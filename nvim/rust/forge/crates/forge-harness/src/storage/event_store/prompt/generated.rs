use anyhow::{Context, Result, ensure};
use forge_provider_api::{DeliveryAttemptId, InvocationScope, SubmissionId, TurnId};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};
use std::{collections::HashSet, path::Path, sync::Arc};

use crate::broker::{Clock, SystemClock};
use crate::exchange::InputConsumption;
use crate::input::{InputDelivery, InputMessage, InputPurpose, InputRoute, UserInputContent};
use crate::provider::{
    ScopeOwner, ThreadOwner,
    session_execution::AcceptedInputDelivery,
    submission::{SubmissionRecord, SubmissionState, SubmissionStore},
};
use crate::storage::{
    SqliteStore,
    event_store::{
        content,
        delivery::{
            self, Delivery, Opening, RecipientDelivery, RecoveryBoundary, Source, Transition,
        },
        exchange,
    },
};

const STREAM_PREFIX: &str = "queued-input:";

/// Reconstruct immutable admission receipts separately from the active owner projection.
pub(crate) type GeneratedInputAdmissions = Vec<(String, InputMessage)>;

/// Accepted result content and its position among the exchange's native items.
pub(in crate::storage::event_store) struct AcceptedCheckInput {
    pub(in crate::storage::event_store) position: i64,
    pub(in crate::storage::event_store) id: String,
    pub(in crate::storage::event_store) receipt: SubmissionId,
    pub(in crate::storage::event_store) content: UserInputContent,
    pub(in crate::storage::event_store) consumption: InputConsumption,
    pub(in crate::storage::event_store) accepted_at_ms: i64,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
struct Phase {
    delivery: InputDelivery,
    route: Option<InputRoute>,
    receipt: Option<SubmissionId>,
    error: Option<String>,
}

#[derive(Serialize)]
struct DispatchBinding<'receipt> {
    receipt: &'receipt SubmissionId,
    attempt: &'receipt DeliveryAttemptId,
    route: InputRoute,
}

impl SqliteStore {
    /// Persist one channel's generated queue changes without recording an editor notification.
    pub(crate) fn save_event_generated_queue(
        connection: &Connection,
        root: &Path,
        session: &str,
        checks: bool,
        messages: &[InputMessage],
        admission: Option<(&str, &str)>,
        removed: &HashSet<&str>,
    ) -> Result<()> {
        let pending = pending_inputs(connection, session)?;
        let mut retained = HashSet::new();
        for message in messages
            .iter()
            .filter(|message| belongs_to_channel(message, checks))
        {
            retained.insert(message.id.as_str());
            let existing = pending
                .iter()
                .find(|delivery| delivery.identity.delivery_id == message.id);
            let Some(existing) = existing else {
                if message.delivery() == InputDelivery::Accepted {
                    let receipt = Phase::of(message)?
                        .receipt
                        .context("accepted delivery has no receipt")?;
                    ensure!(
                        Self::has_event_generated_acceptance(
                            connection,
                            session,
                            &message.id,
                            &receipt
                        )?,
                        "accepted delivery has no durable receipt",
                    );
                    continue;
                }
                let operation = admission
                    .filter(|(_, input)| *input == message.id.as_str())
                    .map_or(message.id.as_str(), |(operation, _)| operation);
                admit(connection, session, operation, message)?;
                continue;
            };
            let phase = Phase::of(message)?;
            if phase.delivery == InputDelivery::Accepted {
                let receipt = phase
                    .receipt
                    .as_ref()
                    .context("accepted delivery has no receipt")?;
                let record = Self::event_prompt_receipt(root, receipt)?;
                verify_receipt(&record, session, &message.id)?;
                ensure!(
                    matches!(record.delivery, SubmissionState::Accepted { .. }),
                    "generated input has no acceptance"
                );
                acknowledge(connection, session, existing, phase, &record, None)?;
            } else {
                save_phase(connection, session, existing, &phase)?;
            }
        }
        for existing in &pending {
            let id = existing.identity.delivery_id.as_str();
            if retained.contains(id) {
                continue;
            }
            let message = read_message(connection, existing)?;
            if !belongs_to_channel(&message, checks)
                || matches!(
                    message.purpose,
                    InputPurpose::ExplicitQuestionContinuation { .. }
                        | InputPurpose::QuestionContinuation { .. }
                ) && !removed.contains(id)
            {
                continue;
            }
            if let Some(phase) = latest_phase(connection, session, existing)?
                && let Some(receipt) = &phase.receipt
            {
                let record = Self::event_prompt_receipt(root, receipt)?;
                verify_receipt(&record, session, id)?;
                if matches!(record.delivery, SubmissionState::Accepted { .. }) {
                    acknowledge(connection, session, existing, phase, &record, None)?;
                    continue;
                }
            }
            settle(connection, session, existing, Transition::Retire)?;
        }
        Ok(())
    }

    /// End only the stopped exchange's pending check deliveries inside its close transaction.
    pub(in crate::storage::event_store) fn retire_stopped_check_deliveries(
        connection: &Connection,
        root: &Path,
        owner: exchange::ExchangeOwner<'_>,
        stopped_at: i64,
    ) -> Result<()> {
        for delivery in pending_inputs(connection, owner.session_id)?
            .iter()
            .filter(|delivery| {
                delivery.original_exchange_id.as_deref() == Some(owner.exchange_id)
                    && matches!(delivery.opening.source, Source::CheckResult { .. })
            })
        {
            if let Some(phase) = latest_phase(connection, owner.session_id, delivery)?
                && let Some(receipt) = &phase.receipt
            {
                let record = Self::event_prompt_receipt(root, receipt)?;
                verify_receipt(&record, owner.session_id, &delivery.identity.delivery_id)?;
                if matches!(record.delivery, SubmissionState::Accepted { .. }) {
                    acknowledge(connection, owner.session_id, delivery, phase, &record, None)?;
                    continue;
                }
            }
            RecipientDelivery {
                session_id: owner.session_id,
                delivery_id: &delivery.identity.delivery_id,
            }
            .transition(
                connection,
                stopped_at,
                delivery.latest_event_id,
                Transition::Retire,
            )?;
        }
        Ok(())
    }

    /// Restore pending generated input and settle native acceptances that survived the old owner.
    pub(crate) fn restore_event_generated_queue(
        connection: &Connection,
        session: &str,
        checks: bool,
        revision: u64,
        submissions: &Arc<SubmissionStore>,
    ) -> Result<Vec<InputMessage>> {
        let mut messages = Vec::new();
        for delivery in pending_inputs(connection, session)? {
            let message = read_message(connection, &delivery)?;
            if !belongs_to_channel(&message, checks) {
                continue;
            }
            let mut phase =
                latest_phase(connection, session, &delivery)?.unwrap_or_else(Phase::queued);
            if let Some(receipt) = &phase.receipt {
                let record = submissions.submission(receipt.as_str())?.record()?;
                verify_receipt(&record, session, &message.id)?;
                match record.delivery {
                    SubmissionState::Accepted { .. } => {
                        acknowledge(connection, session, &delivery, phase, &record, None)?;
                        continue;
                    }
                    SubmissionState::Discarded => {
                        settle(connection, session, &delivery, Transition::Retire)?;
                        continue;
                    }
                    SubmissionState::Sending { .. } => {
                        phase.delivery = InputDelivery::Unknown;
                        phase.error = Some("Delivery requires reconciliation before retry".into());
                    }
                    SubmissionState::Prepared | SubmissionState::Cancelled
                        if phase.delivery != InputDelivery::Failed =>
                    {
                        phase = Phase::queued();
                    }
                    SubmissionState::Prepared | SubmissionState::Cancelled => {}
                }
            } else if phase.delivery == InputDelivery::Delivering {
                phase = Phase::queued();
            }
            save_phase(connection, session, &delivery, &phase)?;
            let turn = message.turn().cloned().map(Box::new);
            messages.push(InputMessage::restore_prompt(
                message.into_draft(),
                revision,
                turn,
                phase.delivery,
                phase.route,
                phase.receipt,
                phase.error,
            )?);
        }
        Ok(messages)
    }

    /// Load immutable source admissions used to deduplicate completed check batches.
    pub(crate) fn event_generated_admissions(
        connection: &Connection,
        session: &str,
        checks: bool,
    ) -> Result<GeneratedInputAdmissions> {
        let mut statement = connection.prepare(
            "SELECT details, stream_id FROM session_event
             WHERE session_id = ?1 AND kind GLOB 'delivery_*' AND kind = 'delivery_opened'
             AND stream_id GLOB 'queued-input:*' ORDER BY event_id",
        )?;
        let mut rows = statement.query([session])?;
        let mut admissions = Vec::new();
        while let Some(row) = rows.next()? {
            let opening: Opening = serde_json::from_str(&row.get::<_, String>(0)?)?;
            if matches!(opening.source, Source::CheckResult { .. }) == checks {
                let message = read_stream(connection, &row.get::<_, String>(1)?)?;
                admissions.push((opening.operation_id, message));
            }
        }
        Ok(admissions)
    }

    /// Recognize a settled generated delivery from its exact provider receipt.
    pub(crate) fn has_event_generated_acceptance(
        connection: &Connection,
        session: &str,
        id: &str,
        receipt: &SubmissionId,
    ) -> Result<bool> {
        let phase: Option<String> = connection
            .query_row(
                "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2
             AND kind = 'queued_input_phase' ORDER BY event_id DESC LIMIT 1",
                params![session, id],
                |row| row.get(0),
            )
            .optional()?;
        let phase = phase
            .map(|phase| serde_json::from_str::<Phase>(&phase))
            .transpose()?;
        Ok(phase.is_some_and(|phase| {
            phase.delivery == InputDelivery::Accepted && phase.receipt.as_ref() == Some(receipt)
        }))
    }

    /// Bind a claimed generated delivery to its exact invocation before dispatch.
    pub(crate) fn bind_event_generated_dispatch(
        connection: &Connection,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        id: &str,
    ) -> Result<bool> {
        ensure!(
            !connection.is_autocommit(),
            "generated input dispatch requires a transaction"
        );
        let owner = scope.owner();
        let session = owner.session_id().as_str();
        let pending = pending_inputs(connection, session)?;
        let Some(delivery) = pending
            .iter()
            .find(|delivery| delivery.identity.delivery_id == id)
        else {
            return Ok(false);
        };
        verify_receipt(record, session, id)?;
        ensure!(
            record.request.owner()? == owner
                && matches!(record.delivery, SubmissionState::Prepared),
            "generated input does not own a prepared attempt",
        );
        let mut phase = latest_phase(connection, session, delivery)?
            .context("generated input has no claimed delivery")?;
        let claim = phase
            .route
            .context("generated input has no claimed route")?;
        let receipt = SubmissionId::try_from(record.id.as_str())?;
        ensure!(
            phase.delivery == InputDelivery::Delivering
                && phase.receipt.as_ref().is_none_or(|bound| bound == &receipt),
            "generated input changed its pending claim",
        );
        ensure!(
            owns_destination(connection, delivery, scope, claim)?,
            "generated input targets another invocation",
        );
        let route = invocation_route(claim, scope, record)
            .context("generated input targets another invocation")?;
        let previous: Option<bool> = connection.query_row(
            "SELECT exchange_id = ?4 AND turn_id = ?5 AND json_extract(details, '$.route') = ?6
             FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = 'queued_input_bound'
               AND json_extract(details, '$.receipt') = ?3 AND json_extract(details, '$.attempt') = ?7
             ORDER BY event_id DESC LIMIT 1",
            params![session, id, receipt.as_str(), scope.exchange_id.as_str(), scope.turn_id.as_str(),
                match route { InputRoute::Turn => "turn", InputRoute::Steering => "steering" }, record.attempt_id.as_str()],
            |row| row.get(0),
        ).optional()?;
        ensure!(
            previous != Some(false),
            "generated input attempt is bound to another invocation"
        );
        if previous.is_none() {
            let details = serde_json::to_string(&DispatchBinding {
                receipt: &receipt,
                attempt: &record.attempt_id,
                route,
            })?;
            let written = connection.execute(
                "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
                 SELECT session_id, exchange_id, turn_id, ?4, 'queued_input_bound', ?5, ?6
                 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                   AND kind = 'turn_requested'",
                params![session, scope.exchange_id.as_str(), scope.turn_id.as_str(), id, SystemClock.now_ms(), details],
            )?;
            ensure!(written == 1, "generated input has no admitted turn");
        }
        phase.receipt = Some(receipt);
        save_phase(connection, session, delivery, &phase)?;
        Ok(true)
    }

    /// Settle generated input without projecting another authored user row.
    pub(crate) fn retain_event_generated_acceptance(
        connection: &Connection,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        id: &str,
        consumed: bool,
    ) -> Result<bool> {
        let owner = scope.owner();
        let session = owner.session_id().as_str();
        let receipt = SubmissionId::try_from(record.id.as_str())?;
        let pending = pending_inputs(connection, session)?;
        let Some(delivery) = pending
            .iter()
            .find(|delivery| delivery.identity.delivery_id == id)
        else {
            return Self::has_event_generated_acceptance(connection, session, id, &receipt);
        };
        verify_receipt(record, session, id)?;
        ensure!(
            record.request.owner()? == owner,
            "generated receipt has another owner"
        );
        let phase = latest_phase(connection, session, delivery)?
            .context("generated input has no claimed route")?;
        ensure!(
            phase.receipt.as_ref() == Some(&receipt),
            "generated input acceptance does not match its active receipt",
        );
        ensure!(
            matches!(record.delivery, SubmissionState::Accepted { .. })
                || consumed && matches!(record.delivery, SubmissionState::Sending { .. }),
            "generated receipt has no provider acceptance",
        );
        acknowledge(connection, session, delivery, phase, record, Some(scope))?;
        Ok(true)
    }
}

/// Read acknowledged check batches with the consumption state needed to replay their source.
pub(in crate::storage::event_store) fn accepted_check_inputs(
    connection: &Connection,
    session: &str,
    exchange: &str,
    cutoff: i64,
    read_messages: bool,
) -> Result<Vec<AcceptedCheckInput>> {
    let mut statement = connection.prepare_cached(
        "SELECT acknowledgement.event_id, acknowledgement.occurred_at_ms, acknowledgement.item_id,
                opening.stream_id, phase.details, request.event_id, slot.turn_id
         FROM session_event AS acknowledgement
         JOIN session_event AS opening ON opening.event_id = (
             SELECT event_id FROM session_event
             WHERE session_id = ?1 AND item_id = acknowledgement.item_id
               AND kind GLOB 'delivery_*' AND kind = 'delivery_opened'
               AND event_id < acknowledgement.event_id
             ORDER BY event_id LIMIT 1
         )
         LEFT JOIN session_event AS phase ON phase.event_id = (
             SELECT event_id FROM session_event
             WHERE session_id = ?1 AND item_id = acknowledgement.item_id
               AND kind = 'queued_input_phase' AND event_id < acknowledgement.event_id
             ORDER BY event_id DESC LIMIT 1
         )
         LEFT JOIN session_event AS binding ON binding.event_id = (
             SELECT event_id FROM session_event
             WHERE session_id = ?1 AND item_id = acknowledgement.item_id
               AND kind = 'queued_input_bound' AND exchange_id = ?2
               AND json_extract(details, '$.receipt') = json_extract(phase.details, '$.receipt')
               AND json_extract(details, '$.route') = json_extract(phase.details, '$.route')
               AND event_id < acknowledgement.event_id
             ORDER BY event_id DESC LIMIT 1
         )
         LEFT JOIN session_event AS request ON request.turn_id = coalesce(phase.turn_id, binding.turn_id)
               AND request.session_id = ?1 AND request.exchange_id = ?2
               AND request.kind IN ('turn_requested', 'turn_resolved', 'turn_finished')
               AND request.kind = 'turn_requested' AND request.event_id < acknowledgement.event_id
         LEFT JOIN session_event AS slot ON slot.kind = 'steering_source_slot'
               AND slot.item_id = json_extract(phase.details, '$.receipt')
               AND slot.session_id = ?1 AND slot.exchange_id = ?2 AND slot.turn_id = request.turn_id
               AND slot.event_id <= ?3 AND ?4
         WHERE acknowledgement.session_id = ?1 AND acknowledgement.exchange_id = ?2
           AND acknowledgement.kind = 'delivery_acknowledged' AND acknowledgement.event_id <= ?3
           AND opening.exchange_id = ?2 AND opening.stream_id GLOB 'queued-input:*'
           AND json_extract(opening.details, '$.source.kind') = 'check_result'
         ORDER BY acknowledgement.event_id",
    )?;
    let mut rows = statement.query(params![session, exchange, cutoff, read_messages])?;
    let mut inputs = Vec::new();
    while let Some(row) = rows.next()? {
        let acknowledgement: i64 = row.get(0)?;
        let id: String = row.get(2)?;
        let stream: String = row.get(3)?;
        let details: Option<String> = row.get(4)?;
        let phase: Phase = serde_json::from_str(
            &details.context("acknowledged check result has no delivery phase")?,
        )?;
        ensure!(
            phase.delivery == InputDelivery::Accepted,
            "check acknowledgement has no acceptance"
        );
        let route = phase
            .route
            .context("accepted check result has no delivery route")?;
        let receipt = phase
            .receipt
            .context("accepted check result has no provider receipt")?;
        let request: Option<i64> = row.get(5)?;
        let echo_turn: Option<String> = row.get(6)?;
        let message = read_stream(connection, &stream)?;
        let InputPurpose::CheckResult {
            exchange_id,
            run_id,
        } = &message.purpose
        else {
            anyhow::bail!("check delivery opened for another input purpose");
        };
        ensure!(
            message.id == id && exchange_id == exchange,
            "check delivery ownership changed"
        );
        let turn = message
            .turn()
            .context("check delivery has no typed result")?;
        let mut results = turn.check_results();
        let result = results
            .next()
            .context("check delivery contains no results")?;
        let additional_results: Vec<_> = results.cloned().collect();
        ensure!(
            result.run_id == *run_id
                && result.exchange_id == exchange
                && additional_results
                    .iter()
                    .all(|result| result.exchange_id == exchange),
            "check delivery contains results for another exchange",
        );
        inputs.push(AcceptedCheckInput {
            position: match route {
                InputRoute::Turn => request.unwrap_or(acknowledgement),
                InputRoute::Steering => acknowledgement,
            },
            id,
            receipt,
            content: UserInputContent::CheckResult {
                result: Box::new(result.clone()),
                additional_results,
            },
            // Replay the matching native echo before applying its retained source marker.
            consumption: match (route, echo_turn) {
                (InputRoute::Turn, _) => InputConsumption::Consumed,
                (InputRoute::Steering, Some(turn_id)) => InputConsumption::AwaitingConsumption {
                    invocation: InvocationScope {
                        thread_id: ThreadOwner::root(session).thread_id(),
                        exchange_id: exchange.into(),
                        turn_id: TurnId::new(turn_id)?,
                    },
                },
                (InputRoute::Steering, None) => InputConsumption::Unconfirmed,
            },
            accepted_at_ms: row.get(1)?,
        });
    }
    inputs.sort_by_key(|input| input.position);
    Ok(inputs)
}

fn pending_inputs(connection: &Connection, session: &str) -> Result<Vec<Delivery>> {
    let close = exchange::latest_local_close(connection, session)?;
    let boundary = close.as_ref().map(|close| RecoveryBoundary {
        event_id: close.event_id,
        pending: &close.details.pending_deliveries,
    });
    Ok(delivery::recover(connection, session, boundary)?
        .into_iter()
        .filter(|delivery| {
            delivery
                .stream_id
                .as_deref()
                .is_some_and(|stream| stream.starts_with(STREAM_PREFIX))
        })
        .collect())
}

fn admit(
    connection: &Connection,
    session: &str,
    operation: &str,
    message: &InputMessage,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "generated input requires a write transaction"
    );
    ensure!(
        !message.id.is_empty() && !message.text.trim().is_empty(),
        "generated input identity and text are required"
    );
    let (source, exchange) = match &message.purpose {
        InputPurpose::User => anyhow::bail!("user prompt requires its canonical prompt row"),
        InputPurpose::CheckResult { exchange_id, .. } => {
            let input = message
                .turn()
                .context("check delivery has no typed result")?;
            ensure!(
                message.config.is_none() && message.attachments.is_empty(),
                "check delivery contains user settings"
            );
            let check_ids = input
                .check_results()
                .flat_map(|result| result.checks.iter().map(|check| check.id.clone()))
                .collect();
            (
                Source::CheckResult { check_ids },
                Some(exchange_id.as_str()),
            )
        }
        InputPurpose::Question { question_id, .. } => (
            Source::QuestionAnswer {
                question_ids: vec![question_id.as_str().to_owned()],
            },
            None,
        ),
        InputPurpose::ExplicitQuestionContinuation { exchange } => {
            (Source::Continuation, Some(exchange.id().as_str()))
        }
        InputPurpose::QuestionContinuation { exchange_id } => {
            (Source::Continuation, Some(exchange_id.as_str()))
        }
        InputPurpose::Clarification { .. }
        | InputPurpose::TaskEntry { .. }
        | InputPurpose::TaskContinuation { .. } => (Source::Continuation, None),
    };
    let turn = message.turn().cloned().map(Box::new);
    let opened = InputMessage::restore_prompt(
        message.clone().into_draft(),
        0,
        turn,
        InputDelivery::Queued,
        None,
        None,
        None,
    )?;
    let stream = format!(
        "{STREAM_PREFIX}{}",
        crate::plan::digest(&serde_json::to_vec(&(session, &message.id))?)
    );
    content::append(connection, &stream, 0, &serde_json::to_string(&opened)?)?;
    RecipientDelivery {
        session_id: session,
        delivery_id: &message.id,
    }
    .open(
        connection,
        SystemClock.now_ms(),
        exchange,
        &Opening {
            operation_id: operation.to_owned(),
            source,
        },
        Some(&stream),
    )?;
    Ok(())
}

fn read_stream(connection: &Connection, stream: &str) -> Result<InputMessage> {
    let content = content::read_characters(connection, stream, 0, usize::MAX)?.content;
    Ok(serde_json::from_str(&content)?)
}

fn read_message(connection: &Connection, delivery: &Delivery) -> Result<InputMessage> {
    let message = read_stream(
        connection,
        delivery
            .stream_id
            .as_deref()
            .context("generated delivery has no input")?,
    )?;
    ensure!(
        message.id == delivery.identity.delivery_id,
        "generated delivery input identity changed"
    );
    Ok(message)
}

fn is_check(message: &InputMessage) -> bool {
    matches!(message.purpose, InputPurpose::CheckResult { .. })
}

fn belongs_to_channel(message: &InputMessage, checks: bool) -> bool {
    !matches!(message.purpose, InputPurpose::User) && is_check(message) == checks
}

fn verify_receipt(
    record: &crate::provider::submission::SubmissionRecord,
    session: &str,
    id: &str,
) -> Result<()> {
    ensure!(
        record.request.harness_session_id == session
            && record.input_message_id.as_deref() == Some(id),
        "generated receipt belongs to another input",
    );
    Ok(())
}

fn invocation_route(
    claim: InputRoute,
    scope: &InvocationScope,
    record: &SubmissionRecord,
) -> Option<InputRoute> {
    match record.steering_target() {
        None if claim == InputRoute::Turn => Some(InputRoute::Turn),
        // A rejected steer rotates its attempt and authenticates the successor as a TurnPrompt.
        Some((target, AcceptedInputDelivery::TurnPrompt)) if target == scope => {
            Some(InputRoute::Turn)
        }
        Some((target, AcceptedInputDelivery::Steering))
            if target == scope && claim == InputRoute::Steering =>
        {
            Some(InputRoute::Steering)
        }
        _ => None,
    }
}

fn owns_destination(
    connection: &Connection,
    delivery: &Delivery,
    scope: &InvocationScope,
    route: InputRoute,
) -> Result<bool> {
    if delivery
        .original_exchange_id
        .as_deref()
        .is_none_or(|original| original == scope.exchange_id.as_str())
    {
        return Ok(true);
    }
    if route != InputRoute::Turn
        || !matches!(
            read_message(connection, delivery)?.purpose,
            InputPurpose::ExplicitQuestionContinuation { .. }
                | InputPurpose::QuestionContinuation { .. }
        )
    {
        return Ok(false);
    }
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
           AND item_id = ?3 AND kind = 'exchange_generated_input')",
        params![
            scope.owner().session_id().as_str(),
            scope.exchange_id.as_str(),
            delivery.identity.delivery_id
        ],
        |row| row.get(0),
    )?)
}

fn settle(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    transition: Transition<'_>,
) -> Result<()> {
    let check_acknowledgement = matches!(transition, Transition::Acknowledge)
        && matches!(delivery.opening.source, Source::CheckResult { .. });
    let now = SystemClock.now_ms();
    let acknowledgement = RecipientDelivery {
        session_id: session,
        delivery_id: &delivery.identity.delivery_id,
    }
    .transition(connection, now, delivery.latest_event_id, transition)?;
    if check_acknowledgement {
        record_delivered_check_results(connection, session, delivery, acknowledgement, now)?;
    }
    Ok(())
}

fn record_delivered_check_results(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    acknowledgement: i64,
    now: i64,
) -> Result<()> {
    use super::super::check::result::{self, DeliveryPosition};

    let exchange_id = delivery
        .original_exchange_id
        .as_deref()
        .context("check result has no owning exchange")?;
    let message = read_message(connection, delivery)?;
    let typed = message
        .turn()
        .context("check delivery has no typed result")?;
    let phase = latest_phase(connection, session, delivery)?
        .context("check result has no accepted phase")?;
    ensure!(
        phase.delivery == InputDelivery::Accepted,
        "check result lacks delivery acceptance"
    );
    let route = phase
        .route
        .context("accepted check result has no delivery route")?;
    let receipt = phase
        .receipt
        .context("check result has no accepted receipt")?;
    let source = if route == InputRoute::Turn {
        connection.prepare_cached(
            "SELECT request.event_id FROM session_event AS request
             WHERE request.session_id = ?1 AND request.exchange_id = ?2 AND request.kind = 'turn_requested'
               AND request.event_id < ?5 AND request.turn_id = coalesce((
                 SELECT phase.turn_id FROM session_event AS phase WHERE phase.session_id = ?1
                   AND phase.item_id = ?3 AND phase.kind = 'queued_input_phase' AND phase.event_id < ?5
                 ORDER BY phase.event_id DESC LIMIT 1
               ), (
                 SELECT binding.turn_id FROM session_event AS binding WHERE binding.session_id = ?1
                   AND binding.exchange_id = ?2 AND binding.item_id = ?3 AND binding.kind = 'queued_input_bound'
                   AND json_extract(binding.details, '$.receipt') = ?4 AND json_extract(binding.details, '$.route') = 'turn'
                   AND binding.event_id < ?5 ORDER BY binding.event_id DESC LIMIT 1
               ))",
        )?.query_row(params![session, exchange_id, delivery.identity.delivery_id, receipt.as_str(), acknowledgement],
            |row| row.get(0)).optional()?.unwrap_or(acknowledgement)
    } else {
        acknowledgement
    };
    let owner = exchange::ExchangeOwner {
        session_id: session,
        exchange_id,
    };
    let position = DeliveryPosition {
        source_event_id: source,
        acknowledgement_event_id: acknowledgement,
    };
    for run in typed.check_results().filter(|run| run.complete) {
        ensure!(
            run.exchange_id == exchange_id,
            "delivered check result crossed its exchange"
        );
        result::record(connection, owner, &run.run_id, &position, now)?;
    }
    Ok(())
}

fn acknowledge(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    mut phase: Phase,
    record: &SubmissionRecord,
    scope: Option<&InvocationScope>,
) -> Result<()> {
    let scope = scope.or_else(|| record.steering_target().map(|(scope, _)| scope));
    if let Some(scope) = scope {
        let claim = phase
            .route
            .context("generated input has no claimed route")?;
        ensure!(
            record.request.owner()? == scope.owner()
                && owns_destination(connection, delivery, scope, claim)?,
            "generated receipt belongs to another invocation",
        );
        phase.route = Some(
            invocation_route(claim, scope, record)
                .context("generated receipt belongs to another invocation")?,
        );
    }
    phase.delivery = InputDelivery::Accepted;
    phase.error = None;
    save_phase_with_scope(connection, session, delivery, &phase, scope)?;
    settle(connection, session, delivery, Transition::Acknowledge)
}

impl Phase {
    fn queued() -> Self {
        Self {
            delivery: InputDelivery::Queued,
            route: None,
            receipt: None,
            error: None,
        }
    }

    fn of(message: &InputMessage) -> Result<Self> {
        Ok(Self {
            delivery: message.delivery(),
            route: message.route(),
            receipt: message
                .submission_id()
                .map(SubmissionId::try_from)
                .transpose()?,
            error: message.error().map(str::to_owned),
        })
    }
}

fn latest_phase(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
) -> Result<Option<Phase>> {
    let phase: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2
         AND kind = 'queued_input_phase' ORDER BY event_id DESC LIMIT 1",
            params![session, delivery.identity.delivery_id],
            |row| row.get(0),
        )
        .optional()?;
    phase
        .map(|phase| serde_json::from_str(&phase).map_err(Into::into))
        .transpose()
}

fn save_phase(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    phase: &Phase,
) -> Result<()> {
    save_phase_with_scope(connection, session, delivery, phase, None)
}

fn save_phase_with_scope(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    phase: &Phase,
    scope: Option<&InvocationScope>,
) -> Result<()> {
    if latest_phase(connection, session, delivery)?
        .as_ref()
        .unwrap_or(&Phase::queued())
        == phase
    {
        return Ok(());
    }
    connection.execute(
        "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details, exchange_id, turn_id)
         VALUES (?1, ?2, 'queued_input_phase', ?3, ?4, ?5, ?6)",
        params![session, delivery.identity.delivery_id, SystemClock.now_ms(), serde_json::to_string(phase)?,
            scope.map(|scope| scope.exchange_id.as_str()), scope.map(|scope| scope.turn_id.as_str())],
    )?;
    Ok(())
}
