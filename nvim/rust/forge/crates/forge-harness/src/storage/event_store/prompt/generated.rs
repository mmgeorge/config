use anyhow::{Context, Result, ensure};
use forge_provider_api::{InvocationScope, SubmissionId};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};
use std::{
    collections::{HashMap, HashSet},
    path::Path,
    sync::Arc,
};

use crate::broker::{Clock, SystemClock};
use crate::exchange::InputConsumption;
use crate::input::{
    InputDelivery, InputDraft, InputIntent, InputMessage, InputPurpose, InputRoute,
    UserInputContent,
};
use crate::provider::{
    ScopeOwner,
    session_execution::AcceptedInputDelivery,
    submission::{SendAttemptState, SubmissionRecord, SubmissionStore},
};
use crate::storage::{
    SqliteStore,
    event_store::{
        admission::row_id,
        check::{CheckOwner, record as check_record},
        content,
        delivery::{
            self, Delivery, Opening, RecipientDelivery, RecoveryBoundary, Source, Transition,
        },
        exchange,
    },
    objects::ObjectStore,
};

const STREAM_PREFIX: &str = "queued-input:";

/// Reconstruct immutable admission receipts separately from the active owner projection.
pub(crate) type GeneratedInputAdmissions = Vec<(String, InputMessage)>;

/// Accepted result content and its position among the exchange's native items.
pub(in crate::storage::event_store) struct AcceptedCheckInput {
    pub(in crate::storage::event_store) position: i64,
    pub(in crate::storage::event_store) id: String,
    pub(in crate::storage::event_store) content: UserInputContent,
    pub(in crate::storage::event_store) consumption: InputConsumption,
    pub(in crate::storage::event_store) accepted_at_ms: i64,
}

#[derive(Serialize, Deserialize)]
struct DispatchBinding {
    route: InputRoute,
}

#[derive(Serialize, Deserialize)]
struct Acceptance {
    source_position: i64,
    consumed: bool,
}

impl SqliteStore {
    /// Rebuild a fresh internal check inbox from collected results under unfinished exchanges.
    pub(crate) fn restore_collected_check_queue(
        connection: &Connection,
        root: &Path,
        session: &str,
        revision: u64,
    ) -> Result<Vec<InputMessage>> {
        for delivery in pending_inputs(connection, session)? {
            if matches!(delivery.opening.source, Source::CheckResult { .. }) {
                settle(connection, session, &delivery, Transition::Retire)?;
            }
        }
        let mut messages = Vec::new();
        let objects = ObjectStore::open_version(root, crate::storage::state::VERSION)?;
        for exchange in exchange::unfinished_exchanges(connection, session)? {
            let owner = exchange::ExchangeOwner {
                session_id: session,
                exchange_id: &exchange.exchange_id,
            };
            for run_id in check_record::replayable_results(connection, owner)? {
                let saved = check_record::current(
                    connection,
                    CheckOwner {
                        exchange: owner,
                        check_id: &run_id,
                    },
                )?
                .context("collected replay check has no saved row")?;
                let run = saved
                    .load_result(connection, &objects, owner)?
                    .context("collected replay check has no saved result")?;
                let turn = forge_provider_api::forge::TurnInput::new(
                    forge_provider_api::forge::TurnKind::CheckResult {
                        result: crate::checks::completion::result(&run, owner.exchange_id),
                    },
                );
                let id = format!("check-replay:{}", uuid::Uuid::new_v4());
                let message = InputMessage::restore_prompt(
                    InputDraft {
                        id,
                        text: turn.label(),
                        purpose: InputPurpose::CheckResult {
                            exchange_id: owner.exchange_id.to_owned(),
                            run_id: run_id.clone(),
                        },
                        attachments: Vec::new(),
                        config: None,
                        intent: InputIntent::Auto,
                    },
                    revision,
                    Some(Box::new(turn)),
                    InputDelivery::Queued,
                    None,
                    None,
                    None,
                )?;
                connection.execute(
                    "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms)
                     VALUES (?1, ?2, ?3, 'check_replay_requested', ?4)",
                    params![session, owner.exchange_id, run_id, SystemClock.now_ms()],
                )?;
                admit(connection, session, &message.id, &message)?;
                messages.push(message);
            }
        }
        Ok(messages)
    }

    /// Persist one channel's generated queue changes without recording an editor notification.
    pub(crate) fn save_event_generated_queue(
        connection: &Connection,
        root: &Path,
        session: &str,
        checks: bool,
        messages: &[InputMessage],
        admission: Option<(&str, &str)>,
        removed: &HashMap<&str, Option<&str>>,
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
            if message.delivery() == InputDelivery::Accepted {
                let receipt = message
                    .submission_id()
                    .map(SubmissionId::try_from)
                    .transpose()?
                    .context("accepted delivery has no receipt")?;
                let record = Self::event_prompt_receipt(root, &receipt)?;
                verify_receipt(&record, session, &message.id)?;
                ensure!(
                    matches!(record.delivery, SendAttemptState::Accepted { .. }),
                    "generated input has no acceptance"
                );
                let scope =
                    delivery_scope(&record).context("generated input has no admitted dispatch")?;
                if let Some(existing) = existing {
                    acknowledge(connection, session, existing, &record, scope, false)?;
                } else {
                    ensure!(
                        generated_acceptance(connection, session, &message.id, scope)?,
                        "accepted generated input has no durable evidence"
                    );
                }
            } else if existing.is_none() {
                let operation = admission
                    .filter(|(_, input)| *input == message.id.as_str())
                    .map_or(message.id.as_str(), |(operation, _)| operation);
                admit(connection, session, operation, message)?;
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
                ) && !removed.contains_key(id)
            {
                continue;
            }
            // Settlement can reach the owner before the receipt watch or native echo.
            // Preserve proven acceptance in the same transaction that removes the input.
            if let Some(Some(submission)) = removed.get(id) {
                let record =
                    Self::event_prompt_receipt(root, &SubmissionId::try_from(*submission)?)?;
                verify_receipt(&record, session, id)?;
                if matches!(record.delivery, SendAttemptState::Accepted { .. }) {
                    let scope = delivery_scope(&record)
                        .context("accepted generated input has no admitted dispatch")?;
                    acknowledge(connection, session, existing, &record, scope, false)?;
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
        _root: &Path,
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

    /// Restore pending workflow work with a fresh live send attempt.
    pub(crate) fn restore_event_generated_queue(
        connection: &Connection,
        session: &str,
        checks: bool,
        revision: u64,
        _submissions: &Arc<SubmissionStore>,
    ) -> Result<Vec<InputMessage>> {
        let mut messages = Vec::new();
        for delivery in pending_inputs(connection, session)? {
            let message = read_message(connection, &delivery)?;
            if !belongs_to_channel(&message, checks) {
                continue;
            }
            let turn = message.turn().cloned().map(Box::new);
            messages.push(InputMessage::restore_prompt(
                message.into_draft(),
                revision,
                turn,
                InputDelivery::Queued,
                None,
                None,
                None,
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

    /// Recognize settled generated input addressed to the originating exchange.
    pub(crate) fn has_event_generated_acceptance(
        connection: &Connection,
        session: &str,
        scope: &InvocationScope,
        id: &str,
        record: &SubmissionRecord,
    ) -> Result<bool> {
        if delivery_scope(record) != Some(scope) {
            return Ok(false);
        }
        verify_receipt(record, session, id)?;
        generated_acceptance(connection, session, id, scope)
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
                && matches!(record.delivery, SendAttemptState::Prepared),
            "generated input does not own a prepared attempt",
        );
        let route = invocation_route(scope, record)
            .context("generated input targets another invocation")?;
        ensure!(
            owns_destination(connection, delivery, scope, route)?,
            "generated input targets another exchange"
        );
        let details = serde_json::to_string(&DispatchBinding { route })?;
        let written = connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
             SELECT session_id, exchange_id, turn_id, ?4, 'generated_input_dispatched', ?5, ?6
             FROM session_event AS requested
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND kind = 'turn_requested'
               AND NOT EXISTS (
                 SELECT 1 FROM session_event AS dispatched
                 WHERE dispatched.session_id = ?1 AND dispatched.exchange_id = ?2
                   AND dispatched.turn_id = ?3 AND dispatched.item_id = ?4
                   AND dispatched.kind = 'generated_input_dispatched' AND dispatched.details = ?6
               )",
            params![session, scope.exchange_id.as_str(), scope.turn_id.as_str(), id, SystemClock.now_ms(), details],
        )?;
        ensure!(
            written == 1 || generated_route(connection, session, id, scope)?.is_some(),
            "generated input has no admitted turn"
        );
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
        let pending = pending_inputs(connection, session)?;
        let Some(delivery) = pending
            .iter()
            .find(|delivery| delivery.identity.delivery_id == id)
        else {
            let accepted = generated_acceptance(connection, session, id, scope)?;
            if accepted {
                verify_receipt(record, session, id)?;
                ensure!(
                    record.request.owner()? == owner && delivery_scope(record) == Some(scope),
                    "generated acceptance belongs to another invocation"
                );
            }
            if accepted && consumed {
                let exchange_id = scope.exchange_id.as_str();
                let turn_id = scope.turn_id.as_str();
                connection.execute(
                    "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms)
                     SELECT ?1, ?2, ?3, ?4, 'generated_check_input_consumed', ?5
                     WHERE EXISTS (
                       SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                         AND turn_id = ?3 AND item_id = ?4 AND kind = 'generated_check_input_accepted'
                         AND json_extract(details, '$.consumed') = 0
                     ) AND NOT EXISTS (
                       SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                         AND turn_id = ?3 AND item_id = ?4 AND kind = 'generated_check_input_consumed'
                     )",
                    params![session, exchange_id, turn_id, id, SystemClock.now_ms()],
                )?;
            }
            return Ok(accepted);
        };
        verify_receipt(record, session, id)?;
        ensure!(
            record.request.owner()? == owner,
            "generated receipt has another owner"
        );
        ensure!(
            matches!(record.delivery, SendAttemptState::Accepted { .. })
                || consumed && matches!(record.delivery, SendAttemptState::Sending { .. }),
            "generated receipt has no provider acceptance",
        );
        acknowledge(connection, session, delivery, record, scope, consumed)?;
        Ok(true)
    }
}

/// Read acknowledged check batches with the consumption state needed to replay their source.
pub(in crate::storage::event_store) fn accepted_check_inputs(
    connection: &Connection,
    session: &str,
    exchange: &str,
    cutoff: i64,
) -> Result<Vec<AcceptedCheckInput>> {
    let mut statement = connection.prepare_cached(
        "SELECT accepted.occurred_at_ms, accepted.item_id, accepted.stream_id, accepted.details,
                EXISTS (SELECT 1 FROM session_event AS consumed WHERE consumed.session_id = accepted.session_id
                    AND consumed.exchange_id = accepted.exchange_id AND consumed.turn_id = accepted.turn_id
                    AND consumed.item_id = accepted.item_id AND consumed.kind = 'generated_check_input_consumed'
                    AND consumed.event_id <= ?3)
         FROM session_event AS accepted
         WHERE accepted.session_id = ?1 AND accepted.exchange_id = ?2
           AND accepted.kind = 'generated_check_input_accepted' AND accepted.event_id <= ?3
         ORDER BY accepted.event_id",
    )?;
    let mut rows = statement.query(params![session, exchange, cutoff])?;
    let mut inputs = Vec::new();
    while let Some(row) = rows.next()? {
        let id: String = row.get(1)?;
        let stream: String = row.get(2)?;
        let acceptance: Acceptance = serde_json::from_str(&row.get::<_, String>(3)?)?;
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
            position: acceptance.source_position,
            id,
            content: UserInputContent::CheckResult {
                result: Box::new(result.clone()),
                additional_results,
            },
            consumption: if acceptance.consumed || row.get::<_, bool>(4)? {
                InputConsumption::Consumed
            } else {
                InputConsumption::Unconfirmed
            },
            accepted_at_ms: row.get(0)?,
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
        InputPurpose::ChildResults { .. } => {
            anyhow::bail!("child results require their recipient inbox")
        }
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

fn invocation_route(scope: &InvocationScope, record: &SubmissionRecord) -> Option<InputRoute> {
    match record.steering_target() {
        None => Some(InputRoute::Turn),
        Some((target, delivery)) if target == scope => Some(match delivery {
            AcceptedInputDelivery::TurnPrompt => InputRoute::Turn,
            AcceptedInputDelivery::Steering => InputRoute::Steering,
        }),
        _ => None,
    }
}

fn delivery_scope(record: &SubmissionRecord) -> Option<&InvocationScope> {
    record
        .steering_target()
        .map(|(scope, _)| scope)
        .or_else(|| record.turn_scope())
}

fn generated_route(
    connection: &Connection,
    session: &str,
    id: &str,
    scope: &InvocationScope,
) -> Result<Option<InputRoute>> {
    let details = connection
        .query_row(
            "SELECT details FROM session_event
         WHERE session_id = ?1 AND item_id = ?2 AND kind = 'generated_input_dispatched'
           AND exchange_id = ?3 AND turn_id = ?4
         ORDER BY event_id DESC LIMIT 1",
            params![
                session,
                id,
                row_id(scope.exchange_id.as_str())?,
                row_id(scope.turn_id.as_str())?
            ],
            |row| row.get::<_, String>(0),
        )
        .optional()?;
    details
        .map(|details| {
            let binding: DispatchBinding = serde_json::from_str(&details)?;
            Ok(binding.route)
        })
        .transpose()
}

fn generated_acceptance(
    connection: &Connection,
    session: &str,
    id: &str,
    scope: &InvocationScope,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1 AND item_id = ?2
           AND kind IN ('generated_input_accepted', 'generated_check_input_accepted')
           AND exchange_id = ?3 AND turn_id = ?4)",
        params![
            session,
            id,
            row_id(scope.exchange_id.as_str())?,
            row_id(scope.turn_id.as_str())?
        ],
        |row| row.get(0),
    )?)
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
    RecipientDelivery {
        session_id: session,
        delivery_id: &delivery.identity.delivery_id,
    }
    .transition(
        connection,
        SystemClock.now_ms(),
        delivery.latest_event_id,
        transition,
    )?;
    Ok(())
}

fn acknowledge(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    record: &SubmissionRecord,
    scope: &InvocationScope,
    consumed: bool,
) -> Result<()> {
    let id = &delivery.identity.delivery_id;
    let exchange_id = scope.exchange_id.as_str();
    let turn_id = scope.turn_id.as_str();
    let route = match generated_route(connection, session, id, scope)? {
        Some(route) => route,
        None => {
            let admission =
                super::super::admitted_input::read(connection, session, exchange_id, turn_id)?
                    .context("generated input has no admitted turn")?;
            ensure!(
                admission.input_id() == Some(id.as_str()),
                "generated input has no matching admission"
            );
            InputRoute::Turn
        }
    };
    ensure!(
        delivery_scope(record) == Some(scope)
            && invocation_route(scope, record) == Some(route)
            && owns_destination(connection, delivery, scope, route)?,
        "generated acceptance belongs to another invocation"
    );
    record_generated_input_acceptance(
        connection,
        session,
        delivery,
        exchange_id,
        turn_id,
        route,
        consumed,
        SystemClock.now_ms(),
    )
}

/// Commit an addressed generated-input acknowledgement and check dependency evidence together.
pub(in crate::storage::event_store) fn record_generated_input_acceptance(
    connection: &Connection,
    session: &str,
    delivery: &Delivery,
    exchange_id: &str,
    turn_id: &str,
    route: InputRoute,
    consumed: bool,
    now: i64,
) -> Result<()> {
    use super::super::check::result::{self, DeliveryPosition};

    let acknowledgement = RecipientDelivery {
        session_id: session,
        delivery_id: &delivery.identity.delivery_id,
    }
    .transition(
        connection,
        now,
        delivery.latest_event_id,
        Transition::Acknowledge,
    )?;
    let source_position = match route {
        InputRoute::Steering => acknowledgement,
        InputRoute::Turn => connection.query_row(
            "SELECT event_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
               AND turn_id = ?3 AND kind = 'turn_requested'",
            params![session, exchange_id, turn_id],
            |row| row.get(0),
        )?,
    };
    let is_check = matches!(delivery.opening.source, Source::CheckResult { .. });
    let kind = if is_check {
        "generated_check_input_accepted"
    } else {
        "generated_input_accepted"
    };
    let details = serde_json::to_string(&Acceptance {
        source_position,
        consumed: consumed || route == InputRoute::Turn,
    })?;
    let accepted_position: i64 = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8) RETURNING event_id",
        params![session, exchange_id, turn_id, delivery.identity.delivery_id, kind, now, details, delivery.stream_id],
        |row| row.get(0),
    )?;
    if is_check {
        ensure!(
            delivery.original_exchange_id.as_deref() == Some(exchange_id),
            "delivered check result crossed its exchange"
        );
        let message = read_message(connection, delivery)?;
        let typed = message
            .turn()
            .context("check delivery has no typed result")?;
        let owner = exchange::ExchangeOwner {
            session_id: session,
            exchange_id,
        };
        let position = DeliveryPosition {
            source_event_id: source_position,
            acknowledgement_event_id: accepted_position,
        };
        for run in typed.check_results().filter(|run| run.complete) {
            ensure!(
                run.exchange_id == exchange_id,
                "delivered check result crossed its exchange"
            );
            result::record(connection, owner, &run.run_id, &position, now)?;
        }
    }
    Ok(())
}
