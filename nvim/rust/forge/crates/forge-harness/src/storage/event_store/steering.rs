use std::{path::Path, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{InvocationScope, SubmissionId};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::exchange::{
    AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeNode, InputConsumption, InputIntent,
    command::InputId,
};
use crate::provider::{
    ScopeOwner,
    submission::{SendAttemptState, SubmissionRecord, SubmissionStore},
};
use crate::storage::SqliteStore;

use super::{
    activity::{Steer, write as display_write},
    admission::row_id,
    admitted_input, content,
    exchange::ExchangeOwner,
    transcript::SourcePosition,
    turn::TurnOwner,
};
use crate::provider::session_execution::AcceptedInputDelivery;

/// Address a provider observation under its exact retained turn and admission.
#[derive(Clone, Copy)]
pub(super) struct InputObservation<'input> {
    pub(super) turn: TurnOwner<'input>,
    pub(super) input_id: &'input str,
    pub(super) steer_admission_event_id: Option<i64>,
}

/// Address a provider-confirmed user steer under its owning admission.
pub(super) struct ConfirmedSteering<'input> {
    pub(super) input: InputObservation<'input>,
    pub(super) dispatch: Option<DispatchSource>,
}

#[derive(serde::Deserialize, Serialize)]
pub(super) struct Details<'prompt> {
    pub(super) prompt_id: &'prompt str,
}

#[derive(Clone, Copy, Debug)]
pub(in crate::storage) struct DispatchSource {
    source_event_id: Option<i64>,
    before_source_event: bool,
}

#[derive(PartialEq, serde::Deserialize, Serialize)]
pub(super) struct Confirmation<'prompt> {
    pub(super) prompt_id: &'prompt str,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) source_event_id: Option<i64>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(super) before_source_event: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) delivery: Option<AcceptedInputDelivery>,
}

/// Resolve the prepared native source gap without reading any other item's body or output.
pub(in crate::storage) fn dispatch_source(
    connection: &Connection,
    exchange: &Exchange,
    scope: &InvocationScope,
    edit: AcceptedInputSourceEdit<'_>,
) -> Result<DispatchSource> {
    use crate::turn::TurnItem;

    let (id, before_source_event) = match edit {
        AcceptedInputSourceEdit::Insert(gap) => (gap.next, gap.next.is_some()),
        AcceptedInputSourceEdit::Replace {
            destination: Some(gap),
            ..
        } => (gap.next, gap.next.is_some()),
        AcceptedInputSourceEdit::Replace {
            anchor,
            destination: None,
        } => (Some(anchor.node.id()), false),
    };
    let source_event_id = id.map(|id| -> Result<i64> {
        let ExchangeNode::TurnContent { turn_id, item, .. } = exchange.content_node(id)
            .context("dispatched input lost its native source node")? else {
                anyhow::bail!("dispatched input source is not native content")
            };
        ensure!(exchange.turn_by_id(turn_id).is_some_and(|turn| &turn.provider().scope == scope),
            "dispatched input source belongs to another invocation");
        let (predicate, item_id) = match item {
            TurnItem::Message { id } => ("item_id = ?4 AND kind IN ('message_opened', 'commentary_opened', 'native_input_echo_opened')", id),
            TurnItem::Tool { id } => ("json_extract(details, '$.native_item_id') = ?4 AND kind = 'tool_opened'
                AND kind IN ('message_opened', 'commentary_opened', 'tool_opened')", id),
        };
        connection.prepare_cached(&format!("SELECT event_id FROM session_event
            WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND {predicate}"))?
            .query_row(params![exchange.session_id, exchange.id, scope.turn_id.as_str(), item_id], |row| row.get(0))
            .optional()?.context("dispatched input source introduction is missing")
    }).transpose()?;
    Ok(DispatchSource {
        source_event_id,
        before_source_event,
    })
}

#[derive(serde::Deserialize, Serialize)]
struct NativeSourceSlot<'item> {
    source_item_id: &'item str,
}

/// Keep a native steering source slot before the acknowledgement makes it readable.
pub(in crate::storage) fn retain_steering_source_slot(
    connection: &Connection,
    session_id: &str,
    scope: &InvocationScope,
    record: &SubmissionRecord,
    source_item_id: &str,
    occurred_at_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "steering source slot requires a write transaction"
    );
    let turn = TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    let input = InputObservation {
        turn,
        input_id: record
            .input_message_id
            .as_deref()
            .context("steering echo has no logical input")?,
        steer_admission_event_id: Some(
            record
                .steering_admission_event_id()
                .context("steering echo has no retained admission")?,
        ),
    };
    let key = input.key();
    let details = serde_json::to_string(&NativeSourceSlot { source_item_id })?;
    if let Some((_, previous)) = retained_source_slot(connection, turn, &key)? {
        ensure!(
            previous == details,
            "steering observation changed its original source slot"
        );
        return Ok(());
    }
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, 'steering_source_slot', ?5, ?6)",
        params![turn.session_id, turn.exchange_id, turn.turn_id, key, occurred_at_ms, details],
    )?;
    Ok(())
}

fn retained_source_slot(
    connection: &Connection,
    turn: TurnOwner<'_>,
    key: &str,
) -> Result<Option<(i64, String)>> {
    Ok(connection.query_row(
        "SELECT event_id, details FROM session_event WHERE item_id = ?1 AND kind = 'steering_source_slot'
         AND session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4",
        params![key, turn.session_id, turn.exchange_id, turn.turn_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    ).optional()?)
}

/// Record the effective paths of a steer transferred into its exchange.
#[derive(Deserialize, Serialize)]
pub(super) struct Adoption<'prompt> {
    pub(super) prompt_id: &'prompt str,
    pub(super) authored_prompt_id: i64,
    operation_id: &'prompt str,
    pub(super) attachments: Vec<crate::attachment::InputAttachment>,
}

/// A provider receipt observed under its original host turn, independent of consumption.
pub(super) struct AcceptedPrompt<'input> {
    pub(super) input: InputObservation<'input>,
    pub(super) delivery: AcceptedInputDelivery,
}

impl InputObservation<'_> {
    pub(super) fn key(self) -> String {
        match self.steer_admission_event_id {
            Some(admission_event_id) => format!("steer-admission:{admission_event_id}"),
            None => format!("turn-input:{}:{}", self.turn.turn_id, self.input_id),
        }
    }

    fn display_prompt(self, connection: &Connection) -> Result<Option<i64>> {
        self.steer_admission_event_id
            .map(|event_id| {
                admitted_input::steer_prompt(connection, self.turn, self.input_id, event_id)
            })
            .transpose()
            .map(Option::flatten)
    }
}

#[derive(Serialize)]
struct AcceptanceDetails<'prompt> {
    prompt_id: &'prompt str,
    delivery: AcceptedInputDelivery,
    display_prompt_id: Option<i64>,
}

/// Introduce the original queued prompt without asserting provider delivery or consumption.
pub(super) fn retain_adoption(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    turn_id: Option<&str>,
    prompt: &ExchangeInput,
    operation_id: &str,
    authored_id: crate::storage::PromptId,
    display_id: crate::storage::PromptId,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "steering adoption requires a write transaction"
    );
    let item = format!("steering-adopted:{}", prompt.id);
    let stream = format!("prompt:{}", display_id.get());
    ensure!(
        !original_row(connection, owner, prompt, true)?,
        "steer is already adopted"
    );
    let details = serde_json::to_string(&Adoption {
        prompt_id: &prompt.id,
        authored_prompt_id: authored_id.get(),
        operation_id,
        attachments: prompt
            .adopted_attachments
            .clone()
            .context("adopted steer has no effective paths")?,
    })?;
    let source_event_id: i64 = connection.query_row(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, 'steering_adopted', ?5, ?6, ?7) RETURNING event_id",
        params![owner.session_id, owner.exchange_id, turn_id, item, prompt.created_at_ms, details, stream],
        |row| row.get(0),
    )?;
    if let Some(turn_id) = turn_id {
        connection.execute(
            "INSERT INTO steer (exchange_id, turn_id, prompt_id, display_at_ms, unconfirmed,
                                source_event_id, source_relative_position, introduction_event_id)
             VALUES (?1, ?2, ?3, ?4, 1, ?5, 1, ?5)",
            params![
                owner.exchange_id,
                turn_id,
                display_id.get(),
                prompt.created_at_ms,
                source_event_id
            ],
        )?;
    }
    Ok(())
}

/// Restore the immutable attachment selection and later replacement evidence for an adopted steer.
pub(super) fn restore_adoption(
    connection: &Connection,
    exchange: &mut Exchange,
    adoption: Adoption<'_>,
    text: String,
    occurred_at_ms: i64,
    cutoff: i64,
) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let prompt_id = adoption.prompt_id;
    let attachments = adoption.attachments;
    let consumed = restart_consumed(connection, owner, prompt_id, cutoff)?;
    exchange.append_content_node(ExchangeNode::ExchangeInput {
        prompt: ExchangeInput {
            steering_observation_event_id: None,
            id: prompt_id.to_owned(),
            intent: InputIntent::user_text(text.clone()),
            text,
            created_at_ms: occurred_at_ms,
            question: None,
            adopted_attachments: Some(attachments),
            submission_id: None,
            restarted_submission: None,
            consumption: InputConsumption::Unconfirmed,
        },
    });
    if consumed {
        exchange.restore_restarted_steering_consumed(prompt_id)?;
    }
    Ok(())
}

/// Verify the exact earlier source row, keeping adopted and provider-accepted identities separate.
pub(super) fn original_row(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    prompt: &ExchangeInput,
    allow_confirmed: bool,
) -> Result<bool> {
    let adopted = prompt.adopted_attachments.is_some();
    let expected_kind = if adopted {
        "steering_adopted"
    } else {
        "steering_unconfirmed"
    };
    let row: Option<(String, String)> = connection
        .query_row(
            "SELECT kind, stream_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND (kind = ?3 OR kind = 'steering_confirmed' AND NOT ?4)
         AND kind IN ('steering_adopted', 'steering_confirmed', 'steering_unconfirmed')
         AND json_extract(details, '$.prompt_id') = ?5
         AND (?6 IS NULL OR item_id = (
             SELECT item_id FROM session_event WHERE event_id = ?6
         ))
         ORDER BY event_id DESC LIMIT 1",
            params![
                owner.session_id,
                owner.exchange_id,
                expected_kind,
                adopted,
                prompt.id,
                prompt.steering_observation_event_id
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    let Some((kind, stream)) = row else {
        return Ok(false);
    };
    Ok((kind == expected_kind || allow_confirmed && !adopted)
        && matches_text(connection, &stream, &prompt.text)?)
}

/// Verify that the original steer can still be carried into a replacement.
pub(super) fn require_unconsumed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    prompt: &ExchangeInput,
) -> Result<()> {
    ensure!(
        !restart_consumed(connection, owner, &prompt.id, i64::MAX)?
            && original_row(connection, owner, prompt, false)?,
        "carried steer has no unconsumed original row"
    );
    Ok(())
}

/// Check whether a replacement consumed this logical input through the supplied history boundary.
pub(super) fn restart_consumed(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    input_id: &str,
    cutoff: i64,
) -> Result<bool> {
    Ok(connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND item_id = ?3 AND kind = 'steering_restart_consumed' AND event_id <= ?4)",
        params![owner.session_id, owner.exchange_id, input_id, cutoff],
        |row| row.get(0),
    )?)
}

impl SqliteStore {
    /// Consume the original rows carried by this exact replacement invocation.
    pub(in crate::storage) fn consume_event_restarted_steering(
        connection: &Connection,
        exchange: &Exchange,
        scope: &InvocationScope,
        record: &SubmissionRecord,
        input_ids: &[String],
        now: i64,
    ) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "restart consumption requires a write transaction"
        );
        let invocation_owner = scope.owner();
        ensure!(
            scope.exchange_id.as_str() == exchange.id
                && invocation_owner == record.request.owner()?
                && invocation_owner.session_id().as_str() == exchange.session_id
                && matches!(
                    record.delivery,
                    SendAttemptState::Sending { .. } | SendAttemptState::Accepted { .. }
                ),
            "restart echo crossed its invocation owner"
        );
        let replacement = SubmissionId::try_from(record.id.as_str())?;
        let request = admitted_input::read(
            connection,
            &exchange.session_id,
            &exchange.id,
            scope.turn_id.as_str(),
        )?
        .context("replacement has no admitted input")?;
        consume_carried(
            connection,
            exchange,
            scope,
            &request,
            &replacement,
            input_ids,
            now,
        )
    }
}

fn consume_carried(
    connection: &Connection,
    exchange: &Exchange,
    scope: &InvocationScope,
    request: &admitted_input::AdmittedTurnInput,
    replacement: &SubmissionId,
    input_ids: &[String],
    now: i64,
) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    for id in input_ids {
        ensure!(
            request.carried_steering().any(|carried| carried == id),
            "replacement did not admit this carried steer"
        );
        let prompt = exchange
            .input_node(id)
            .context("restart echo lost its original input")?;
        if restart_consumed(connection, owner, id, i64::MAX)? {
            continue;
        }
        ensure!(
            (prompt.restarted_submission.as_ref() == Some(replacement)
                && !prompt.consumption.is_consumed())
                || (prompt.restarted_submission.is_none() && prompt.consumption.is_consumed()),
            "restart echo does not match the live carried steer"
        );
        connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms)
             VALUES (?1, ?2, ?3, ?4, 'steering_restart_consumed', ?5)",
            params![owner.session_id, row_id(owner.exchange_id)?, row_id(scope.turn_id.as_str())?, id, now],
        )?;
        connection.execute(
            "UPDATE steer SET unconfirmed = 0 WHERE exchange_id = ?1
             AND introduction_event_id IN (
                SELECT event_id FROM session_event WHERE session_id = ?2 AND exchange_id = ?1
                 AND kind IN ('steering_unconfirmed', 'steering_adopted')
                 AND json_extract(details, '$.prompt_id') = ?3
             )",
            params![row_id(owner.exchange_id)?, owner.session_id, id],
        )?;
    }
    Ok(())
}

/// Confirm carried or newly dispatched steers bound to this invocation.
pub(in crate::storage) fn confirm_resumed_steering_at_start(
    connection: &Connection,
    root: &Path,
    exchange: &Exchange,
    scope: &InvocationScope,
    now: i64,
) -> Result<(Option<SubmissionId>, Option<crate::exchange::PreparedInput>)> {
    let request = admitted_input::read(
        connection,
        &exchange.session_id,
        &exchange.id,
        scope.turn_id.as_str(),
    )?;
    let Some(request) = request else {
        return Ok((None, None));
    };
    let input_ids = request
        .carried_steering()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let carried = input_ids
        .first()
        .and_then(|id| exchange.input_node(id))
        .and_then(|prompt| prompt.restarted_submission.clone());
    if let Some(receipt) = carried.as_ref() {
        consume_carried(
            connection, exchange, scope, &request, receipt, &input_ids, now,
        )?;
    }
    let Some(input_id) = request.input_id() else {
        return Ok((carried, None));
    };
    let trace = Arc::new(crate::trace::TraceStore::open(root)?);
    let store = SubmissionStore::open(root, trace)?;
    let Some(record) = store.latest_input_record(&exchange.session_id, input_id)? else {
        return Ok((carried, None));
    };
    let dispatched = if record.steering_target() == Some((scope, AcceptedInputDelivery::TurnPrompt))
        && record.is_user_input()
        && let Some(id) = &record.input_message_id
    {
        let prepared = exchange.prepare_recovered_dispatch(
            scope,
            id.clone(),
            SubmissionId::try_from(record.id.as_str())?,
            record.request.input.text(),
            now,
        )?;
        let placement = exchange
            .accepted_input_source_edit(&prepared)
            .map(|edit| dispatch_source(connection, exchange, scope, edit))
            .transpose()?;
        SqliteStore::retain_event_prompt_acceptance_at(
            connection,
            scope,
            &record,
            &InputId::new(id)?,
            true,
            placement,
            now,
        )?;
        Some(prepared)
    } else {
        None
    };
    Ok((carried, dispatched))
}

impl AcceptedPrompt<'_> {
    /// Record acceptance without adding a visible user row before the provider consumes a steer.
    pub(super) fn retain(&self, connection: &Connection, now_ms: i64) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "prompt acceptance requires a write transaction"
        );
        let turn = self.input.turn;
        let key = self.input.key();
        let display_prompt_id = self.input.display_prompt(connection)?;
        let details = serde_json::to_string(&AcceptanceDetails {
            prompt_id: self.input.input_id,
            delivery: self.delivery,
            display_prompt_id,
        })?;
        let previous: Option<(bool, Option<String>)> = connection.query_row(
            "SELECT session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4 AND details = ?5, stream_id
             FROM session_event WHERE item_id = ?1 AND kind = 'prompt_accepted'",
            params![key, turn.session_id, turn.exchange_id, turn.turn_id, details],
            |row| Ok((row.get(0)?, row.get(1)?)),
        ).optional()?;
        if let Some((matches, _)) = previous {
            ensure!(
                matches,
                "prompt acceptance conflicts with its original admission"
            );
            return Ok(());
        }
        let stream = display_prompt_id.map(|id| format!("prompt:{id}"));
        let changed = connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
             SELECT requested.session_id, requested.exchange_id, requested.turn_id, ?4, 'prompt_accepted', ?5, ?6, ?7
             FROM session_event AS requested
             WHERE requested.session_id = ?1 AND requested.exchange_id = ?2 AND requested.turn_id = ?3
             AND requested.kind = 'turn_requested'",
            params![turn.session_id, turn.exchange_id, turn.turn_id, key,
                now_ms, details, stream],
        )?;
        ensure!(
            changed == 1,
            "prompt acceptance has no submitted prompt or requested turn"
        );
        Ok(())
    }
}

fn matches_text(connection: &Connection, stream: &str, text: &str) -> Result<bool> {
    let stored = content::read_bytes(connection, stream, 0, text.len().max(1))?;
    Ok(stored.total == text.len() && stored.content == text.as_bytes())
}

/// Present accepted steers that still lack consumption evidence at turn settlement.
///
/// Late acceptance calls this after the turn has already settled. Both paths reuse the
/// acceptance text and keep the original receipt identity.
pub(super) fn retain_unconfirmed(
    connection: &Connection,
    turn: TurnOwner<'_>,
    now_ms: i64,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "steering settlement requires a write transaction"
    );
    let mut statement = connection.prepare_cached(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         SELECT accepted.session_id, accepted.exchange_id, accepted.turn_id, accepted.item_id,
                'steering_unconfirmed', ?4, accepted.details, accepted.stream_id
         FROM session_event AS accepted
         WHERE accepted.session_id = ?1 AND accepted.exchange_id = ?2 AND accepted.turn_id = ?3
           AND accepted.kind = 'prompt_accepted' AND accepted.stream_id IS NOT NULL
           AND NOT EXISTS (
               SELECT 1 FROM session_event AS shown WHERE shown.turn_id = accepted.turn_id
                 AND shown.item_id = accepted.item_id
                 AND shown.kind IN ('steering_confirmed', 'steering_unconfirmed')
           )
         ORDER BY accepted.event_id
         RETURNING event_id, json_extract(details, '$.display_prompt_id')",
    )?;
    let retained = statement
        .query_map(
            params![turn.session_id, turn.exchange_id, turn.turn_id, now_ms],
            |row| Ok((row.get::<_, i64>(0)?, row.get::<_, i64>(1)?)),
        )?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    for (event_id, prompt_id) in retained {
        display_write::steer(
            connection,
            display_turn(turn)?,
            display_write::Introduction {
                position: SourcePosition::at(event_id),
                display_at_ms: now_ms,
            },
            &Steer {
                prompt_id,
                unconfirmed: true,
            },
        )?;
    }
    Ok(())
}

fn display_turn(turn: TurnOwner<'_>) -> Result<display_write::TurnOwner> {
    Ok(display_write::TurnOwner {
        exchange_id: row_id(turn.exchange_id)?,
        turn_id: row_id(turn.turn_id)?,
    })
}

/// Check whether the original turn already retained an acceptance for the admitted input.
pub(super) fn accepted(connection: &Connection, input: InputObservation<'_>) -> Result<bool> {
    let existing = connection.query_row(
        "SELECT session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4 AND json_extract(details, '$.prompt_id') = ?5
         FROM session_event WHERE item_id = ?1 AND kind = 'prompt_accepted'",
        params![input.key(), input.turn.session_id, input.turn.exchange_id, input.turn.turn_id, input.input_id],
        |row| row.get::<_, bool>(0),
    ).optional()?;
    ensure!(
        existing != Some(false),
        "prompt acceptance belongs to another input"
    );
    Ok(existing == Some(true))
}

impl ConfirmedSteering<'_> {
    /// Retain a confirmed steering boundary and its exact visible text.
    ///
    /// The caller validates the live provider observation. An exact replay reuses the boundary,
    /// and separately admitted occurrences retain their own positions.
    pub(super) fn retain(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        text: &str,
    ) -> Result<i64> {
        ensure!(
            !connection.is_autocommit(),
            "confirmed steering requires a write transaction"
        );
        let turn = self.input.turn;
        let key = self.input.key();
        let slot = self
            .dispatch
            .or(
                retained_source_slot(connection, turn, &key)?.map(|(source_event_id, _)| {
                    DispatchSource {
                        source_event_id: Some(source_event_id),
                        before_source_event: false,
                    }
                }),
            );
        let confirmation = Confirmation {
            prompt_id: self.input.input_id,
            source_event_id: slot.and_then(|slot| slot.source_event_id),
            before_source_event: slot.is_some_and(|slot| slot.before_source_event),
            delivery: self.dispatch.map(|_| AcceptedInputDelivery::TurnPrompt),
        };
        let details = serde_json::to_string(&confirmation)?;
        let previous: Option<(i64, bool, String, Option<String>)> = connection
            .query_row(
                "SELECT event_id, session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4, details, stream_id
             FROM session_event WHERE item_id = ?1 AND kind = 'steering_confirmed'",
                params![
                    key,
                    turn.session_id,
                    turn.exchange_id,
                    turn.turn_id
                ],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
            )
            .optional()?;
        if let Some((event_id, same_owner, previous, stream_id)) = previous {
            let previous: Confirmation<'_> = serde_json::from_str(&previous)?;
            ensure!(
                same_owner && previous == confirmation,
                "steering observation for {key} conflicts with its original occurrence"
            );
            if let Some(stream_id) = &stream_id {
                ensure!(
                    matches_text(connection, stream_id, text)?,
                    "confirmed steer text differs from its admitted prompt"
                );
            }
            return Ok(event_id);
        }
        let display_prompt_id = if self.dispatch.is_some() {
            admitted_input::successor_steer_prompt(connection, turn, self.input.input_id)?
        } else {
            self.input.display_prompt(connection)?
        };
        let stream_id = display_prompt_id.map(|id| format!("prompt:{id}"));
        if let Some(stream_id) = &stream_id {
            ensure!(
                matches_text(connection, stream_id, text)?,
                "confirmed steer text differs from its admitted prompt"
            );
        }
        let event_id = connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms,
                                       details, stream_id, source_event_id, source_relative_position)
             SELECT requested.session_id, requested.exchange_id, requested.turn_id, ?4, 'steering_confirmed', ?5,
                    ?6, ?7, ?8, ?9
             FROM session_event AS requested
             WHERE requested.session_id = ?1 AND requested.exchange_id = ?2 AND requested.turn_id = ?3
                   AND requested.kind = 'turn_requested'
             RETURNING event_id",
            params![turn.session_id, turn.exchange_id, turn.turn_id,
                key, occurred_at_ms, details, stream_id, confirmation.source_event_id,
                if confirmation.before_source_event { 0 } else { 1 }],
            |row| row.get(0),
        ).optional()?.context("steering observation has no admitted turn")?;
        if let Some(prompt_id) = display_prompt_id {
            let position = SourcePosition::from_display_parts(
                confirmation.source_event_id.unwrap_or(event_id),
                if confirmation.before_source_event {
                    0
                } else {
                    1
                },
                event_id,
            )?;
            let introduction = display_write::Introduction {
                position,
                display_at_ms: occurred_at_ms,
            };
            let owner = display_turn(turn)?;
            let unconfirmed: Option<i64> = connection
                .query_row(
                    "SELECT steer.id FROM steer JOIN session_event AS placement
                   ON placement.event_id = steer.introduction_event_id
                 WHERE steer.exchange_id = ?1 AND steer.turn_id = ?2 AND placement.item_id = ?3
                   AND placement.kind = 'steering_unconfirmed'",
                    params![owner.exchange_id, owner.turn_id, key],
                    |row| row.get(0),
                )
                .optional()?;
            if let Some(steer_id) = unconfirmed {
                display_write::confirm_steer(connection, owner, steer_id, introduction)?;
            } else {
                display_write::steer(
                    connection,
                    owner,
                    introduction,
                    &Steer {
                        prompt_id,
                        unconfirmed: false,
                    },
                )?;
            }
        }
        Ok(event_id)
    }
}

#[cfg(test)]
mod tests;
