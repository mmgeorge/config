use std::{borrow::Cow, path::Path};

use anyhow::{Context, Result, ensure};
use forge_provider_api::{InvocationScope, SubmissionId};
use rusqlite::{Connection, OptionalExtension, params};
use serde::Serialize;

use crate::exchange::{
    AcceptedInputSourceEdit, Exchange, ExchangeInput, ExchangeNode, InputConsumption, InputIntent,
    command::InputId,
};
use crate::provider::{
    ScopeOwner, SessionId,
    submission::{SubmissionRecord, SubmissionState},
};
use crate::storage::SqliteStore;

use super::{
    content,
    exchange::ExchangeOwner,
    prompt::{self, PromptKey, State},
    turn::TurnOwner,
};
use crate::provider::session_execution::AcceptedInputDelivery;

/// Address a provider-confirmed user steer under its durable turn and submission receipt.
pub(super) struct ConfirmedSteering<'receipt> {
    pub(super) turn: TurnOwner<'receipt>,
    pub(super) prompt_id: &'receipt InputId,
    pub(super) receipt: &'receipt SubmissionId,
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
    follow_up_at_ms: Option<i64>,
}

#[derive(PartialEq, serde::Deserialize, Serialize)]
pub(super) struct Confirmation<'prompt> {
    pub(super) prompt_id: &'prompt str,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) source_event_id: Option<i64>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub(super) before_source_event: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) follow_up_at_ms: Option<i64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) delivery: Option<AcceptedInputDelivery>,
}

/// Resolve the prepared native source gap without reading any other item's body or output.
pub(in crate::storage) fn dispatch_source(
    connection: &Connection,
    exchange: &Exchange,
    scope: &InvocationScope,
    edit: AcceptedInputSourceEdit<'_>,
    follow_up_at_ms: Option<i64>,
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
        follow_up_at_ms,
    })
}

#[derive(serde::Deserialize, Serialize)]
struct NativeSourceSlot<'item> {
    source_item_id: &'item str,
    follow_up_at_ms: Option<i64>,
}

/// Keep a native steering source slot before the acknowledgement makes it readable.
pub(in crate::storage) fn retain_steering_source_slot(
    connection: &Connection,
    session_id: &str,
    scope: &InvocationScope,
    receipt: &SubmissionId,
    source_item_id: &str,
    occurred_at_ms: i64,
    follow_up_at_ms: Option<i64>,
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
    let details = serde_json::to_string(&NativeSourceSlot {
        source_item_id,
        follow_up_at_ms,
    })?;
    if let Some((_, previous)) = retained_source_slot(connection, turn, receipt)? {
        ensure!(
            previous == details,
            "steering receipt changed its original source slot"
        );
        return Ok(());
    }
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, ?4, 'steering_source_slot', ?5, ?6)",
        params![turn.session_id, turn.exchange_id, turn.turn_id, receipt.as_str(), occurred_at_ms, details],
    )?;
    Ok(())
}

fn retained_source_slot(
    connection: &Connection,
    turn: TurnOwner<'_>,
    receipt: &SubmissionId,
) -> Result<Option<(i64, String)>> {
    Ok(connection.query_row(
        "SELECT event_id, details FROM session_event WHERE item_id = ?1 AND kind = 'steering_source_slot'
         AND session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4",
        params![receipt.as_str(), turn.session_id, turn.exchange_id, turn.turn_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    ).optional()?)
}

/// Apply only the decision owned by this native echo under the current history cutoff.
pub(super) fn restore_native_source_slot(
    connection: &Connection,
    exchange: &mut Exchange,
    scope: &InvocationScope,
    receipt: &SubmissionId,
    item_id: &str,
    cutoff: i64,
) -> Result<()> {
    let turn = TurnOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
        turn_id: scope.turn_id.as_str(),
    };
    if let Some((event_id, details)) = retained_source_slot(connection, turn, receipt)?
        && event_id <= cutoff
    {
        let source: NativeSourceSlot<'_> = serde_json::from_str(&details)?;
        if source.source_item_id == item_id {
            exchange.restore_steering_source_marker(scope, receipt, source.follow_up_at_ms)?;
        }
    }
    Ok(())
}

#[derive(Serialize)]
struct Adoption<'prompt> {
    prompt_id: &'prompt str,
    operation_id: &'prompt str,
}

/// A provider receipt observed under its original host turn, independent of consumption.
pub(super) struct AcceptedPrompt<'receipt> {
    pub(super) turn: TurnOwner<'receipt>,
    pub(super) prompt_id: &'receipt InputId,
    pub(super) receipt: &'receipt SubmissionId,
    pub(super) delivery: AcceptedInputDelivery,
    pub(super) authored_stream: &'receipt str,
}

#[derive(Serialize)]
struct AcceptanceDetails<'prompt> {
    prompt_id: &'prompt str,
    delivery: AcceptedInputDelivery,
}

/// Observe the persisted replacement or consumption of a carried steer.
pub(super) enum Restart {
    Bound(SubmissionId),
    Consumed,
}

/// Introduce the original queued prompt without asserting provider delivery or consumption.
pub(super) fn retain_adoption(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    turn_id: Option<&str>,
    prompt: &ExchangeInput,
    operation_id: &str,
    authored_stream: Option<&str>,
) -> Result<()> {
    ensure!(
        !connection.is_autocommit(),
        "steering adoption requires a write transaction"
    );
    let item = original_key(prompt)?;
    let stream = authored_stream.unwrap_or(item.as_ref());
    ensure!(
        !original_row(connection, owner, prompt, true)?,
        "steer is already adopted"
    );
    let details = serde_json::to_string(&Adoption {
        prompt_id: &prompt.id,
        operation_id,
    })?;
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
         VALUES (?1, ?2, ?3, ?4, 'steering_adopted', ?5, ?6, ?7)",
        params![owner.session_id, owner.exchange_id, turn_id, item.as_ref(), prompt.created_at_ms, details, stream],
    )?;
    if authored_stream.is_none() && !prompt.text.is_empty() {
        content::append(connection, stream, 0, &prompt.text)?;
    }
    Ok(())
}

/// Restore the immutable attachment selection and later replacement evidence for an adopted steer.
pub(super) fn restore_adoption(
    connection: &Connection,
    root: Option<&Path>,
    exchange: &mut Exchange,
    prompt_id: &str,
    item: &str,
    text: String,
    occurred_at_ms: i64,
    cutoff: i64,
) -> Result<()> {
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let session = SessionId::from(owner.session_id);
    let id = InputId::new(prompt_id)?;
    let prior = PromptKey {
        session_id: &session,
        id: &id,
    }
    .get(connection)?
    .context("adopted steering lost its prompt")?;
    ensure!(
        prior.state == State::Removed
            && prior
                .exchange_id
                .as_ref()
                .is_some_and(|id| id.as_str() == owner.exchange_id),
        "adopted steering lost its original exchange"
    );
    let attachments =
        prompt::adoption_attachments(connection, root, prior.delivery_attachments(connection)?)?;
    let restart = restart(connection, owner, item, cutoff)?;
    exchange.append_content_node(ExchangeNode::ExchangeInput {
        prompt: ExchangeInput {
            id: prompt_id.to_owned(),
            intent: InputIntent::user_text(text.clone()),
            text,
            created_at_ms: occurred_at_ms,
            question: None,
            adopted_attachments: Some(attachments),
            submission_id: None,
            restarted_submission: None,
            consumption: InputConsumption::Unconfirmed,
            follow_up_at_ms: None,
        },
    });
    match restart {
        Some(Restart::Bound(replacement)) => {
            exchange.bind_restarted_steering(prompt_id, replacement)?
        }
        Some(Restart::Consumed) => exchange.restore_restarted_steering_consumed(prompt_id)?,
        None => {}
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
    let original = original_key(prompt)?;
    let expected_kind = if prompt.submission_id.is_some() {
        "steering_unconfirmed"
    } else {
        "steering_adopted"
    };
    let row: Option<(String, String)> = connection
        .query_row(
            "SELECT kind, stream_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND item_id = ?3 AND (kind = ?4 OR kind = 'steering_confirmed')
         AND kind IN ('steering_adopted', 'steering_confirmed', 'steering_unconfirmed')
         AND json_extract(details, '$.prompt_id') = ?5 ORDER BY event_id DESC LIMIT 1",
            params![
                owner.session_id,
                owner.exchange_id,
                original.as_ref(),
                expected_kind,
                prompt.id
            ],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    let Some((kind, stream)) = row else {
        return Ok(false);
    };
    Ok(
        (kind == expected_kind || allow_confirmed && prompt.submission_id.is_some())
            && matches_text(connection, &stream, &prompt.text)?,
    )
}

fn original_key(prompt: &ExchangeInput) -> Result<Cow<'_, str>> {
    if let Some(receipt) = &prompt.submission_id {
        return Ok(Cow::Borrowed(receipt.as_str()));
    }
    ensure!(
        prompt.adopted_attachments.is_some(),
        "carried steer has no original row"
    );
    Ok(Cow::Owned(format!("steering-adopted:{}", prompt.id)))
}

/// Retain the replacement receipt without moving the original steering introduction.
pub(super) fn bind_restart(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    prompt: &ExchangeInput,
    previous: Option<&SubmissionId>,
    replacement: &SubmissionId,
    now: i64,
) -> Result<()> {
    let original = original_key(prompt)?;
    let retained = restart(connection, owner, &original, i64::MAX)?;
    let bound = match &retained {
        Some(Restart::Bound(submission)) => Some(submission),
        Some(Restart::Consumed) => anyhow::bail!("carried steer already consumed by a replacement"),
        None => None,
    };
    ensure!(
        bound == previous,
        "restart lost its durable steer binding predecessor"
    );
    ensure!(
        original_row(connection, owner, prompt, false)?,
        "carried steer has no unconsumed original row"
    );
    connection.execute(
        "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
         VALUES (?1, ?2, ?3, 'steering_restart_bound', ?4, ?5)",
        params![owner.session_id, owner.exchange_id, original.as_ref(), now, serde_json::to_string(replacement)?],
    )?;
    Ok(())
}

/// Seek the original row's restart state through an inclusive history boundary.
pub(super) fn restart(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    original: &str,
    cutoff: i64,
) -> Result<Option<Restart>> {
    let consumed: bool = connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND item_id = ?3 AND kind = 'steering_restart_consumed' AND event_id <= ?4)",
        params![owner.session_id, owner.exchange_id, original, cutoff],
        |row| row.get(0),
    )?;
    if consumed {
        return Ok(Some(Restart::Consumed));
    }
    let binding: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND item_id = ?3 AND kind = 'steering_restart_bound' AND event_id <= ?4
         ORDER BY event_id DESC LIMIT 1",
            params![owner.session_id, owner.exchange_id, original, cutoff],
            |row| row.get(0),
        )
        .optional()?;
    Ok(binding
        .map(|binding| serde_json::from_str(&binding).map(Restart::Bound))
        .transpose()?)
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
        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let invocation_owner = scope.owner();
        ensure!(
            scope.exchange_id.as_str() == owner.exchange_id
                && invocation_owner == record.request.owner()?
                && invocation_owner.session_id().as_str() == owner.session_id
                && matches!(
                    record.delivery,
                    SubmissionState::Sending { .. } | SubmissionState::Accepted { .. }
                ),
            "restart echo crossed its invocation owner"
        );
        let replacement = SubmissionId::try_from(record.id.as_str())?;
        let dispatched: bool = connection.query_row(
            "SELECT EXISTS (SELECT 1 FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
               AND turn_id = ?3 AND item_id = ?4 AND kind = 'exchange_resume_dispatched' AND details = ?5)",
            params![owner.session_id, owner.exchange_id, scope.turn_id.as_str(), replacement.as_str(),
                serde_json::to_string(&record.attempt_id)?],
            |row| row.get(0),
        )?;
        ensure!(dispatched, "restart receipt has no exact durable dispatch");
        for id in input_ids {
            let prompt = exchange
                .input_node(id)
                .context("restart echo lost its original input")?;
            let original = original_key(prompt)?;
            let matches_live = (prompt.restarted_submission.as_ref() == Some(&replacement)
                && !prompt.consumption.is_consumed())
                || (prompt.restarted_submission.is_none() && prompt.consumption.is_consumed());
            ensure!(
                record
                    .request
                    .input
                    .turn()
                    .restarted_steering_ids()
                    .any(|carried| carried == id)
                    && matches_live
                    && matches!(restart(connection, owner, &original, i64::MAX)?,
                        Some(Restart::Bound(bound)) if bound == replacement),
                "restart echo does not match the retained carried steer"
            );
            connection.execute(
                "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms)
                 VALUES (?1, ?2, ?3, ?4, 'steering_restart_consumed', ?5)",
                params![owner.session_id, owner.exchange_id, scope.turn_id.as_str(), original.as_ref(), now],
            )?;
        }
        Ok(())
    }
}

/// Confirm carried or newly dispatched steers bound to this invocation.
pub(in crate::storage) fn confirm_resumed_steering_at_start(
    connection: &Connection,
    root: &Path,
    exchange: &Exchange,
    scope: &InvocationScope,
    now: i64,
) -> Result<(Option<SubmissionId>, Option<crate::exchange::PreparedInput>)> {
    let receipt: Option<String> = connection
        .query_row(
            "SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND turn_id = ?3 AND kind = 'exchange_resume_dispatched'",
            params![exchange.session_id, exchange.id, scope.turn_id.as_str()],
            |row| row.get(0),
        )
        .optional()?;
    let Some(receipt) = receipt else {
        return Ok((None, None));
    };
    let receipt = SubmissionId::try_from(receipt.as_str())?;
    let record = SqliteStore::event_prompt_receipt(root, &receipt)?;
    let input_ids = record
        .request
        .input
        .turn()
        .restarted_steering_ids()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let carried = if input_ids.is_empty() {
        None
    } else {
        SqliteStore::consume_event_restarted_steering(
            connection, exchange, scope, &record, &input_ids, now,
        )?;
        Some(receipt.clone())
    };
    let dispatched = if record.steering_target() == Some((scope, AcceptedInputDelivery::TurnPrompt))
        && record.is_user_input()
        && let Some(id) = &record.input_message_id
    {
        let prepared = exchange.prepare_recovered_dispatch(
            scope,
            id.clone(),
            receipt,
            record.request.input.text(),
            now,
        )?;
        let placement = exchange
            .accepted_input_source_edit(&prepared)
            .map(|edit| {
                dispatch_source(
                    connection,
                    exchange,
                    scope,
                    edit,
                    prepared.prompt(exchange).follow_up_at_ms,
                )
            })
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
    pub(super) fn retain(&self, connection: &Connection, now_ms: i64, text: &str) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "prompt acceptance requires a write transaction"
        );
        let details = serde_json::to_string(&AcceptanceDetails {
            prompt_id: self.prompt_id.as_str(),
            delivery: self.delivery,
        })?;
        let previous: Option<(bool, Option<String>)> = connection.query_row(
            "SELECT session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4 AND details = ?5, stream_id
             FROM session_event WHERE item_id = ?1 AND kind = 'prompt_accepted'",
            params![self.receipt.as_str(), self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, details],
            |row| Ok((row.get(0)?, row.get(1)?)),
        ).optional()?;
        if let Some((matches, stream)) = previous {
            ensure!(
                matches,
                "prompt acceptance conflicts with the original receipt"
            );
            if let Some(stream) = stream {
                ensure!(
                    matches_text(connection, &stream, text)?,
                    "accepted steering text changed"
                );
            }
            return Ok(());
        }
        let stream = if self.delivery == AcceptedInputDelivery::Steering {
            if matches_text(connection, self.authored_stream, text)? {
                Some(self.authored_stream.to_owned())
            } else {
                let stream = format!("steering:{}", self.receipt.as_str());
                if !text.is_empty() {
                    content::append(connection, &stream, 0, text)?;
                }
                Some(stream)
            }
        } else {
            None
        };
        let changed = connection.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
             SELECT requested.session_id, requested.exchange_id, requested.turn_id, ?4, 'prompt_accepted', ?5, ?6, ?8
             FROM session_event AS requested JOIN prompt ON prompt.session_id = requested.session_id
             WHERE requested.session_id = ?1 AND requested.exchange_id = ?2 AND requested.turn_id = ?3
             AND requested.kind = 'turn_requested' AND prompt.id = ?7 AND prompt.intent IS NOT NULL",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.receipt.as_str(),
                now_ms, details, self.prompt_id.as_str(), stream],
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
    connection.execute(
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
         ORDER BY accepted.event_id",
        params![turn.session_id, turn.exchange_id, turn.turn_id, now_ms],
    )?;
    Ok(())
}

/// Check whether the exact prompt receipt was already retained by the original exchange.
pub(super) fn accepted(
    connection: &Connection,
    session: &str,
    exchange: &str,
    prompt: &str,
    receipt: &SubmissionId,
) -> Result<bool> {
    let existing = connection.query_row(
        "SELECT session_id = ?2 AND exchange_id = ?3 AND json_extract(details, '$.prompt_id') = ?4
         FROM session_event WHERE item_id = ?1 AND kind = 'prompt_accepted'",
        params![receipt.as_str(), session, exchange, prompt],
        |row| row.get::<_, bool>(0),
    ).optional()?;
    ensure!(
        existing != Some(false),
        "prompt acceptance belongs to another input"
    );
    Ok(existing == Some(true))
}

/// Read the acceptance and consumption state under the exact original invocation.
pub(super) fn consumption(
    connection: &Connection,
    session: &str,
    scope: &InvocationScope,
    prompt: &InputId,
    receipt: &SubmissionId,
) -> Result<Option<InputConsumption>> {
    let delivery: Option<String> = connection.query_row(
        "SELECT json_quote(json_extract(details, '$.delivery'))
         FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
         AND item_id = ?4 AND kind = 'prompt_accepted' AND json_extract(details, '$.prompt_id') = ?5",
        params![session, scope.exchange_id.as_str(), scope.turn_id.as_str(), receipt.as_str(), prompt.as_str()],
        |row| row.get(0),
    ).optional()?;
    let Some(delivery) = delivery else {
        return Ok(None);
    };
    let delivery: AcceptedInputDelivery = serde_json::from_str(&delivery)?;
    let state = if delivery == AcceptedInputDelivery::TurnPrompt {
        InputConsumption::Consumed
    } else {
        let confirmed = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1
             AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4 AND kind = 'steering_confirmed')",
            params![session, scope.exchange_id.as_str(), scope.turn_id.as_str(), receipt.as_str()],
            |row| row.get::<_, bool>(0),
        )?;
        let finished = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id = ?1
             AND exchange_id = ?2 AND turn_id = ?3 AND kind = 'turn_finished')",
            params![session, scope.exchange_id.as_str(), scope.turn_id.as_str()],
            |row| row.get::<_, bool>(0),
        )?;
        if confirmed
            || matches!(
                restart(
                    connection,
                    ExchangeOwner {
                        session_id: session,
                        exchange_id: scope.exchange_id.as_str()
                    },
                    receipt.as_str(),
                    i64::MAX,
                )?,
                Some(Restart::Consumed)
            )
        {
            InputConsumption::Consumed
        } else if finished {
            InputConsumption::Unconfirmed
        } else {
            InputConsumption::AwaitingConsumption {
                invocation: scope.clone(),
            }
        }
    };
    Ok(Some(state))
}

impl ConfirmedSteering<'_> {
    /// Retain a confirmed steering boundary and its exact visible text.
    ///
    /// The caller validates acceptance with the provider journal and commits the associated queue
    /// transition in this transaction. An exact retry reuses the boundary. Separate receipts for
    /// the same prompt retain each accepted delivery.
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
        let slot = self
            .dispatch
            .or(retained_source_slot(connection, self.turn, self.receipt)?
                .map(|(source_event_id, details)| -> Result<_> {
                    let source: NativeSourceSlot<'_> = serde_json::from_str(&details)?;
                    Ok(DispatchSource {
                        source_event_id: Some(source_event_id),
                        before_source_event: false,
                        follow_up_at_ms: source.follow_up_at_ms,
                    })
                })
                .transpose()?);
        let confirmation = Confirmation {
            prompt_id: self.prompt_id.as_str(),
            source_event_id: slot.and_then(|slot| slot.source_event_id),
            before_source_event: slot.is_some_and(|slot| slot.before_source_event),
            follow_up_at_ms: slot.and_then(|slot| slot.follow_up_at_ms),
            delivery: self.dispatch.map(|_| AcceptedInputDelivery::TurnPrompt),
        };
        let details = serde_json::to_string(&confirmation)?;
        let receipt = self.receipt.as_str();
        let accepted_stream: Option<String> = connection.query_row(
            "SELECT stream_id FROM session_event WHERE item_id = ?1 AND kind = 'prompt_accepted'
             AND session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4
             AND json_extract(details, '$.prompt_id') = ?5",
            params![receipt, self.turn.session_id, self.turn.exchange_id, self.turn.turn_id, self.prompt_id.as_str()],
            |row| row.get::<_, Option<String>>(0),
        ).optional()?.flatten();
        let stream_id = accepted_stream
            .clone()
            .unwrap_or_else(|| format!("steering:{receipt}"));
        let previous: Option<(i64, bool, String)> = connection
            .query_row(
                "SELECT event_id, session_id = ?2 AND exchange_id = ?3 AND turn_id = ?4, details
             FROM session_event WHERE item_id = ?1 AND kind = 'steering_confirmed'",
                params![
                    receipt,
                    self.turn.session_id,
                    self.turn.exchange_id,
                    self.turn.turn_id
                ],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )
            .optional()?;
        if let Some((event_id, same_owner, previous)) = previous {
            let mut previous: Confirmation<'_> = serde_json::from_str(&previous)?;
            // A repeated dispatch can observe the same gap at a later clock value. The first
            // confirmation still owns its original follow-up timestamp.
            if previous.delivery == Some(AcceptedInputDelivery::TurnPrompt)
                && previous.follow_up_at_ms.is_some()
                && confirmation.follow_up_at_ms.is_some()
            {
                previous.follow_up_at_ms = confirmation.follow_up_at_ms;
            }
            ensure!(
                same_owner
                    && previous == confirmation
                    && matches_text(connection, &stream_id, text)?,
                "steering receipt {receipt} conflicts with its original occurrence"
            );
            return Ok(event_id);
        }
        let event_id = connection.query_row(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details, stream_id)
             SELECT requested.session_id, requested.exchange_id, requested.turn_id, ?4, 'steering_confirmed', ?5, ?6, ?7
             FROM session_event AS requested JOIN prompt ON prompt.session_id = requested.session_id
             WHERE requested.session_id = ?1 AND requested.exchange_id = ?2 AND requested.turn_id = ?3
                   AND requested.kind = 'turn_requested' AND prompt.id = ?8 AND prompt.intent IS NOT NULL
             RETURNING event_id",
            params![self.turn.session_id, self.turn.exchange_id, self.turn.turn_id,
                receipt, occurred_at_ms, details, stream_id, self.prompt_id.as_str()],
            |row| row.get(0),
        ).optional()?.context("steering receipt has no admitted prompt or turn")?;
        if accepted_stream.is_none() && !text.is_empty() {
            content::append(connection, &stream_id, 0, text)?;
        }
        Ok(event_id)
    }
}

#[cfg(test)]
mod tests;
