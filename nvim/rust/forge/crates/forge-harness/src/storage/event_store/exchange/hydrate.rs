use anyhow::{Context, Result, ensure};
use forge_provider_api::{
    InvocationScope, ItemId, ProviderEvent, ToolDescriptor, TurnId,
    message::{
        AgentMessageStart, ItemCompletion, ItemEvent, ItemStart, MessageClassification,
        MessageCompletion, MessageItemEvent, MessageOutcome, ReasoningKind, ReasoningStart,
        UserMessageStart,
    },
    tool::{TextUpdate, ToolCompletion, ToolItemEvent},
};
use rusqlite::{Connection, OptionalExtension, params};
use serde::Deserialize;
use std::iter::Peekable;

use crate::{
    exchange::{
        CommittedObservedTool, Exchange, ExchangeNode, ExchangeOpening, ExchangePhase,
        ExchangeState,
    },
    provider::{ThreadOwner, TurnAddress},
    question::{QuestionId, QuestionRequirement, QuestionResolution},
    storage::SqliteStore,
    turn::{MessageKind, MessageState, ToolAddress, ToolKind, ToolTransitionPredecessor},
};

use super::super::{
    checkpoint,
    compaction::{self, ExchangeCompaction},
    content,
    delegation::{self, ParentReference},
    message,
    prompt::generated::{AcceptedCheckInput, accepted_check_inputs},
    question,
    tool::{ToolActivity, ToolFinish, ToolOpening, runtime::Snapshot as ToolSnapshot},
    turn::{InterruptionCause, TurnFinish, TurnOwner},
    usage,
};
use super::{
    ExchangeClose, ExchangeOwner, Finalization, Opening, OpeningInput,
    read::{self, SourceRow},
    read_state,
};

#[derive(Deserialize)]
struct Resolution {
    native_turn_id: TurnId,
}

#[derive(Deserialize)]
struct ToolMetadata {
    #[serde(flatten)]
    descriptor: ToolDescriptor,
    runtime: Option<ToolSnapshot>,
}

enum ExchangeSource {
    CheckInput(AcceptedCheckInput),
    Compaction(ExchangeCompaction),
    Delegation(ParentReference),
    ImplementationReport(ExchangeNode),
    Read(SourceRow),
}

impl SqliteStore {
    pub(in crate::storage) fn list_event_exchanges(&self, session: &str) -> Result<Vec<Exchange>> {
        self.read_snapshot(|| {
            let mut statement = self.connection.prepare_cached(
                "SELECT exchange_id FROM session_event AS opened WHERE session_id = ?1
                   AND kind = 'exchange_opened'
                   AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                       WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted')
                 ORDER BY event_id",
            )?;
            let mut exchanges = Vec::new();
            for id in statement.query_map([session], |row| row.get::<_, String>(0))? {
                exchanges.push(load(&self.connection, &id?, Some(&self.data_root), true)?
                    .context("opened exchange is missing")?);
            }
            Ok(exchanges)
        })
    }

    /// Reconstruct one locally owned exchange in a consistent event history snapshot.
    pub(in crate::storage) fn load_event_exchange(&self, id: &str) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            load_visible(
                &self.connection,
                id,
                None,
                Some(&self.data_root),
                true,
                i64::MAX,
            )
        })
    }

    /// Recover exchange lifecycle and tool facts while leaving tool bodies in the store.
    pub(in crate::storage) fn load_event_exchange_metadata(
        &self,
        id: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| load(&self.connection, id, Some(&self.data_root), false))
    }

    /// Read the complete display source of one retained owner while deferring tool output.
    pub(crate) fn load_event_exchange_with_message_nodes(
        &self,
        id: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| load(&self.connection, id, Some(&self.data_root), true))
    }

    pub(in crate::storage) fn load_event_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.read_snapshot(|| {
            let id: Option<String> = self.connection.query_row(
                "SELECT opening.exchange_id FROM session_event AS opening
                 WHERE opening.session_id = ?1 AND opening.kind = 'exchange_opened'
                   AND (json_extract(opening.details, '$.prompt_id') = ?2 OR EXISTS (
                       SELECT 1 FROM session_event AS generated
                       WHERE generated.session_id = opening.session_id
                         AND generated.exchange_id = opening.exchange_id
                         AND generated.kind = 'exchange_generated_input' AND generated.item_id = ?2
                   ))
                   AND NOT EXISTS (SELECT 1 FROM session_event AS rollback
                     WHERE rollback.exchange_id = opening.exchange_id AND rollback.kind = 'exchange_rolled_back')
                   AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                     WHERE retracted.exchange_id = opening.exchange_id AND retracted.kind = 'exchange_retracted')
                 ORDER BY opening.event_id DESC LIMIT 1",
                params![session, input], |row| row.get(0),
            ).optional()?;
            let Some(id) = id else { return Ok(None); };
            load(&self.connection, &id, Some(&self.data_root), true)
        })
    }
}

/// Hydrate one local exchange inside the caller's snapshot.
pub(in crate::storage) fn load(
    connection: &Connection,
    id: &str,
    deferred_output: Option<&std::path::Path>,
    read_messages: bool,
) -> Result<Option<Exchange>> {
    hydrate_through(
        connection,
        id,
        deferred_output,
        deferred_output,
        read_messages,
        i64::MAX,
    )
}

/// Hydrate one exchange through the inclusive boundary selected in the caller's snapshot.
pub(in crate::storage::event_store) fn load_through(
    connection: &Connection,
    id: &str,
    deferred_output: Option<&std::path::Path>,
    read_messages: bool,
    cutoff: i64,
) -> Result<Option<Exchange>> {
    load_visible(
        connection,
        id,
        deferred_output,
        deferred_output,
        read_messages,
        cutoff,
    )
}

fn load_visible(
    connection: &Connection,
    id: &str,
    deferred_output: Option<&std::path::Path>,
    history_root: Option<&std::path::Path>,
    read_messages: bool,
    cutoff: i64,
) -> Result<Option<Exchange>> {
    if super::super::lineage::exchange_retracted(connection, id, cutoff)? {
        return Ok(None);
    }
    hydrate_through(
        connection,
        id,
        deferred_output,
        history_root,
        read_messages,
        cutoff,
    )
}

fn hydrate_through(
    connection: &Connection,
    id: &str,
    deferred_output: Option<&std::path::Path>,
    history_root: Option<&std::path::Path>,
    read_messages: bool,
    cutoff: i64,
) -> Result<Option<Exchange>> {
    let row = connection
        .query_row(
            "SELECT work.session_id, work.state, opened.event_id, opened.occurred_at_ms,
                opened.details, opened.stream_id
         FROM exchange AS work LEFT JOIN session_event AS opened
           ON opened.session_id = work.session_id AND opened.exchange_id = work.id
                AND opened.kind = 'exchange_opened'
         WHERE work.id = ?1",
            [id],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    read_state(row, 1)?,
                    row.get::<_, Option<i64>>(2)?,
                    row.get::<_, Option<i64>>(3)?,
                    row.get::<_, Option<String>>(4)?,
                    row.get::<_, Option<String>>(5)?,
                ))
            },
        )
        .optional()?;
    let Some((session_id, state, opening_event, created_at_ms, opened, stream)) = row else {
        return Ok(None);
    };
    let opening_event = opening_event.context("exchange has no opening event")?;
    if opening_event > cutoff {
        return Ok(None);
    }
    let created_at_ms = created_at_ms.context("exchange opening lacks its timestamp")?;
    let opening: Opening =
        serde_json::from_str(&opened.context("exchange opening lacks its facts")?)?;
    let prompt = read_text(connection, stream.as_deref())?;
    let introduction = match opening.input {
        OpeningInput::UserText => ExchangeOpening::user_text(prompt.clone()),
        OpeningInput::Generated { content } => ExchangeOpening::User { content },
        OpeningInput::TaskStarted { start } => ExchangeOpening::TaskStarted { start },
        OpeningInput::TaskContinuation { reason } => ExchangeOpening::TaskContinuation { reason },
    };
    let mut exchange = Exchange::retained_root(
        id.to_owned(),
        session_id,
        opening.ordinal,
        prompt,
        introduction,
        opening.state,
        created_at_ms,
    )?;
    exchange.input_message_id = opening.prompt_id.or(connection
        .query_row(
            "SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
               AND kind = 'exchange_generated_input' AND event_id <= ?3 ORDER BY event_id LIMIT 1",
            params![exchange.session_id, exchange.id, cutoff],
            |row| row.get(0),
        )
        .optional()?);
    exchange.approval_mode = opening.approval_mode;
    exchange.opening_access_label = opening.access_label;
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    exchange.checklist = super::super::checklist::visible(connection, owner, cutoff)?;
    if let Some(resume) = super::resume::latest(connection, owner, cutoff)? {
        exchange.approval_mode = resume.approval_mode;
        exchange.input_message_id = resume.input_id;
    }

    if opening.state == ExchangeState::Queued && state != ExchangeState::Queued {
        let started_at = connection.query_row(
            "SELECT occurred_at_ms FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                AND kind = 'exchange_started' AND event_id <= ?3 ORDER BY event_id LIMIT 1",
            params![exchange.session_id, exchange.id, cutoff],
            |row| row.get::<_, i64>(0),
        ).optional()?;
        if let Some(started_at) = started_at {
            exchange.phase = ExchangePhase::Running;
            exchange.resume(started_at)?;
        }
    }
    exchange.metrics = usage::ledger(connection, &exchange.session_id, &exchange.id, cutoff)?;
    let observed_elapsed = exchange.metrics.observed_elapsed_ms;
    restore_turns(
        connection,
        &mut exchange,
        deferred_output.is_none(),
        history_root,
        read_messages,
        cutoff,
    )?;
    // Replay timestamps order content. Retained clock observations measure execution.
    exchange.metrics.observed_elapsed_ms = observed_elapsed;
    exchange.restore_turn_usage();
    super::wait::restore(connection, &mut exchange, cutoff)?;
    super::runtime::restore_clock(connection, &mut exchange, cutoff)?;
    super::host_effect::restore(connection, &mut exchange, cutoff)?;
    let mut file_changes = connection.prepare_cached(
        "WITH recorded AS (
            SELECT min(event_id) AS first, max(event_id) AS latest FROM session_event
            WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'managed_host_file_changed'
              AND event_id <= ?3
            GROUP BY item_id
         )
         SELECT change.details FROM recorded JOIN session_event AS change ON change.event_id = recorded.latest
         ORDER BY recorded.first",
    )?;
    let changes = file_changes
        .query_map(params![exchange.session_id, exchange.id, cutoff], |row| {
            row.get::<_, String>(0)
        })?;
    for change in changes {
        exchange
            .host_file_changes
            .push(serde_json::from_str(&change?)?);
    }
    exchange.output_store = deferred_output.map(std::path::Path::to_path_buf);
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let cycle_start = owner.continuation_start(connection, cutoff)?;
    let pinned_checkpoint = restore_phase(connection, &mut exchange, state, cutoff, cycle_start)?;
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    if exchange.state() == ExchangeState::Running {
        exchange.provider_retry = super::super::turn::provider_retry(connection, owner, cutoff)?;
    }
    exchange.tool_timeout = super::super::tool::timeout::restore(connection, owner, cutoff)?;
    if let Some(initial) = checkpoint::find(connection, owner, checkpoint::Role::Initial, cutoff)? {
        exchange.checkpoint_before = Some(initial.checkpoint_id);
        exchange.check_owner = initial.check_owner;
    }
    let closing = checkpoint::find(
        connection,
        owner,
        checkpoint::Role::Closing,
        pinned_checkpoint.unwrap_or(cutoff),
    )?
    .filter(|capture| cycle_start.is_none_or(|start| capture.event_id > start));
    if let Some(pinned) = pinned_checkpoint {
        ensure!(
            closing
                .as_ref()
                .is_some_and(|capture| capture.event_id == pinned),
            "exchange close references a different closing checkpoint"
        );
    }
    exchange.checkpoint_after = closing.map(|capture| capture.checkpoint_id);
    if let Some(wait) = super::runtime::task_wait(connection, owner, cutoff)? {
        exchange.check_setup = wait.check_setup;
        if !exchange.is_finished() {
            exchange.set_awaiting_input(wait.awaiting_input);
        }
    }
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    if let Some((_, elicitation)) = question::interaction::active_through(
        connection,
        owner.session_id,
        owner.exchange_id,
        cutoff,
    )? {
        exchange.set_elicitation(Some(elicitation));
        exchange.set_awaiting_input(true);
    } else if !exchange.is_finished() && has_required_question(connection, owner, cutoff)? {
        exchange.set_awaiting_input(true);
    }
    Ok(Some(exchange))
}

fn restore_turns(
    connection: &Connection,
    exchange: &mut Exchange,
    read_tool_output: bool,
    history_root: Option<&std::path::Path>,
    read_messages: bool,
    cutoff: i64,
) -> Result<()> {
    if read_messages {
        restore_turnless_steering(connection, history_root, exchange, cutoff)?;
    }
    let mut source: Vec<_> = accepted_check_inputs(
        connection,
        &exchange.session_id,
        &exchange.id,
        cutoff,
        read_messages,
    )?
    .into_iter()
    .map(|input| (input.position, ExchangeSource::CheckInput(input)))
    .collect();
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    for mut notice in compaction::visible_exchange_compactions(connection, owner, cutoff)? {
        if read_messages && let Some(stream) = notice.summary_stream_id.take() {
            notice.compaction.result.summary_content = Some(read_text(connection, Some(&stream))?);
        }
        source.push((notice.position, ExchangeSource::Compaction(notice)));
    }
    source.extend(
        delegation::parent_references(connection, owner, cutoff, read_messages)?
            .into_iter()
            .map(|reference| (reference.position, ExchangeSource::Delegation(reference))),
    );
    if let Some((position, report)) = super::report::visible(connection, owner, cutoff)? {
        source.push((position, ExchangeSource::ImplementationReport(report)));
    }
    if read_messages {
        source.extend(
            read::visible_rows(connection, owner, cutoff)?
                .into_iter()
                .map(|read| (read.position, ExchangeSource::Read(read))),
        );
    }
    source.sort_by_key(|(position, _)| *position);
    let mut source = source.into_iter().peekable();
    let mut statement = connection.prepare_cached(
        "SELECT request.turn_id, resolved.details, finished.details, finished.occurred_at_ms,
                collected.details, collected.event_id > finished.event_id, request.event_id
         FROM session_event AS request
         LEFT JOIN session_event AS resolved ON resolved.turn_id = request.turn_id
            AND resolved.session_id = request.session_id AND resolved.exchange_id = request.exchange_id
            AND resolved.kind = 'turn_resolved' AND resolved.event_id <= ?3
         LEFT JOIN session_event AS finished ON finished.turn_id = request.turn_id
            AND finished.session_id = request.session_id AND finished.exchange_id = request.exchange_id
            AND finished.kind = 'turn_finished' AND finished.event_id <= ?3
         LEFT JOIN session_event AS collected ON collected.turn_id = request.turn_id
            AND collected.session_id = request.session_id AND collected.exchange_id = request.exchange_id
            AND collected.kind = 'turn_collected' AND collected.event_id <= ?3
         WHERE request.exchange_id = ?1 AND request.session_id = ?2 AND request.kind = 'turn_requested'
           AND request.event_id <= ?3
         ORDER BY request.event_id",
    )?;
    let thread_id = ThreadOwner::root(exchange.session_id.as_str()).thread_id();
    let rows = statement.query_map(params![exchange.id, exchange.session_id, cutoff], |row| {
        Ok((
            row.get::<_, String>(0)?,
            row.get::<_, Option<String>>(1)?,
            row.get::<_, Option<String>>(2)?,
            row.get::<_, Option<i64>>(3)?,
            row.get::<_, Option<String>>(4)?,
            row.get::<_, Option<bool>>(5)?,
            row.get::<_, i64>(6)?,
        ))
    })?;
    for row in rows {
        let (turn_id, resolution, finished, finished_at, collection, late_collection, requested) =
            row?;
        restore_sources_through(connection, exchange, &mut source, requested)?;
        let owner = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: &turn_id,
        };
        let Some((_, timing)) = owner.timing_through(connection, cutoff)? else {
            continue;
        };
        let Some(started_at) = timing.native_started_at_ms else {
            continue;
        };
        let reports = usage::reports(connection, owner, cutoff)?;
        let collection: Option<forge_provider_api::CompletedTurn> = collection
            .as_deref()
            .map(serde_json::from_str)
            .transpose()?;
        let (model, errors) = owner.metadata_through(connection, cutoff)?;
        let resolution: Option<Resolution> = resolution
            .as_deref()
            .map(serde_json::from_str)
            .transpose()?;
        if let Some(Resolution { native_turn_id }) = resolution {
            ensure!(
                !native_turn_id.as_str().is_empty(),
                "native turn resolution has no identity"
            );
        }
        let turn_id = TurnId::new(turn_id)?;
        let address = TurnAddress {
            scope: InvocationScope {
                thread_id: thread_id.clone(),
                exchange_id: exchange.id.as_str().into(),
                turn_id: turn_id.clone(),
            },
            thread_id: thread_id.clone(),
            turn_id,
        };
        exchange.start_turn(address.clone(), started_at)?;
        exchange
            .turn_mut(&address)?
            .record_access_label(timing.access_label.as_deref());
        restore_items(
            connection,
            exchange,
            &address,
            read_tool_output,
            history_root,
            read_messages,
            cutoff,
            &mut source,
        )?;
        exchange
            .turn_mut(&address)?
            .restore_metadata_history(model, errors);
        for report in reports {
            exchange.turn_mut(&address)?.project_usage_report(report);
        }
        if let Some(finished) = finished {
            let finish: TurnFinish = serde_json::from_str(&finished)?;
            let finished_at = finished_at.context("turn finish lacks its timestamp")?;
            if let Some(receipt) = &collection {
                if late_collection == Some(true) {
                    ensure!(
                        finish
                            .checkpoint_id
                            .as_ref()
                            .is_none_or(
                                |checkpoint| receipt.result().checkpoint_id() == Some(checkpoint)
                            ),
                        "late collection changed the retained fork checkpoint"
                    );
                } else {
                    ensure!(
                        receipt.result().completed_at_ms() == finished_at
                            && receipt.result().checkpoint_id() == finish.checkpoint_id.as_ref(),
                        "retained collection disagrees with the terminal event"
                    );
                }
            }
            exchange.turn_mut(&address)?.restore_retained_finish(
                finish.outcome,
                finished_at,
                finish.reported_duration_ms,
                collection,
            )?;
            exchange.stop_unrecorded_provider_work =
                finish.cause == Some(InterruptionCause::Stopped) && finish.checkpoint_id.is_none();
            if let Some(checkpoint) = finish.checkpoint_id {
                exchange.provider_checkpoint_id = Some(checkpoint.as_str().to_owned());
            }
        }
    }
    restore_sources_through(connection, exchange, &mut source, cutoff)
}

fn restore_items(
    connection: &Connection,
    exchange: &mut Exchange,
    address: &TurnAddress,
    read_tool_output: bool,
    history_root: Option<&std::path::Path>,
    read_messages: bool,
    cutoff: i64,
    source: &mut Peekable<impl Iterator<Item = (i64, ExchangeSource)>>,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT item_id, occurred_at_ms, details, kind, stream_id, event_id FROM session_event AS visible
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
           AND (kind IN ('message_opened', 'commentary_opened', 'native_input_echo_opened',
                         'tool_opened', 'steering_unconfirmed', 'steering_confirmed', 'steering_adopted')
               OR (kind = 'prompt_accepted' AND stream_id IS NOT NULL)
               OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL))
           AND (kind = 'tool_opened' OR ?4) AND event_id <= ?5
           AND (kind NOT IN ('prompt_accepted', 'steering_unconfirmed') OR NOT EXISTS (
               SELECT 1 FROM session_event AS observed WHERE observed.kind = 'steering_confirmed'
                 AND observed.item_id = visible.item_id AND observed.event_id <= ?5
           ))
           AND (kind != 'prompt_accepted' OR NOT EXISTS (
               SELECT 1 FROM session_event AS finished WHERE finished.kind = 'turn_finished'
                 AND finished.turn_id = visible.turn_id AND finished.event_id <= ?5
           ))
         ORDER BY event_id",
    )?;
    let openings = statement.query_map(
        params![
            exchange.session_id,
            exchange.id,
            address.scope.turn_id.as_str(),
            read_messages,
            cutoff
        ],
        |row| {
            Ok((
                row.get::<_, String>(0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, String>(2)?,
                row.get::<_, String>(3)?,
                row.get::<_, Option<String>>(4)?,
                row.get::<_, i64>(5)?,
            ))
        },
    )?;
    for row in openings {
        let (local_id, timestamp, opening, kind, stream_id, opened) = row?;
        restore_sources_through(connection, exchange, source, opened)?;
        if kind == "plan_lifecycle" {
            super::super::plan::read_submission_nodes(
                connection,
                &stream_id.context("plan submission has no node stream")?,
            )?
            .append_to(exchange);
            continue;
        }
        if kind == "plan_amendment_submitted" {
            let change = super::super::plan::read_amendment_artifact(
                connection,
                &stream_id.context("plan amendment has no artifact stream")?,
            )?;
            exchange.append_content_node(crate::exchange::ExchangeNode::ArtifactChange { change });
            continue;
        }
        if kind == "steering_adopted" {
            let facts: super::super::steering::Details<'_> = serde_json::from_str(&opening)?;
            let text = read_text(connection, stream_id.as_deref())?;
            super::super::steering::restore_adoption(
                connection,
                history_root,
                exchange,
                facts.prompt_id,
                &local_id,
                text,
                timestamp,
                cutoff,
            )?;
            continue;
        }
        if matches!(
            kind.as_str(),
            "prompt_accepted" | "steering_confirmed" | "steering_unconfirmed"
        ) {
            use super::super::steering::{self, Restart};
            use crate::provider::session_execution::AcceptedInputDelivery;

            let details: steering::Details<'_> = serde_json::from_str(&opening)?;
            let text = read_text(connection, stream_id.as_deref())?;
            let original = forge_provider_api::SubmissionId::try_from(local_id)?;
            if kind == "prompt_accepted" {
                exchange.restore_awaiting_steering(
                    &address.scope,
                    details.prompt_id.to_owned(),
                    original,
                    text,
                    timestamp,
                )?;
                continue;
            }
            if kind == "steering_confirmed" {
                let confirmation: steering::Confirmation<'_> = serde_json::from_str(&opening)?;
                if confirmation.delivery == Some(AcceptedInputDelivery::TurnPrompt) {
                    exchange.restore_accepted_steering(
                        &address.scope,
                        details.prompt_id.to_owned(),
                        original.clone(),
                        text,
                        AcceptedInputDelivery::TurnPrompt,
                        timestamp,
                    )?;
                    exchange.restore_steering_source_marker(
                        &address.scope,
                        &original,
                        confirmation.follow_up_at_ms,
                    )?;
                    continue;
                }
            }
            let owner = ExchangeOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
            };
            let restart = if kind == "steering_confirmed" {
                Some(Restart::Consumed)
            } else {
                steering::restart(connection, owner, original.as_str(), cutoff)?
            };
            let original = exchange.restore_accepted_steering(
                &address.scope,
                details.prompt_id.to_owned(),
                original,
                text,
                crate::provider::session_execution::AcceptedInputDelivery::Steering,
                timestamp,
            )?;
            if kind == "steering_confirmed" && original.consumption.is_consumed() {
                continue;
            }
            match restart {
                Some(Restart::Bound(replacement)) => {
                    exchange.bind_restarted_steering(details.prompt_id, replacement)?
                }
                Some(Restart::Consumed) => {
                    exchange.restore_restarted_steering_consumed(details.prompt_id)?
                }
                None => {}
            }
            continue;
        }
        if kind != "tool_opened" {
            let (opening, submission_id) = if kind == "native_input_echo_opened" {
                let echo: message::NativeEchoOpening = serde_json::from_str(&opening)?;
                (echo.message, Some(echo.submission_id))
            } else {
                (serde_json::from_str(&opening)?, None)
            };
            restore_message(
                connection,
                exchange,
                address,
                &local_id,
                timestamp,
                opening,
                submission_id.clone(),
                &stream_id.context("message opening has no stream")?,
                cutoff,
            )?;
            if let Some(receipt) = submission_id {
                super::super::steering::restore_native_source_slot(
                    connection,
                    exchange,
                    &address.scope,
                    &receipt,
                    &local_id,
                    cutoff,
                )?;
            }
            continue;
        }
        let ToolOpening {
            native_item_id,
            kind,
            descriptor,
            runtime,
        } = serde_json::from_str(&opening)?;
        let start = match kind {
            ToolKind::CommandExecution => ItemStart::CommandExecution(descriptor),
            ToolKind::FileChange => ItemStart::FileChange(descriptor),
            ToolKind::ToolCall => ItemStart::ToolCall(descriptor),
        };
        apply_tool(
            exchange,
            address,
            &native_item_id,
            timestamp,
            ItemEvent::Started(start),
        )?;

        // The visible opening owns subsequent tool state and output, including after a fork.
        let metadata = connection
            .query_row(
                "SELECT occurred_at_ms, details FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND exchange_id = ?3 AND turn_id = ?4
               AND kind = 'tool_metadata_changed' ORDER BY event_id DESC LIMIT 1",
                params![
                    exchange.session_id,
                    local_id,
                    exchange.id,
                    address.scope.turn_id.as_str()
                ],
                |row| Ok((row.get::<_, i64>(0)?, row.get::<_, String>(1)?)),
            )
            .optional()?;
        let metadata = metadata
            .map(|(occurred_at, detail)| {
                serde_json::from_str::<ToolMetadata>(&detail).map(|value| (occurred_at, value))
            })
            .transpose()?;
        let retained = metadata
            .as_ref()
            .and_then(|(_, value)| value.runtime.as_ref())
            .or(runtime.as_ref());
        let mut updates = connection.prepare_cached(
            "SELECT kind, occurred_at_ms, details FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND exchange_id = ?3 AND turn_id = ?4
               AND kind IN ('tool_state_changed', 'tool_finished')
             ORDER BY event_id",
        )?;
        let updates = updates.query_map(
            params![
                exchange.session_id,
                local_id,
                exchange.id,
                address.scope.turn_id.as_str()
            ],
            |row| {
                Ok((
                    row.get::<_, String>(0)?,
                    row.get::<_, i64>(1)?,
                    row.get::<_, String>(2)?,
                ))
            },
        )?;
        let mut terminal_duration = None;
        for update in updates {
            let (event, occurred_at, details) = update?;
            let (event, occurred_at) = if event == "tool_state_changed" {
                let event = match serde_json::from_str::<ToolActivity>(&details)? {
                    ToolActivity::Foreground { .. } => ToolItemEvent::ExecutionStarted,
                    ToolActivity::Background { .. } => ToolItemEvent::Backgrounded,
                };
                let started_at = retained.and_then(|snapshot| snapshot.tool.started_at_ms);
                (ItemEvent::Tool { event }, started_at.unwrap_or(occurred_at))
            } else {
                let finish: ToolFinish = serde_json::from_str(&details)?;
                terminal_duration = finish.observed_duration_ms;
                let result = ToolCompletion {
                    outcome: finish.outcome,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                };
                (
                    ItemEvent::Completed(match kind {
                        ToolKind::CommandExecution => ItemCompletion::CommandExecution(result),
                        ToolKind::FileChange => ItemCompletion::FileChange(result),
                        ToolKind::ToolCall => ItemCompletion::ToolCall(result),
                    }),
                    occurred_at,
                )
            };
            apply_tool(exchange, address, &native_item_id, occurred_at, event)?;
        }

        if let Some((occurred_at, value)) = &metadata {
            let event = ToolItemEvent::DescriptorUpdated(value.descriptor.clone());
            apply_tool(
                exchange,
                address,
                &native_item_id,
                *occurred_at,
                ItemEvent::Tool { event },
            )?;
        }
        if let Some(retained) = retained {
            restore_tool_runtime(
                exchange,
                address,
                &native_item_id,
                retained,
                read_tool_output,
                terminal_duration,
            )?;
        }
        let owner = super::super::tool::ToolOwner {
            turn: TurnOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
                turn_id: address.scope.turn_id.as_str(),
            },
            item_id: &local_id,
        };
        if let Some((occurred_at, changes)) =
            super::super::tool::changes::current(connection, owner)?
        {
            let event = ToolItemEvent::Changes(changes);
            apply_tool(
                exchange,
                address,
                &native_item_id,
                occurred_at,
                ItemEvent::Tool { event },
            )?;
        }
        if !read_tool_output {
            continue;
        }
        let output = connection
            .query_row(
                "SELECT occurred_at_ms, stream_id FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND exchange_id = ?3 AND turn_id = ?4
               AND kind = 'tool_output' ORDER BY event_id DESC LIMIT 1",
                params![
                    exchange.session_id,
                    local_id,
                    exchange.id,
                    address.scope.turn_id.as_str()
                ],
                |row| Ok((row.get::<_, i64>(0)?, row.get::<_, String>(1)?)),
            )
            .optional()?;
        if let Some((occurred_at, stream)) = output {
            let event =
                ToolItemEvent::Output(TextUpdate::Replace(read_text(connection, Some(&stream))?));
            apply_tool(
                exchange,
                address,
                &native_item_id,
                occurred_at,
                ItemEvent::Tool { event },
            )?;
        }
    }
    Ok(())
}

fn restore_turnless_steering(
    connection: &Connection,
    history_root: Option<&std::path::Path>,
    exchange: &mut Exchange,
    cutoff: i64,
) -> Result<()> {
    let mut statement = connection.prepare_cached(
        "SELECT item_id, occurred_at_ms, details, stream_id FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id IS NULL
           AND kind = 'steering_adopted' AND event_id <= ?3 ORDER BY event_id",
    )?;
    let mut rows = statement.query(params![exchange.session_id, exchange.id, cutoff])?;
    while let Some(row) = rows.next()? {
        let item: String = row.get(0)?;
        let details: String = row.get(2)?;
        let facts: super::super::steering::Details<'_> = serde_json::from_str(&details)?;
        let stream: String = row.get(3)?;
        let text = read_text(connection, Some(&stream))?;
        super::super::steering::restore_adoption(
            connection,
            history_root,
            exchange,
            facts.prompt_id,
            &item,
            text,
            row.get(1)?,
            cutoff,
        )?;
    }
    Ok(())
}

fn restore_sources_through(
    connection: &Connection,
    exchange: &mut Exchange,
    source: &mut Peekable<impl Iterator<Item = (i64, ExchangeSource)>>,
    through: i64,
) -> Result<()> {
    while let Some((_, source)) = source.next_if(|(position, _)| *position <= through) {
        match source {
            ExchangeSource::CheckInput(input) => exchange.restore_accepted_check_input(
                input.id,
                input.receipt,
                input.content,
                input.consumption,
                input.accepted_at_ms,
            )?,
            ExchangeSource::Compaction(notice) => {
                exchange.observe_compaction(notice.compaction, notice.occurred_at_ms);
            }
            ExchangeSource::Delegation(reference) => reference.restore(connection, exchange)?,
            ExchangeSource::ImplementationReport(report) => {
                exchange.append_content_node(report);
            }
            ExchangeSource::Read(read) => read.restore(exchange)?,
        }
    }
    Ok(())
}

fn apply_tool(
    exchange: &mut Exchange,
    address: &TurnAddress,
    item_id: &ItemId,
    timestamp: i64,
    event: ItemEvent,
) -> Result<()> {
    exchange.observe_provider_event(
        &address.scope.clone().into(),
        &ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        },
        timestamp,
    )?;
    Ok(())
}

fn restore_tool_runtime(
    exchange: &mut Exchange,
    address: &TurnAddress,
    item_id: &ItemId,
    retained: &ToolSnapshot,
    read_tool_output: bool,
    terminal_duration: Option<u64>,
) -> Result<()> {
    let call = ToolAddress {
        turn: address.clone(),
        item_id: item_id.clone(),
    };
    let (turn_id, tool, execution) = exchange
        .tool_history_record(&call)
        .context("tool has no hydrated owner")?;
    ensure!(
        retained.execution.address == *address
            && retained.execution.item_id == *item_id
            && retained.tool.id == tool.id
            && retained.tool.kind == tool.kind,
        "tool runtime changed its original owner"
    );
    let attribution = retained
        .tool
        .checklist_item_id
        .as_ref()
        .map(|target| (turn_id.to_owned(), target));
    let mut exact_tool = tool.clone();
    exact_tool.started_at_ms = retained.tool.started_at_ms.or(tool.started_at_ms);
    exact_tool.started_active_ms = retained.tool.started_active_ms.or(tool.started_active_ms);
    let mut exact_execution = execution.clone();
    if retained.execution.outcome == execution.outcome {
        exact_tool.completed_at_ms = retained.tool.completed_at_ms;
        exact_tool.completed_active_ms = retained.tool.completed_active_ms;
        if read_tool_output {
            exact_execution = retained.execution.clone();
        }
    } else {
        // Turn settlement can record an outcome without a native completion snapshot.
        ensure!(
            retained.execution.outcome.is_none() && execution.outcome.is_some(),
            "retained tool outcome disagrees with its finish"
        );
        exact_tool.completed_active_ms = exact_tool
            .started_active_ms
            .zip(terminal_duration)
            .and_then(|(started, duration)| started.checked_add(duration));
        exact_execution = retained.execution.clone();
        exact_execution.outcome.clone_from(&execution.outcome);
        exact_execution.descriptor.clone_from(&execution.descriptor);
        if !read_tool_output {
            exact_execution.input.clear();
        }
    }
    let event = ItemEvent::Tool {
        event: ToolItemEvent::DescriptorUpdated((*execution.descriptor).clone()),
    };
    let record = CommittedObservedTool {
        call,
        tool: exact_tool,
        execution: exact_execution,
        predecessor: ToolTransitionPredecessor::capture(tool, execution, &event),
        prior_bytes: tool.output.len(),
        prior_digest: tool.output.digest().to_owned(),
        was_settled: false,
        replace_output: false,
        elapsed_ms: exchange.metrics.observed_elapsed_ms,
        activity_elapsed_ms: exchange.metrics.observed_elapsed_ms,
    };
    ensure!(
        exchange.project_committed_observed_tool(record)?,
        "tool runtime has no matching projection"
    );
    if let Some((turn_id, target)) = attribution {
        // Runtime projection preserves existing attribution. Restore the durable link explicitly.
        ensure!(
            exchange.attribute_tool(&turn_id, item_id, target)?,
            "tool checklist attribution has no matching projection"
        );
    }
    Ok(())
}

fn restore_message(
    connection: &Connection,
    exchange: &mut Exchange,
    address: &TurnAddress,
    local_id: &str,
    timestamp: i64,
    opening: message::Opening,
    submission_id: Option<forge_provider_api::SubmissionId>,
    stream_id: &str,
    cutoff: i64,
) -> Result<()> {
    let session_id = exchange.session_id.clone();
    let exchange_id = exchange.id.clone();
    let message = message::MessageOwner {
        turn: TurnOwner {
            session_id: &session_id,
            exchange_id: &exchange_id,
            turn_id: address.scope.turn_id.as_str(),
        },
        item_id: local_id,
    };
    let mut apply = |event, checks| -> Result<()> {
        exchange.observe_provider_evidence(
            &address.scope.clone().into(),
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: opening.native_item_id.clone(),
                event,
            },
            timestamp,
            checks,
        )?;
        Ok(())
    };
    let original = read_message_text(connection, stream_id, opening.body.byte_end)?;
    let start = match opening.kind {
        MessageKind::User => ItemStart::UserMessage(UserMessageStart {
            text: original,
            submission_id,
        }),
        MessageKind::Assistant | MessageKind::Unknown => {
            ItemStart::AgentMessage(AgentMessageStart {
                text: original.into(),
                classification: opening.classification,
            })
        }
        MessageKind::Reasoning | MessageKind::ReasoningSummary => {
            ItemStart::Reasoning(ReasoningStart {
                text: original,
                kind: if opening.kind == MessageKind::ReasoningSummary {
                    ReasoningKind::Summary
                } else {
                    ReasoningKind::Full
                },
            })
        }
    };
    apply(ItemEvent::Started(start), opening.pending_check_ids.clone())?;
    if let Some((_, details)) =
        message.lifecycle_through(connection, "message_classified", cutoff)?
    {
        let classification: message::Classification = serde_json::from_str(&details)?;
        apply(
            ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(
                    classification.role,
                )),
            },
            classification.pending_check_ids,
        )?;
    }
    let body = message.body(connection, cutoff)?;
    if let Some((_, details)) = message.lifecycle_through(connection, "message_finished", cutoff)? {
        let outcome = match serde_json::from_str(&details)? {
            MessageState::Completed => MessageOutcome::Completed,
            MessageState::Interrupted => MessageOutcome::Interrupted,
            MessageState::Streaming => {
                anyhow::bail!("retained message finish has a streaming state")
            }
        };
        let completion = MessageCompletion {
            text: read_message_text(connection, &body.stream_id, body.byte_end)?.into(),
            outcome,
        };
        let completion = match opening.kind {
            MessageKind::User => ItemCompletion::UserMessage(completion),
            MessageKind::Assistant | MessageKind::Unknown => {
                ItemCompletion::AgentMessage(completion)
            }
            MessageKind::Reasoning | MessageKind::ReasoningSummary => {
                ItemCompletion::Reasoning(completion)
            }
        };
        return apply(ItemEvent::Completed(completion), Vec::new());
    }

    let mut offset = opening.body.byte_end;
    if body.byte_end == offset {
        return Ok(());
    }
    ensure!(
        body.stream_id == stream_id,
        "streaming message replaced its original stream"
    );
    let text = read_message_text(connection, stream_id, body.byte_end)?;
    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
         AND item_id = ?4 AND kind = 'message_text' AND event_id <= ?5 ORDER BY event_id",
    )?;
    let updates = statement.query_map(
        params![
            session_id,
            exchange_id,
            address.scope.turn_id.as_str(),
            local_id,
            cutoff
        ],
        |row| row.get::<_, String>(0),
    )?;
    for update in updates {
        let version: message::BodyVersion = serde_json::from_str(&update?)?;
        let appended = text
            .get(offset..version.byte_end)
            .context("message append has an invalid extent")?;
        apply(
            ItemEvent::Message {
                event: MessageItemEvent::Delta(appended.to_owned()),
            },
            Vec::new(),
        )?;
        offset = version.byte_end;
    }
    ensure!(
        offset == body.byte_end,
        "streaming message append history is incomplete"
    );
    Ok(())
}

fn read_message_text(connection: &Connection, stream_id: &str, byte_end: usize) -> Result<String> {
    if byte_end == 0 {
        return Ok(String::new());
    }
    let bytes = content::read_bytes(connection, stream_id, 0, byte_end)?.content;
    ensure!(
        bytes.len() == byte_end,
        "message body is shorter than its retained extent"
    );
    Ok(String::from_utf8(bytes)?)
}

fn restore_phase(
    connection: &Connection,
    exchange: &mut Exchange,
    state: ExchangeState,
    cutoff: i64,
    cycle_start: Option<i64>,
) -> Result<Option<i64>> {
    let mut statement = connection.prepare_cached(
        "SELECT kind, occurred_at_ms, details FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2
            AND kind IN ('exchange_opened', 'exchange_finalizing', 'exchange_closed',
                'turn_requested', 'turn_resolved', 'turn_finished',
                'tool_opened', 'tool_state_changed', 'tool_finished')
            AND kind IN ('exchange_finalizing', 'exchange_closed') AND event_id <= ?3
            AND event_id > ?4
         ORDER BY event_id",
    )?;
    let rows = statement.query_map(
        params![
            exchange.session_id,
            exchange.id,
            cutoff,
            cycle_start.unwrap_or(0)
        ],
        |row| {
            Ok((
                row.get::<_, String>(0)?,
                row.get::<_, i64>(1)?,
                row.get::<_, String>(2)?,
            ))
        },
    )?;
    let mut closing_checkpoint = None;
    for row in rows {
        let (kind, timestamp, details) = row?;
        if kind == "exchange_finalizing" {
            let finalization: Finalization = serde_json::from_str(&details)?;
            exchange.begin_finalization(finalization.outcome, timestamp)?;
            exchange.finalization_error = finalization.finalization_error;
        } else {
            let close: ExchangeClose = serde_json::from_str(&details)?;
            ensure!(
                exchange
                    .turn
                    .iter()
                    .all(|turn| turn.state() != crate::turn::TurnState::Running),
                "closed exchange contains an unfinished execution"
            );
            exchange.finish(close.outcome, timestamp)?;
            if let Some(error) = close.finalization_error {
                exchange.finalization_error = Some(error);
            }
            closing_checkpoint = close.closing_checkpoint_event_id;
        }
    }
    ensure!(
        cutoff != i64::MAX || exchange.state() == state,
        "exchange state disagrees with its lifecycle events"
    );
    let disposition = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    }
    .disposition(connection, cutoff)?;
    if disposition != exchange.disposition() {
        exchange.set_disposition(disposition)?;
    }
    Ok(closing_checkpoint)
}

/// Determine whether this exchange still waits for a required answer through the cutoff.
pub(in crate::storage::event_store) fn has_required_question(
    connection: &Connection,
    owner: ExchangeOwner<'_>,
    cutoff: i64,
) -> Result<bool> {
    let mut statement = connection.prepare_cached(
        "SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
            AND kind IN ('question_opened', 'question_revised', 'question_answered', 'question_withdrawn')
            AND kind = 'question_opened' AND event_id <= ?3",
    )?;
    let ids = statement.query_map(
        params![owner.session_id, owner.exchange_id, cutoff],
        |row| row.get::<_, String>(0),
    )?;
    for id in ids {
        let id = QuestionId::try_from(id?)?;
        if question::get(connection, owner.session_id, &id, cutoff)?.is_some_and(|question| {
            question.opening.requirement == QuestionRequirement::Required
                && matches!(question.resolution, QuestionResolution::Pending)
        }) {
            return Ok(true);
        }
    }
    Ok(false)
}

fn read_text(connection: &Connection, stream: Option<&str>) -> Result<String> {
    match stream {
        Some(stream) => Ok(String::from_utf8(
            content::read_bytes(connection, stream, 0, usize::MAX)?.content,
        )?),
        None => Ok(String::new()),
    }
}

#[cfg(test)]
mod tests {
    use crate::exchange::ExchangeOutcome;

    use super::super::super::{
        schema,
        tool::{ToolOutput, ToolOwner},
        turn::TurnTiming,
    };
    use super::super::{OpeningText, PendingWork};
    use super::*;

    #[test]
    fn indexed_read_rows_restore_in_order_through_history_cutoff() -> Result<()> {
        use forge_provider_api::{AgentMessageRole, InstructionRead, TurnEvent};

        use crate::{
            exchange::ExchangeNode,
            provider::HostEvent,
            session::SessionStore,
            storage::test::{event_history, running_exchange, seed_event_turn_request, session},
        };

        let directory = tempfile::tempdir()?;
        let mut store = event_history(directory.path())?;
        store.save_session(&session("session", "."))?;
        let mut exchange = running_exchange("read-owner");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::turn::test_support::address(&exchange, "reads");
        let scope = address.scope.clone().into();
        seed_event_turn_request(&store, &address.scope, 30)?;
        let turn_event = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        let start = exchange
            .observe_provider_evidence(
                &scope,
                &turn_event(TurnEvent::Started(
                    forge_provider_api::turn::TurnStarted::new(40),
                )),
                40,
                Vec::new(),
            )?
            .turn_start
            .context("missing native start")?;
        assert!(store.save_native_turn_start(&exchange, &start)?);
        let item_id = ItemId::new("commentary")?;
        let message = ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: "Reading setup".to_owned().into(),
                classification: MessageClassification::Known(AgentMessageRole::Commentary),
            })),
        };
        assert!(exchange.observe_provider_event(&scope, &message, 41)?);
        let commentary = exchange.turn[0]
            .provider_message(&item_id)
            .context("missing commentary admission")?;
        let transaction = store.connection.transaction()?;
        message::MessageOwner {
            turn: TurnOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
                turn_id: address.scope.turn_id.as_str(),
            },
            item_id: commentary.id(),
        }
        .open(
            &transaction,
            41,
            message::Placement::Commentary,
            &message::Opening {
                native_item_id: item_id.clone(),
                kind: MessageKind::Assistant,
                classification: MessageClassification::Known(AgentMessageRole::Commentary),
                pending_check_ids: Vec::new(),
                body: message::BodyVersion {
                    byte_end: commentary.text().len(),
                },
            },
            commentary.text(),
        )?;
        transaction.commit()?;
        let predecessor = exchange.source_node_count();
        assert_eq!(predecessor, 1);
        assert!(exchange.observe_provider_event(
            &scope,
            &turn_event(TurnEvent::InstructionRead(InstructionRead {
                path: "/workspace/AGENTS.md".into(),
                file_name: "AGENTS.md".into(),
            })),
            42,
        )?);
        assert!(store.save_addressed_read_rows(&exchange, &address, predecessor)?);
        let cutoff: i64 = store.connection().query_row(
            "SELECT max(event_id) FROM session_event WHERE exchange_id = ?1",
            [&exchange.id],
            |row| row.get(0),
        )?;
        let skill_start = exchange.source_node_count();
        let skill = HostEvent::SkillRead {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            read: vec![crate::skill::SkillRead {
                resource_id: "setup".into(),
                name: "Setup".into(),
                path: "/workspace/setup/SKILL.md".into(),
                tool_id: item_id.as_str().into(),
            }],
        };
        assert!(exchange.observe_host_event(&scope, &skill, 43)?);
        assert!(store.save_addressed_read_rows(&exchange, &address, skill_start)?);
        assert!(
            store
                .save_addressed_read_rows(&exchange, &address, skill_start)
                .is_err()
        );

        let before_skill = load_through(
            &store.connection,
            &exchange.id,
            Some(directory.path()),
            true,
            cutoff,
        )?
        .context("missing exchange through instruction cutoff")?;
        assert_eq!(before_skill.source_node_count(), 2);
        assert!(
            matches!(before_skill.source_node(1), Some(ExchangeNode::InstructionRead { id, turn_id, read })
            if id == "read-owner:turn:1:instruction:/workspace/AGENTS.md" && turn_id == "read-owner:turn:1"
                && read.file_name == "AGENTS.md")
        );
        let restored = store
            .load_exchange(&exchange.id)?
            .context("missing read owner")?;
        assert_eq!(restored.source_node_count(), 3);
        assert!(
            matches!(restored.source_node(2), Some(ExchangeNode::SkillRead { id, turn_id, read })
            if id == "read-owner:turn:1:skill:setup" && turn_id == "read-owner:turn:1"
                && read.path == "/workspace/setup/SKILL.md" && read.tool_id == "commentary")
        );
        assert_eq!(
            restored.metrics.observed_elapsed_ms,
            exchange.metrics.observed_elapsed_ms
        );
        let accepted = crate::timeline::SessionEventRecord {
            id: "session:task-start:after-reads".into(),
            session_id: exchange.session_id.clone(),
            owner: crate::timeline::TimelineOwner::exchange(&exchange),
            created_at_ms: 44,
            detail: crate::timeline::SessionEventKind::TaskStarted {
                start: crate::exchange::TaskStart {
                    kind: crate::task::TaskKind::Goal,
                    title: "Use the setup".into(),
                },
                prompt: "Proceed with the setup".into(),
            },
        };
        assert!(store.save_task_start_acceptance(&exchange, &address.scope, &accepted, false)?);

        let owner = ExchangeOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
        };
        let transaction = store.connection.transaction()?;
        let turn = TurnOwner {
            session_id: owner.session_id,
            exchange_id: owner.exchange_id,
            turn_id: address.scope.turn_id.as_str(),
        };
        turn.finish(
            &transaction,
            46,
            &TurnFinish {
                outcome: forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                checkpoint_id: None,
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            },
        )?;
        let closed = owner.close(
            &transaction,
            48,
            ExchangeOutcome::Complete,
            None,
            PendingWork::default(),
        )?;
        transaction.commit()?;
        let late = [crate::skill::SkillRead {
            resource_id: "follow-up".into(),
            name: "Follow up".into(),
            path: "/workspace/follow-up/SKILL.md".into(),
            tool_id: item_id.as_str().into(),
        }];
        let crate::storage::RetainedRead::Committed(edit) = store.save_retained_read_rows(
            &exchange.session_id,
            &address,
            crate::storage::ReadEvidence::Skills(&late),
            true,
            49,
        )?
        else {
            anyhow::bail!("settled skill was not committed")
        };
        assert!(edit.turn_settled);
        assert_eq!(edit.clock.completed_at_ms, Some(48));
        assert_eq!(
            edit.predecessor.as_deref(),
            Some("read-owner:turn:1:skill:setup")
        );
        assert_eq!(edit.rows.len(), 1);
        assert_eq!(edit.rows[0].id(), "read-owner:turn:1:skill:follow-up");
        let crate::storage::RetainedRead::Committed(replay) = store.save_retained_read_rows(
            &exchange.session_id,
            &address,
            crate::storage::ReadEvidence::Skills(&late),
            true,
            50,
        )?
        else {
            anyhow::bail!("settled skill replay lost its owner")
        };
        assert!(replay.rows.is_empty());
        let closed = load_through(
            &store.connection,
            &exchange.id,
            Some(directory.path()),
            true,
            closed,
        )?
        .context("missing exchange through close cutoff")?;
        let latest = store
            .load_exchange(&exchange.id)?
            .context("missing late read owner")?;
        assert_eq!(latest.source_node_count(), closed.source_node_count() + 1);
        assert_eq!(latest.state(), closed.state());
        assert_eq!(latest.completed_at_ms(), closed.completed_at_ms());
        Ok(())
    }

    #[test]
    fn delegation_restores_at_its_parent_source_position_and_cutoff() -> Result<()> {
        use forge_provider_api::AgentMessageRole;

        use super::super::super::{
            delegation::Assignment,
            session::{self, Purpose, SessionRow},
        };
        use crate::{
            agent::AgentSource, exchange::ExchangeNode, storage::test::session as fixture_session,
            turn::TurnItem,
        };

        let mut connection = Connection::open_in_memory()?;
        schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        let root = SessionRow::from_session(&fixture_session("root", "/workspace"), None);
        session::create(&transaction, &root)?;
        let mut child = SessionRow::from_session(&fixture_session("child", "/workspace"), None);
        child.purpose = Purpose::ManagedChild {
            root_session_id: root.id.clone(),
            agent_path: "/root/child".into(),
            profile: "writer".into(),
        };
        session::create(&transaction, &child)?;
        let parent = ExchangeOwner {
            session_id: "root",
            exchange_id: "parent",
        };
        parent.open(&transaction, 1, ExchangeState::Running)?;
        let turn = TurnOwner {
            session_id: "root",
            exchange_id: "parent",
            turn_id: "local-turn",
        };
        turn.request(&transaction, 2)?;
        turn.observe_timing(
            &transaction,
            3,
            TurnTiming {
                native_started_at_ms: Some(3),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        let response = |id, text: &str, now| -> Result<()> {
            let owner = message::MessageOwner { turn, item_id: id };
            owner.open(
                &transaction,
                now,
                message::Placement::Message,
                &message::Opening {
                    native_item_id: ItemId::new(id)?,
                    kind: MessageKind::Assistant,
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                    pending_check_ids: Vec::new(),
                    body: message::BodyVersion {
                        byte_end: text.len(),
                    },
                },
                text,
            )?;
            owner.finish(&transaction, now, MessageState::Completed)?;
            Ok(())
        };
        response("before", "Before assignment", 4)?;
        Assignment {
            parent,
            child_session_id: "child",
            child_exchange_id: "child-work",
            operation_id: "delegation-request",
            source: AgentSource::Model,
            instruction: "Inspect the patch",
        }
        .admit(&transaction, 5)?;
        let introduction: i64 = transaction.query_row(
            "SELECT event_id FROM session_event WHERE exchange_id = 'parent' AND kind = 'delegation'",
            [],
            |row| row.get(0),
        )?;
        response("after", "After assignment", 6)?;
        turn.finish(
            &transaction,
            7,
            &TurnFinish {
                outcome: forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                checkpoint_id: None,
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            },
        )?;

        let source_text = |exchange: &Exchange| -> Vec<String> {
            exchange
                .node_list
                .iter()
                .filter_map(|node| match node {
                    ExchangeNode::AgentReference { agent } => Some(agent.task.clone()),
                    ExchangeNode::TurnContent {
                        item: TurnItem::Message { id },
                        ..
                    } => exchange.turn[0]
                        .message(id)
                        .map(|message| message.text().to_owned()),
                    _ => None,
                })
                .collect()
        };
        let before = load_through(&transaction, "parent", None, true, introduction - 1)?
            .context("missing parent before delegation")?;
        assert_eq!(source_text(&before), ["Before assignment"]);
        let introduced = load_through(&transaction, "parent", None, true, introduction)?
            .context("missing parent at delegation cutoff")?;
        assert_eq!(
            source_text(&introduced),
            ["Before assignment", "Inspect the patch"]
        );
        let restored = load(&transaction, "parent", None, true)?.context("missing parent")?;
        assert_eq!(
            source_text(&restored),
            ["Before assignment", "Inspect the patch", "After assignment"]
        );
        let agent = restored
            .node_list
            .iter()
            .find_map(|node| match node {
                ExchangeNode::AgentReference { agent } => Some(agent),
                _ => None,
            })
            .context("missing delegation reference")?;
        assert_eq!(agent.id, "parent:agent:child:delegation-request");
        assert_eq!(agent.parent_turn_id.as_deref(), Some("parent:turn:1"));
        assert_eq!(agent.child_agent_id, "child");
        assert_eq!(agent.child_exchange_id, "child-work");
        assert_eq!(agent.created_at_ms, 5);

        let metadata = load_through(&transaction, "parent", None, false, introduction)?
            .context("missing parent metadata at delegation cutoff")?;
        assert_eq!(metadata.source_node_count(), 1);
        assert!(
            matches!(metadata.source_node(0), Some(ExchangeNode::AgentReference { agent: reference })
            if reference.id == agent.id && reference.parent_turn_id == agent.parent_turn_id
                && reference.child_agent_id == agent.child_agent_id && reference.child_exchange_id == agent.child_exchange_id
                && reference.task.is_empty())
        );
        Ok(())
    }

    #[test]
    fn accepted_check_result_restores_response_dependency_at_its_delivery_position() -> Result<()> {
        check_result_delivery(crate::input::InputRoute::Steering)?;
        check_result_delivery(crate::input::InputRoute::Turn)
    }

    fn check_result_delivery(route: crate::input::InputRoute) -> Result<()> {
        use super::super::super::delivery::{self, RecipientDelivery, Transition};
        use crate::input::{InputDraft, InputIntent, InputMessage, InputPurpose, InputRoute};
        use forge_provider_api::{
            AgentMessageRole,
            forge::{CheckResult, CheckResultState, TurnInput, TurnKind},
        };

        let mut connection = Connection::open_in_memory()?;
        schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', '{}', 'codex', '{}', 0, 1, 1)",
            [],
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "work",
        };
        owner.open_with_prompt(
            &transaction,
            1,
            &Opening {
                ordinal: 1,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            Some(OpeningText::Dispatched("Run the check")),
        )?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "work",
            turn_id: "reply",
        };
        turn.request(&transaction, 2)?;
        turn.observe_timing(
            &transaction,
            3,
            TurnTiming {
                native_started_at_ms: Some(3),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        let response = |turn, id, text: &str, now| -> Result<()> {
            let message = message::MessageOwner { turn, item_id: id };
            message.open(
                &transaction,
                now,
                message::Placement::Message,
                &message::Opening {
                    native_item_id: ItemId::new(id)?,
                    kind: MessageKind::Assistant,
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                    pending_check_ids: vec!["run".into()],
                    body: message::BodyVersion {
                        byte_end: text.len(),
                    },
                },
                text,
            )?;
            message.finish(&transaction, now, MessageState::Completed)?;
            Ok(())
        };
        response(turn, "waiting", "The check is still running", 4)?;
        let input = InputMessage::queued(InputDraft {
            id: "check-result:run".into(),
            text: "Check completed".into(),
            purpose: InputPurpose::CheckResult {
                exchange_id: "work".into(),
                run_id: "run".into(),
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        })
        .with_turn(TurnInput::new(TurnKind::CheckResult {
            result: CheckResult {
                run_id: "run".into(),
                exchange_id: "work".into(),
                state: CheckResultState::Failed,
                complete: true,
                checks: Vec::new(),
            },
        }));
        content::append(
            &transaction,
            "queued-input:result",
            0,
            &serde_json::to_string(&input)?,
        )?;
        let delivery = RecipientDelivery {
            session_id: "source",
            delivery_id: &input.id,
        };
        let opened = delivery.open(
            &transaction,
            5,
            Some("work"),
            &delivery::Opening {
                operation_id: input.id.clone(),
                source: delivery::Source::CheckResult {
                    check_ids: Vec::new(),
                },
            },
            Some("queued-input:result"),
        )?;
        // A turn prompt belongs before its output even when its acknowledgement arrives later.
        let receiving_turn = match route {
            InputRoute::Steering => turn,
            InputRoute::Turn => {
                turn.finish(
                    &transaction,
                    6,
                    &TurnFinish {
                        outcome: forge_provider_api::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        },
                        checkpoint_id: None,
                        observed_duration_ms: None,
                        reported_duration_ms: None,
                        cause: None,
                    },
                )?;
                let continuation = TurnOwner {
                    turn_id: "check-reply",
                    ..turn
                };
                continuation.request(&transaction, 7)?;
                continuation.observe_timing(
                    &transaction,
                    7,
                    TurnTiming {
                        native_started_at_ms: Some(7),
                        observed_duration_ms: None,
                        access_label: None,
                    },
                )?;
                transaction.execute(
                    "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
                     VALUES ('source', 'work', 'check-reply', ?1, 'queued_input_bound', 7, ?2)",
                    params![input.id, r#"{"receipt":"receipt","attempt":"attempt","route":"turn"}"#],
                )?;
                response(continuation, "answer", "The check failed", 8)?;
                continuation
            }
        };
        let callback_scope = (route == InputRoute::Steering).then_some(receiving_turn.turn_id);
        transaction.execute(
            "INSERT INTO session_event (session_id, exchange_id, turn_id, item_id, kind, occurred_at_ms, details)
             VALUES ('source', 'work', ?1, ?2, 'queued_input_phase', 9, ?3)",
            params![callback_scope, input.id, serde_json::json!({
                "delivery": "accepted",
                "route": route,
                "receipt": "receipt",
                "error": null,
            }).to_string()],
        )?;
        delivery.transition(&transaction, 9, opened, Transition::Acknowledge)?;
        if route == InputRoute::Steering {
            response(receiving_turn, "answer", "The check failed", 10)?;
        }

        let before = load_through(&transaction, "work", None, true, opened)?
            .context("missing exchange before acknowledgement")?;
        assert!(!before.has_complete_check_result("run"));
        assert!(before.response().is_none());
        let reopened = load(&transaction, "work", None, true)?.context("missing exchange")?;
        assert!(reopened.has_complete_check_result("run"));
        assert_eq!(
            reopened.response().map(|(_, message)| message.text()),
            Some("The check failed")
        );
        assert_eq!(reopened.input_nodes().count(), 1);
        assert_eq!(
            reopened
                .input_nodes()
                .next()
                .unwrap()
                .consumption
                .is_consumed(),
            route == InputRoute::Turn
        );
        Ok(())
    }

    #[test]
    fn hydrate_uses_positive_start_and_exact_local_turn_identity() -> Result<()> {
        let mut connection = Connection::open_in_memory()?;
        schema::initialize(&mut connection, 107)?;
        let transaction = connection.transaction()?;
        transaction.execute(
            "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', '{}', 'codex', '{}', 0, 1, 1)",
            [],
        )?;
        let owner = ExchangeOwner {
            session_id: "source",
            exchange_id: "work",
        };
        owner.open_with_prompt(
            &transaction,
            1,
            &Opening {
                ordinal: 1,
                state: ExchangeState::Running,
                prompt_id: None,
                approval_mode: None,
                access_label: None,
                input: OpeningInput::UserText,
            },
            Some(OpeningText::Dispatched("Do the work")),
        )?;
        let unstarted = TurnOwner {
            session_id: "source",
            exchange_id: "work",
            turn_id: "unstarted",
        };
        unstarted.request(&transaction, 2)?;
        unstarted.finish(
            &transaction,
            3,
            &TurnFinish {
                outcome: forge_provider_api::turn::TurnOutcome::Interrupted,
                checkpoint_id: None,
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            },
        )?;
        let started = TurnOwner {
            session_id: "source",
            exchange_id: "work",
            turn_id: "local-turn",
        };
        started.request(&transaction, 4)?;
        started.resolve(&transaction, 5, &TurnId::new("native-turn")?)?;
        started.observe_timing(
            &transaction,
            6,
            TurnTiming {
                native_started_at_ms: Some(6),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        let item_id = ItemId::new("native-item")?;
        let tool = ToolOwner {
            turn: started,
            item_id: "local-item",
        };
        tool.open(
            &transaction,
            7,
            &ToolOpening {
                native_item_id: item_id.clone(),
                kind: ToolKind::ToolCall,
                descriptor: forge_provider_api::ToolDescriptor {
                    name: "example".to_owned(),
                    title: "Example tool".to_owned(),
                    semantics: Default::default(),
                    arguments: forge_provider_api::InspectableArguments::new(
                        serde_json::Value::Null,
                    ),
                },
                runtime: None,
            },
        )?;
        tool.output(
            &transaction,
            7,
            "example-output",
            ToolOutput::Append {
                offset: 0,
                text: "tool output",
            },
        )?;
        started.finish(
            &transaction,
            8,
            &TurnFinish {
                outcome: forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                checkpoint_id: Some(forge_provider_api::CheckpointId::new("native-checkpoint")?),
                observed_duration_ms: Some(2),
                reported_duration_ms: Some(1),
                cause: None,
            },
        )?;
        owner.begin_finalization(&transaction, 9, ExchangeOutcome::Complete)?;
        owner.close(
            &transaction,
            10,
            ExchangeOutcome::Complete,
            None,
            PendingWork::default(),
        )?;

        let stored =
            load(&transaction, "work", None, true)?.context("exchange was not hydrated")?;
        assert_eq!(stored.prompt, "Do the work");
        assert_eq!(stored.state(), ExchangeState::Complete);
        assert_eq!(stored.completed_at_ms(), Some(10));
        assert_eq!(stored.turn.len(), 1);
        assert_eq!(stored.turn[0].provider().turn_id.as_str(), "local-turn");
        assert_eq!(stored.turn[0].started_at_ms(), 6);
        assert_eq!(stored.turn[0].duration_ms(), Some(1));
        let call = crate::turn::ToolAddress {
            turn: stored.turn[0].provider().clone(),
            item_id,
        };
        let (_, tool, _) = stored
            .tool_history_record(&call)
            .context("tool was not hydrated")?;
        assert_eq!(tool.output.len(), "tool output".len());
        assert_eq!(stored.native_checkpoint(), Some("native-checkpoint"));
        let metadata = load(
            &transaction,
            "work",
            Some(std::path::Path::new("retained")),
            false,
        )?
        .context("exchange metadata was not hydrated")?;
        let (_, metadata_tool, _) = metadata
            .tool_history_record(&call)
            .context("missing tool metadata")?;
        assert!(metadata_tool.output.is_empty());
        assert_eq!(
            metadata.output_store.as_deref(),
            Some(std::path::Path::new("retained"))
        );
        assert!(load(&transaction, "absent", None, true)?.is_none());
        Ok(())
    }
}
