//! Batched settlement persistence for root exchanges and observed child agents.
//!
//! Under the observer model, mid-exchange events mutate in-memory state only.
//! When an exchange settles (`Complete`, `Failed`, `Interrupted`, `Cancelled`),
//! this module flushes every root turn, message, tool call, read row, steering
//! row, approval decision, host file change, compaction state, and observed
//! child agent inside the caller's single settlement transaction.

use std::collections::{HashMap, HashSet};

use forge_exchange::{
    Exchange, ExchangeNode, HostFileChangeEdit,
    turn::{MessageState, ToolKind, TurnItem, TurnState},
};
use forge_history::{
    identity::row_id,
    message::entity as message_entity,
    notice::{self, NoticeBody, NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice},
    state_code::StateCode,
    steering,
    tool::{
        ToolOwner,
        runtime::{Snapshot, retain_final_details},
        stored_outcome,
    },
    turn::{InterruptionCause, TurnFinish, TurnOwner, record::Lifecycle},
};
use forge_provider_api::{
    CheckpointId, ItemId, ToolDescriptor, ToolOutcome, agent::AgentOutcome, tool::ToolSemantics,
    turn::TurnOutcome,
};
use rusqlite::{Connection, OptionalExtension, params};

use crate::{
    error::{Context, Result, ensure},
    history::{PromptId, objects::ObjectStore},
    session::agents::{ObservedAgent, ObservedAgentState, summary::ChildSummary},
    session::presentation::tool_outcome,
    session::provider::{PermissionApprovalEvent, PermissionDecision},
};

/// A steering row staged in memory during a running exchange for batched settlement commit.
#[derive(Clone, Debug)]
pub(crate) struct DeferredSteerRow {
    pub turn_id: String,
    pub prompt_id: PromptId,
    pub input_id: String,
    pub submission_id: Option<String>,
    pub consumption_observed: bool,
    pub display_at_ms: i64,
}

/// Borrowed observed child snapshot written inside its parent exchange's settlement transaction.
pub(crate) struct SettledObservedChild<'a> {
    pub agent: &'a ObservedAgent,
    pub summary: ChildSummary,
    pub parent_key: Option<String>,
    pub origin_turn_id: i64,
}

/// Additional in-memory state flushed alongside a settling root exchange.
#[derive(Default)]
pub(crate) struct SettlementPayload<'a> {
    pub observed_children: &'a [SettledObservedChild<'a>],
    pub deferred_steers: &'a [DeferredSteerRow],
    pub restarted_compaction_at: Option<i64>,
    pub diff_revisions: Option<(&'a str, &'a std::collections::BTreeMap<String, String>)>,
}

/// Flush every root entity row and observed child owned by `exchange` inside one transaction.
///
/// The caller owns the SQLite transaction (`BEGIN IMMEDIATE ... COMMIT`). Every statement
/// is idempotent so repeated close retries or tests that pre-seeded rows remain valid.
pub(in crate::history) fn write_settled_exchange_contents(
    tx: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    payload: &SettlementPayload<'_>,
) -> Result<()> {
    ensure!(
        !tx.is_autocommit(),
        "batched exchange settlement requires an active transaction"
    );
    let exchange_row_id = row_id(&exchange.id)?;
    let now_ms = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);

    let tool_ids = write_root_turns_and_items(
        tx,
        exchange,
        exchange_row_id,
        payload.diff_revisions,
        now_ms,
    )?;
    write_root_reads(tx, exchange, exchange_row_id, now_ms, &tool_ids)?;
    write_agent_interactions(tx, exchange, exchange_row_id, payload.observed_children)?;
    write_root_steers(tx, exchange, payload.deferred_steers)?;
    write_root_approvals(tx, exchange, exchange_row_id)?;
    write_root_host_file_changes(tx, objects, exchange, now_ms)?;
    write_root_compactions(
        tx,
        exchange,
        exchange_row_id,
        payload.restarted_compaction_at,
        now_ms,
    )?;
    write_observed_children(tx, exchange, exchange_row_id, payload.observed_children)?;
    Ok(())
}

fn write_agent_interactions(
    tx: &Connection,
    exchange: &Exchange,
    exchange_id: i64,
    children: &[SettledObservedChild<'_>],
) -> Result<()> {
    for node in &exchange.node_list {
        let ExchangeNode::AgentInteraction {
            id,
            turn_id,
            target_id,
            interaction,
            observed_at_ms,
        } = node
        else {
            continue;
        };
        let turn = exchange
            .turn_by_id(turn_id)
            .context("interaction lost its turn")?;
        let turn_id = row_id(turn.provider().scope.turn_id.as_str())?;
        let heading = children
            .iter()
            .find(|child| child.summary.native_id.as_ref() == Some(target_id))
            .map(|child| child.summary.interaction_heading());
        let body = interaction.detail.as_deref().map(|detail| {
            let body = NoticeBody {
                stream_id: id.clone(),
                end_byte: detail.len() as u64,
            };
            (body, detail)
        });
        notice::insert_row(
            tx,
            NoticeRowWrite {
                owner: NoticeOwner::Exchange {
                    session_id: &exchange.session_id,
                    exchange_id,
                    turn_id: Some(turn_id),
                },
                item_id: Some(id),
                detail_json: None,
                display_at_ms: *observed_at_ms,
                heading: heading
                    .as_deref()
                    .unwrap_or_else(|| interaction.summary.as_str()),
                body: body.as_ref().map(|(body, detail)| (body, *detail)),
                kind: NoticeKind::Status(StatusNotice::AgentInteraction),
            },
        )?;
    }
    Ok(())
}

fn write_root_turns_and_items(
    tx: &Connection,
    exchange: &Exchange,
    exchange_row_id: i64,
    diff_revisions: Option<(&str, &std::collections::BTreeMap<String, String>)>,
    now_ms: i64,
) -> Result<HashMap<(i64, String), i64>> {
    let mut tool_ids = HashMap::new();
    let stop_cause = exchange
        .cancellation_requested
        .then_some(InterruptionCause::Stopped);

    for (turn_index, turn) in exchange.turn.iter().enumerate() {
        let local_turn_id = turn.provider().scope.turn_id.as_str();
        let turn_row_id = row_id(local_turn_id)?;
        let turn_owner = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: local_turn_id,
        };
        let native_turn_id = (turn.provider().turn_id != turn.provider().scope.turn_id)
            .then_some(turn.provider().turn_id.as_str());
        let resolved_model = turn.resolved_model();
        let resolved_model_json = resolved_model.map(serde_json::to_string).transpose()?;
        let diagnostics_json = serde_json::to_string(turn.errors())?;
        let native_model_active_ms = turn
            .native_model_active_spans
            .as_deref()
            .map(|spans| forge_exchange::metrics::timing::duration_ms(spans.to_vec()));

        let (
            lifecycle,
            completion_reason,
            failure_json,
            finished_at_ms,
            observed_duration_ms,
            reported_duration_ms,
            provider_boundary_id,
            native_completed_at_ms,
            native_completion_digest,
            interruption_cause,
            terminal_finish,
        ) = match turn.state() {
            TurnState::Running => (
                Lifecycle::Running,
                None,
                None,
                None,
                None,
                turn.duration_ms().map(i64::try_from).transpose()?,
                turn.provider_boundary().map(CheckpointId::as_str),
                None,
                None,
                None,
                None,
            ),
            TurnState::Finished { outcome } => {
                let (state, reason, failure) = terminal_values(outcome)?;
                let finished_at = turn
                    .completed_at_ms()
                    .unwrap_or(now_ms)
                    .max(turn.started_at_ms());
                let observed = finished_at
                    .checked_sub(turn.started_at_ms())
                    .and_then(|d| u64::try_from(d).ok());
                let reported = turn.duration_ms();
                let completion = turn.completed();
                let cause = (outcome == TurnOutcome::Interrupted
                    && completion.is_none()
                    && stop_cause.is_some())
                .then_some(InterruptionCause::Stopped);
                let finish = TurnFinish {
                    outcome,
                    checkpoint_id: turn.provider_boundary().cloned(),
                    observed_duration_ms: observed,
                    reported_duration_ms: reported,
                    cause,
                };
                (
                    state,
                    reason,
                    failure,
                    Some(finished_at),
                    observed.map(i64::try_from).transpose()?,
                    reported.map(i64::try_from).transpose()?,
                    turn.provider_boundary().map(CheckpointId::as_str),
                    completion.map(|c| c.result().completed_at_ms()),
                    completion
                        .map(forge_plan::digest_serialized_bytes)
                        .transpose()?,
                    cause.map(interruption_cause_str),
                    Some((finished_at, finish)),
                )
            }
        };

        tx.execute(
            "UPDATE turn
             SET native_turn_id = COALESCE(?3, native_turn_id),
                 started_at_ms = COALESCE(started_at_ms, ?4),
                 access_label = COALESCE(?5, access_label),
                 model_id = COALESCE(?6, model_id),
                 resolved_model_json = COALESCE(?7, resolved_model_json),
                 diagnostics_json = CASE
                     WHEN json_array_length(diagnostics_json) < json_array_length(?8)
                     THEN ?8 ELSE diagnostics_json END,
                 estimated_model_active_ms = CASE
                     WHEN ?9 > estimated_model_active_ms THEN ?9 ELSE estimated_model_active_ms END,
                 native_model_active_ms = COALESCE(?10, native_model_active_ms),
                 state = ?11,
                 finished_at_ms = COALESCE(finished_at_ms, ?12),
                 observed_duration_ms = COALESCE(?13, observed_duration_ms),
                 reported_duration_ms = COALESCE(?14, reported_duration_ms),
                 provider_boundary_id = COALESCE(?15, provider_boundary_id),
                 native_completed_at_ms = COALESCE(native_completed_at_ms, ?16),
                 native_completion_digest = COALESCE(native_completion_digest, ?17),
                 interruption_cause = COALESCE(interruption_cause, ?18),
                 completion_reason = COALESCE(?19, completion_reason),
                 failure_json = COALESCE(?20, failure_json)
             WHERE id = ?1 AND exchange_id = ?2",
            params![
                turn_row_id,
                exchange_row_id,
                native_turn_id,
                turn.started_at_ms(),
                turn.access_label(),
                resolved_model.map(|m| m.model_id.as_str()),
                resolved_model_json,
                diagnostics_json,
                turn.estimated_model_active_ms,
                native_model_active_ms,
                StateCode(lifecycle),
                finished_at_ms,
                observed_duration_ms,
                reported_duration_ms,
                provider_boundary_id,
                native_completed_at_ms,
                native_completion_digest,
                interruption_cause,
                completion_reason,
                failure_json,
            ],
        )?;

        for (position, error) in turn.errors().iter().enumerate() {
            notice::record_turn_status_row(
                tx,
                NoticeOwner::invocation(&exchange.session_id, &exchange.id, local_turn_id)?,
                &format!("turn:{turn_row_id}:diagnostic:{position}"),
                finished_at_ms.unwrap_or(now_ms),
                StatusNotice::TurnDiagnostic,
                &format!("Provider turn error: {error}"),
            )?;
        }
        if let Some((completed_at, finish)) = terminal_finish.as_ref() {
            super::turn::retain_terminal_notice(turn_owner, tx, *completed_at, finish)?;
        }

        // Persist messages and tools in exact turn item order so tie-break row IDs match live order.
        let mut last_display_at_ms = turn.started_at_ms();
        let mut last_was_tool = false;
        for item in turn.items() {
            match item {
                TurnItem::Message { id } => {
                    let Some(message) = turn.message(id) else {
                        continue;
                    };
                    let mut display_at_ms = message.opened_at_ms().max(last_display_at_ms);
                    if last_was_tool && display_at_ms == last_display_at_ms {
                        display_at_ms += 1;
                    }
                    last_display_at_ms = display_at_ms;
                    last_was_tool = false;
                    let waits_for_check = !message.pending_check_results.is_empty()
                        && exchange
                            .content_node(&format!("{}:content:{}", turn.id(), message.id()))
                            .is_some_and(|node| exchange.awaits_check_result(node, message));
                    let response_replaced = turn_index < exchange.response_start_turn()
                        && message.state() == MessageState::Completed
                        && message.role() == Some(forge_provider_api::AgentMessageRole::Response);
                    let display_kind = if response_replaced {
                        Some(StateCode(forge_history::activity::TextKind::Commentary))
                    } else {
                        message_entity::display_kind(message, waits_for_check)
                    };
                    let body = (message.state() == MessageState::Completed).then(|| message.text());
                    let text_end_byte = body.map_or(0, str::len);
                    let msg_finished_at = (message.state() != MessageState::Streaming)
                        .then(|| finished_at_ms.unwrap_or(now_ms));
                    let stream = message_entity::stream_id(message.id());
                    let pinned_revisions = diff_revisions
                        .filter(|(target_stream, _)| *target_stream == stream)
                        .map(|(_, revisions)| revisions);
                    let content_json = if response_replaced || pinned_revisions.is_some() {
                        let mut value = serde_json::to_value(&message.content)?;
                        if let Some(object) = value.as_object_mut() {
                            if response_replaced {
                                object.insert("response_replaced".into(), serde_json::json!(1));
                            }
                            if let Some(revisions) = pinned_revisions {
                                object.insert(
                                    "diff_revisions".into(),
                                    serde_json::to_value(revisions)?,
                                );
                            }
                        }
                        serde_json::to_string(&value)?
                    } else {
                        serde_json::to_string(&message.content)?
                    };
                    tx.execute(
                        "INSERT INTO exchange_text (
                             exchange_id, turn_id, item_id, native_item_id, display_at_ms,
                             kind, content_json, pending_check_ids_json, state, finished_at_ms,
                             stream_id, body, text_end_byte
                         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13)
                         ON CONFLICT(turn_id, item_id) DO UPDATE SET
                             kind = CASE
                                 WHEN json_extract(exchange_text.content_json, '$.response_replaced') IS NOT NULL
                                 THEN exchange_text.kind
                                 ELSE excluded.kind
                             END,
                             content_json = CASE
                                 WHEN json_extract(exchange_text.content_json, '$.response_replaced') IS NOT NULL
                                 THEN json_insert(
                                     CASE
                                         WHEN json_extract(exchange_text.content_json, '$.diff_revisions') IS NOT NULL
                                         THEN json_insert(excluded.content_json, '$.diff_revisions',
                                              json(json_extract(exchange_text.content_json, '$.diff_revisions')))
                                         ELSE excluded.content_json
                                     END,
                                     '$.response_replaced',
                                     json(json_extract(exchange_text.content_json, '$.response_replaced'))
                                 )
                                 WHEN json_extract(exchange_text.content_json, '$.diff_revisions') IS NOT NULL
                                 THEN json_insert(excluded.content_json, '$.diff_revisions',
                                      json(json_extract(exchange_text.content_json, '$.diff_revisions')))
                                 ELSE excluded.content_json
                             END,
                             pending_check_ids_json = excluded.pending_check_ids_json,
                             state = excluded.state,
                             finished_at_ms = COALESCE(exchange_text.finished_at_ms, excluded.finished_at_ms),
                             body = COALESCE(excluded.body, exchange_text.body),
                             text_end_byte = CASE
                                 WHEN excluded.body IS NOT NULL THEN excluded.text_end_byte
                                 ELSE exchange_text.text_end_byte
                             END",
                        params![
                            exchange_row_id,
                            turn_row_id,
                            message.id(),
                            message.provider_id().as_str(),
                            display_at_ms,
                            display_kind,
                            content_json,
                            serde_json::to_string(&message.pending_check_results)?,
                            StateCode(message.state()),
                            msg_finished_at,
                            stream,
                            body,
                            i64::try_from(text_end_byte)?,
                        ],
                    )?;
                }
                TurnItem::Tool { id } => {
                    let Ok(item_id) = ItemId::new(id.clone()) else {
                        continue;
                    };
                    let Some(tool) = exchange.tool(turn.id(), &item_id) else {
                        continue;
                    };
                    let Some(execution) = exchange.tool_execution(turn.id(), id) else {
                        continue;
                    };
                    let kind = match tool.kind.as_str() {
                        "command" => ToolKind::CommandExecution,
                        "file_change" => ToolKind::FileChange,
                        _ => ToolKind::ToolCall,
                    };
                    let display_at_ms = tool
                        .started_at_ms
                        .unwrap_or(last_display_at_ms)
                        .max(last_display_at_ms);
                    last_display_at_ms = display_at_ms;
                    last_was_tool = true;
                    let snapshot = Snapshot::new(tool, execution);
                    let execution_json = forge_protocol::codec::to_string(&snapshot)?;
                    let native_outcome_json = execution
                        .outcome
                        .as_ref()
                        .map(forge_protocol::codec::to_string)
                        .transpose()?;
                    let outcome = execution
                        .outcome
                        .as_ref()
                        .map(stored_outcome)
                        .map(StateCode);
                    let approval_diagnostic =
                        exchange.approval_resolution.iter().find_map(|event| {
                            let matches = tool_outcome::matches_item(
                                event,
                                &turn.provider().thread_id,
                                turn.provider().turn_id.as_str(),
                                id,
                            );
                            matches
                                .then(|| tool_outcome::approval_line(event))
                                .flatten()
                        });
                    let outcome_diagnostic = approval_diagnostic.or_else(|| {
                        execution
                            .outcome
                            .as_ref()
                            .and_then(super::tool::DISPLAY.outcome)
                    });
                    let duration_ms = tool
                        .elapsed_ms(exchange.tool_clock().instant(now_ms))
                        .map(i64::try_from)
                        .transpose()?;
                    let tool_interruption_cause = (matches!(
                        execution.outcome,
                        Some(ToolOutcome::Interrupted | ToolOutcome::Cancelled)
                    ) && exchange.cancellation_requested)
                        .then_some("stopped");
                    let background = execution.is_running_background(tool);

                    let tool_row_id: i64 = tx.query_row(
                        "INSERT INTO tool_call (
                             session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title,
                             command_shell, execution_json, native_outcome_json, started_at_ms,
                             started_active_ms, completed_active_ms, completed_at_ms, outcome,
                             outcome_diagnostic, duration_ms, interruption_cause, background
                         ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14, ?15, ?16, ?17, ?18, ?19)
                         ON CONFLICT(turn_id, item_id) DO UPDATE SET
                             title = excluded.title,
                             command_shell = COALESCE(excluded.command_shell, tool_call.command_shell),
                             execution_json = excluded.execution_json,
                             native_outcome_json = COALESCE(excluded.native_outcome_json, tool_call.native_outcome_json),
                             started_at_ms = COALESCE(tool_call.started_at_ms, excluded.started_at_ms),
                             started_active_ms = COALESCE(tool_call.started_active_ms, excluded.started_active_ms),
                             completed_active_ms = COALESCE(excluded.completed_active_ms, tool_call.completed_active_ms),
                             completed_at_ms = COALESCE(excluded.completed_at_ms, tool_call.completed_at_ms),
                             outcome = COALESCE(excluded.outcome, tool_call.outcome),
                             outcome_diagnostic = COALESCE(excluded.outcome_diagnostic, tool_call.outcome_diagnostic),
                             duration_ms = COALESCE(excluded.duration_ms, tool_call.duration_ms),
                             interruption_cause = COALESCE(tool_call.interruption_cause, excluded.interruption_cause),
                             background = excluded.background
                         RETURNING id",
                        params![
                            exchange.session_id,
                            exchange_row_id,
                            turn_row_id,
                            id,
                            display_at_ms,
                            StateCode(kind),
                            tool.title,
                            descriptor_shell(&execution.descriptor),
                            execution_json,
                            native_outcome_json,
                            tool.started_at_ms,
                            tool.started_active_ms,
                            tool.completed_active_ms,
                            tool.completed_at_ms,
                            outcome,
                            outcome_diagnostic,
                            duration_ms,
                            tool_interruption_cause,
                            background,
                        ],
                        |row| row.get(0),
                    )?;

                    let tool_owner = ToolOwner {
                        display: super::tool::DISPLAY,
                        turn: turn_owner,
                        item_id: id,
                    };
                    retain_final_details(tx, tool_owner, tool, execution, now_ms)?;
                    super::question::position_for_tool(tx, turn_owner, id, tool_row_id)?;
                    tool_ids.insert((turn_row_id, id.clone()), tool_row_id);
                }
            }
        }
    }

    super::tool::timeout::retain(tx, exchange)?;
    Ok(tool_ids)
}

fn write_root_reads(
    tx: &Connection,
    exchange: &Exchange,
    exchange_row_id: i64,
    now_ms: i64,
    tool_ids: &HashMap<(i64, String), i64>,
) -> Result<()> {
    for node in &exchange.node_list {
        match node {
            ExchangeNode::InstructionRead { turn_id, read, .. } => {
                let Some(turn) = exchange.turn.iter().find(|t| t.id() == turn_id) else {
                    continue;
                };
                let turn_row_id = row_id(turn.provider().scope.turn_id.as_str())?;
                let display_at_ms = turn.started_at_ms();
                tx.execute(
                    "INSERT INTO instruction_read (exchange_id, turn_id, display_at_ms, path, file_name)
                     VALUES (?1, ?2, ?3, ?4, ?5) ON CONFLICT (turn_id, path) DO NOTHING",
                    params![
                        exchange_row_id,
                        turn_row_id,
                        display_at_ms,
                        read.path,
                        read.file_name,
                    ],
                )?;
            }
            ExchangeNode::SkillRead { turn_id, read, .. } => {
                let Some(turn) = exchange.turn.iter().find(|t| t.id() == turn_id) else {
                    continue;
                };
                let turn_row_id = row_id(turn.provider().scope.turn_id.as_str())?;
                let tool_call_id = match tool_ids.get(&(turn_row_id, read.tool_id.clone())).copied()
                {
                    Some(id) => id,
                    None => match tx
                        .query_row(
                            "SELECT id FROM tool_call WHERE turn_id = ?1 AND item_id = ?2",
                            params![turn_row_id, read.tool_id],
                            |row| row.get::<_, i64>(0),
                        )
                        .optional()?
                    {
                        Some(id) => id,
                        None => continue,
                    },
                };
                let display_at_ms = ItemId::new(read.tool_id.clone())
                    .ok()
                    .and_then(|item_id| exchange.tool(turn.id(), &item_id))
                    .and_then(|t| t.started_at_ms)
                    .unwrap_or(now_ms);
                tx.execute(
                    "INSERT INTO skill_read (exchange_id, turn_id, display_at_ms, tool_call_id, resource_id, name, path)
                     VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7) ON CONFLICT (turn_id, resource_id) DO NOTHING",
                    params![
                        exchange_row_id,
                        turn_row_id,
                        display_at_ms,
                        tool_call_id,
                        read.resource_id,
                        read.name,
                        read.path,
                    ],
                )?;
            }
            _ => {}
        }
    }
    Ok(())
}

fn write_root_steers(
    tx: &Connection,
    exchange: &Exchange,
    steers: &[DeferredSteerRow],
) -> Result<()> {
    for row in steers {
        let owner = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: &row.turn_id,
        };
        steering::retain_row(
            tx,
            owner,
            row.prompt_id,
            &row.input_id,
            row.submission_id.as_deref(),
            row.consumption_observed,
            row.display_at_ms,
        )?;
    }
    Ok(())
}

fn write_root_approvals(tx: &Connection, exchange: &Exchange, exchange_row_id: i64) -> Result<()> {
    use crate::session::ThoughtCall;
    use crate::session::provider::ApprovalScope;

    for event in &exchange.approval_resolution {
        let (scope, display_at_ms, timeout) = match event {
            PermissionApprovalEvent::Resolved(resolution) => {
                let timed_out = resolution
                    .targets
                    .iter()
                    .any(|target| matches!(target.decision, PermissionDecision::TimedOut));
                (
                    &resolution.scope,
                    resolution.resolved_at_ms,
                    timed_out.then_some(resolution),
                )
            }
            PermissionApprovalEvent::Cancelled(cancellation) => {
                (&cancellation.scope, cancellation.cancelled_at_ms, None)
            }
            PermissionApprovalEvent::Requested(_) => continue,
        };
        let (turn, item_id) = match scope {
            ApprovalScope::Item {
                thread_id,
                turn_id,
                item_id,
            } => (
                exchange.turn.iter().find(|turn| {
                    let address = turn.provider();
                    &address.thread_id == thread_id && &address.turn_id == turn_id
                }),
                Some(item_id),
            ),
            ApprovalScope::Turn { thread_id, turn_id } => (
                exchange.turn.iter().find(|turn| {
                    let address = turn.provider();
                    &address.thread_id == thread_id && &address.turn_id == turn_id
                }),
                None,
            ),
            ApprovalScope::Thread { .. } | ApprovalScope::Operation { .. } => (None, None),
        };
        let local_turn_id = turn.map(|turn| turn.provider().scope.turn_id.as_str());
        let local_turn_row = local_turn_id.map(row_id).transpose()?;
        let session_id = &exchange.session_id;
        let item = turn.zip(item_id).and_then(|(turn, item_id)| {
            exchange.tool(turn.id(), item_id).map(|tool| ThoughtCall {
                id: &tool.id,
                turn,
                tool,
            })
        });
        let notice_owner = if let Some((tool, turn_id)) = item.as_ref().zip(local_turn_row) {
            NoticeOwner::Tool {
                session_id,
                exchange_id: exchange_row_id,
                turn_id,
                tool_item_id: tool.id,
            }
        } else {
            NoticeOwner::Exchange {
                session_id,
                exchange_id: exchange_row_id,
                turn_id: local_turn_row,
            }
        };
        let key = format!(
            "approval-decision:{exchange_row_id}:{}",
            event.request_id().as_str()
        );
        let detail = crate::codec::to_string(event)?;
        notice::insert_row(
            tx,
            notice::NoticeRowWrite {
                owner: notice_owner,
                item_id: Some(&key),
                detail_json: Some(&detail),
                display_at_ms,
                heading: "",
                body: None,
                kind: notice::NoticeKind::Status(StatusNotice::ApprovalDecision),
            },
        )?;
        let Some((call, turn_id)) = item.as_ref().zip(local_turn_id) else {
            continue;
        };
        if let Some(diagnostic) = tool_outcome::approval_line(event) {
            let diagnostic = tool_outcome::timed_out(exchange, call)
                .map_or(diagnostic, tool_outcome::timeout_line);
            ToolOwner {
                display: super::tool::DISPLAY,
                turn: TurnOwner {
                    session_id,
                    exchange_id: &exchange.id,
                    turn_id,
                },
                item_id: call.id,
            }
            .retain_diagnostic(tx, &diagnostic)?;
        }
        if let Some(resolution) = timeout {
            let detail = tool_outcome::approval_timeout_body(exchange, call)?;
            notice::record_approval_timeout(
                tx,
                notice_owner,
                resolution.request_id.as_str(),
                display_at_ms,
                tool_outcome::APPROVAL_TIMEOUT_HEADING,
                &detail,
            )?;
        }
    }
    Ok(())
}

fn write_root_host_file_changes(
    tx: &Connection,
    objects: &ObjectStore,
    exchange: &Exchange,
    now_ms: i64,
) -> Result<()> {
    if exchange.host_file_changes.is_empty() {
        return Ok(());
    }
    let mut statement = tx.prepare_cached(
        "SELECT ordinal FROM artifact_reference
         WHERE owner_kind = 'exchange' AND owner_id = ?1 AND role = 'host_file_change'",
    )?;
    let existing: HashSet<usize> = statement
        .query_map([&exchange.id], |row| row.get::<_, usize>(0))?
        .collect::<rusqlite::Result<_>>()?;
    for position in 0..exchange.host_file_changes.len() {
        if existing.contains(&position) {
            continue;
        }
        super::record_host_file_change(
            tx,
            objects,
            exchange,
            HostFileChangeEdit::Append { position },
            now_ms,
        )?;
    }
    Ok(())
}

fn write_root_compactions(
    tx: &Connection,
    exchange: &Exchange,
    exchange_row_id: i64,
    restarted_compaction_at: Option<i64>,
    now_ms: i64,
) -> Result<()> {
    if let Some(started_at_ms) = restarted_compaction_at {
        super::activity::write::mark_restarted_compactions(tx, exchange_row_id, started_at_ms)?;
    }
    let scope = super::compaction::Scope {
        capture: super::compaction::capture,
        session_id: &exchange.session_id,
        exchange_id: Some(&exchange.id),
        turn_id: None,
    };
    for node in &exchange.node_list {
        let ExchangeNode::Compaction { compaction, .. } = node else {
            continue;
        };
        let turn_restarted = compaction.manual
            && compaction.state == crate::session::provider::CompactionState::Completed
            && compaction.started_at_ms.is_some_and(|started| {
                exchange
                    .turn
                    .iter()
                    .any(|turn| turn.started_at_ms() >= started)
            });
        forge_history::compaction::settle_resident_exchange_compaction(
            tx,
            scope,
            compaction,
            compaction.completed_at_ms.unwrap_or(now_ms),
            turn_restarted,
        )?;
    }
    Ok(())
}

fn write_observed_children(
    tx: &Connection,
    exchange: &Exchange,
    exchange_row_id: i64,
    children: &[SettledObservedChild<'_>],
) -> Result<()> {
    for child in children {
        let agent = child.agent;
        let summary = &child.summary;
        let description = agent.description();
        let state = match summary.state {
            ObservedAgentState::Finished(AgentOutcome::Completed) => "completed",
            ObservedAgentState::Finished(AgentOutcome::Failed(_)) => "failed",
            ObservedAgentState::Finished(AgentOutcome::Interrupted) => "interrupted",
            ObservedAgentState::Finished(AgentOutcome::Closed) => "closed",
            ObservedAgentState::Active(_) => "active",
            ObservedAgentState::NotObserved
            | ObservedAgentState::Finished(AgentOutcome::Unknown) => "incomplete",
        };
        let totals = &summary.totals;
        let (additions, deletions) = summary.line_counts.unzip();
        tx.execute(
            "INSERT INTO agent(exchange_id,id,parent_id,origin_turn_id,invocation_key,native_id,
               native_thread_id,identity_json,ancillary_json,nickname,definition,task,model_id,reasoning_effort,
               state,started_at_ms,finished_at_ms,failure_json,tool_count,tool_success_count,tool_denial_count,
               tool_duration_ms,input_tokens,cached_input_tokens,output_tokens,file_changed_count,
               file_added_line_count,file_deleted_line_count)
             VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17,?18,?19,?20,?21,?22,?23,?24,?25,?26,?27,?28)
             ON CONFLICT(exchange_id,id) DO UPDATE SET
                native_thread_id=excluded.native_thread_id,identity_json=excluded.identity_json,
                ancillary_json=excluded.ancillary_json,nickname=excluded.nickname,definition=excluded.definition,
                task=excluded.task,model_id=excluded.model_id,reasoning_effort=excluded.reasoning_effort,
                state=excluded.state,finished_at_ms=excluded.finished_at_ms,failure_json=excluded.failure_json,
                tool_count=excluded.tool_count,tool_success_count=excluded.tool_success_count,
                tool_denial_count=excluded.tool_denial_count,tool_duration_ms=excluded.tool_duration_ms,
                input_tokens=excluded.input_tokens,cached_input_tokens=excluded.cached_input_tokens,
                output_tokens=excluded.output_tokens,file_changed_count=excluded.file_changed_count,
                file_added_line_count=excluded.file_added_line_count,
                file_deleted_line_count=excluded.file_deleted_line_count",
            params![
                exchange_row_id,
                summary.key,
                child.parent_key.as_deref(),
                child.origin_turn_id,
                serde_json::to_string(agent.key().binding_id())?,
                agent.key().agent_id().as_str(),
                agent.thread_id().map(|id| id.as_str()),
                serde_json::to_string(&agent.head)?,
                Option::<&str>::None,
                description.nickname,
                description.definition.as_deref(),
                description.task,
                description.model,
                description.reasoning_effort,
                state,
                summary.started,
                summary.finished,
                matches!(summary.state, ObservedAgentState::Finished(AgentOutcome::Failed(_) | AgentOutcome::Unknown))
                    .then(|| serde_json::to_string(&summary.state))
                    .transpose()?,
                totals.agent_tool_count,
                totals.agent_tool_success_count,
                totals.agent_tool_denial_count,
                totals.agent_tool_duration_ms,
                totals.agent_token_input_count,
                totals.agent_token_cached_input_count,
                totals.agent_token_output_count,
                totals.agent_file_changed_count,
                additions,
                deletions,
            ],
        )?;

        for record in agent.exchanges() {
            let Some(turn) = record.turn.first() else {
                continue;
            };
            let native = &turn.provider().turn_id;
            let local: i64 = match tx
                .query_row(
                    "SELECT id FROM turn WHERE exchange_id = ?1 AND agent_id = ?2 AND native_turn_id = ?3",
                    params![exchange_row_id, summary.key, native.as_str()],
                    |row| row.get::<_, i64>(0),
                )
                .optional()?
            {
                Some(existing) => existing,
                None => {
                    let admitted = tx.execute(
                        "INSERT INTO turn(exchange_id, agent_id, native_turn_id, agent_address_json,
                            provider, model_id, reasoning_effort, state, requested_at_ms, started_at_ms)
                         SELECT ?1, ?2, ?3, ?4, provider, ?5, ?6, 1, ?7, ?7 FROM turn
                         WHERE id = ?8 AND exchange_id = ?1 AND agent_id IS NULL",
                        params![
                            exchange_row_id,
                            summary.key,
                            native.as_str(),
                            serde_json::to_string(turn.provider())?,
                            description.model,
                            description.reasoning_effort,
                            turn.started_at_ms(),
                            child.origin_turn_id,
                        ],
                    )?;
                    ensure!(admitted == 1, "native child turn has no root invocation");
                    tx.last_insert_rowid()
                }
            };

            let local_id = local.to_string();
            let child_turn_owner = TurnOwner {
                session_id: &exchange.session_id,
                exchange_id: &exchange.id,
                turn_id: &local_id,
            };

            let mut child_last_display_at_ms = turn.started_at_ms();
            let mut child_last_was_tool = false;
            for item in turn.items() {
                match item {
                    TurnItem::Message { id } => {
                        let Some(message) = turn.message(id) else {
                            continue;
                        };
                        let mut display_at_ms =
                            message.opened_at_ms().max(child_last_display_at_ms);
                        if child_last_was_tool && display_at_ms == child_last_display_at_ms {
                            display_at_ms += 1;
                        }
                        child_last_display_at_ms = display_at_ms;
                        child_last_was_tool = false;
                        let finished = (message.state() != MessageState::Streaming)
                            .then(|| agent.updated_at_ms());
                        let body =
                            (message.state() == MessageState::Completed).then(|| message.text());
                        let text_end_byte = body.map_or(0, str::len);
                        tx.execute(
                            "INSERT INTO exchange_text(exchange_id,turn_id,item_id,native_item_id,display_at_ms,
                                content_json,pending_check_ids_json,state,finished_at_ms,stream_id,body,text_end_byte,kind)
                             VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13)
                             ON CONFLICT(turn_id,item_id) DO UPDATE SET content_json=excluded.content_json,kind=excluded.kind,
                                pending_check_ids_json=excluded.pending_check_ids_json,state=excluded.state,
                                finished_at_ms=excluded.finished_at_ms,body=excluded.body,text_end_byte=excluded.text_end_byte",
                            params![
                                exchange_row_id,
                                local,
                                message.id(),
                                message.provider_id().as_str(),
                                display_at_ms,
                                serde_json::to_string(&message.content)?,
                                serde_json::to_string(&message.pending_check_results)?,
                                StateCode(message.state()),
                                finished,
                                format!("agent:{local}:{}", message.id()),
                                body,
                                i64::try_from(text_end_byte)?,
                                message_entity::display_kind(message, false),
                            ],
                        )?;
                    }
                    TurnItem::Tool { id } => {
                        let Ok(item_id) = ItemId::new(id.clone()) else {
                            continue;
                        };
                        let (Some(tool), Some(execution)) = (
                            record.tool(turn.id(), &item_id),
                            record.tool_execution(turn.id(), id),
                        ) else {
                            continue;
                        };
                        let display_at_ms = tool
                            .started_at_ms
                            .unwrap_or(child_last_display_at_ms)
                            .max(child_last_display_at_ms);
                        child_last_display_at_ms = display_at_ms;
                        child_last_was_tool = true;
                        let address = ToolOwner {
                            display: super::tool::DISPLAY,
                            turn: child_turn_owner,
                            item_id: id,
                        };
                        let kind = match tool.kind.as_str() {
                            "command" => ToolKind::CommandExecution,
                            "file_change" => ToolKind::FileChange,
                            _ => ToolKind::ToolCall,
                        };
                        tx.execute(
                            "INSERT INTO tool_call(session_id,exchange_id,turn_id,item_id,display_at_ms,kind,title,
                                  started_at_ms,completed_at_ms,execution_json,native_outcome_json,completed_active_ms,
                                  outcome,outcome_diagnostic,duration_ms,started_active_ms,background)
                             VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11,?12,?13,?14,?15,?16,?17)
                             ON CONFLICT(turn_id,item_id) DO UPDATE SET title=excluded.title,completed_at_ms=excluded.completed_at_ms,
                                  execution_json=excluded.execution_json,native_outcome_json=excluded.native_outcome_json,
                                  completed_active_ms=excluded.completed_active_ms,outcome=excluded.outcome,
                                  outcome_diagnostic=excluded.outcome_diagnostic,duration_ms=excluded.duration_ms,
                                  started_active_ms=excluded.started_active_ms,background=excluded.background",
                            params![
                                exchange.session_id,
                                exchange_row_id,
                                local,
                                id,
                                display_at_ms,
                                StateCode(kind),
                                tool.title,
                                tool.started_at_ms,
                                tool.completed_at_ms,
                                forge_protocol::codec::to_string(&Snapshot::new(tool, execution))?,
                                execution
                                    .outcome
                                    .as_ref()
                                    .map(forge_protocol::codec::to_string)
                                    .transpose()?,
                                tool.completed_active_ms,
                                execution.outcome.as_ref().map(stored_outcome).map(StateCode),
                                execution
                                    .outcome
                                    .as_ref()
                                    .and_then(super::tool::DISPLAY.outcome),
                                tool.elapsed_ms(
                                    record.tool_clock().instant(agent.updated_at_ms())
                                ),
                                tool.started_active_ms,
                                execution.is_running_background(tool),
                            ],
                        )?;
                        retain_final_details(tx, address, tool, execution, agent.updated_at_ms())?;
                    }
                }
            }

            if !record.host_file_changes.is_empty() || !record.approval_resolution.is_empty() {
                tx.execute(
                    "UPDATE turn SET agent_effects_json = ?2 WHERE id = ?1 AND agent_id = ?3",
                    params![
                        local,
                        serde_json::to_string(&(
                            &record.approval_resolution,
                            &record.host_file_changes
                        ))?,
                        summary.key,
                    ],
                )?;
            }
            if let Some(completion) = turn.completed() {
                forge_history::usage::commit_child_usage(
                    tx,
                    exchange_row_id,
                    local,
                    &summary.key,
                    record,
                )?;
                let state = match completion.result().outcome() {
                    TurnOutcome::Completed { .. } => 2_i64,
                    TurnOutcome::Failed { .. } => 3_i64,
                    TurnOutcome::Interrupted => 4_i64,
                    TurnOutcome::Unknown => 5_i64,
                };
                tx.execute(
                    "UPDATE turn SET state = ?2, finished_at_ms = ?3, agent_completion_json = ?4
                     WHERE id = ?1 AND agent_id = ?5",
                    params![
                        local,
                        state,
                        turn.completed_at_ms(),
                        serde_json::to_string(completion)?,
                        summary.key,
                    ],
                )?;
            } else if let TurnState::Finished { outcome } = turn.state() {
                let state = match outcome {
                    TurnOutcome::Completed { .. } => 2_i64,
                    TurnOutcome::Failed { .. } => 3_i64,
                    TurnOutcome::Interrupted => 4_i64,
                    TurnOutcome::Unknown => 5_i64,
                };
                tx.execute(
                    "UPDATE turn SET state = ?2, finished_at_ms = ?3
                     WHERE id = ?1 AND agent_id = ?4",
                    params![local, state, turn.completed_at_ms(), summary.key],
                )?;
            }
        }
    }
    Ok(())
}

fn descriptor_shell(descriptor: &ToolDescriptor) -> Option<&str> {
    match &descriptor.semantics {
        ToolSemantics::Command { shell, .. } => shell.as_deref(),
        ToolSemantics::Other | ToolSemantics::Read { .. } => None,
    }
}

fn interruption_cause_str(cause: InterruptionCause) -> &'static str {
    match cause {
        InterruptionCause::OwnerLost => "owner_lost",
        InterruptionCause::Stopped => "stopped",
    }
}

fn terminal_values(outcome: TurnOutcome) -> Result<(Lifecycle, Option<String>, Option<String>)> {
    Ok(match outcome {
        TurnOutcome::Completed { stop_reason } => (
            Lifecycle::Completed,
            Some(serde_json::to_string(&stop_reason)?),
            None,
        ),
        TurnOutcome::Failed { error, retry } => (
            Lifecycle::Failed,
            None,
            Some(serde_json::to_string(&(error, retry))?),
        ),
        TurnOutcome::Interrupted => (Lifecycle::Interrupted, None, None),
        TurnOutcome::Unknown => (Lifecycle::Unknown, None, None),
    })
}

#[cfg(test)]
mod tests;
