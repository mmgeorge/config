//! Save the exchange, its receipts and child records in one transaction.
//!
//! Provider output stays in memory during streaming. Close, Stop and restart
//! hand the accumulated records to history in one batch.

use std::{collections::HashMap, sync::Arc};

use forge_exchange::{
    Exchange, ExchangeNode, HostFileChangeEdit,
    agent::ChildSummary,
    turn::{Message, MessageState, Turn, TurnItem, TurnState},
};
use forge_history::{
    activity::write as activity,
    exchange::{
        agent::{self as child_history, AgentRecord},
        resource_reads,
    },
    identity::row_id,
    message::{self, ResponseDisplay},
    notice::{self, NoticeBody, NoticeKind, NoticeLocation, NoticeRowWrite, StatusNotice},
    question, steering,
    tool::ToolKey,
    turn::{TurnKey, record},
};
use forge_provider_api::{AgentMessageRole, InvocationScope, ItemId, SubmissionId};
use forge_transcript::tool_outcome;
use rusqlite::Connection;

use crate::{
    error::{Context, Result, ensure},
    history::{PromptId, objects::ObjectStore},
    session::agents::Agent,
    session::provider::{PermissionApprovalEvent, PermissionDecision},
};

/// A consumed steer waiting to be written with the exchange's turn rows.
#[derive(Clone, Debug)]
pub(crate) struct DeferredSteerRow {
    turn_id: String,
    prompt_id: PromptId,
    input_id: String,
    submission_id: Option<String>,
    display_at_ms: i64,
}

impl DeferredSteerRow {
    /// Capture the authored prompt and the invocation that consumed it.
    pub(super) fn consumed(
        scope: &InvocationScope,
        prompt_id: PromptId,
        input_id: &str,
        submission: Option<&SubmissionId>,
        display_at_ms: i64,
    ) -> Self {
        Self {
            turn_id: scope.turn_id.as_str().to_owned(),
            prompt_id,
            input_id: input_id.to_owned(),
            submission_id: submission.map(|id| id.as_str().to_owned()),
            display_at_ms,
        }
    }
}

/// Child agent snapshot written inside its parent exchange's settlement transaction.
pub(crate) struct SettledChild {
    pub agent: Arc<Agent>,
    pub summary: ChildSummary,
    pub parent_key: Option<String>,
    pub origin_turn_id: i64,
}

/// Additional in-memory state flushed alongside a settling root exchange.
#[derive(Default)]
pub(crate) struct SettlementPayload<'a> {
    pub children: &'a [SettledChild],
    pub deferred_steers: &'a [DeferredSteerRow],
    pub restarted_compaction_at: Option<i64>,
    pub diff_revisions: Option<(&'a str, &'a std::collections::BTreeMap<String, String>)>,
}

/// Write the root exchange's records and child agents in one transaction.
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
    resource_reads::save(tx, exchange, exchange_row_id, now_ms, &tool_ids)?;
    write_agent_interactions(tx, exchange, exchange_row_id, payload.children)?;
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
    write_child_agents(tx, exchange, exchange_row_id, payload.children)?;
    Ok(())
}

fn write_agent_interactions(
    tx: &Connection,
    exchange: &Exchange,
    exchange_id: i64,
    children: &[SettledChild],
) -> Result<()> {
    for node in &exchange.node_list {
        let ExchangeNode::AgentInteraction {
            id,
            turn_id,
            target_id,
            interaction,
            received_at_ms,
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
            .map(|child| forge_transcript::agent::summary::interaction_heading(&child.summary));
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
                location: NoticeLocation::Exchange {
                    session_id: &exchange.session_id,
                    exchange_id,
                    turn_id: Some(turn_id),
                },
                item_id: Some(id),
                detail_json: None,
                display_at_ms: *received_at_ms,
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

fn write_root_turns_and_items<'a>(
    tx: &Connection,
    exchange: &'a Exchange,
    exchange_row_id: i64,
    diff_revisions: Option<(&str, &std::collections::BTreeMap<String, String>)>,
    now_ms: i64,
) -> Result<HashMap<(i64, &'a str), i64>> {
    let mut tool_ids = HashMap::new();
    for (turn_index, turn) in exchange.turn.iter().enumerate() {
        let local_turn_id = turn.provider().scope.turn_id.as_str();
        let turn_rows = activity::TurnRowIds {
            exchange_id: exchange_row_id,
            turn_id: row_id(local_turn_id)?,
        };
        let turn_key = TurnKey {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: local_turn_id,
        };
        let finished_at_ms = record::save(tx, exchange, turn, turn_rows, now_ms)?;
        if let (Some(finished_at), TurnState::Finished { outcome }) =
            (finished_at_ms, turn.state())
        {
            super::turn::retain_stop_reason(turn_key, tx, finished_at, outcome)?;
        }

        // Preserve item order for entries that share a display timestamp.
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
                    message::save(
                        tx,
                        turn_rows,
                        message,
                        display_at_ms,
                        finished_at_ms.unwrap_or(now_ms),
                        response_display(exchange, turn, turn_index, message),
                        diff_revisions,
                    )?;
                }
                TurnItem::Tool { id } => {
                    let Ok(item_id) = ItemId::new(id.clone()) else {
                        continue;
                    };
                    let (Some(tool), Some(execution)) = (
                        exchange.tool(turn.id(), &item_id),
                        exchange.tool_execution(turn.id(), id),
                    ) else {
                        continue;
                    };
                    let display_at_ms = tool
                        .started_at_ms
                        .unwrap_or(last_display_at_ms)
                        .max(last_display_at_ms);
                    last_display_at_ms = display_at_ms;
                    last_was_tool = true;
                    let tool_key = ToolKey {
                        turn: turn_key,
                        item_id: id,
                    };
                    let tool_row_id = tool_key.save(
                        tx,
                        tool,
                        execution,
                        exchange,
                        display_at_ms,
                        now_ms,
                    )?;
                    question::position_for_tool(tx, turn_key, id, tool_row_id)?;
                    tool_ids.insert((turn_rows.turn_id, id.as_str()), tool_row_id);
                }
            }
        }
    }

    super::tool::timeout::retain(tx, exchange)?;
    Ok(tool_ids)
}

fn response_display(
    exchange: &Exchange,
    turn: &Turn,
    turn_index: usize,
    message: &Message,
) -> ResponseDisplay {
    if turn_index < exchange.response_start_turn()
        && message.state() == MessageState::Completed
        && message.role() == Some(AgentMessageRole::Response)
    {
        return ResponseDisplay::Replaced;
    }
    if !message.pending_check_results.is_empty()
        && exchange
            .content_node(&format!("{}:content:{}", turn.id(), message.id()))
            .is_some_and(|node| exchange.awaits_check_result(node, message))
    {
        return ResponseDisplay::WaitingForCheck;
    }
    ResponseDisplay::EarlierAnswer
}

fn write_root_steers(
    tx: &Connection,
    exchange: &Exchange,
    steers: &[DeferredSteerRow],
) -> Result<()> {
    for row in steers {
        let turn_key = TurnKey {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: &row.turn_id,
        };
        steering::retain_row(
            tx,
            turn_key,
            row.prompt_id,
            &row.input_id,
            row.submission_id.as_deref(),
            true,
            row.display_at_ms,
        )?;
    }
    Ok(())
}

fn write_root_approvals(tx: &Connection, exchange: &Exchange, exchange_row_id: i64) -> Result<()> {
    use crate::session::ThoughtCall;
    use crate::session::provider::ApprovalScope;

    let find_turn = |thread_id, turn_id| {
        exchange.turn.iter().find(|turn| {
            let address = turn.provider();
            &address.thread_id == thread_id && &address.turn_id == turn_id
        })
    };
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
            ApprovalScope::Item { thread_id, turn_id, item_id } => {
                (find_turn(thread_id, turn_id), Some(item_id))
            }
            ApprovalScope::Turn { thread_id, turn_id } => (find_turn(thread_id, turn_id), None),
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
        let notice_location = if let Some((tool, turn_id)) = item.as_ref().zip(local_turn_row) {
            NoticeLocation::Tool {
                session_id,
                exchange_id: exchange_row_id,
                turn_id,
                tool_item_id: tool.id,
            }
        } else {
            NoticeLocation::Exchange {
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
                location: notice_location,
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
            ToolKey {
                turn: TurnKey {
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
                notice_location,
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
    let existing = forge_history::exchange::file_changes::saved_positions(tx, &exchange.id)?;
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
        session_id: &exchange.session_id,
        exchange_id: Some(&exchange.id),
        turn_id: None,
    };
    for node in &exchange.node_list {
        let ExchangeNode::Compaction { compaction, .. } = node else {
            continue;
        };
        forge_history::compaction::settle_exchange_compaction(
            tx,
            scope,
            compaction,
            compaction.completed_at_ms.unwrap_or(now_ms),
            exchange.turn_restarted_after(compaction),
        )?;
    }
    Ok(())
}

fn write_child_agents(
    tx: &Connection,
    exchange: &Exchange,
    exchange_row_id: i64,
    children: &[SettledChild],
) -> Result<()> {
    for child in children {
        let agent = &child.agent;
        child_history::save(
            tx,
            exchange,
            exchange_row_id,
            AgentRecord {
                summary: &child.summary,
                parent_key: child.parent_key.as_deref(),
                origin_turn_id: child.origin_turn_id,
                binding_id: agent.key().binding_id(),
                native_id: agent.key().agent_id(),
                thread_id: agent.thread_id(),
                identity_json: &serde_json::to_string(&agent.info)?,
                description: agent.description(),
                exchanges: agent.exchanges(),
                updated_at_ms: agent.updated_at_ms(),
            },
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod tests;
