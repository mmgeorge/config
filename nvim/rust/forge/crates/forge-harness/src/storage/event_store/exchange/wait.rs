use anyhow::Result;

use crate::{exchange::Exchange, provider::PermissionApprovalEvent, storage::SqliteStore};

impl SqliteStore {
    /// Save a resolved approval and any visible tool diagnostic at its owning boundary.
    pub(in crate::storage) fn save_event_approval_wait(
        &mut self,
        exchange: &Exchange,
        event: &PermissionApprovalEvent,
    ) -> Result<()> {
        use super::super::{admission::row_id, notice, tool::ToolOwner, turn::TurnOwner};
        use crate::{
            buffer::tool_outcome, exchange::ThoughtCall, provider::PermissionDecision,
            storage::writer::WriteScope,
        };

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
            PermissionApprovalEvent::Requested(_) => return Ok(()),
        };
        let (turn, item_id) = approval_owner(exchange, scope);
        let local_turn_id = turn.map(|turn| turn.provider().scope.turn_id.as_str());
        let local_turn_row = local_turn_id.map(row_id).transpose()?;
        let exchange_id = row_id(&exchange.id)?;
        let session_id = &exchange.session_id;
        let item = turn.zip(item_id).and_then(|(turn, item_id)| {
            exchange.tool(turn.id(), item_id).map(|tool| ThoughtCall {
                id: &tool.id,
                turn,
                tool,
            })
        });
        let notice_owner = if let Some((tool, turn_id)) = item.as_ref().zip(local_turn_row) {
            notice::NoticeOwner::Tool {
                session_id,
                exchange_id,
                turn_id,
                tool_item_id: tool.id,
            }
        } else {
            notice::NoticeOwner::Exchange {
                session_id,
                exchange_id,
                turn_id: local_turn_row,
            }
        };
        let key = format!(
            "approval-decision:{exchange_id}:{}",
            event.request_id().as_str()
        );
        let detail = crate::codec::to_string(event)?;
        let writer = self.connection.writer(&self.data_root)?;

        writer.commit_borrowed(
            WriteScope::Session(exchange.session_id.clone()),
            |transaction| {
                notice::insert_row(
                    transaction,
                    notice::NoticeRowWrite {
                        owner: notice_owner,
                        item_id: Some(&key),
                        detail_json: Some(&detail),
                        display_at_ms,
                        heading: "",
                        body: None,
                        kind: notice::NoticeKind::Status(notice::StatusNotice::ApprovalDecision),
                    },
                )?;
                let Some((call, turn_id)) = item.as_ref().zip(local_turn_id) else {
                    return Ok(());
                };
                if let Some(diagnostic) = tool_outcome::approval_line(event) {
                    let diagnostic = tool_outcome::timed_out(exchange, call)
                        .map_or(diagnostic, tool_outcome::timeout_line);
                    ToolOwner {
                        turn: TurnOwner {
                            session_id,
                            exchange_id: &exchange.id,
                            turn_id,
                        },
                        item_id: call.id,
                    }
                    .retain_diagnostic(transaction, &diagnostic)?;
                }
                if let Some(resolution) = timeout {
                    let detail = tool_outcome::approval_timeout_body(exchange, call)?;
                    notice::record_approval_timeout(
                        transaction,
                        notice_owner,
                        resolution.request_id.as_str(),
                        display_at_ms,
                        tool_outcome::APPROVAL_TIMEOUT_HEADING,
                        &detail,
                    )?;
                }
                Ok(())
            },
        )
    }
}

/// Read structured terminal approval decisions for the addressed saved exchange.
pub(super) fn read_approval_decisions(
    connection: &rusqlite::Connection,
    exchange_id: i64,
) -> Result<Vec<PermissionApprovalEvent>> {
    use super::super::{notice::StatusNotice, state_code::StateCode};

    let mut statement = connection.prepare_cached(
        "SELECT detail_json FROM notice WHERE exchange_id = ?1 AND kind = ?2
           AND retired_at_ms IS NULL ORDER BY display_at_ms, id",
    )?;
    statement
        .query_map(
            rusqlite::params![exchange_id, StateCode(StatusNotice::ApprovalDecision)],
            |row| row.get::<_, String>(0),
        )?
        .map(|detail| Ok(crate::codec::from_str(&detail?)?))
        .collect()
}

fn approval_owner<'exchange, 'scope>(
    exchange: &'exchange Exchange,
    scope: &'scope crate::provider::ApprovalScope,
) -> (
    Option<&'exchange crate::turn::Turn>,
    Option<&'scope forge_provider_api::ItemId>,
) {
    use crate::provider::ApprovalScope;

    let (thread_id, turn_id, item_id) = match scope {
        ApprovalScope::Item {
            thread_id,
            turn_id,
            item_id,
        } => (thread_id, turn_id, Some(item_id)),
        ApprovalScope::Turn { thread_id, turn_id } => (thread_id, turn_id, None),
        ApprovalScope::Thread { .. } | ApprovalScope::Operation { .. } => return (None, None),
    };
    let turn = exchange.turn.iter().find(|turn| {
        let address = turn.provider();
        &address.thread_id == thread_id && &address.turn_id == turn_id
    });
    (turn, item_id)
}
