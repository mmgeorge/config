use super::super::{pending_messages::PendingInbox, turn::TurnOwner};
use super::{ToolFinish, ToolOpening, ToolOwner};
use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, bail, ensure};
use crate::{
    history::{
        SqliteStore,
        writer::{HistoryTransaction, WriteScope},
    },
    session::provider::ScopeOwner,
    session::{Exchange, ToolLifecycleUpdate},
};
use forge_exchange::turn::{ToolAddress, ToolKind};
use forge_history::tool::runtime::{
    Snapshot, persist_snapshot, retain_final_details, retain_input,
};
use forge_provider_api::ToolOutcome;

impl SqliteStore {
    /// Commit the tool opening under the immutable native admission and group.
    pub(in crate::history) fn event_admit_tool(
        &mut self,
        exchange: &Exchange,
        call: &ToolAddress,
        observed_at_ms: i64,
    ) -> Result<()> {
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool admission has no owner")?;
        let turn = turn_owner(&exchange.session_id, call)?;
        let owner = ToolOwner {
            display: crate::history::event_store::tool::DISPLAY,
            turn,
            item_id: call.item_id.as_str(),
        };
        let runtime = Snapshot::new(tool, execution);
        let kind = match tool.kind.as_str() {
            "command" => ToolKind::CommandExecution,
            "file_change" => ToolKind::FileChange,
            "tool_call" => ToolKind::ToolCall,
            kind => bail!("unsupported tool kind {kind}"),
        };
        let writer = self.writer()?;
        let inbox = execution
            .outcome
            .as_ref()
            .and_then(|_| writer.pending(turn.session_id));
        let opened = writer.commit_borrowed(
            WriteScope::Session(turn.session_id.to_owned()),
            |transaction| {
                let opened = owner.open(
                    transaction,
                    observed_at_ms,
                    &ToolOpening {
                        native_item_id: call.item_id.clone(),
                        kind,
                        descriptor: (*execution.descriptor).clone(),
                        runtime: Some(runtime),
                    },
                )?;
                super::super::question::position_for_tool(
                    transaction,
                    turn,
                    owner.item_id,
                    opened,
                )?;
                if let Some(diagnostic) = exchange.approval_resolution.iter().find_map(|event| {
                    let matches = crate::session::presentation::tool_outcome::matches_item(
                        event,
                        &call.turn.thread_id,
                        call.turn.turn_id.as_str(),
                        owner.item_id,
                    );
                    matches
                        .then(|| crate::session::presentation::tool_outcome::approval_line(event))
                        .flatten()
                }) {
                    owner.retain_diagnostic(transaction, &diagnostic)?;
                }
                if let Some(outcome) = execution.outcome.as_ref() {
                    retain_final_details(transaction, owner, tool, execution, observed_at_ms)?;
                    owner.finish(
                        transaction,
                        tool.completed_at_ms.unwrap_or(observed_at_ms),
                        &ToolFinish {
                            outcome: outcome.clone(),
                            observed_duration_ms: tool
                                .elapsed_ms(exchange.tool_clock().instant(observed_at_ms)),
                            cause: None,
                        },
                    )?;
                }
                remove_confirmed_inputs(
                    transaction,
                    owner,
                    inbox.as_deref(),
                    execution.outcome.as_ref(),
                )?;
                Ok(opened)
            },
        )?;
        execution.retain_saved_tool_id(opened)?;
        if let Some(inbox) = inbox {
            inbox.release_tool_confirmation(turn.turn_id, owner.item_id);
        }
        Ok(())
    }

    /// Commit an accepted lifecycle observation using the resident tool.
    pub(in crate::history) fn event_save_existing_tool(
        &mut self,
        exchange: &Exchange,
        update: &ToolLifecycleUpdate,
    ) -> Result<()> {
        let call = &update.call;
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool update has no owner")?;
        let owner = ToolOwner {
            display: crate::history::event_store::tool::DISPLAY,
            turn: turn_owner(&exchange.session_id, call)?,
            item_id: call.item_id.as_str(),
        };
        let now = SystemClock.now_ms();
        let next = Snapshot::new(tool, execution);
        let completion = matches!(
            update.lifecycle,
            forge_exchange::turn::ToolLifecycle::Completed
        )
        .then_some(execution.outcome.as_ref())
        .flatten();
        let writer = self.writer()?;
        let inbox = completion.and_then(|_| writer.pending(owner.turn.session_id));
        writer.commit_borrowed(
            WriteScope::Session(owner.turn.session_id.to_owned()),
            |transaction| {
                if completion.is_some() {
                    retain_final_details(transaction, owner, tool, execution, now)?;
                } else if matches!(
                    update.lifecycle,
                    forge_exchange::turn::ToolLifecycle::Backgrounded
                ) && !execution.input.is_empty()
                {
                    // A later completion may outlive this turn's resident arguments.
                    retain_input(transaction, owner, &execution.input)?;
                }
                persist_snapshot(
                    transaction,
                    owner,
                    &next,
                    exchange.tool_clock().instant(now),
                )?;
                remove_confirmed_inputs(transaction, owner, inbox.as_deref(), completion)
                    .map_err(forge_history::StorageError::from)
            },
        )?;
        if let Some(inbox) = inbox {
            inbox.release_tool_confirmation(owner.turn.turn_id, owner.item_id);
        }
        Ok(())
    }
}

fn turn_owner<'call>(session_id: &'call str, call: &'call ToolAddress) -> Result<TurnOwner<'call>> {
    let scope = &call.turn.scope;
    ensure!(
        scope.owner().session_id().as_str() == session_id,
        "tool update crosses original session"
    );
    Ok(TurnOwner {
        session_id,
        exchange_id: scope.exchange_id.as_str(),
        turn_id: scope.turn_id.as_str(),
    })
}

fn remove_confirmed_inputs(
    transaction: &HistoryTransaction<'_>,
    owner: ToolOwner<'_>,
    inbox: Option<&PendingInbox>,
    outcome: Option<&ToolOutcome>,
) -> Result<()> {
    if let Some(inbox) = inbox
        && matches!(outcome, Some(ToolOutcome::Succeeded))
    {
        for id in inbox.tool_confirmation_ids(owner.turn.turn_id, owner.item_id) {
            transaction.remove_pending(owner.turn.session_id, &id)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests;
