use super::super::{exchange::ExchangeOwner, pending_messages::PendingInbox, turn::TurnOwner};
use super::{ToolFinish, ToolOpening, ToolOwner};
use crate::error::{Context, Result, bail, ensure};
use crate::{
    exchange::{CommittedBackgroundTool, Exchange, ToolLifecycleUpdate},
    provider::ScopeOwner,
    storage::{
        SqliteStore,
        tool_output::SettledToolUpdate,
        writer::{HistoryTransaction, WriteScope},
    },
    turn::{ToolAddress, ToolKind},
};
use forge_harness_storage::tool::runtime::{
    Snapshot, find_snapshot, late_clock, persist_snapshot, retain_final_details, retain_input,
    retain_late_outcome, save_snapshot, settled,
};
use forge_provider_api::{ItemEvent, ToolOutcome};

impl SqliteStore {
    /// Commit the tool opening under the immutable native admission and group.
    pub(in crate::storage) fn event_admit_tool(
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
            display: crate::storage::event_store::tool::DISPLAY,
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
        let writer = self.connection.writer(&self.data_root)?;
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
                    let matches = crate::buffer::tool_outcome::matches_item(
                        event,
                        &call.turn.thread_id,
                        call.turn.turn_id.as_str(),
                        owner.item_id,
                    );
                    matches
                        .then(|| crate::buffer::tool_outcome::approval_line(event))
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
    pub(in crate::storage) fn event_save_existing_tool(
        &mut self,
        exchange: &Exchange,
        update: &ToolLifecycleUpdate,
    ) -> Result<()> {
        let call = &update.call;
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool update has no owner")?;
        let owner = ToolOwner {
            display: crate::storage::event_store::tool::DISPLAY,
            turn: turn_owner(&exchange.session_id, call)?,
            item_id: call.item_id.as_str(),
        };
        let now = crate::provider::retry::now_ms();
        let next = Snapshot::new(tool, execution);
        let completion = matches!(update.lifecycle, crate::turn::ToolLifecycle::Completed)
            .then_some(execution.outcome.as_ref())
            .flatten();
        let writer = self.connection.writer(&self.data_root)?;
        let inbox = completion.and_then(|_| writer.pending(owner.turn.session_id));
        writer.commit_borrowed(
            WriteScope::Session(owner.turn.session_id.to_owned()),
            |transaction| {
                if completion.is_some() {
                    retain_final_details(transaction, owner, tool, execution, now)?;
                } else if matches!(update.lifecycle, crate::turn::ToolLifecycle::Backgrounded)
                    && !execution.input.is_empty()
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
                    .map_err(forge_harness_storage::StorageError::from)
            },
        )?;
        if let Some(inbox) = inbox {
            inbox.release_tool_confirmation(owner.turn.turn_id, owner.item_id);
        }
        Ok(())
    }

    /// Route a late native event through the original admitted tool and clock.
    pub(in crate::storage) fn event_update_settled_tool(
        &mut self,
        session_id: &str,
        call: ToolAddress,
        event: &ItemEvent,
        now: i64,
    ) -> Result<SettledToolUpdate> {
        let writer = self.connection.writer(&self.data_root)?;
        writer
            .commit_borrowed(WriteScope::Session(session_id.to_owned()), |transaction| {
                let turn = turn_owner(session_id, &call)?;
                let owner = ToolOwner {
                    display: crate::storage::event_store::tool::DISPLAY,
                    turn,
                    item_id: call.item_id.as_str(),
                };
                match settled(transaction, turn)? {
                    None => return Ok(SettledToolUpdate::Ignored),
                    Some(false) => return Ok(SettledToolUpdate::Unresolved),
                    Some(true) => {}
                }
                let Some(mut previous) = find_snapshot(transaction, owner, &call, true)? else {
                    forge_harness_storage::ensure!(
                        matches!(event, ItemEvent::Completed(_)),
                        "completed turn rejects tool events"
                    );
                    return Ok(SettledToolUpdate::Ignored);
                };
                if let Some((_, changes)) =
                    forge_harness_storage::tool::changes::current(transaction, owner)?
                {
                    previous.tool.change = changes;
                }
                let exchange = ExchangeOwner {
                    session_id: turn.session_id,
                    exchange_id: turn.exchange_id,
                };
                let mut next = previous.clone();
                let clock = late_clock(transaction, exchange)?;
                let instant = clock.instant(now);
                if !next
                    .execution
                    .record_settled(&mut next.tool, &call, event, instant)?
                {
                    return Ok(SettledToolUpdate::Ignored);
                }
                let elapsed_ms = clock.elapsed(now);
                let output = std::mem::take(&mut next.tool.output);
                save_snapshot(transaction, owner, &previous, &next, instant)?;
                if previous.execution.outcome != next.execution.outcome {
                    retain_late_outcome(transaction, exchange, &previous.tool, &next.tool)?;
                }
                next.tool.output = output;
                let exchange_id = turn.exchange_id.to_owned();
                Ok(SettledToolUpdate::Updated {
                    exchange_id,
                    record: Box::new(CommittedBackgroundTool {
                        call,
                        tool: next.tool,
                        execution: next.execution,
                        elapsed_ms,
                    }),
                })
            })
            .map_err(crate::HarnessError::from)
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
