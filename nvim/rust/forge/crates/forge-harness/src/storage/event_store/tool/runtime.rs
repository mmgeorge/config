use anyhow::{Context, Result, bail, ensure};
use forge_provider_api::{ItemEvent, ItemId, ToolOutcome};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize, Serializer};

use crate::{
    exchange::{
        ChecklistAttribution, CommittedBackgroundTool, Exchange, ToolClock, ToolLifecycleUpdate,
    },
    provider::ScopeOwner,
    storage::{
        SqliteStore,
        tool_output::SettledToolUpdate,
        writer::{HistoryTransaction, WriteScope},
    },
    turn::{
        ToolAddress, ToolCall, ToolExecution, ToolInstant, ToolKind,
        ToolOutputText,
    },
};

use super::super::{
    admission::row_id, exchange::ExchangeOwner,
    pending_messages::PendingInbox, turn::TurnOwner,
};
use super::{ToolFinish, ToolOpening, ToolOwner, descriptor_shell};

/// Retain execution facts needed to validate native callbacks after a turn ends.
#[derive(Clone, Deserialize, Serialize)]
pub(in crate::storage) struct Snapshot {
    #[serde(serialize_with = "serialize_tool_metadata")]
    pub(in crate::storage) tool: ToolCall,
    #[serde(serialize_with = "serialize_execution_metadata")]
    pub(in crate::storage) execution: ToolExecution,
}

/// One saved tool under the original exchange.
pub(in crate::storage::event_store) struct SavedTool {
    /// Stable tool row used to order activity with equal display timestamps.
    pub(in crate::storage::event_store) id: i64,
    /// The local turn row that owns this tool.
    pub(in crate::storage::event_store) turn_id: i64,
    /// Native item identity within the owning turn.
    pub(in crate::storage::event_store) item_id: ItemId,
    /// Position timestamp captured at admission.
    pub(in crate::storage::event_store) display_at_ms: i64,
    /// Most recent committed native execution facts.
    pub(in crate::storage::event_store) snapshot: Option<Snapshot>,
}

fn serialize_tool_metadata<S: Serializer>(
    tool: &ToolCall,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = tool.clone();
    metadata.output = ToolOutputText::default();
    metadata.change = Default::default();
    metadata.serialize(serializer)
}

fn serialize_execution_metadata<S: Serializer>(
    execution: &ToolExecution,
    serializer: S,
) -> std::result::Result<S::Ok, S::Error> {
    let mut metadata = execution.clone();
    metadata.input = ToolOutputText::default();
    metadata.remove_history_output();
    metadata.serialize(serializer)
}

impl Snapshot {
    fn new(tool: &ToolCall, execution: &ToolExecution) -> Self {
        let mut tool = tool.clone();
        tool.output = ToolOutputText::default();
        Self {
            tool,
            execution: execution.clone(),
        }
    }
}

impl SqliteStore {
    /// Commit the tool opening under the immutable native admission and group.
    pub(in crate::storage) fn event_admit_tool(
        &mut self,
        exchange: &Exchange,
        call: &ToolAddress,
        observed_at_ms: i64,
        checklist: Option<&ChecklistAttribution>,
    ) -> Result<()> {
        let (_, tool, execution) = exchange
            .tool_history_record(call)
            .context("accepted tool admission has no owner")?;
        let turn = turn_owner(&exchange.session_id, call)?;
        let owner = ToolOwner {
            turn,
            item_id: call.item_id.as_str(),
        };
        let mut runtime = Snapshot::new(tool, execution);
        if let Some(attribution) = checklist {
            runtime.tool.checklist_item_id = Some(attribution.target.clone());
        }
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
                if let Some(attribution) = checklist {
                    super::super::checklist::attribute(transaction, turn, attribution)?;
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
        writer.commit_borrowed(WriteScope::Session(session_id.to_owned()), |transaction| {
            let turn = turn_owner(session_id, &call)?;
            let owner = ToolOwner {
                turn,
                item_id: call.item_id.as_str(),
            };
            match settled(transaction, turn)? {
                None => return Ok(SettledToolUpdate::Ignored),
                Some(false) => return Ok(SettledToolUpdate::Unresolved),
                Some(true) => {}
            }
            let Some(mut previous) = find_snapshot(transaction, owner, &call, true)? else {
                ensure!(
                    matches!(event, ItemEvent::Completed(_)),
                    "completed turn rejects tool events"
                );
                return Ok(SettledToolUpdate::Ignored);
            };
            if let Some((_, changes)) = super::changes::current(transaction, owner)?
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

fn retain_final_details(
    connection: &Connection,
    owner: ToolOwner<'_>,
    tool: &ToolCall,
    execution: &ToolExecution,
    occurred_at_ms: i64,
) -> Result<()> {
    retain_input(connection, owner, &execution.input)?;
    if !tool.change.is_empty() {
        owner.changes(connection, occurred_at_ms, &tool.change)?;
    }
    Ok(())
}

fn retain_input(connection: &Connection, owner: ToolOwner<'_>, input: &ToolOutputText) -> Result<()> {
    let address = owner.display_owner()?;
    let input = (!input.is_empty()).then_some(&**input);
    connection.execute(
        "UPDATE tool_call SET input_text = ?4
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![address.exchange_id, address.turn_id, owner.item_id, input],
    )?;
    Ok(())
}

fn find_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    call: &ToolAddress,
    read_input: bool,
) -> Result<Option<Snapshot>> {
    let details: Option<(i64, SavedSnapshot)> = connection
        .query_row(
            "SELECT execution_json, native_outcome_json, completed_at_ms, completed_active_ms,
                    input_text, id
             FROM tool_call
             WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3 AND item_id = ?4",
            params![
                owner.turn.session_id,
                row_id(owner.turn.exchange_id)?,
                row_id(owner.turn.turn_id)?,
                owner.item_id,
            ],
            |row| Ok((row.get(5)?, SavedSnapshot::read(row, 0)?)),
        )
        .optional()?;
    let Some((id, details)) = details else {
        return Ok(None);
    };
    let Some(snapshot) = details.decode(read_input)? else {
        return Ok(None);
    };
    ensure!(
        snapshot.execution.address == call.turn && snapshot.execution.item_id == call.item_id,
        "tool update has no exact native owner"
    );
    snapshot.execution.retain_saved_tool_id(id)?;
    Ok(Some(snapshot))
}

/// Read tools under the requested exchange without replaying native observations.
pub(in crate::storage::event_store) fn saved_for_exchange(
    connection: &Connection,
    exchange_id: i64,
    read_details: bool,
) -> Result<Vec<SavedTool>> {
    let mut statement = connection.prepare_cached(
        "SELECT turn_id, item_id, display_at_ms, execution_json, native_outcome_json,
           completed_at_ms, completed_active_ms, CASE WHEN ?2 THEN input_text END, id,
           CASE WHEN ?2 THEN file_changes_json END, outcome_diagnostic
         FROM tool_call WHERE exchange_id = ?1 ORDER BY display_at_ms, id",
    )?;
    let mut rows = statement.query(params![exchange_id, read_details])?;
    let mut tools = Vec::new();
    while let Some(row) = rows.next()? {
        let id = row.get(8)?;
        let mut snapshot = SavedSnapshot::read(row, 3)?.decode(read_details)?;
        if let Some(snapshot) = snapshot.as_mut() {
            snapshot.execution.retain_saved_tool_id(id)?;
            snapshot.tool.set_saved_diagnostic(row.get(10)?);
            if read_details {
                let body: Option<String> = row.get(9)?;
                snapshot.tool.change = super::changes::read_changes(body.as_deref())?;
            }
        }
        tools.push(SavedTool {
            id,
            turn_id: row.get(0)?,
            item_id: ItemId::new(row.get::<_, String>(1)?)?,
            display_at_ms: row.get(2)?,
            snapshot,
        });
    }
    Ok(tools)
}

struct SavedSnapshot {
    execution_json: Option<String>,
    native_outcome_json: Option<String>,
    completed_at_ms: Option<i64>,
    completed_active_ms: Option<u64>,
    input_text: Option<String>,
}

impl SavedSnapshot {
    fn read(row: &rusqlite::Row<'_>, start: usize) -> rusqlite::Result<Self> {
        Ok(Self {
            execution_json: row.get(start)?,
            native_outcome_json: row.get(start + 1)?,
            completed_at_ms: row.get(start + 2)?,
            completed_active_ms: row.get(start + 3)?,
            input_text: row.get(start + 4)?,
        })
    }

    fn decode(self, read_input: bool) -> Result<Option<Snapshot>> {
        let Some(execution) = self.execution_json else {
            return Ok(None);
        };
        let mut snapshot: Snapshot = crate::codec::from_str(&execution)?;
        if read_input && let Some(text) = self.input_text {
            snapshot.execution.input = text.into();
        }
        if let Some(outcome) = self.native_outcome_json {
            let outcome: ToolOutcome = crate::codec::from_str(&outcome)?;
            snapshot.execution.restore_committed_finish(
                &mut snapshot.tool,
                outcome,
                self.completed_at_ms
                    .context("settled tool has no completion time")?,
                self.completed_active_ms,
            );
        }
        Ok(Some(snapshot))
    }
}

fn same_snapshot(old: &Snapshot, new: &Snapshot) -> Result<bool> {
    Ok(crate::codec::to_vec(&(&old.tool, &old.execution))?
        == crate::codec::to_vec(&(&new.tool, &new.execution))?)
}

fn save_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    old: &Snapshot,
    new: &Snapshot,
    instant: ToolInstant,
) -> Result<()> {
    ensure!(
        old.execution.outcome.is_none() || old.execution.outcome == new.execution.outcome,
        "tool update changes a committed outcome"
    );
    if !same_snapshot(old, new)? {
        if old.execution.input != new.execution.input {
            retain_input(connection, owner, &new.execution.input)?;
        }
        if old.tool.change != new.tool.change {
            owner.changes(connection, instant.wall_ms, &new.tool.change)?;
        }
        persist_snapshot(connection, owner, new, instant)?;
    }
    Ok(())
}

fn retain_late_outcome(
    transaction: &Connection,
    exchange: ExchangeOwner<'_>,
    previous: &ToolCall,
    current: &ToolCall,
) -> Result<()> {
    let previous = crate::exchange::ToolCounter::contribution(previous);
    let current = crate::exchange::ToolCounter::contribution(current);
    let success_delta = i64::try_from(current.completed)? - i64::try_from(previous.completed)?;
    let failure_delta = i64::try_from(current.failed)? - i64::try_from(previous.failed)?;
    let denial_delta = i64::try_from(current.denied)? - i64::try_from(previous.denied)?;
    if success_delta == 0 && failure_delta == 0 && denial_delta == 0 {
        return Ok(());
    }

    let exchange_id = row_id(exchange.exchange_id)?;
    let changed = transaction.execute(
        "UPDATE exchange_summary SET tool_success_count = tool_success_count + ?2,
           tool_failure_count = tool_failure_count + ?3, tool_denial_count = tool_denial_count + ?4
         WHERE exchange_id = ?1",
        params![exchange_id, success_delta, failure_delta, denial_delta],
    )?;
    if changed == 1 && (success_delta != 0 || denial_delta != 0) {
        let parent: Option<i64> = transaction
            .query_row(
                "SELECT assigning_exchange_id FROM exchange WHERE id = ?1 AND session_id = ?2
             AND history_disposition = 0 AND retracted_at_ms IS NULL",
                params![exchange_id, exchange.session_id],
                |row| row.get::<_, Option<i64>>(0),
            )
            .optional()?
            .flatten();
        if let Some(parent) = parent {
            transaction.execute(
                "UPDATE exchange_summary SET agent_tool_success_count = agent_tool_success_count + ?2,
                   agent_tool_denial_count = agent_tool_denial_count + ?3 WHERE exchange_id = ?1",
                params![parent, success_delta, denial_delta],
            )?;
        }
    }
    Ok(())
}

fn persist_snapshot(
    connection: &Connection,
    owner: ToolOwner<'_>,
    snapshot: &Snapshot,
    instant: ToolInstant,
) -> Result<()> {
    let address = owner.display_owner()?;
    let tool = &snapshot.tool;
    let execution = &snapshot.execution;
    let background = execution.is_running_background(tool);
    let duration = tool.elapsed_ms(instant);
    let changed = connection.execute(
        "UPDATE tool_call SET execution_json = ?4, title = ?5, command_shell = ?6,
           started_at_ms = ?7, started_active_ms = ?8, completed_active_ms = ?9,
           background = ?10,
           duration_ms = CASE WHEN outcome IS NULL THEN ?11 ELSE duration_ms END
         WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
        params![
            address.exchange_id,
            address.turn_id,
            owner.item_id,
            crate::codec::to_string(snapshot)?,
            execution.descriptor.title,
            descriptor_shell(&execution.descriptor),
            tool.started_at_ms,
            tool.started_active_ms,
            tool.completed_active_ms,
            background,
            duration,
        ],
    )?;
    ensure!(
        changed == 1,
        "tool update has no matching committed owner"
    );
    if let Some(outcome) = &execution.outcome {
        owner.finish(
            connection,
            tool.completed_at_ms.unwrap_or(instant.wall_ms),
            &ToolFinish {
                outcome: outcome.clone(),
                observed_duration_ms: duration,
                cause: None,
            },
        )?;
    }
    Ok(())
}

fn settled(connection: &Connection, turn: TurnOwner<'_>) -> Result<Option<bool>> {
    Ok(connection
        .query_row(
            "SELECT finished_at_ms IS NOT NULL FROM turn WHERE id = ?1 AND exchange_id = ?2",
            params![row_id(turn.turn_id)?, row_id(turn.exchange_id)?],
            |row| row.get(0),
        )
        .optional()?)
}

fn late_clock(connection: &Connection, owner: ExchangeOwner<'_>) -> Result<ToolClock> {
    let (elapsed_ms, closed_at_ms) = connection.query_row(
        "SELECT observed_elapsed_ms, closed_at_ms FROM exchange WHERE session_id = ?1 AND id = ?2",
        params![owner.session_id, row_id(owner.exchange_id)?],
        |row| Ok((row.get::<_, u64>(0)?, row.get::<_, Option<i64>>(1)?)),
    )?;
    Ok(ToolClock {
        clock: crate::exchange::ExchangeClock::Paused { elapsed_ms },
        running: false,
        completed_at_ms: closed_at_ms,
    })
}

#[cfg(test)]
mod tests;
