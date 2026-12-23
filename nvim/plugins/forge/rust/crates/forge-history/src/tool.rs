use crate::ensure;
use crate::{Context, Result};
use forge_provider_api::{
    ItemId, ProviderChangeSet, ToolDescriptor, ToolOutcome, tool::ToolSemantics,
};
use rusqlite::{Connection, OptionalExtension, params};

use forge_exchange::turn::ToolKind;

use super::{
    activity::{self, write as display_write},
    identity::row_id,
    state_code::StateCode,
    turn::{InterruptionCause, TurnOwner},
};

/// Capture the display facts committed with a tool's lifecycle update.
#[derive(Clone, Copy, Debug)]
pub struct ToolDisplay {
    pub outcome: fn(&ToolOutcome) -> Option<String>,
    pub changes: fn(&ProviderChangeSet) -> Result<changes::ChangeFacts>,
}

pub mod changes;
pub mod entity;
pub mod runtime;
pub mod timeout;

/// Describe a tool at its fixed introduction in the exchange history.
pub struct ToolOpening {
    pub native_item_id: ItemId,
    pub kind: ToolKind,
    pub descriptor: ToolDescriptor,
    pub runtime: Option<runtime::Snapshot>,
}

/// Preserve the operation result and the last measured execution time.
#[derive(Debug)]
pub struct ToolFinish {
    pub outcome: ToolOutcome,
    pub observed_duration_ms: Option<u64>,
    pub cause: Option<InterruptionCause>,
}

/// Find updates through their original tool opening even after its turn settles.
#[derive(Clone, Copy, Debug)]
pub struct ToolOwner<'tool> {
    pub display: ToolDisplay,
    pub turn: TurnOwner<'tool>,
    pub item_id: &'tool str,
}

impl ToolOwner<'_> {
    /// Place one tool under the original admitted turn.
    pub fn open(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        opening: &ToolOpening,
    ) -> Result<i64> {
        self.ensure_write(connection)?;
        let owner = self.display_owner()?;
        let runtime = opening.runtime.as_ref();
        let execution = runtime.map(forge_protocol::codec::to_string).transpose()?;
        let tool = runtime.map(|runtime| &runtime.tool);
        let background =
            runtime.is_some_and(|runtime| runtime.execution.is_running_background(&runtime.tool));
        ensure!(
            self.item_id == opening.native_item_id.as_str(),
            "tool admission changed its item ID"
        );
        Ok(connection.query_row(
            "INSERT INTO tool_call (
                 session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title, command_shell,
                 execution_json, started_at_ms, started_active_ms, completed_active_ms, background
             ) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13)
             RETURNING id",
            params![
                self.turn.session_id,
                owner.exchange_id,
                owner.turn_id,
                self.item_id,
                occurred_at_ms,
                StateCode(opening.kind),
                opening.descriptor.title,
                descriptor_shell(&opening.descriptor),
                execution,
                tool.and_then(|tool| tool.started_at_ms),
                tool.and_then(|tool| tool.started_active_ms),
                tool.and_then(|tool| tool.completed_active_ms),
                background,
            ],
            |row| row.get(0),
        )?)
    }

    /// Record the native file observations under their original operation.
    pub fn changes(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        changes: &ProviderChangeSet,
    ) -> Result<i64> {
        self.ensure_write(connection)?;
        changes::record(connection, self, occurred_at_ms, changes)
    }

    /// Retain the host's explanation under the original tool.
    pub fn retain_diagnostic(self, connection: &Connection, diagnostic: &str) -> Result<()> {
        self.ensure_write(connection)?;
        let owner = self.display_owner()?;
        let changed = connection.execute(
            "UPDATE tool_call SET outcome_diagnostic = ?4
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
            params![owner.exchange_id, owner.turn_id, self.item_id, diagnostic],
        )?;
        ensure!(changed == 1, "tool diagnostic has no admitted owner");
        Ok(())
    }

    /// Freeze the execution outcome under the original tool.
    pub fn finish(
        self,
        connection: &Connection,
        occurred_at_ms: i64,
        finish: &ToolFinish,
    ) -> Result<i64> {
        ensure!(
            finish.cause.is_none()
                || matches!(
                    finish.outcome,
                    ToolOutcome::Interrupted | ToolOutcome::Cancelled
                ),
            "tool interruption cause requires an interrupted or cancelled outcome"
        );
        self.ensure_write(connection)?;
        let owner = self.display_owner()?;
        let outcome = StateCode(stored_outcome(&finish.outcome));
        let diagnostic = (self.display.outcome)(&finish.outcome);
        let cause = finish.cause.map(entity::interruption_cause);
        connection
            .query_row(
                "UPDATE tool_call SET outcome = coalesce(outcome, ?4),
               outcome_diagnostic = coalesce(outcome_diagnostic, ?5),
               duration_ms = coalesce(?6, duration_ms), native_outcome_json = ?9,
               completed_at_ms = coalesce(completed_at_ms, ?7), interruption_cause = ?8
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3
               AND (outcome IS NULL OR (native_outcome_json = ?9
                                        AND duration_ms IS coalesce(?6, duration_ms)
                                        AND interruption_cause IS ?8))
             RETURNING id",
                params![
                    owner.exchange_id,
                    owner.turn_id,
                    self.item_id,
                    outcome,
                    diagnostic,
                    finish.observed_duration_ms,
                    occurred_at_ms,
                    cause,
                    forge_protocol::codec::to_string(&finish.outcome)?,
                ],
                |row| row.get(0),
            )
            .optional()?
            .with_context(|| format!("tool {} has no matching admitted state", self.item_id))
    }

    /// Settle an unfinished tool using the native turn owner's prepared facts.
    pub fn finish_turn(
        self,
        connection: &Connection,
        completed_at_ms: i64,
        edit: &forge_exchange::turn::ToolTurnFinish,
    ) -> Result<()> {
        let duration = edit
            .completed_active_ms
            .zip(edit.started_active_ms)
            .and_then(|(completed, started)| completed.checked_sub(started));
        self.finish(
            connection,
            edit.completed_at_ms.unwrap_or(completed_at_ms),
            &ToolFinish {
                outcome: edit.outcome.clone(),
                observed_duration_ms: duration,
                cause: None,
            },
        )?;
        let owner = self.display_owner()?;
        connection.execute(
            "UPDATE tool_call SET input_text = ?4, title = ?5, command_shell = ?6,
               execution_json = CASE WHEN execution_json IS NOT NULL
                   THEN json_set(execution_json, '$.execution.descriptor', json(?7),
                                  '$.tool.title', ?5, '$.tool.command_shell', ?6)
                   ELSE NULL END
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
            params![
                owner.exchange_id,
                owner.turn_id,
                self.item_id,
                (!edit.input.is_empty()).then_some(&*edit.input),
                edit.descriptor.title,
                descriptor_shell(&edit.descriptor),
                forge_protocol::codec::to_string(edit.descriptor.as_ref())?,
            ],
        )?;
        if !edit.changes.is_empty() {
            self.changes(connection, completed_at_ms, &edit.changes)?;
        }
        self.retain_late_finish(connection, edit)
    }

    /// Fill final active timing reported after the tool outcome was already committed.
    pub fn retain_late_finish(
        self,
        connection: &Connection,
        edit: &forge_exchange::turn::ToolTurnFinish,
    ) -> Result<()> {
        self.ensure_write(connection)?;
        let owner = self.display_owner()?;
        let changed = connection.execute(
            "UPDATE tool_call SET completed_active_ms = coalesce(completed_active_ms, ?4)
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3 AND outcome IS NOT NULL",
            params![
                owner.exchange_id,
                owner.turn_id,
                self.item_id,
                edit.completed_active_ms
            ],
        )?;
        ensure!(changed == 1, "collected tool has no committed outcome");
        Ok(())
    }

    fn display_owner(self) -> Result<display_write::TurnOwner> {
        Ok(display_write::TurnOwner {
            exchange_id: row_id(self.turn.exchange_id)?,
            turn_id: row_id(self.turn.turn_id)?,
        })
    }

    fn ensure_write(self, connection: &Connection) -> Result<()> {
        ensure!(
            !connection.is_autocommit(),
            "tool events require a write transaction"
        );
        ensure!(
            !self.item_id.trim().is_empty(),
            "tool item identity is empty"
        );
        Ok(())
    }
}

fn descriptor_shell(descriptor: &ToolDescriptor) -> Option<&str> {
    match &descriptor.semantics {
        ToolSemantics::Command { shell, .. } => shell.as_deref(),
        ToolSemantics::Other | ToolSemantics::Read { .. } => None,
    }
}

/// Map native terminal evidence to the saved display outcome.
pub fn stored_outcome(outcome: &ToolOutcome) -> activity::ToolOutcome {
    match outcome {
        ToolOutcome::Succeeded => activity::ToolOutcome::Succeeded,
        ToolOutcome::Failed { .. } => activity::ToolOutcome::Failed,
        ToolOutcome::Denied { .. } => activity::ToolOutcome::Denied,
        ToolOutcome::Cancelled => activity::ToolOutcome::Cancelled,
        ToolOutcome::Interrupted => activity::ToolOutcome::Interrupted,
        ToolOutcome::Unknown => activity::ToolOutcome::Unknown,
    }
}

#[cfg(test)]
mod tests {
    use forge_provider_api::InspectableArguments;

    use super::*;

    #[test]
    fn repeated_finish_keeps_the_original_tool_placement() -> Result<()> {
        let mut connection = crate::tests::history_database()?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '/workspace', 'Source', 0, 'codex', '{}', 0, 1, 1);
             SAVEPOINT fixture_exchange;
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
             VALUES (1, 'source', 1, 1, 0, '/workspace');
             INSERT INTO exchange_summary (exchange_id) VALUES (1);
             RELEASE fixture_exchange;
             INSERT INTO turn (id, exchange_id, state, provider, requested_at_ms) VALUES (1, 1, 1, 'codex', 1);",
        )?;
        let turn = TurnOwner {
            session_id: "source",
            exchange_id: "1",
            turn_id: "1",
        };
        let tool = ToolOwner {
            display: ToolDisplay {
                outcome: |_| None,
                changes: |_| unreachable!(),
            },
            turn,
            item_id: "native-tool",
        };
        let descriptor = ToolDescriptor {
            name: "read".to_owned(),
            title: "Read".to_owned(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        };
        let opening = ToolOpening {
            native_item_id: ItemId::new("native-tool")?,
            kind: ToolKind::ToolCall,
            descriptor: descriptor.clone(),
            runtime: None,
        };
        let opening_id = tool.open(&transaction, 2, &opening)?;
        let finish = ToolFinish {
            outcome: ToolOutcome::Succeeded,
            observed_duration_ms: Some(3),
            cause: None,
        };
        assert_eq!(tool.finish(&transaction, 6, &finish)?, opening_id);
        assert_eq!(tool.finish(&transaction, 7, &finish)?, opening_id);
        let (display_at_ms, completed_at_ms) = transaction.query_row(
            "SELECT display_at_ms, completed_at_ms FROM tool_call WHERE id = ?1",
            [opening_id],
            |row| Ok((row.get::<_, i64>(0)?, row.get::<_, i64>(1)?)),
        )?;
        assert_eq!(display_at_ms, 2);
        assert_eq!(completed_at_ms, 6);
        Ok(())
    }
}
