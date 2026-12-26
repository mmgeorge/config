use crate::{Result, ensure};
use forge_exchange::{
    Exchange,
    turn::{ToolCall, ToolExecution, ToolKind, native_outcome_line},
};
use forge_provider_api::{ToolDescriptor, ToolOutcome, tool::ToolSemantics};
use rusqlite::{Connection, params};

use super::{
    activity::{self, write::TurnRowIds},
    identity::row_id,
    state_code::StateCode,
    turn::{InterruptionCause, TurnKey},
};

pub mod changes;
pub(crate) mod entity;
pub mod runtime;

/// Find updates through their original tool opening even after its turn settles.
#[derive(Clone, Copy, Debug)]
pub struct ToolKey<'tool> {
    pub turn: TurnKey<'tool>,
    pub item_id: &'tool str,
}

impl ToolKey<'_> {
    /// Save a tool in its original position inside the exchange's settlement transaction.
    ///
    /// A later save can supply the result and details while preserving the row ID and position.
    pub fn save(
        self,
        connection: &Connection,
        tool: &ToolCall,
        execution: &ToolExecution,
        exchange: &Exchange,
        display_at_ms: i64,
        now_ms: i64,
    ) -> Result<i64> {
        self.ensure_write(connection)?;
        let turn_rows = self.turn_rows()?;
        let snapshot = runtime::Snapshot::new(tool, execution);
        let execution_json = forge_protocol::codec::to_string(&snapshot)?;
        let native_outcome = execution.outcome.as_ref();
        let native_outcome_json = native_outcome
            .map(forge_protocol::codec::to_string)
            .transpose()?;
        let outcome = native_outcome.map(stored_outcome).map(StateCode);
        let diagnostic = native_outcome.and_then(native_outcome_line);
        let duration_ms = tool
            .elapsed_ms(exchange.tool_clock().instant(now_ms))
            .map(i64::try_from)
            .transpose()?;
        let cause = (matches!(
            native_outcome,
            Some(ToolOutcome::Interrupted | ToolOutcome::Cancelled)
        ) && exchange.cancellation_requested)
            .then_some(entity::interruption_cause(InterruptionCause::Stopped));
        let background = execution.is_running_background(tool);
        let id = connection.query_row(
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
                self.turn.session_id,
                turn_rows.exchange_id,
                turn_rows.turn_id,
                self.item_id,
                display_at_ms,
                StateCode(tool_kind(tool)),
                tool.title,
                descriptor_shell(&execution.descriptor),
                execution_json,
                native_outcome_json,
                tool.started_at_ms,
                tool.started_active_ms,
                tool.completed_active_ms,
                tool.completed_at_ms,
                outcome,
                diagnostic,
                duration_ms,
                cause,
                background,
            ],
            |row| row.get(0),
        )?;
        runtime::retain_final_details(connection, self, tool, execution)?;
        Ok(id)
    }

    /// Save a child's tool and its details. Replace its saved lifecycle with the latest provider state.
    pub(crate) fn save_child(
        self,
        connection: &Connection,
        tool: &ToolCall,
        execution: &ToolExecution,
        exchange: &Exchange,
        display_at_ms: i64,
        now_ms: i64,
    ) -> Result<()> {
        let turn_rows = self.turn_rows()?;
        connection.execute(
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
                self.turn.session_id,
                turn_rows.exchange_id,
                turn_rows.turn_id,
                self.item_id,
                display_at_ms,
                StateCode(tool_kind(tool)),
                tool.title,
                tool.started_at_ms,
                tool.completed_at_ms,
                forge_protocol::codec::to_string(&runtime::Snapshot::new(tool, execution))?,
                execution
                    .outcome
                    .as_ref()
                    .map(forge_protocol::codec::to_string)
                    .transpose()?,
                tool.completed_active_ms,
                execution.outcome.as_ref().map(stored_outcome).map(StateCode),
                execution.outcome.as_ref().and_then(native_outcome_line),
                tool.elapsed_ms(exchange.tool_clock().instant(now_ms)),
                tool.started_active_ms,
                execution.is_running_background(tool),
            ],
        )?;
        runtime::retain_final_details(connection, self, tool, execution)
    }

    /// Retain the host's explanation under the original tool.
    pub fn retain_diagnostic(self, connection: &Connection, diagnostic: &str) -> Result<()> {
        self.ensure_write(connection)?;
        let turn_rows = self.turn_rows()?;
        let changed = connection.execute(
            "UPDATE tool_call SET outcome_diagnostic = ?4
             WHERE exchange_id = ?1 AND turn_id = ?2 AND item_id = ?3",
            params![
                turn_rows.exchange_id,
                turn_rows.turn_id,
                self.item_id,
                diagnostic
            ],
        )?;
        ensure!(changed == 1, "tool diagnostic has no admitted owner");
        Ok(())
    }

    fn turn_rows(self) -> Result<TurnRowIds> {
        Ok(TurnRowIds {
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

fn tool_kind(tool: &ToolCall) -> ToolKind {
    match tool.kind.as_str() {
        "command" => ToolKind::CommandExecution,
        "file_change" => ToolKind::FileChange,
        _ => ToolKind::ToolCall,
    }
}

fn descriptor_shell(descriptor: &ToolDescriptor) -> Option<&str> {
    match &descriptor.semantics {
        ToolSemantics::Command { shell, .. } => shell.as_deref(),
        ToolSemantics::Other | ToolSemantics::Read { .. } => None,
    }
}

/// Map native terminal evidence to the saved display outcome.
pub(crate) fn stored_outcome(outcome: &ToolOutcome) -> activity::ToolOutcome {
    match outcome {
        ToolOutcome::Succeeded => activity::ToolOutcome::Succeeded,
        ToolOutcome::Failed { .. } => activity::ToolOutcome::Failed,
        ToolOutcome::Denied { .. } => activity::ToolOutcome::Denied,
        ToolOutcome::Cancelled => activity::ToolOutcome::Cancelled,
        ToolOutcome::Interrupted => activity::ToolOutcome::Interrupted,
        ToolOutcome::Unknown => activity::ToolOutcome::Unknown,
    }
}
