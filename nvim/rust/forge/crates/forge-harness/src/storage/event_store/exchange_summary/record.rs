//! Scalar display facts published with a settled exchange.

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, Row, named_params};
use serde::{Deserialize, Serialize};

use crate::{
    checks::CheckState,
    exchange::{Exchange, ExchangeOutcome, ExchangeState, ProviderChangeIndex, ToolCounter},
};

use super::super::{
    admission::row_id,
    checkpoint::EditsUnavailableReason,
    state_code::{StateCode, StoredState, UnknownStateCode},
};

impl StoredState for EditsUnavailableReason {
    fn storage_code(self) -> i64 {
        match self {
            Self::InvalidPatch => 0,
            Self::InvalidDisplaySource => 1,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCode> {
        match code {
            0 => Ok(Self::InvalidPatch),
            1 => Ok(Self::InvalidDisplaySource),
            _ => Err(UnknownStateCode::new("EditsUnavailableReason", code)),
        }
    }
}

/// Store width-independent headings and references for a completed exchange.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(in crate::storage::event_store) struct CompletedExchangeSummary {
    pub(in crate::storage::event_store) exchange_id: i64,
    pub(in crate::storage::event_store) exchange_outcome: ExchangeOutcome,
    pub(in crate::storage::event_store) exchange_elapsed_ms: Option<u64>,

    pub(in crate::storage::event_store) opening_text_end_byte: Option<u64>,
    pub(in crate::storage::event_store) opening_access_label: Option<String>,

    pub(in crate::storage::event_store) thinking_has_detail: bool,

    pub(in crate::storage::event_store) response_stream_id: Option<String>,
    pub(in crate::storage::event_store) response_text_end_byte: Option<u64>,
    pub(in crate::storage::event_store) response_at_ms: Option<i64>,
    pub(in crate::storage::event_store) response_source_event_id: Option<i64>,
    /// Output for the same measured provider work as `response_duration_ms`.
    pub(in crate::storage::event_store) response_token_output_count: Option<u64>,
    pub(in crate::storage::event_store) response_duration_ms: Option<u64>,
    pub(in crate::storage::event_store) response_timing_complete: Option<bool>,

    pub(in crate::storage::event_store) tool_count: u64,
    pub(in crate::storage::event_store) tool_success_count: u64,
    pub(in crate::storage::event_store) tool_failure_count: u64,
    pub(in crate::storage::event_store) tool_denial_count: u64,
    pub(in crate::storage::event_store) tool_duration_ms: Option<u64>,

    pub(in crate::storage::event_store) token_input_count: Option<u64>,
    pub(in crate::storage::event_store) token_cached_input_count: Option<u64>,
    /// Output across the exchange's admitted turns, including continuations.
    pub(in crate::storage::event_store) token_output_count: Option<u64>,
    /// Reserved for verified whole credits. The v108 writer leaves this absent.
    pub(in crate::storage::event_store) credits_used: Option<u64>,

    pub(in crate::storage::event_store) file_changed_count: Option<u64>,
    pub(in crate::storage::event_store) file_added_line_count: Option<u64>,
    pub(in crate::storage::event_store) file_deleted_line_count: Option<u64>,
    pub(in crate::storage::event_store) file_provider_changed_count: Option<u64>,
    pub(in crate::storage::event_store) file_edits_unavailable_reason:
        Option<EditsUnavailableReason>,
    pub(in crate::storage::event_store) file_edits_diagnostic: Option<String>,
    pub(in crate::storage::event_store) file_checkpoint_before_id: Option<String>,
    pub(in crate::storage::event_store) file_checkpoint_after_id: Option<String>,

    pub(in crate::storage::event_store) check_latest_state: Option<CheckState>,
    pub(in crate::storage::event_store) check_latest_diagnostic: Option<String>,
    pub(in crate::storage::event_store) check_has_detail: bool,
    pub(in crate::storage::event_store) check_duration_ms: Option<u64>,
    pub(in crate::storage::event_store) check_run_count: u64,
    pub(in crate::storage::event_store) check_definition_count: u64,
    pub(in crate::storage::event_store) check_definition_passed_count: u64,
    pub(in crate::storage::event_store) check_case_count: u64,
    pub(in crate::storage::event_store) check_case_passed_count: u64,

    pub(in crate::storage::event_store) agent_count: u64,
    pub(in crate::storage::event_store) agent_completed_count: u64,
    pub(in crate::storage::event_store) agent_elapsed_ms: Option<u64>,
    pub(in crate::storage::event_store) agent_tool_count: u64,
    pub(in crate::storage::event_store) agent_tool_success_count: u64,
    pub(in crate::storage::event_store) agent_tool_denial_count: u64,
    pub(in crate::storage::event_store) agent_tool_duration_ms: Option<u64>,
    pub(in crate::storage::event_store) agent_token_input_count: Option<u64>,
    pub(in crate::storage::event_store) agent_token_cached_input_count: Option<u64>,
    pub(in crate::storage::event_store) agent_token_output_count: Option<u64>,

    pub(in crate::storage::event_store) checklist_id: Option<i64>,
    pub(in crate::storage::event_store) checklist_name: Option<String>,
    pub(in crate::storage::event_store) checklist_item_count: u64,
    pub(in crate::storage::event_store) checklist_completed_count: u64,
    pub(in crate::storage::event_store) checklist_superseded_count: u64,

    pub(in crate::storage::event_store) timeline_has_notices: bool,
}

impl CompletedExchangeSummary {
    /// Start a settled summary with absent display sections.
    pub(in crate::storage::event_store) fn new(
        exchange_id: i64,
        exchange_outcome: ExchangeOutcome,
    ) -> Self {
        Self {
            exchange_id,
            exchange_outcome,
            exchange_elapsed_ms: None,
            opening_text_end_byte: None,
            opening_access_label: None,
            thinking_has_detail: false,
            response_stream_id: None,
            response_text_end_byte: None,
            response_at_ms: None,
            response_source_event_id: None,
            response_token_output_count: None,
            response_duration_ms: None,
            response_timing_complete: None,
            tool_count: 0,
            tool_success_count: 0,
            tool_failure_count: 0,
            tool_denial_count: 0,
            tool_duration_ms: None,
            token_input_count: None,
            token_cached_input_count: None,
            token_output_count: None,
            credits_used: None,
            file_changed_count: None,
            file_added_line_count: None,
            file_deleted_line_count: None,
            file_provider_changed_count: None,
            file_edits_unavailable_reason: None,
            file_edits_diagnostic: None,
            file_checkpoint_before_id: None,
            file_checkpoint_after_id: None,
            check_latest_state: None,
            check_latest_diagnostic: None,
            check_has_detail: false,
            check_duration_ms: None,
            check_run_count: 0,
            check_definition_count: 0,
            check_definition_passed_count: 0,
            check_case_count: 0,
            check_case_passed_count: 0,
            agent_count: 0,
            agent_completed_count: 0,
            agent_elapsed_ms: None,
            agent_tool_count: 0,
            agent_tool_success_count: 0,
            agent_tool_denial_count: 0,
            agent_tool_duration_ms: None,
            agent_token_input_count: None,
            agent_token_cached_input_count: None,
            agent_token_output_count: None,
            checklist_id: None,
            checklist_name: None,
            checklist_item_count: 0,
            checklist_completed_count: 0,
            checklist_superseded_count: 0,
            timeline_has_notices: false,
        }
    }

    /// Save the same measurements used by the live heading after settlement or late usage.
    pub(in crate::storage::event_store) fn measure(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            row_id(&exchange.id)? == self.exchange_id,
            "summary measurements belong to a different exchange"
        );
        let ToolCounter {
            total,
            completed,
            running: _,
            failed,
            denied,
        } = exchange.tool_counter;
        let display_at_ms = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
        let elapsed_ms = exchange.elapsed(display_at_ms);
        let usage = exchange.usage();
        let metrics = &exchange.metrics;
        let mut changes = ProviderChangeIndex::default();
        changes.record(exchange);
        let changed_files = changes
            .paths()
            .iter()
            .filter(|path| !crate::plan::is_authoring_path(path))
            .count();

        self.exchange_elapsed_ms = Some(elapsed_ms);
        self.tool_count = total.try_into()?;
        self.tool_success_count = completed.try_into()?;
        self.tool_failure_count = failed.try_into()?;
        self.tool_denial_count = denied.try_into()?;
        self.tool_duration_ms = exchange.tool_duration(display_at_ms);
        self.token_input_count = usage.input;
        self.token_cached_input_count = usage.cached_input;
        self.token_output_count = usage.output;
        self.response_token_output_count = metrics.reported_output_tokens;
        self.response_duration_ms = metrics.reported_response_ms;
        self.response_timing_complete = Some(metrics.timing_complete);
        self.file_provider_changed_count = Some(changed_files.try_into()?);
        Ok(())
    }

    /// Decode the scalar heading facts from an exchange_summary row.
    pub(in crate::storage::event_store) fn read(row: &Row<'_>) -> rusqlite::Result<Self> {
        Ok(Self {
            exchange_id: row.get("exchange_id")?,
            exchange_outcome: row
                .get::<_, StateCode<ExchangeOutcome>>("exchange_outcome")?
                .0,
            exchange_elapsed_ms: row.get("exchange_elapsed_ms")?,
            opening_text_end_byte: row.get("opening_text_end_byte")?,
            opening_access_label: row.get("opening_access_label")?,
            thinking_has_detail: row.get("thinking_has_detail")?,
            response_stream_id: row.get("response_stream_id")?,
            response_text_end_byte: row.get("response_text_end_byte")?,
            response_at_ms: row.get("response_at_ms")?,
            response_source_event_id: row.get("response_source_event_id")?,
            response_token_output_count: row.get("response_token_output_count")?,
            response_duration_ms: row.get("response_duration_ms")?,
            response_timing_complete: row.get("response_timing_complete")?,
            tool_count: row.get("tool_count")?,
            tool_success_count: row.get("tool_success_count")?,
            tool_failure_count: row.get("tool_failure_count")?,
            tool_denial_count: row.get("tool_denial_count")?,
            tool_duration_ms: row.get("tool_duration_ms")?,
            token_input_count: row.get("token_input_count")?,
            token_cached_input_count: row.get("token_cached_input_count")?,
            token_output_count: row.get("token_output_count")?,
            credits_used: row.get("credits_used")?,
            file_changed_count: row.get("file_changed_count")?,
            file_added_line_count: row.get("file_added_line_count")?,
            file_deleted_line_count: row.get("file_deleted_line_count")?,
            file_provider_changed_count: row.get("file_provider_changed_count")?,
            file_edits_unavailable_reason: row
                .get::<_, Option<StateCode<EditsUnavailableReason>>>(
                    "file_edits_unavailable_reason",
                )?
                .map(|state| state.0),
            file_edits_diagnostic: row.get("file_edits_diagnostic")?,
            file_checkpoint_before_id: row.get("file_checkpoint_before_id")?,
            file_checkpoint_after_id: row.get("file_checkpoint_after_id")?,
            check_latest_state: row
                .get::<_, Option<StateCode<CheckState>>>("check_latest_state")?
                .map(|state| state.0),
            check_latest_diagnostic: row.get("check_latest_diagnostic")?,
            check_has_detail: row.get("check_has_detail")?,
            check_duration_ms: row.get("check_duration_ms")?,
            check_run_count: row.get("check_run_count")?,
            check_definition_count: row.get("check_definition_count")?,
            check_definition_passed_count: row.get("check_definition_passed_count")?,
            check_case_count: row.get("check_case_count")?,
            check_case_passed_count: row.get("check_case_passed_count")?,
            agent_count: row.get("agent_count")?,
            agent_completed_count: row.get("agent_completed_count")?,
            agent_elapsed_ms: row.get("agent_elapsed_ms")?,
            agent_tool_count: row.get("agent_tool_count")?,
            agent_tool_success_count: row.get("agent_tool_success_count")?,
            agent_tool_denial_count: row.get("agent_tool_denial_count")?,
            agent_tool_duration_ms: row.get("agent_tool_duration_ms")?,
            agent_token_input_count: row.get("agent_token_input_count")?,
            agent_token_cached_input_count: row.get("agent_token_cached_input_count")?,
            agent_token_output_count: row.get("agent_token_output_count")?,
            checklist_id: row.get("checklist_id")?,
            checklist_name: row.get("checklist_name")?,
            checklist_item_count: row.get("checklist_item_count")?,
            checklist_completed_count: row.get("checklist_completed_count")?,
            checklist_superseded_count: row.get("checklist_superseded_count")?,
            timeline_has_notices: row.get("timeline_has_notices")?,
        })
    }

    /// Publish a complete summary or replace it after an addressed late observation.
    pub(in crate::storage::event_store) fn write(&self, transaction: &Connection) -> Result<()> {
        ensure!(
            !transaction.is_autocommit(),
            "summary writes require an owner transaction"
        );
        let (StateCode(state), closed_at): (StateCode<ExchangeState>, Option<i64>) = transaction
            .query_row(
                "SELECT state, closed_at_ms FROM exchange WHERE id = ?1",
                [self.exchange_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?
            .with_context(|| format!("summary exchange {} is missing", self.exchange_id))?;
        ensure!(
            closed_at.is_some() && state == self.exchange_outcome.state(),
            "summary outcome differs from the closed exchange {}",
            self.exchange_id
        );
        ensure!(
            !matches!(
                self.check_latest_state,
                Some(CheckState::Pending | CheckState::Running)
            ),
            "completed exchange summary requires a settled check state"
        );

        // The summary has no inbound references. Publish all fields together.
        transaction.execute(
            "INSERT OR REPLACE INTO exchange_summary (
                exchange_id,
                exchange_outcome,
                exchange_elapsed_ms,
                opening_text_end_byte,
                opening_access_label,
                thinking_has_detail,
                response_stream_id,
                response_text_end_byte,
                response_at_ms,
                response_source_event_id,
                response_token_output_count,
                response_duration_ms,
                response_timing_complete,
                tool_count,
                tool_success_count,
                tool_failure_count,
                tool_denial_count,
                tool_duration_ms,
                token_input_count,
                token_cached_input_count,
                token_output_count,
                credits_used,
                file_changed_count,
                file_added_line_count,
                file_deleted_line_count,
                file_provider_changed_count,
                file_edits_unavailable_reason,
                file_edits_diagnostic,
                file_checkpoint_before_id,
                file_checkpoint_after_id,
                check_latest_state,
                check_latest_diagnostic,
                check_has_detail,
                check_duration_ms,
                check_run_count,
                check_definition_count,
                check_definition_passed_count,
                check_case_count,
                check_case_passed_count,
                agent_count,
                agent_completed_count,
                agent_elapsed_ms,
                agent_tool_count,
                agent_tool_success_count,
                agent_tool_denial_count,
                agent_tool_duration_ms,
                agent_token_input_count,
                agent_token_cached_input_count,
                agent_token_output_count,
                checklist_id,
                checklist_name,
                checklist_item_count,
                checklist_completed_count,
                checklist_superseded_count,
                timeline_has_notices
             ) VALUES (
                :exchange_id,
                :exchange_outcome,
                :exchange_elapsed_ms,
                :opening_text_end_byte,
                :opening_access_label,
                :thinking_has_detail,
                :response_stream_id,
                :response_text_end_byte,
                :response_at_ms,
                :response_source_event_id,
                :response_token_output_count,
                :response_duration_ms,
                :response_timing_complete,
                :tool_count,
                :tool_success_count,
                :tool_failure_count,
                :tool_denial_count,
                :tool_duration_ms,
                :token_input_count,
                :token_cached_input_count,
                :token_output_count,
                :credits_used,
                :file_changed_count,
                :file_added_line_count,
                :file_deleted_line_count,
                :file_provider_changed_count,
                :file_edits_unavailable_reason,
                :file_edits_diagnostic,
                :file_checkpoint_before_id,
                :file_checkpoint_after_id,
                :check_latest_state,
                :check_latest_diagnostic,
                :check_has_detail,
                :check_duration_ms,
                :check_run_count,
                :check_definition_count,
                :check_definition_passed_count,
                :check_case_count,
                :check_case_passed_count,
                :agent_count,
                :agent_completed_count,
                :agent_elapsed_ms,
                :agent_tool_count,
                :agent_tool_success_count,
                :agent_tool_denial_count,
                :agent_tool_duration_ms,
                :agent_token_input_count,
                :agent_token_cached_input_count,
                :agent_token_output_count,
                :checklist_id,
                :checklist_name,
                :checklist_item_count,
                :checklist_completed_count,
                :checklist_superseded_count,
                :timeline_has_notices
             )",
            named_params! {
                ":exchange_id": self.exchange_id,
                ":exchange_outcome": StateCode(self.exchange_outcome),
                ":exchange_elapsed_ms": self.exchange_elapsed_ms,
                ":opening_text_end_byte": self.opening_text_end_byte,
                ":opening_access_label": self.opening_access_label,
                ":thinking_has_detail": self.thinking_has_detail,
                ":response_stream_id": self.response_stream_id,
                ":response_text_end_byte": self.response_text_end_byte,
                ":response_at_ms": self.response_at_ms,
                ":response_source_event_id": self.response_source_event_id,
                ":response_token_output_count": self.response_token_output_count,
                ":response_duration_ms": self.response_duration_ms,
                ":response_timing_complete": self.response_timing_complete,
                ":tool_count": self.tool_count,
                ":tool_success_count": self.tool_success_count,
                ":tool_failure_count": self.tool_failure_count,
                ":tool_denial_count": self.tool_denial_count,
                ":tool_duration_ms": self.tool_duration_ms,
                ":token_input_count": self.token_input_count,
                ":token_cached_input_count": self.token_cached_input_count,
                ":token_output_count": self.token_output_count,
                ":credits_used": self.credits_used,
                ":file_changed_count": self.file_changed_count,
                ":file_added_line_count": self.file_added_line_count,
                ":file_deleted_line_count": self.file_deleted_line_count,
                ":file_provider_changed_count": self.file_provider_changed_count,
                ":file_edits_unavailable_reason": self.file_edits_unavailable_reason.map(StateCode),
                ":file_edits_diagnostic": self.file_edits_diagnostic,
                ":file_checkpoint_before_id": self.file_checkpoint_before_id,
                ":file_checkpoint_after_id": self.file_checkpoint_after_id,
                ":check_latest_state": self.check_latest_state.map(StateCode),
                ":check_latest_diagnostic": self.check_latest_diagnostic,
                ":check_has_detail": self.check_has_detail,
                ":check_duration_ms": self.check_duration_ms,
                ":check_run_count": self.check_run_count,
                ":check_definition_count": self.check_definition_count,
                ":check_definition_passed_count": self.check_definition_passed_count,
                ":check_case_count": self.check_case_count,
                ":check_case_passed_count": self.check_case_passed_count,
                ":agent_count": self.agent_count,
                ":agent_completed_count": self.agent_completed_count,
                ":agent_elapsed_ms": self.agent_elapsed_ms,
                ":agent_tool_count": self.agent_tool_count,
                ":agent_tool_success_count": self.agent_tool_success_count,
                ":agent_tool_denial_count": self.agent_tool_denial_count,
                ":agent_tool_duration_ms": self.agent_tool_duration_ms,
                ":agent_token_input_count": self.agent_token_input_count,
                ":agent_token_cached_input_count": self.agent_token_cached_input_count,
                ":agent_token_output_count": self.agent_token_output_count,
                ":checklist_id": self.checklist_id,
                ":checklist_name": self.checklist_name,
                ":checklist_item_count": self.checklist_item_count,
                ":checklist_completed_count": self.checklist_completed_count,
                ":checklist_superseded_count": self.checklist_superseded_count,
                ":timeline_has_notices": self.timeline_has_notices,
            },
        )?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rusqlite::Connection;

    #[test]
    fn summary_requires_the_closed_exchange_and_preserves_nullable_credits() -> Result<()> {
        #[expect(
            clippy::disallowed_methods,
            reason = "exercise summary writes using a disposable schema"
        )]
        let mut connection = Connection::open_in_memory()?;
        connection.execute_batch(include_str!("../schema_v108.sql"))?;
        let transaction = connection.transaction()?;
        transaction.execute_batch(
            "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
                                   deleted, created_at_ms, updated_at_ms)
             VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 1, 1);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                                   opening_source_event_id)
             VALUES (1, 'source', 1, 1, 0, 1);",
        )?;
        let mut summary = CompletedExchangeSummary::new(1, ExchangeOutcome::Complete);
        assert!(summary.write(&transaction).is_err());
        transaction.execute(
            "UPDATE exchange SET state = 3, closed_at_ms = 5 WHERE id = 1",
            [],
        )?;
        summary.write(&transaction)?;
        let saved = transaction.query_row(
            "SELECT * FROM exchange_summary WHERE exchange_id = 1",
            [],
            CompletedExchangeSummary::read,
        )?;
        assert_eq!(saved, summary);
        summary.credits_used = Some(0);
        summary.write(&transaction)?;
        let saved = transaction.query_row(
            "SELECT * FROM exchange_summary WHERE exchange_id = 1",
            [],
            CompletedExchangeSummary::read,
        )?;
        assert_eq!(saved, summary);
        transaction.commit()?;
        Ok(())
    }
}
