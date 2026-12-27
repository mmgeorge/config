//! Scalar display facts published with a settled exchange.

use crate::Result;
use crate::{checkpoint::EditsSummary, identity::row_id};
use forge_exchange::{Exchange, ToolCounter, checks::heading::CheckRunHeading, node::ExchangeNode, question::QuestionCounts};
use crate::ensure;
use rusqlite::{Connection, Row, named_params};
use serde::{Deserialize, Serialize};

use crate::state_code::{StateCode, StoredState, UnknownStateCodeError};
use forge_checks::CheckState;
use forge_exchange::{ExchangeOutcome, agent::AgentTotals};

/// Identify why the transcript could not display the saved edits.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum EditsUnavailableReason {
    InvalidPatch,
    InvalidDisplaySource,
    MissingClosingCheckpoint,
}

impl StoredState for EditsUnavailableReason {
    fn storage_code(self) -> i64 {
        match self {
            Self::InvalidPatch => 0,
            Self::InvalidDisplaySource => 1,
            Self::MissingClosingCheckpoint => 2,
        }
    }

    fn decode_storage_code(code: i64) -> Result<Self, UnknownStateCodeError> {
        match code {
            0 => Ok(Self::InvalidPatch),
            1 => Ok(Self::InvalidDisplaySource),
            2 => Ok(Self::MissingClosingCheckpoint),
            _ => Err(UnknownStateCodeError::new("EditsUnavailableReason", code)),
        }
    }
}

/// Store width-independent headings and references for a completed exchange.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CompletedExchangeSummary {
    pub exchange_id: i64,
    pub exchange_outcome: ExchangeOutcome,
    pub exchange_elapsed_ms: Option<u64>,

    pub opening_text_end_byte: Option<u64>,
    pub(crate) opening_access_label: Option<String>,

    pub thinking_has_detail: bool,

    pub response_stream_id: Option<String>,
    pub response_text_end_byte: Option<u64>,
    pub response_at_ms: Option<i64>,
    /// Output from the normally completed turns covered by the model-active estimate.
    pub response_token_output_count: Option<u64>,
    pub estimated_model_active_ms: u64,

    pub tool_count: u64,
    pub tool_success_count: u64,
    pub tool_denial_count: u64,
    pub tool_duration_ms: Option<u64>,

    pub token_input_count: Option<u64>,
    pub token_cached_input_count: Option<u64>,
    /// Output across the exchange's admitted turns, including continuations.
    pub token_output_count: Option<u64>,

    pub file_changed_count: Option<u64>,
    pub file_added_line_count: Option<u64>,
    pub file_deleted_line_count: Option<u64>,
    /// Verified net changes. An absent count distinguishes older history from zero.
    pub edit_file_count: Option<u64>,
    pub edit_added_line_count: Option<u64>,
    pub edit_deleted_line_count: Option<u64>,
    /// Digest of the immutable net patch and its file identities.
    pub edit_object_id: Option<String>,
    /// Comparison with the closing checkpoint, absent for unmeasured exchanges.
    pub edit_comparison: Option<String>,
    pub file_edits_unavailable_reason: Option<EditsUnavailableReason>,
    pub file_edits_diagnostic: Option<String>,
    pub file_checkpoint_before_id: Option<String>,
    pub file_checkpoint_after_id: Option<String>,

    pub check_latest_state: Option<CheckState>,
    pub check_latest_diagnostic: Option<String>,
    pub check_has_detail: bool,
    pub check_duration_ms: Option<u64>,
    pub check_run_count: u64,
    pub check_definition_count: u64,
    pub check_definition_passed_count: u64,
    pub check_case_count: u64,
    pub check_case_passed_count: u64,

    /// Exclusive measurements across provider-owned children.
    pub agent_totals: AgentTotals,

    pub response_text: Option<String>,
    pub agent_closed_count: Option<u64>,
    pub agent_incomplete_count: Option<u64>,
    pub agent_revision: u64,
    pub has_plan_edits: bool,
    pub question_answered_count: u64,
    pub question_pending_count: u64,
    pub question_withdrawn_count: u64,
    pub question_moved_count: u64,

    /// Context before the exchange's first measured turn.
    pub context_before: Option<u64>,
    /// Context after the exchange's last measured turn.
    pub context_after: Option<u64>,
}

impl CompletedExchangeSummary {
    /// Start a settled summary with absent display sections.
    pub fn new(exchange_id: i64, exchange_outcome: ExchangeOutcome) -> Self {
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
            response_token_output_count: None,
            estimated_model_active_ms: 0,
            tool_count: 0,
            tool_success_count: 0,
            tool_denial_count: 0,
            tool_duration_ms: None,
            token_input_count: None,
            token_cached_input_count: None,
            token_output_count: None,
            file_changed_count: None,
            file_added_line_count: None,
            file_deleted_line_count: None,
            edit_file_count: None,
            edit_added_line_count: None,
            edit_deleted_line_count: None,
            edit_object_id: None,
            edit_comparison: None,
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
            agent_totals: AgentTotals::default(),
            response_text: None,
            agent_closed_count: None,
            agent_incomplete_count: None,
            agent_revision: 0,
            has_plan_edits: false,
            question_answered_count: 0,
            question_pending_count: 0,
            question_withdrawn_count: 0,
            question_moved_count: 0,
            context_before: None,
            context_after: None,
        }
    }

    /// Decode the scalar heading facts from an exchange_summary row.
    pub fn read(row: &Row<'_>) -> rusqlite::Result<Self> {
        Self::read_heading(row, row.get("response_text")?)
    }

    /// Decode the settled heading while leaving response bytes with their scoped body reader.
    pub(crate) fn read_heading(
        row: &Row<'_>,
        response_text: Option<String>,
    ) -> rusqlite::Result<Self> {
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
            response_token_output_count: row.get("response_token_output_count")?,
            estimated_model_active_ms: row.get("estimated_model_active_ms")?,
            tool_count: row.get("tool_count")?,
            tool_success_count: row.get("tool_success_count")?,
            tool_denial_count: row.get("tool_denial_count")?,
            tool_duration_ms: row.get("tool_duration_ms")?,
            token_input_count: row.get("token_input_count")?,
            token_cached_input_count: row.get("token_cached_input_count")?,
            token_output_count: row.get("token_output_count")?,
            file_changed_count: row.get("file_changed_count")?,
            file_added_line_count: row.get("file_added_line_count")?,
            file_deleted_line_count: row.get("file_deleted_line_count")?,
            edit_file_count: row.get("edit_file_count")?,
            edit_added_line_count: row.get("edit_added_line_count")?,
            edit_deleted_line_count: row.get("edit_deleted_line_count")?,
            edit_object_id: row.get("edit_object_id")?,
            edit_comparison: row.get("edit_comparison")?,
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
            agent_totals: AgentTotals {
                agent_completed_count: row.get("agent_completed_count")?,
                agent_failed_count: row.get("agent_failed_count")?,
                agent_cancelled_count: row.get("agent_cancelled_count")?,
                agent_interrupted_count: row.get("agent_interrupted_count")?,
                agent_elapsed_ms: row.get("agent_elapsed_ms")?,
                agent_tool_count: row.get("agent_tool_count")?,
                agent_tool_success_count: row.get("agent_tool_success_count")?,
                agent_tool_denial_count: row.get("agent_tool_denial_count")?,
                agent_tool_duration_ms: row.get("agent_tool_duration_ms")?,
                agent_token_input_count: row.get("agent_token_input_count")?,
                agent_token_cached_input_count: row.get("agent_token_cached_input_count")?,
                agent_token_output_count: row.get("agent_token_output_count")?,
                agent_file_changed_count: row.get("agent_file_changed_count")?,
            },
            response_text,
            agent_closed_count: row.get("agent_closed_count")?,
            agent_incomplete_count: row.get("agent_incomplete_count")?,
            agent_revision: row.get("agent_revision")?,
            has_plan_edits: row.get("has_plan_edits")?,
            question_answered_count: row.get("question_answered_count")?,
            question_pending_count: row.get("question_pending_count")?,
            question_withdrawn_count: row.get("question_withdrawn_count")?,
            question_moved_count: row.get("question_moved_count")?,
            context_before: row.get("context_before")?,
            context_after: row.get("context_after")?,
        })
    }

    /// Publish a summary prepared by the exchange owner at the terminal boundary.
    ///
    /// The caller verifies closure and commits the terminal state and summary in
    /// the same transaction. Checkpoint and outcome fields live on the exchange.
    /// Publish the question counts captured at the same terminal boundary.
    pub fn write_row(&self, transaction: &Connection) -> Result<()> {
        ensure!(
            !transaction.is_autocommit(),
            "summary writes require an owner transaction"
        );
        ensure!(
            !matches!(
                self.check_latest_state,
                Some(CheckState::Pending | CheckState::Running)
            ),
            "completed exchange summary requires a settled check state"
        );

        if self.exchange_outcome == ExchangeOutcome::Interrupted {
            return Ok(());
        }
        ensure!(
            self.response_stream_id.is_some() == self.response_text.is_some(),
            "selected response requires its retained body"
        );

        // Publish the final facts on the placeholder reserved at admission.
        let changed = transaction.execute(
            "UPDATE exchange_summary SET
                exchange_elapsed_ms = :exchange_elapsed_ms,
                opening_text_end_byte = :opening_text_end_byte,
                opening_access_label = :opening_access_label,
                thinking_has_detail = :thinking_has_detail,
                response_stream_id = :response_stream_id,
                response_text_end_byte = :response_text_end_byte,
                response_at_ms = :response_at_ms,
                response_token_output_count = :response_token_output_count,
                estimated_model_active_ms = :estimated_model_active_ms,
                tool_count = :tool_count,
                tool_success_count = :tool_success_count,
                tool_denial_count = :tool_denial_count,
                tool_duration_ms = :tool_duration_ms,
                token_input_count = :token_input_count,
                token_cached_input_count = :token_cached_input_count,
                token_output_count = :token_output_count,
                file_changed_count = :file_changed_count,
                file_added_line_count = :file_added_line_count,
                file_deleted_line_count = :file_deleted_line_count,
                edit_file_count = :edit_file_count,
                edit_added_line_count = :edit_added_line_count,
                edit_deleted_line_count = :edit_deleted_line_count,
                edit_object_id = :edit_object_id,
                edit_comparison = :edit_comparison,
                file_edits_unavailable_reason = :file_edits_unavailable_reason,
                file_edits_diagnostic = :file_edits_diagnostic,
                check_latest_state = :check_latest_state,
                check_latest_diagnostic = :check_latest_diagnostic,
                check_has_detail = :check_has_detail,
                check_duration_ms = :check_duration_ms,
                check_run_count = :check_run_count,
                check_definition_count = :check_definition_count,
                check_definition_passed_count = :check_definition_passed_count,
                check_case_count = :check_case_count,
                check_case_passed_count = :check_case_passed_count,
                agent_completed_count = :agent_completed_count,
                agent_failed_count = :agent_failed_count,
                agent_cancelled_count = :agent_cancelled_count,
                agent_interrupted_count = :agent_interrupted_count,
                agent_elapsed_ms = :agent_elapsed_ms,
                agent_tool_count = :agent_tool_count,
                agent_tool_success_count = :agent_tool_success_count,
                agent_tool_denial_count = :agent_tool_denial_count,
                agent_tool_duration_ms = :agent_tool_duration_ms,
                agent_token_input_count = :agent_token_input_count,
                agent_token_cached_input_count = :agent_token_cached_input_count,
                agent_token_output_count = :agent_token_output_count,
                agent_file_changed_count = :agent_file_changed_count,
                response_text = :response_text,
                agent_closed_count = :agent_closed_count,
                agent_incomplete_count = :agent_incomplete_count,
                agent_revision = :agent_revision,
                has_plan_edits = :has_plan_edits,
                question_answered_count = :question_answered_count,
                question_pending_count = :question_pending_count,
                question_withdrawn_count = :question_withdrawn_count,
                question_moved_count = :question_moved_count,
                context_before = :context_before,
                context_after = :context_after
             WHERE exchange_id = :exchange_id",
            named_params! {
                ":exchange_id": self.exchange_id,
                ":exchange_elapsed_ms": self.exchange_elapsed_ms,
                ":opening_text_end_byte": self.opening_text_end_byte,
                ":opening_access_label": self.opening_access_label,
                ":thinking_has_detail": self.thinking_has_detail,
                ":response_stream_id": self.response_stream_id,
                ":response_text_end_byte": self.response_text_end_byte,
                ":response_at_ms": self.response_at_ms,
                ":response_token_output_count": self.response_token_output_count,
                ":estimated_model_active_ms": self.estimated_model_active_ms,
                ":tool_count": self.tool_count,
                ":tool_success_count": self.tool_success_count,
                ":tool_denial_count": self.tool_denial_count,
                ":tool_duration_ms": self.tool_duration_ms,
                ":token_input_count": self.token_input_count,
                ":token_cached_input_count": self.token_cached_input_count,
                ":token_output_count": self.token_output_count,
                ":file_changed_count": self.file_changed_count,
                ":file_added_line_count": self.file_added_line_count,
                ":file_deleted_line_count": self.file_deleted_line_count,
                ":edit_file_count": self.edit_file_count,
                ":edit_added_line_count": self.edit_added_line_count,
                ":edit_deleted_line_count": self.edit_deleted_line_count,
                ":edit_object_id": self.edit_object_id,
                ":edit_comparison": self.edit_comparison,
                ":file_edits_unavailable_reason": self.file_edits_unavailable_reason.map(StateCode),
                ":file_edits_diagnostic": self.file_edits_diagnostic,
                ":check_latest_state": self.check_latest_state.map(StateCode),
                ":check_latest_diagnostic": self.check_latest_diagnostic,
                ":check_has_detail": self.check_has_detail,
                ":check_duration_ms": self.check_duration_ms,
                ":check_run_count": self.check_run_count,
                ":check_definition_count": self.check_definition_count,
                ":check_definition_passed_count": self.check_definition_passed_count,
                ":check_case_count": self.check_case_count,
                ":check_case_passed_count": self.check_case_passed_count,
                ":agent_completed_count": self.agent_totals.agent_completed_count,
                ":agent_failed_count": self.agent_totals.agent_failed_count,
                ":agent_cancelled_count": self.agent_totals.agent_cancelled_count,
                ":agent_interrupted_count": self.agent_totals.agent_interrupted_count,
                ":agent_elapsed_ms": self.agent_totals.agent_elapsed_ms,
                ":agent_tool_count": self.agent_totals.agent_tool_count,
                ":agent_tool_success_count": self.agent_totals.agent_tool_success_count,
                ":agent_tool_denial_count": self.agent_totals.agent_tool_denial_count,
                ":agent_tool_duration_ms": self.agent_totals.agent_tool_duration_ms,
                ":agent_token_input_count": self.agent_totals.agent_token_input_count,
                ":agent_token_cached_input_count": self.agent_totals.agent_token_cached_input_count,
                ":agent_token_output_count": self.agent_totals.agent_token_output_count,
                ":agent_file_changed_count": self.agent_totals.agent_file_changed_count,
                ":response_text": self.response_text,
                ":agent_closed_count": self.agent_closed_count,
                ":agent_incomplete_count": self.agent_incomplete_count,
                ":agent_revision": self.agent_revision,
                ":has_plan_edits": self.has_plan_edits,
                ":question_answered_count": self.question_answered_count,
                ":question_pending_count": self.question_pending_count,
                ":question_withdrawn_count": self.question_withdrawn_count,
                ":question_moved_count": self.question_moved_count,
                ":context_before": self.context_before,
                ":context_after": self.context_after,
            },
        )?;
        ensure!(
            changed == 1,
            "settlement is missing its reserved exchange summary"
        );
        if let (Some(stream), Some(text)) = (&self.response_stream_id, &self.response_text) {
            let moved = transaction.execute(
                "UPDATE exchange_text SET body = NULL WHERE exchange_id = ?1 AND stream_id = ?2
                   AND (body IS NULL OR body = ?3)",
                rusqlite::params![self.exchange_id, stream, text],
            )?;
            ensure!(moved == 1, "selected response lost its owning message body");
        }
        Ok(())
    }

    pub(super) fn measure(&mut self, exchange: &Exchange) -> Result<()> {
        ensure!(
            row_id(&exchange.id)? == self.exchange_id,
            "summary measurements belong to a different exchange"
        );
        let ToolCounter {
            total,
            completed,
            running: _,
            failed: _,
            denied,
        } = exchange.tool_counter;
        let display_at_ms = exchange.completed_at_ms().unwrap_or(exchange.created_at_ms);
        let elapsed_ms = exchange.elapsed(display_at_ms);
        let usage = exchange.heading_usage();

        self.exchange_elapsed_ms = Some(elapsed_ms);
        self.tool_count = total.try_into()?;
        self.tool_success_count = completed.try_into()?;
        self.tool_denial_count = denied.try_into()?;
        self.tool_duration_ms = exchange.tool_duration(display_at_ms);
        self.token_input_count = usage.input;
        self.token_cached_input_count = usage.cached_input;
        self.token_output_count = usage.output;
        Ok(())
    }

    pub(super) fn count_questions(
        &mut self,
        connection: &Connection,
        questions: Option<QuestionCounts>,
    ) -> Result<()> {
        let questions = match questions {
            Some(questions) => questions,
            None => crate::question::display::counts(connection, self.exchange_id)?,
        };
        self.question_pending_count = questions.pending;
        self.question_answered_count = questions.answered;
        self.question_withdrawn_count = questions.withdrawn;
        self.question_moved_count = questions.moved;
        Ok(())
    }

    pub(super) fn record_edits(&mut self, exchange: &Exchange, edits: Option<EditsSummary>) -> Result<()> {
        if let Some(edits) = exchange.metrics.edit_view() {
            use forge_exchange::change::replay::EditComparison;

            self.edit_file_count = Some(edits.stats.file_count.try_into()?);
            self.edit_added_line_count = Some(edits.stats.additions.try_into()?);
            self.edit_deleted_line_count = Some(edits.stats.deletions.try_into()?);
            self.edit_object_id.clone_from(&edits.object_id);
            let comparison = match edits.comparison {
                EditComparison::Matches => "matches",
                EditComparison::Differs => "differs",
                EditComparison::Incomplete | EditComparison::Pending => "incomplete",
            };
            self.edit_comparison = Some(comparison.to_owned());
        }
        self.has_plan_edits = exchange.metrics.agent_has_plan_edits
            || forge_exchange::change::has_authoring_changes(exchange);
        let Some(edits) = edits else {
            return Ok(());
        };
        match edits {
            EditsSummary::Compared {
                files,
                additions,
                deletions,
            } => {
                self.file_changed_count = Some(files.try_into()?);
                self.file_added_line_count = Some(additions.try_into()?);
                self.file_deleted_line_count = Some(deletions.try_into()?);
            }
            EditsSummary::Unavailable { kind, reason } => {
                self.file_edits_unavailable_reason = Some(kind);
                self.file_edits_diagnostic = Some(reason);
            }
        }
        Ok(())
    }

    pub(super) fn record_model_usage(&mut self, exchange: &Exchange) {
        if let Some(totals) = &exchange.metrics.agent_totals {
            self.agent_totals.clone_from(totals);
        }
        self.agent_closed_count = exchange.metrics.agent_closed_count;
        self.agent_incomplete_count = exchange.metrics.agent_incomplete_count;
        self.agent_revision = exchange.metrics.agent_revision;
        (self.context_before, self.context_after) = exchange.context_endpoints();
        let (tokens, duration) = exchange.model_throughput_measurement();
        self.response_token_output_count = tokens;
        self.estimated_model_active_ms = duration;
    }

    pub(super) fn record_messages(&mut self, exchange: &Exchange) -> Result<()> {
        self.opening_access_label = exchange.opening_access_label.clone();
        self.opening_text_end_byte = Some(exchange.prompt.len().try_into()?);
        if let Some((body, displayed_at)) = crate::message::response_range(exchange) {
            self.response_stream_id = Some(body.stream_id);
            self.response_text_end_byte = Some(body.end_byte.try_into()?);
            self.response_at_ms = Some(displayed_at);
        }
        let response_id = exchange.response().map(|(node, message)| {
            if self.response_stream_id.is_some() {
                self.response_text = Some(message.text().to_owned());
            }
            node.id()
        });
        self.thinking_has_detail = exchange.tools().next().is_some()
            || exchange.node_list.iter().any(|node| {
                matches!(
                    node,
                    ExchangeNode::InstructionRead { .. }
                        | ExchangeNode::AgentInteraction { .. }
                        | ExchangeNode::ExchangeInput { .. }
                        | ExchangeNode::Compaction { .. }
                ) || (response_id != Some(node.id())
                    && exchange.displays_node(node)
                    && exchange.message_for_node(node).is_some_and(|message| {
                        message.kind().is_assistant_prose() && message.has_visible_text
                    }))
            });
        Ok(())
    }

    pub(super) fn record_checks(&mut self, headings: &[CheckRunHeading]) {
        let Some(group) = CheckRunHeading::settled(headings) else {
            return;
        };
        self.check_latest_state = Some(group.state);
        self.check_latest_diagnostic = group.diagnostic;
        self.check_has_detail = group.has_details;
        self.check_duration_ms = Some(group.duration_ms);
        self.check_run_count = group.run_count;
        (
            self.check_definition_passed_count,
            self.check_definition_count,
        ) = group.definitions;
        (self.check_case_passed_count, self.check_case_count) = group.cases;
    }
}
