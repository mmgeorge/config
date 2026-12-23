//! Exclusive ownership of the foreground record through settlement.

use crate::error::Result;
use crate::session::planning::PlanRecord;
use crate::session::provider::{
    HarnessEvent, PromptMode, ProviderRequest, events::InputPresentation,
};
use crate::session::state::{
    AppliedProviderEvent, AppliedQuestionEffect, CommittedPlanSubmission, ExchangeRuntime,
    ExecutionControlEvidence, ExecutionControlStage, FinalCheckpointCommit, FinalCheckpointResult,
    ForegroundAction, ForegroundAdmission, ForegroundFinalization, PlanQuestionResult,
    PlanSubmissionResult, SessionState, StagedHostCompletion,
};
use crate::session::updates::stream::TimelinePatch;
use crate::session::{Exchange, ExchangeCollection, ExchangeNode, ExchangeOutcome, RunningTurn};
use forge_protocol::message::SessionEvent;
use std::sync::Arc;

use forge_provider_api::{InvocationScope, ThreadId};

/// Own one admitted foreground exchange through its close or transfer to the waiting slot.
pub(crate) struct ActiveExchange {
    record: Exchange,
}

impl ActiveExchange {
    pub(crate) fn new(record: Exchange) -> Self {
        Self { record }
    }

    pub(crate) fn record(&self) -> &Exchange {
        &self.record
    }

    pub(crate) fn into_record(self) -> Exchange {
        self.record
    }

    pub(crate) fn running_turn(
        &mut self,
        scope: &InvocationScope,
        thread: &ThreadId,
    ) -> Option<RunningTurn<'_>> {
        RunningTurn::current(&mut self.record, scope, thread)
    }

    pub(crate) fn request_cancellation(&mut self) {
        self.record.cancellation_requested = true;
    }

    pub(crate) fn collect(&mut self, collection: ExchangeCollection) -> bool {
        if self.record.is_finished() {
            return false;
        }
        self.record.collection = Some(collection);
        true
    }

    pub(crate) fn restore_question_state(&mut self, owner: &Exchange) {
        self.record.set_elicitation(owner.elicitation().cloned());
        self.record.set_awaiting_input(owner.awaiting_input());
    }

    pub(crate) fn update_question_waits(
        &mut self,
        awaited: &std::collections::BTreeSet<String>,
        now_ms: i64,
    ) -> Result<bool> {
        self.record
            .commit_question_waits(awaited, now_ms, |_, _, _, _| Ok(()))
    }

    pub(crate) fn retract(
        &mut self,
        store: &mut crate::history::SqliteStore,
        now_ms: i64,
    ) -> Result<()> {
        store.retract_resident_exchange(&mut self.record, now_ms, &[])
    }

    pub(crate) fn prepare_failure(&mut self, error: Option<String>) {
        self.record.set_awaiting_input(false);
        self.record.finalization_error = error;
    }

    pub(crate) fn set_finalization_error(&mut self, diagnostic: String) {
        self.record.finalization_error = Some(diagnostic);
    }

    pub(crate) fn append_checkpoint_diagnostic(&mut self, diagnostic: String) {
        match &mut self.record.finalization_error {
            Some(original) => {
                original.push('\n');
                original.push_str(&diagnostic);
            }
            None => self.record.finalization_error = Some(diagnostic),
        }
    }

    pub(crate) fn record_attributed_diff(&mut self, diff: Option<String>) {
        self.record.attributed_diff_text = diff;
        self.record.attributed_matches_checkpoint = false;
    }

    pub(crate) fn commit_owned_final_checkpoint(
        &mut self,
        session_state: &mut SessionState,
        captured: FinalCheckpointResult,
        outcome: ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
        phase: Option<&crate::session::tasks::PreparedPhaseClose>,
    ) -> Result<FinalCheckpointCommit> {
        session_state.commit_final_checkpoint_as(
            &mut self.record,
            captured,
            outcome,
            Some(events),
            phase,
        )
    }

    pub(crate) fn commit_live_file_change(
        &mut self,
        session_state: &mut SessionState,
        change: &crate::session::tools::lsp::HostFileChange,
        id: crate::session::provider::session_execution::HostEffectId,
        settlement: &Arc<crate::session::provider::session_execution::SettlementCell>,
    ) -> Result<()> {
        session_state.commit_host_file_change(&mut self.record, change, id, Some(settlement), false)
    }

    /// Preserve totals when finalizing a retained exchange with historical child records.
    pub(crate) fn prepare_agent_totals(&mut self, session_state: &SessionState) -> Result<()> {
        session_state.prepare_agent_totals(&mut self.record)
    }

    pub(crate) fn commit_finish(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
        commit: impl FnOnce(&Exchange) -> Result<()>,
    ) -> Result<()> {
        self.record.commit_finish(outcome, now_ms, commit)
    }

    pub(crate) fn begin_finalization(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        Ok(self.record.begin_finalization(outcome, now_ms)?)
    }

    pub(crate) fn settle_running_turns(
        &mut self,
        outcome: ExchangeOutcome,
        now_ms: i64,
    ) -> crate::error::Result<()> {
        Ok(self.record.settle_running_turns(outcome, now_ms)?)
    }

    pub(crate) fn append_content_node(&mut self, node: ExchangeNode) {
        self.record.append_content_node(node)
    }

    pub(crate) fn append_projected_plan_event(
        &mut self,
        event: std::sync::Arc<crate::session::planning::ExchangePlanEvent>,
    ) {
        self.record.append_projected_plan_event(event)
    }

    pub(crate) fn finish_initial_checkpoint(
        &mut self,
        session_state: &mut SessionState,
        runtime: &mut ExchangeRuntime,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<()> {
        session_state.finish_initial_checkpoint(runtime, &mut self.record, result)
    }

    pub(crate) fn apply_provider_event(
        &mut self,
        session_state: &mut SessionState,
        runtime: &mut ExchangeRuntime,
        observation: HarnessEvent,
        _events: &mut Vec<SessionEvent>,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &[String],
    ) -> Result<AppliedProviderEvent> {
        session_state.apply_provider_event(
            runtime,
            &mut self.record,
            observation,
            _events,
            receipt,
            pending_message_ids,
        )
    }

    pub(crate) fn apply_input_acceptance(
        &mut self,
        session_state: &mut SessionState,
        runtime: &mut ExchangeRuntime,
        scope: &crate::session::provider::InvocationScope,
        receipt: &Arc<crate::session::provider::submission::Submission>,
        acknowledgement: &InputPresentation,
    ) -> Result<AppliedProviderEvent> {
        session_state.apply_input_acceptance(
            runtime,
            &mut self.record,
            scope,
            receipt,
            acknowledgement,
        )
    }

    pub(crate) fn present_clock_stop(
        &mut self,
        session_state: &mut SessionState,
    ) -> Result<TimelinePatch> {
        session_state.present_clock_stop(&mut self.record)
    }

    pub(crate) fn apply_owned_question_effect(
        &mut self,
        session_state: &mut SessionState,
        staged: &mut StagedHostCompletion,
    ) -> Result<Option<AppliedQuestionEffect>> {
        session_state.apply_owned_question_effect(&mut self.record, staged)
    }

    pub(crate) fn stage_host_completion(
        &mut self,
        session_state: &mut SessionState,
        output: crate::session::provider::ProviderCompletion,
        mode: PromptMode,
    ) -> Result<Box<StagedHostCompletion>> {
        session_state.stage_host_completion(&mut self.record, output, mode)
    }

    pub(crate) fn commit_plan_submission(
        &mut self,
        session_state: &mut SessionState,
        scope: &crate::session::provider::InvocationScope,
        current: &mut PlanRecord,
        permit: &crate::session::tasks::TaskPermit,
        entry_id: Option<&crate::session::tasks::TaskInputId>,
        result: PlanSubmissionResult,
    ) -> Result<CommittedPlanSubmission> {
        session_state.commit_plan_submission(
            &mut self.record,
            scope,
            current,
            permit,
            entry_id,
            result,
        )
    }

    pub(crate) fn commit_plan_question(
        &mut self,
        session_state: &mut SessionState,
        current: &mut PlanRecord,
        permit: &crate::session::tasks::TaskPermit,
        entry_id: Option<&crate::session::tasks::TaskInputId>,
        result: PlanQuestionResult,
    ) -> Result<Vec<SessionEvent>> {
        session_state.commit_plan_question(&mut self.record, current, permit, entry_id, result)
    }

    pub(crate) fn finish_failed_exchange(
        &mut self,
        session_state: &mut SessionState,
        outcome: ExchangeOutcome,
    ) -> Result<()> {
        session_state.finish_failed_exchange(&mut self.record, outcome)
    }

    pub(crate) fn prepare_owned_clarification(
        &mut self,
        session_state: &mut SessionState,
        previous: &ProviderRequest,
        admission: &mut ForegroundAdmission,
    ) -> Result<Option<(ProviderRequest, Vec<SessionEvent>)>> {
        session_state.prepare_owned_clarification(&mut self.record, previous, admission)
    }

    pub(crate) fn effects_delivered(
        &mut self,
        session_state: &mut SessionState,
        finalization: &mut ForegroundFinalization,
        runtime: &mut ExchangeRuntime,
        outcome: crate::session::ExchangeOutcome,
        delivered_question_replies: &[forge_provider_api::QuestionReply],
    ) -> Result<ForegroundAction> {
        finalization.effects_delivered(
            session_state,
            runtime,
            &mut self.record,
            outcome,
            delivered_question_replies,
        )
    }

    pub(crate) fn initial_checkpoint_completed(
        &mut self,
        session_state: &mut SessionState,
        finalization: &mut ForegroundFinalization,
        runtime: &mut ExchangeRuntime,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<ForegroundAction> {
        finalization.initial_checkpoint_completed(session_state, runtime, &mut self.record, result)
    }

    pub(crate) fn checkpoint_completed(
        &mut self,
        session_state: &mut SessionState,
        finalization: &mut ForegroundFinalization,
        result: Result<FinalCheckpointResult>,
    ) -> Result<ForegroundAction> {
        finalization.checkpoint_completed(session_state, &mut self.record, result)
    }

    pub(crate) fn commit_final_checkpoint(
        &mut self,
        session_state: &mut SessionState,
        captured: FinalCheckpointResult,
    ) -> Result<FinalCheckpointCommit> {
        session_state.commit_final_checkpoint(&mut self.record, captured)
    }

    pub(crate) fn apply_execution_control(
        &mut self,
        session_state: &mut SessionState,
        evidence: ExecutionControlEvidence,
    ) -> Result<ExecutionControlStage> {
        session_state.apply_execution_control(evidence, &mut self.record)
    }
}
