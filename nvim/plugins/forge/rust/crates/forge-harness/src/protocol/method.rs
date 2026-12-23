use serde::Deserialize;

/// Identifies an accepted runtime operation before session state is accessed.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
pub enum RuntimeMethod {
    #[serde(rename = "session.active.command.status.get")]
    SessionCommandStatusGet,
    #[serde(rename = "session.active.input.apply")]
    SessionInputApply,
    #[serde(rename = "session.active.input.get")]
    SessionInputGet,
    #[serde(rename = "session.active.input.operation.get")]
    SessionInputOperationGet,
    #[serde(rename = "session.active.lsp.authorize")]
    SessionLspAuthorize,
    #[serde(rename = "session.active.lsp.respond")]
    SessionLspRespond,
    #[serde(rename = "session.active.lsp.analyze")]
    SessionLspAnalyze,
    #[serde(rename = "session.active.check.list")]
    SessionCheckList,
    #[serde(rename = "session.active.check.delete")]
    SessionCheckDelete,
    #[serde(rename = "session.active.check.ignore.set")]
    SessionCheckIgnoreSet,
    #[serde(rename = "session.active.check.editing.set")]
    SessionCheckEditingSet,
    #[serde(rename = "session.active.tui_test.toggle")]
    SessionTuiTestToggle,
    #[serde(rename = "session.active.check.override")]
    SessionCheckOverride,
    #[serde(rename = "session.active.check.complete")]
    SessionCheckComplete,
    #[serde(rename = "session.active.check.status")]
    SessionCheckStatus,
    #[serde(rename = "session.active.task.get")]
    SessionTaskGet,
    #[serde(rename = "session.active.command.apply")]
    SessionCommandApply,
    #[serde(rename = "session.active.command.operation.get")]
    SessionCommandOperationGet,
    #[serde(rename = "session.active.health.get")]
    SessionHealthGet,
    #[serde(rename = "session.performance.get")]
    SessionPerformanceGet,
    #[serde(rename = "session.active.state.get")]
    SessionStateGet,
    #[serde(rename = "session.list")]
    SessionList,
    #[serde(rename = "session.pin.set")]
    SessionPinSet,
    #[serde(rename = "session.archive.set")]
    SessionArchiveSet,
    #[serde(rename = "host.trace.status")]
    HostTraceStatus,
    #[serde(rename = "host.trace.configure")]
    HostTraceConfigure,
    #[serde(rename = "session.trace.clear")]
    SessionTraceClear,
    #[serde(rename = "session.active.provider.model.list")]
    SessionProviderModelList,
    /// Read usage for the selected session's active provider binding.
    #[serde(rename = "session.active.provider.usage.get")]
    SessionProviderUsageGet,
    /// Read retained token expenditure for the session and its managed children.
    #[serde(rename = "session.usage.tokens.get")]
    SessionUsageTokensGet,
    /// Read live billing for the current binding.
    #[serde(rename = "session.active.usage.billing.get")]
    SessionUsageBillingGet,
    /// Read committed measurements for one session and its managed children.
    #[serde(rename = "session.usage.breakdown.get")]
    SessionUsageBreakdownGet,
    /// Read committed root transcript rows.
    #[serde(rename = "session.transcript.get")]
    SessionTranscriptGet,
    /// Expand one previously addressed saved transcript target.
    #[serde(rename = "session.transcript.detail.get")]
    SessionTranscriptDetailGet,
    /// Read eligible native fork turns.
    #[serde(rename = "session.fork.turn.list")]
    SessionForkTurnList,
    #[serde(rename = "session.active.provider.mock_response")]
    SessionProviderMockResponse,
    #[serde(rename = "session.active.provider.capabilities.get")]
    SessionProviderCapabilitiesGet,
    #[serde(rename = "settings.get")]
    SettingsGet,
    #[serde(rename = "settings.update")]
    SettingsUpdate,
    #[serde(rename = "settings.provider.set")]
    SettingsProviderSet,
    #[serde(rename = "settings.import.preview")]
    SettingsImportPreview,
    #[serde(rename = "settings.import.apply")]
    SettingsImportApply,
    #[serde(rename = "provider.model.jumplist.get")]
    ProviderModelJumplistGet,
    #[serde(rename = "provider.model.jumplist.set")]
    ProviderModelJumplistSet,
    #[serde(rename = "provider.model.pin.list")]
    ProviderModelPinList,
    #[serde(rename = "provider.model.pin.set")]
    ProviderModelPinSet,
    #[serde(rename = "session.active.agent.model.list")]
    SessionAgentModelList,
    #[serde(rename = "session.active.agent.history.list")]
    SessionAgentHistoryList,
    #[serde(rename = "agent.profile.get")]
    AgentProfileGet,
    #[serde(rename = "agent.profile.save")]
    AgentProfileSave,
    #[serde(rename = "permissions.document.open")]
    PermissionsDocumentOpen,
    #[serde(rename = "permissions.document.save")]
    PermissionsDocumentSave,
    #[serde(rename = "session.active.permission.set")]
    SessionPermissionSet,
    #[serde(rename = "session.active.prompt.submit")]
    SessionPromptSubmit,
    /// Recall one authored composer draft across sessions.
    #[serde(rename = "session.prompt.history.recall")]
    SessionPromptHistoryRecall,
    #[serde(rename = "session.active.prompt.history.record")]
    SessionPromptHistoryRecord,
    #[serde(rename = "session.active.plan.accept")]
    SessionPlanAccept,
    /// Inspect whether a specific working review still matches the sources it applies to.
    #[serde(rename = "session.active.plan.freshness")]
    SessionPlanFreshness,
    #[serde(rename = "session.active.plan.entity.rename")]
    SessionPlanEntityRename,
    #[serde(rename = "session.active.plan.test.delete")]
    SessionPlanTestDelete,
    #[serde(rename = "session.active.plan.check.update")]
    SessionPlanCheckUpdate,
    #[serde(rename = "session.active.plan.changes.request")]
    SessionPlanChangesRequest,
    #[serde(rename = "session.active.plan.cancel")]
    SessionPlanCancel,
    #[serde(rename = "session.plan.get")]
    SessionPlanGet,
    #[serde(rename = "session.plan.declaration.get")]
    SessionPlanDeclarationGet,
    #[serde(rename = "session.plan.list")]
    SessionPlanList,
    #[serde(rename = "session.active.question.answer")]
    SessionQuestionAnswer,
    #[serde(rename = "session.active.question.answer_batch")]
    SessionQuestionAnswerBatch,
    #[serde(rename = "session.active.question.skip")]
    SessionQuestionSkip,
    #[serde(rename = "session.active.question.continue")]
    SessionQuestionContinue,
    #[serde(rename = "session.active.goal.set")]
    SessionGoalSet,
    #[serde(rename = "session.active.goal.pause")]
    SessionGoalPause,
    #[serde(rename = "session.active.goal.resume")]
    SessionGoalResume,
    #[serde(rename = "session.active.goal.clear")]
    SessionGoalClear,
    #[serde(rename = "session.exchange.list")]
    SessionExchangeList,
    /// Read the root exchange that a queued user input opened.
    #[serde(rename = "session.exchange.answer.get")]
    SessionExchangeAnswerGet,
    /// List inline discussion links in the supplied source comparison.
    #[serde(rename = "thread.list")]
    ThreadList,
    /// List active review-owned threads.
    #[serde(rename = "review.thread.list")]
    ReviewThreadList,
    /// Update one review-owned thread.
    #[serde(rename = "review.thread.update")]
    ReviewThreadUpdate,
    /// Read display messages from one inline discussion fork.
    #[serde(rename = "thread.exchange.list")]
    ThreadExchangeList,
    /// Render the resident status of a discussion exchange.
    #[serde(rename = "thread.status.get")]
    ThreadStatusGet,
    /// Archive an inline card's session after stopping its matching foreground.
    #[serde(rename = "thread.archive")]
    ThreadArchive,
    /// Restore admitted change requests in one Status comparison.
    #[serde(rename = "status.change.list")]
    StatusChangeList,
    /// Prepare or resume the read-only fork reserved for an opening input.
    #[serde(rename = "thread.open")]
    ThreadOpen,
    #[serde(rename = "session.active.exchange.rollback.prepare")]
    SessionExchangeRollbackPrepare,
    #[serde(rename = "session.active.exchange.rollback.apply")]
    SessionExchangeRollbackApply,
    #[serde(rename = "session.active.exchange.rollback.preview")]
    SessionExchangeRollbackPreview,
    #[serde(rename = "session.active.exchange.recovery")]
    SessionExchangeRecovery,
    #[serde(rename = "session.new")]
    SessionNew,
    #[serde(rename = "session.preview")]
    SessionPreview,
    #[serde(rename = "session.resume")]
    SessionResume,
    #[serde(rename = "session.active.rename")]
    SessionRename,
    #[serde(rename = "session.active.configure")]
    SessionConfigure,
    #[serde(rename = "session.active.compact")]
    SessionCompact,
    #[serde(rename = "session.delete")]
    SessionDelete,
    /// Unload the selected session after collecting its active work.
    #[serde(rename = "session.active.stop")]
    SessionStop,
    #[serde(rename = "session.fork")]
    SessionFork,
    #[serde(rename = "host.shutdown")]
    HostShutdown,
    #[serde(rename = "session.active.turn.cancel")]
    SessionTurnCancel,
    #[serde(rename = "session.active.turn.interrupt")]
    SessionTurnInterrupt,
    #[serde(rename = "session.active.turn.steer")]
    SessionTurnSteer,
    #[serde(rename = "session.active.approval.resolve")]
    SessionApprovalResolve,
    #[serde(rename = "session.active.provider.skill.list")]
    SessionProviderSkillList,
    #[serde(rename = "session.active.provider.instructions.list")]
    SessionProviderInstructionsList,
    #[serde(rename = "session.active.provider.instructions.set")]
    SessionProviderInstructionsSet,
    #[serde(rename = "settings.skill.set_enabled")]
    SettingsSkillSetEnabled,
    #[serde(rename = "session.active.provider.mcp.list")]
    SessionProviderMcpList,
    /// Inspect an active session's context and retained observation metadata.
    #[serde(rename = "session.active.provider.context.get")]
    SessionProviderContextGet,
    #[serde(rename = "settings.mcp.set_enabled")]
    SettingsMcpSetEnabled,
}

impl RuntimeMethod {
    /// Decode an exact wire name and return a fixed rejection message.
    pub fn decode(method: &str) -> crate::error::Result<Self> {
        if matches!(
            method,
            "session.plan.acceptance.begin" | "session.plan.acceptance.cancel"
        ) {
            crate::error::bail!("unsupported runtime method: retired plan acceptance lifecycle");
        }
        if method == "session.approval.continue" {
            crate::error::bail!(
                "unsupported runtime method: approval timeout feedback is owned internally"
            );
        }
        if method == "session.turn.restart" {
            crate::error::bail!(
                "unsupported runtime method: restart is owned by configuration transitions"
            );
        }
        if matches!(
            method,
            "session.question.ask" | "session.check.run" | "session.check.cancel"
        ) {
            crate::error::bail!(
                "unsupported runtime method: use input submission, check tools, or exchange cancellation"
            );
        }
        Self::deserialize(serde::de::value::StrDeserializer::<serde::de::value::Error>::new(method))
            .map_err(|_| crate::error::HarnessError::Rejected("unknown runtime method".to_owned()))
    }

    /// Identifies explicit workflow operations whose outcome may settle the selected task.
    pub fn settles_task(self) -> bool {
        matches!(
            self,
            Self::SessionCommandApply
                | Self::SessionPromptSubmit
                | Self::SessionCheckComplete
                | Self::SessionPlanAccept
                | Self::SessionPlanChangesRequest
                | Self::SessionQuestionAnswerBatch
                | Self::SessionQuestionAnswer
                | Self::SessionQuestionSkip
                | Self::SessionQuestionContinue
                | Self::SessionGoalSet
                | Self::SessionGoalPause
                | Self::SessionGoalResume
                | Self::SessionGoalClear
                | Self::SessionTurnCancel
        )
    }

    /// Return whether dispatch must await provider-fork readiness.
    pub fn requires_provider_fork(self) -> bool {
        matches!(
            self,
            Self::SessionPromptSubmit | Self::SessionCheckComplete | Self::SessionQuestionContinue
        )
    }

    /// Select methods that must retain transport order within a session.
    pub fn requires_ordered_preparation(self, method: &str) -> bool {
        forge_protocol::contract::method_policy(method).is_some_and(|policy| {
            policy.recovery == forge_protocol::method_policy::Recovery::SessionCommand
        }) || self.requires_provider_fork()
            || matches!(
                self,
                Self::SessionCommandApply
                    | Self::SessionPermissionSet
                    | Self::SessionCompact
                    | Self::SessionCheckEditingSet
                    | Self::SessionTuiTestToggle
                    | Self::SessionCheckOverride
                    | Self::SessionExchangeRollbackPrepare
                    | Self::SessionExchangeRecovery
            )
    }

}
