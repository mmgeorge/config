use serde::Deserialize;

/// Identifies an accepted runtime operation before session state is accessed.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
pub enum RuntimeMethod {
    #[serde(rename = "session.command.status.get")]
    SessionCommandStatusGet,
    #[serde(rename = "session.input.apply")]
    SessionInputApply,
    #[serde(rename = "session.input.get")]
    SessionInputGet,
    #[serde(rename = "session.input.operation.get")]
    SessionInputOperationGet,
    #[serde(rename = "session.attachment.import")]
    SessionAttachmentImport,
    #[serde(rename = "session.lsp.authorize")]
    SessionLspAuthorize,
    #[serde(rename = "session.lsp.respond")]
    SessionLspRespond,
    #[serde(rename = "session.lsp.analyze")]
    SessionLspAnalyze,
    #[serde(rename = "session.check.list")]
    SessionCheckList,
    #[serde(rename = "session.check.delete")]
    SessionCheckDelete,
    #[serde(rename = "session.check.ignore.set")]
    SessionCheckIgnoreSet,
    #[serde(rename = "session.check.editing.set")]
    SessionCheckEditingSet,
    #[serde(rename = "session.tui_test.toggle")]
    SessionTuiTestToggle,
    #[serde(rename = "session.check.override")]
    SessionCheckOverride,
    #[serde(rename = "session.check.complete")]
    SessionCheckComplete,
    #[serde(rename = "session.check.status")]
    SessionCheckStatus,
    #[serde(rename = "session.task.get")]
    SessionTaskGet,
    #[serde(rename = "session.command.apply")]
    SessionCommandApply,
    #[serde(rename = "session.command.operation.get")]
    SessionCommandOperationGet,
    #[serde(rename = "session.health.get")]
    SessionHealthGet,
    #[serde(rename = "session.state.get")]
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
    #[serde(rename = "session.provider.model.list")]
    SessionProviderModelList,
    /// Read usage for the selected session's active provider binding.
    #[serde(rename = "session.provider.usage.get")]
    SessionProviderUsageGet,
    /// Read retained token expenditure for the session and its managed children.
    #[serde(rename = "session.usage.tokens.get")]
    SessionUsageTokensGet,
    /// Read one session usage breakdown.
    #[serde(rename = "session.usage.breakdown.get")]
    SessionUsageBreakdownGet,
    #[serde(rename = "session.provider.mock_response")]
    SessionProviderMockResponse,
    #[serde(rename = "session.provider.capabilities.get")]
    SessionProviderCapabilitiesGet,
    #[serde(rename = "settings.get")]
    SettingsGet,
    #[serde(rename = "settings.update")]
    SettingsUpdate,
    #[serde(rename = "settings.provider.get")]
    SettingsProviderGet,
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
    #[serde(rename = "provider.registry.list")]
    ProviderRegistryList,
    #[serde(rename = "session.agent.start")]
    SessionAgentStart,
    #[serde(rename = "session.agent.message.send")]
    SessionAgentMessageSend,
    #[serde(rename = "session.agent.followup")]
    SessionAgentFollowup,
    #[serde(rename = "session.agent.interrupt")]
    SessionAgentInterrupt,
    #[serde(rename = "session.agent.interrupt_all")]
    SessionAgentInterruptAll,
    #[serde(rename = "session.agent.model.list")]
    SessionAgentModelList,
    #[serde(rename = "agent.profile.get")]
    AgentProfileGet,
    #[serde(rename = "agent.profile.save")]
    AgentProfileSave,
    #[serde(rename = "permissions.document.open")]
    PermissionsDocumentOpen,
    #[serde(rename = "permissions.document.save")]
    PermissionsDocumentSave,
    #[serde(rename = "session.permission.set")]
    SessionPermissionSet,
    #[serde(rename = "session.prompt.submit")]
    SessionPromptSubmit,
    /// Recall one authored composer draft across sessions.
    #[serde(rename = "session.prompt.history.recall")]
    SessionPromptHistoryRecall,
    #[serde(rename = "session.prompt.history.record")]
    SessionPromptHistoryRecord,
    #[serde(rename = "session.plan.accept")]
    SessionPlanAccept,
    /// Inspect whether a specific working review still matches the sources it applies to.
    #[serde(rename = "session.plan.freshness")]
    SessionPlanFreshness,
    #[serde(rename = "session.plan.entity.rename")]
    SessionPlanEntityRename,
    #[serde(rename = "session.plan.test.delete")]
    SessionPlanTestDelete,
    #[serde(rename = "session.plan.check.update")]
    SessionPlanCheckUpdate,
    #[serde(rename = "session.plan.changes.request")]
    SessionPlanChangesRequest,
    #[serde(rename = "session.plan.question.answer")]
    SessionPlanQuestionAnswer,
    #[serde(rename = "session.plan.cancel")]
    SessionPlanCancel,
    #[serde(rename = "session.plan.get")]
    SessionPlanGet,
    #[serde(rename = "session.plan.declaration.get")]
    SessionPlanDeclarationGet,
    #[serde(rename = "session.plan.list")]
    SessionPlanList,
    #[serde(rename = "session.question.answer")]
    SessionQuestionAnswer,
    #[serde(rename = "session.question.answer_batch")]
    SessionQuestionAnswerBatch,
    #[serde(rename = "session.question.skip")]
    SessionQuestionSkip,
    #[serde(rename = "session.question.continue")]
    SessionQuestionContinue,
    #[serde(rename = "session.input.timeout.configure")]
    SessionInputTimeoutConfigure,
    #[serde(rename = "session.goal.set")]
    SessionGoalSet,
    #[serde(rename = "session.goal.pause")]
    SessionGoalPause,
    #[serde(rename = "session.goal.resume")]
    SessionGoalResume,
    #[serde(rename = "session.goal.clear")]
    SessionGoalClear,
    #[serde(rename = "session.exchange.list")]
    SessionExchangeList,
    /// Read the root exchange that a queued user input opened.
    #[serde(rename = "session.exchange.answer.get")]
    SessionExchangeAnswerGet,
    /// Read the activated session's links for one worktree and base.
    #[serde(rename = "session.status.question.list")]
    SessionStatusQuestionList,
    /// Attach an accepted session input to a diff change.
    #[serde(rename = "session.status.question.save")]
    SessionStatusQuestionSave,
    #[serde(rename = "session.exchange.rollback.prepare")]
    SessionExchangeRollbackPrepare,
    #[serde(rename = "session.exchange.rollback.apply")]
    SessionExchangeRollbackApply,
    #[serde(rename = "session.exchange.rollback.preview")]
    SessionExchangeRollbackPreview,
    #[serde(rename = "session.exchange.recovery")]
    SessionExchangeRecovery,
    #[serde(rename = "session.new")]
    SessionNew,
    #[serde(rename = "session.preview")]
    SessionPreview,
    #[serde(rename = "session.resume")]
    SessionResume,
    #[serde(rename = "session.rename")]
    SessionRename,
    #[serde(rename = "session.configure")]
    SessionConfigure,
    #[serde(rename = "session.compact")]
    SessionCompact,
    #[serde(rename = "session.delete")]
    SessionDelete,
    /// Unload the selected session after collecting its active work.
    #[serde(rename = "session.stop")]
    SessionStop,
    #[serde(rename = "session.fork")]
    SessionFork,
    #[serde(rename = "host.shutdown")]
    HostShutdown,
    #[serde(rename = "session.turn.cancel")]
    SessionTurnCancel,
    #[serde(rename = "session.turn.interrupt")]
    SessionTurnInterrupt,
    #[serde(rename = "session.turn.steer")]
    SessionTurnSteer,
    #[serde(rename = "session.approval.resolve")]
    SessionApprovalResolve,
    #[serde(rename = "session.provider.skill.list")]
    SessionProviderSkillList,
    #[serde(rename = "session.provider.instructions.list")]
    SessionProviderInstructionsList,
    #[serde(rename = "session.provider.instructions.set")]
    SessionProviderInstructionsSet,
    #[serde(rename = "settings.skill.set_enabled")]
    SettingsSkillSetEnabled,
    #[serde(rename = "session.provider.mcp.list")]
    SessionProviderMcpList,
    /// Inspect an active session's context and retained observation metadata.
    #[serde(rename = "session.provider.context.get")]
    SessionProviderContextGet,
    #[serde(rename = "settings.mcp.set_enabled")]
    SettingsMcpSetEnabled,
}

impl RuntimeMethod {
    /// Decode an exact wire name and return a fixed rejection message.
    pub fn decode(method: &str) -> anyhow::Result<Self> {
        if matches!(
            method,
            "session.plan.acceptance.begin" | "session.plan.acceptance.cancel"
        ) {
            anyhow::bail!("unsupported runtime method: retired plan acceptance lifecycle");
        }
        if method == "session.approval.continue" {
            anyhow::bail!(
                "unsupported runtime method: approval timeout feedback is owned internally"
            );
        }
        if method == "session.turn.restart" {
            anyhow::bail!(
                "unsupported runtime method: restart is owned by configuration transitions"
            );
        }
        if matches!(
            method,
            "session.question.ask" | "session.check.run" | "session.check.cancel"
        ) {
            anyhow::bail!(
                "unsupported runtime method: use input submission, check tools, or exchange cancellation"
            );
        }
        Self::deserialize(serde::de::value::StrDeserializer::<serde::de::value::Error>::new(method))
            .map_err(|_| anyhow::anyhow!("unknown runtime method"))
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
            Self::SessionPromptSubmit
                | Self::SessionCheckComplete
                | Self::SessionAgentStart
                | Self::SessionQuestionContinue
        )
    }
}
