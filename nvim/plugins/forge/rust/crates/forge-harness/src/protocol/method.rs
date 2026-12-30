use serde::Deserialize;

macro_rules! runtime_methods {
  ($( $(#[$doc:meta])* $variant:ident => $wire_name:literal, )+) => {
    /// Identifies an accepted runtime operation before session state is accessed.
    #[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
    pub enum RuntimeMethod {
      $(
        $(#[$doc])*
        #[serde(rename = $wire_name)]
        $variant,
      )+
    }

    #[cfg(test)]
    const RUNTIME_WIRE_NAMES: &[&str] = &[$($wire_name),+];
  };
}

runtime_methods! {
  SessionInputApply => "session.active.input.apply",
  SessionInputGet => "session.active.input.get",
  SessionLspAuthorize => "session.active.lsp.authorize",
  SessionLspRespond => "session.active.lsp.respond",
  SessionLspAnalyze => "session.active.lsp.analyze",
  SessionCheckList => "session.active.check.list",
  SessionCheckDelete => "session.active.check.delete",
  SessionCheckIgnoreSet => "session.active.check.ignore.set",
  SessionCheckEditingSet => "session.active.check.editing.set",
  SessionTuiTestToggle => "session.active.tui_test.toggle",
  SessionCommandApply => "session.active.command.apply",
  SessionPerformanceGet => "session.performance.get",
  SessionStateGet => "session.active.state.get",
  SessionList => "session.list",
  SessionPinSet => "session.pin.set",
  SessionArchiveSet => "session.archive.set",
  HostTraceStatus => "host.trace.status",
  HostTraceConfigure => "host.trace.configure",
  SessionTraceClear => "session.trace.clear",
  SessionProviderModelList => "session.active.provider.model.list",
  /// Read usage for the selected session's active provider binding.
  SessionProviderUsageGet => "session.active.provider.usage.get",
  /// Read retained token expenditure for the session and its managed children.
  SessionUsageTokensGet => "session.usage.tokens.get",
  /// Read live billing for the current binding.
  SessionUsageBillingGet => "session.active.usage.billing.get",
  /// Read committed measurements for one session and its managed children.
  SessionUsageBreakdownGet => "session.usage.breakdown.get",
  /// Open a read-only transcript of a session that another host holds.
  SessionTranscriptGet => "session.transcript.get",
  /// Read eligible native fork turns.
  SessionForkTurnList => "session.fork.turn.list",
  SessionProviderMockResponse => "session.active.provider.mock_response",
  SessionProviderCapabilitiesGet => "session.active.provider.capabilities.get",
  SettingsGet => "settings.get",
  SettingsUpdate => "settings.update",
  SettingsProviderSet => "settings.provider.set",
  ProviderModelJumplistGet => "provider.model.jumplist.get",
  ProviderModelJumplistSet => "provider.model.jumplist.set",
  ProviderModelPinList => "provider.model.pin.list",
  ProviderModelPinSet => "provider.model.pin.set",
  SessionAgentHistoryList => "session.active.agent.history.list",
  AgentProfileGet => "agent.profile.get",
  AgentProfileSave => "agent.profile.save",
  PermissionsDocumentOpen => "permissions.document.open",
  PermissionsDocumentSave => "permissions.document.save",
  SessionPermissionSet => "session.active.permission.set",
  /// Recall one authored composer draft across sessions.
  SessionPromptHistoryRecall => "session.prompt.history.recall",
  SessionPromptHistoryRecord => "session.active.prompt.history.record",
  SessionPlanAccept => "session.active.plan.accept",
  /// Inspect whether a specific working review still matches the sources it
  /// applies to.
  SessionPlanFreshness => "session.active.plan.freshness",
  SessionPlanEntityRename => "session.active.plan.entity.rename",
  SessionPlanTestDelete => "session.active.plan.test.delete",
  SessionPlanCheckUpdate => "session.active.plan.check.update",
  SessionPlanChangesRequest => "session.active.plan.changes.request",
  SessionPlanCancel => "session.active.plan.cancel",
  SessionPlanGet => "session.plan.get",
  SessionPlanList => "session.plan.list",
  SessionQuestionAnswer => "session.active.question.answer",
  SessionQuestionAnswerBatch => "session.active.question.answer_batch",
  SessionQuestionContinue => "session.active.question.continue",
  SessionExchangeList => "session.exchange.list",
  /// Read the root exchange that a queued user input opened.
  SessionExchangeAnswerGet => "session.exchange.answer.get",
  /// List active review-owned threads.
  ReviewThreadList => "review.thread.list",
  /// Update one review-owned thread.
  ReviewThreadUpdate => "review.thread.update",
  /// Read display messages from one inline discussion fork.
  ThreadExchangeList => "thread.exchange.list",
  /// Render the cached status of a discussion exchange.
  ThreadStatusGet => "thread.status.get",
  /// Prepare or resume the read-only fork reserved for an opening input.
  ThreadOpen => "thread.open",
  SessionExchangeRollbackPrepare => "session.active.exchange.rollback.prepare",
  SessionExchangeRollbackApply => "session.active.exchange.rollback.apply",
  SessionExchangeRollbackPreview => "session.active.exchange.rollback.preview",
  SessionExchangeRecovery => "session.active.exchange.recovery",
  SessionNew => "session.new",
  SessionPreview => "session.preview",
  SessionResume => "session.resume",
  SessionRename => "session.active.rename",
  SessionConfigure => "session.active.configure",
  SessionCompact => "session.active.compact",
  SessionDelete => "session.delete",
  /// Unload the selected session after collecting its active work.
  SessionStop => "session.active.stop",
  SessionFork => "session.fork",
  SessionTurnCancel => "session.active.turn.cancel",
  SessionTurnInterrupt => "session.active.turn.interrupt",
  SessionApprovalResolve => "session.active.approval.resolve",
  SessionProviderSkillList => "session.active.provider.skill.list",
  SessionProviderInstructionsList => "session.active.provider.instructions.list",
  SessionProviderInstructionsSet => "session.active.provider.instructions.set",
  SettingsSkillSetEnabled => "settings.skill.set_enabled",
  SessionProviderMcpList => "session.active.provider.mcp.list",
  /// Inspect an active session's context and retained observation metadata.
  SessionProviderContextGet => "session.active.provider.context.get",
  SettingsMcpSetEnabled => "settings.mcp.set_enabled",
}


impl RuntimeMethod {
  /// Decode an exact wire name and return a fixed rejection message.
  pub fn decode(method: &str) -> crate::error::Result<Self> {
    Self::deserialize(serde::de::value::StrDeserializer::<serde::de::value::Error>::new(method))
      .map_err(|_| crate::error::HarnessError::Rejected("unknown runtime method".to_owned()))
  }
}

#[cfg(test)]
mod tests {
  use {
    super::{RUNTIME_WIRE_NAMES, RuntimeMethod},
    forge_protocol::contract::METHODS,
    std::collections::BTreeSet,
  };

  #[test]
  fn runtime_wire_names_match_the_contract() {
    let expected = METHODS.iter().map(|(name, _)| *name).filter(|name| {
      let (prefix, _) = name.split_once('.').expect("qualified method name");
      match prefix {
        "session" => !matches!(*name, "session.initialize" | "session.active.document" | "session.diff.open"),
        "agent" | "permissions" | "provider" | "review" | "settings" | "thread" => true,
        "host" => name.starts_with("host.trace."),
        _ => false,
      }
    }).collect::<BTreeSet<_>>();
    let declared = RUNTIME_WIRE_NAMES.iter().copied().collect::<BTreeSet<_>>();
    assert_eq!(declared.len(), RUNTIME_WIRE_NAMES.len());
    assert_eq!(declared, expected);
    for name in declared {
      assert!(RuntimeMethod::decode(name).is_ok(), "{name}");
    }
  }
}
