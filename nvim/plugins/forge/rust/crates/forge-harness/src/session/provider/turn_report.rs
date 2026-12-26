use super::{ProviderCapability, ProviderError, ProviderRuntimeInfo};

/// Provider events and results recorded for one call.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(crate) struct TurnMetadata {
    pub(crate) provider_session_id: Option<forge_provider_api::ProviderSessionId>,
    pub(crate) provider_checkpoint_id: Option<String>,
    pub(crate) evidence: TurnEvidence,
    pub(crate) capability: ProviderCapability,
    pub(crate) runtime: ProviderRuntimeInfo,
    pub(crate) context_usage: Option<forge_provider_api::context::ContextUsage>,
}

/// Evidence of native tools and workspace changes that can make replay unsafe.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub(crate) struct TurnEvidence {
    pub(crate) workspace_changed: bool,
    pub(crate) tool_called: bool,
}

/// Provider turn metadata and the changes or requests recorded by its callbacks.
#[derive(Clone, Debug, Default)]
pub(crate) struct TurnReport {
    /// Metadata reported by the provider.
    pub(crate) native: TurnMetadata,

    pub(crate) plan_submit: Option<PlanSubmitRequest>,
    pub(crate) lsp_edit_error: Option<String>,
    /// Prevent replay after independently owned native descendant work was admitted.
    pub(crate) descendant_work_admitted: bool,
    /// Workspace changes committed by a host tool.
    pub(crate) host_file_changes: Vec<crate::session::tools::lsp::HostFileChange>,
    pub(crate) goal_request: Option<crate::task::GoalRequest>,
}

impl TurnReport {
    /// Check whether native and host effects still permit replay.
    pub(super) fn can_replay(&self) -> bool {
        !self.descendant_work_admitted
            && self.host_file_changes.is_empty()
            && !self.evidence.tool_called
            && !self.evidence.workspace_changed
            && self.plan_submit.is_none()
            && self.goal_request.is_none()
            && self.lsp_edit_error.is_none()
    }

    /// Preserve native failure and explicit retry permission independently of host effects.
    pub(crate) fn resolve_turn(
        result: &forge_provider_api::TurnResult,
        native: &TurnMetadata,
        address: &forge_provider_api::TurnAddress,
        updates: Option<Self>,
    ) -> std::result::Result<Self, ProviderError> {
        use forge_provider_api::turn::{RetryDecision, TurnOutcome};
        match result.outcome() {
            TurnOutcome::Completed { .. } | TurnOutcome::Unknown => {
                let mut output = updates.unwrap_or_default();
                output.merge_native(native.clone());
                output.native.provider_checkpoint_id =
                    result.checkpoint_id().map(|id| id.as_str().to_owned());
                Ok(output)
            }
            TurnOutcome::Interrupted => Err(ProviderError::Interrupted),
            TurnOutcome::Failed {
                retry: RetryDecision::NotAllowed,
                ..
            } => Err(result.failure_error().expect("failed turn has an error")),
            TurnOutcome::Failed {
                error,
                retry: RetryDecision::Allowed { .. },
            } => {
                let mut retained = updates.unwrap_or_default();
                retained.merge_native(native.clone());
                if !retained.can_replay() {
                    return Err(result.failure_error().expect("failed turn has an error"));
                }
                let category = if error.kind() == forge_provider_api::ProviderErrorKind::RateLimited
                {
                    forge_provider_api::retry::RetryCategory::RateLimited
                } else if error.kind() == forge_provider_api::ProviderErrorKind::Transport {
                    forge_provider_api::retry::RetryCategory::TemporaryTransport
                } else {
                    forge_provider_api::retry::RetryCategory::TemporaryCapacity
                };
                Err(ProviderError::Retryable(Box::new(
                    forge_provider_api::retry::RetryableError::new(
                        address.clone(),
                        result,
                        category,
                    )?,
                )))
            }
        }
    }

    /// Combine the reports retained across follow-up calls.
    pub(crate) fn merge(&mut self, next: Self) {
        let Self {
            native,
            plan_submit,
            lsp_edit_error,
            mut host_file_changes,
            descendant_work_admitted,
            goal_request,
        } = next;
        self.merge_native(native);
        self.plan_submit = plan_submit.or(self.plan_submit.take());
        self.lsp_edit_error = lsp_edit_error.or(self.lsp_edit_error.take());
        self.host_file_changes.append(&mut host_file_changes);
        self.descendant_work_admitted |= descendant_work_admitted;
        self.goal_request = goal_request.or(self.goal_request.take());
    }

    pub(crate) fn merge_native(&mut self, mut native: TurnMetadata) {
        native.evidence.tool_called |= self.native.evidence.tool_called;
        native.evidence.workspace_changed |= self.native.evidence.workspace_changed;
        self.native = native;
    }
}

/// Validated plan draft entering review.
#[derive(Clone, Debug)]
pub(crate) struct PlanSubmitRequest {
    /// Rationale shown with the submitted contract diff.
    pub(crate) reason: Option<String>,
    /// Working document version the draft was imported from.
    pub(crate) expected_version: u64,
    /// Draft that passed validation. Saving it checks that the planning directory still matches.
    pub(crate) document: Box<crate::plan::PlanDocument>,
    /// Carry unused processing time from tool validation to session state validation.
    pub(crate) resolution_remaining: Option<std::time::Duration>,
}

impl std::ops::Deref for TurnReport {
    type Target = TurnMetadata;

    fn deref(&self) -> &Self::Target {
        &self.native
    }
}

impl std::ops::DerefMut for TurnReport {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.native
    }
}

impl From<TurnMetadata> for TurnReport {
    fn from(native: TurnMetadata) -> Self {
        Self {
            native,
            ..Self::default()
        }
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::session::provider::ThreadScope;

    #[test]
    fn provider_message_retry_requires_permission_and_replayable_changes() {
        use forge_provider_api::turn::{RetryDecision, TurnOutcome};
        let scope = crate::session::provider::InvocationScope::new(
            crate::session::provider::ThreadIdentity::root("retry"),
            "exchange",
        );
        let address = forge_provider_api::TurnAddress {
            thread_id: scope.thread_id().clone(),
            turn_id: scope.turn_id.clone(),
            scope,
        };
        let failure = forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderErrorKind::RateLimited,
        );
        for (retry, native_tool, host_edit, allowed) in [
            (RetryDecision::NotAllowed, false, false, false),
            (
                RetryDecision::Allowed { retry_after: None },
                false,
                false,
                true,
            ),
            (
                RetryDecision::Allowed { retry_after: None },
                true,
                false,
                false,
            ),
            (
                RetryDecision::Allowed { retry_after: None },
                false,
                true,
                false,
            ),
        ] {
            let result = forge_provider_api::TurnResult::new(
                TurnOutcome::Failed {
                    error: failure,
                    retry,
                },
                1,
                None,
                vec![],
                vec![],
                None,
            )
            .unwrap()
            .with_failure_message(Some("capacity detail".into()));
            let mut native = TurnMetadata::default();
            native.evidence.tool_called = native_tool;
            let mut report = TurnReport::default();
            report.evidence.workspace_changed = host_edit;
            let outcome = TurnReport::resolve_turn(&result, &native, &address, Some(report));
            assert_eq!(
                outcome.as_ref().unwrap_err().message(),
                Some("capacity detail")
            );
            assert_eq!(
                matches!(
                    outcome,
                    Err(crate::session::provider::ProviderError::Retryable(_))
                ),
                allowed
            );
        }
    }
}
