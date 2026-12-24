use super::{PromptMode, ProviderInput, ServiceTier, SessionId, ThreadIdentity, ThreadIdentityError};
use crate::error::Result;
use crate::session::ApprovalMode;
use serde::{Deserialize, Serialize};
use std::sync::Arc;

pub(crate) const HARNESS_SYSTEM_MESSAGE: &str = include_str!("../../prompts/system.md");

/// Prompt, provider settings, and input receipt for one turn.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderRequest {
    /// Observe this live attempt's handoff; restoring saved requests starts a fresh tracker.
    #[serde(skip, default)]
    pub send_tracker: super::SendTracker,
    pub harness_session_id: String,
    pub workspace: String,
    pub input: ProviderInput,
    pub mode: PromptMode,
    pub model: String,
    pub effort: String,
    pub context_window: Option<String>,
    /// Carries the session tier through explicit and continuation turns.
    pub service_tier: ServiceTier,
    pub access: crate::session::AccessPolicy,
    pub approval_mode: ApprovalMode,
    #[serde(alias = "backend_session_id")]
    pub provider_session_id: Option<forge_provider_api::ProviderSessionId>,
    #[serde(skip, default)]
    /// Durable acknowledgment capability attached before dispatch.
    pub submission: Option<std::sync::Arc<super::submission::Submission>>,
    /// Ordered owed inputs carried before this invocation's own instruction.
    #[serde(skip)]
    pub(crate) pending_inputs: Arc<[ProviderInput]>,
    /// Local pending row IDs presented in this invocation and retired on acceptance.
    #[serde(skip)]
    pub(crate) pending_message_ids: Vec<String>,
    #[serde(skip, default)]
    pub control_context: Option<crate::session::tools::ControlTurnContext>,
}

impl ProviderRequest {
    /// Get the normalized model selection admitted for this input.
    pub(super) fn model_selection(&self) -> forge_provider_api::ModelSelection {
        model_selection(
            &self.model,
            &self.effort,
            self.context_window.as_deref(),
            self.service_tier,
        )
    }

    /// Get the authoring scope that extends the root implementer's workspace access.
    pub(crate) fn amendment(&self) -> Option<&crate::session::planning::PlanAuthoringScope> {
        self.control_context
            .as_ref()
            .and_then(crate::session::tools::ControlTurnContext::amendment)
    }

    /// Apply the plan authoring scope to the provider's directory policy.
    pub(crate) fn provider_access(&self) -> crate::session::AccessPolicy {
        let mut access = self.access.clone();
        if let Some(scope) = self.amendment() {
            scope.include_amendment(&mut access);
        }
        access
    }

    /// Retain the original text and address for this send.
    pub(super) fn submitted_input(&self) -> SubmittedInput {
        SubmittedInput {
            scope: self.submission_scope(),
            input: self.input.clone(),
        }
    }

    /// Validate the provider runtime key before admission or cancellation routing.
    pub fn thread(&self) -> Result<ThreadIdentity, crate::session::provider::ThreadIdentityError> {
        ThreadIdentity::try_root(self.harness_session_id.as_str())
    }

    /// Get the session, owner and workspace that may send this input.
    pub(super) fn submission_scope(&self) -> SubmissionScope {
        SubmissionScope {
            session_id: SessionId::from(self.harness_session_id.as_str()),
            workspace: self.workspace.clone(),
        }
    }
}

/// Normalize model choices at the provider boundary.
pub(super) fn model_selection(
    model: &str,
    effort: &str,
    context_window: Option<&str>,
    service_tier: forge_provider_api::ServiceTier,
) -> forge_provider_api::ModelSelection {
    forge_provider_api::ModelSelection {
        model: (model != "default").then(|| model.to_owned()),
        reasoning: if effort == "default" {
            forge_provider_api::ReasoningSelection::Default
        } else {
            forge_provider_api::ReasoningSelection::Level(effort.to_owned())
        },
        context_window: context_window.map(str::to_owned),
        service_tier,
    }
}

/// Original input and its session and workspace.
#[derive(Clone, Debug)]
pub struct SubmittedInput {
    pub(crate) scope: SubmissionScope,
    pub input: ProviderInput,
}

impl SubmittedInput {
    pub(crate) fn thread(&self) -> Result<ThreadIdentity, ThreadIdentityError> {
        ThreadIdentity::try_root(self.scope.session_id.as_str())
    }
}

/// Session and workspace that admitted the input.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct SubmissionScope {
    pub(crate) session_id: SessionId,
    workspace: String,
}


/// Describes a provider fork after the target session identity is allocated.
#[derive(Clone, Debug)]
pub struct ProviderForkRequest {
    pub source: ProviderRequest,
    /// Identify the owner that will open the copied conversation.
    pub target: ThreadIdentity,
    /// Native checkpoint to copy through, or the source binding's latest history when absent.
    pub checkpoint_id: Option<String>,
    /// Distinguishes native attempts for one target. The bridge retains the first request and
    /// outcome under each operation identity, so a later attempt needs an identity of its own.
    pub attempt_id: String,
}
