//! Describe the input and settings sent to the provider.

use std::sync::Arc;

use serde::{Deserialize, Serialize};

use super::{ProviderInput, ServiceTier, SessionId, ThreadIdentity, ThreadIdentityError};
use crate::error::Result;
use crate::session::ApprovalMode;

const HARNESS_SYSTEM_MESSAGE: &str = include_str!("../../prompts/system.md");

/// Select the instructions, tool permissions and workflow for one prompt.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PromptMode {
    /// Run a persistent tool-free generation request.
    Background,
    Chat,
    Plan,
    PlanDiscussion,
    ExecutePlan,
    #[serde(rename = "goal_continuation")]
    Goal,
    RequestChanges,
}

/// Prompt, provider settings, and input receipt for one turn.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProviderRequest {
    /// Send progress for this attempt. Restoring a saved request starts a fresh tracker.
    #[serde(skip, default)]
    pub send_tracker: super::SendTracker,
    pub harness_session_id: String,
    pub workspace: String,
    pub input: ProviderInput,
    pub mode: PromptMode,
    pub model: String,
    pub effort: String,
    pub context_window: Option<String>,
    /// Service tier for initial and follow-up prompts.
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
    pub(crate) pending_message_ids: Arc<[String]>,
    #[serde(skip, default)]
    pub(crate) check_shell: crate::session::CheckShell,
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

    /// Get the session and workspace that may send this input.
    pub(super) fn submission_scope(&self) -> SubmissionScope {
        SubmissionScope {
            session_id: SessionId::from(self.harness_session_id.as_str()),
            workspace: self.workspace.clone(),
        }
    }

    /// Build the instructions shared by all prompts when a thread opens or resumes.
    /// Send settings that can change with each prompt instead.
    pub(crate) fn open_instructions(
        &self,
        channel: forge_provider_api::forge::ContextChannel,
    ) -> String {
        if self.mode == PromptMode::Background {
            return super::BACKGROUND_SYSTEM_MESSAGE.to_owned();
        }
        let interpreter = match self.check_shell {
            crate::session::CheckShell::Nushell => "Nushell",
            crate::session::CheckShell::System if cfg!(windows) => "PowerShell 7 (pwsh)",
            crate::session::CheckShell::System => "the system login shell",
        };
        format!(
            "{}\n\nSaved project checks run in {interpreter}, so setup commands must target that shell.\n\n{}\n\n{}",
            HARNESS_SYSTEM_MESSAGE.trim_end(),
            include_str!("../../prompts/lsp.md").trim_end(),
            forge_provider_api::forge::overview(channel)
        )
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
    /// Thread that will open the fork.
    pub target: ThreadIdentity,
    /// Native checkpoint to copy through, or the source binding's latest history when absent.
    pub checkpoint_id: Option<String>,
    /// Distinguishes native attempts for one target. The bridge retains the first request and
    /// outcome under each operation identity, so a later attempt needs an identity of its own.
    pub attempt_id: String,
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
