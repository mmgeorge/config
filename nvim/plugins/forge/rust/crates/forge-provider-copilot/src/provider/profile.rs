//! Translate an admitted request into Copilot's per-session configuration.

use super::callbacks::CallbackRouter;
use crate::thread_open::ThreadOpenOptions;
use forge_provider_api::SessionHistory;
use forge_provider_api::session::SessionRequest;
use std::sync::Arc;

/// Apply one policy to session setup, event intake and capability reporting.
pub(super) fn delegation_enabled(request: &SessionRequest) -> bool {
    request.configuration.resources.native_agents
        && matches!(
            request.mode,
            forge_provider_api::session::SessionMode::Interactive
        )
        && !matches!(request.history, SessionHistory::Temporary)
}

/// Keep open and replacement sessions on the same discovery and override policy.
///
/// `resume` names the native history to continue, or creates a new session.
pub(super) fn options(
    request: &SessionRequest,
    callbacks: Arc<CallbackRouter>,
    reasoning_effort: Option<String>,
    resume: Option<String>,
) -> ThreadOpenOptions {
    let mut resources = request.configuration.resources.clone();
    resources.native_agents = delegation_enabled(request);
    ThreadOpenOptions {
        isolated_text: matches!(request.history, SessionHistory::Temporary),
        native_session_id: resume,
        model: request.configuration.model.model.clone(),
        reasoning_effort,
        context_tier: request.configuration.model.context_window.clone(),
        workspace: request.workspace.clone().into(),
        system_message: request.system_instructions.clone(),
        resources,
        tools: request.tools.clone(),
        native_callbacks: callbacks,
    }
}
