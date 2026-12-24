//! Translate an admitted request into Copilot's per-session configuration.

use super::callbacks::NativeCallbackRouter;
use crate::thread_open::ThreadOpenOptions;
use forge_provider_api::SessionHistory;
use forge_provider_api::session::SessionRequest;
use std::sync::Arc;

/// Apply one policy to session creation, observation and capability reporting.
pub(super) fn delegation_enabled(request: &SessionRequest) -> bool {
    request.configuration.resources.native_agents
        && matches!(request.mode, forge_provider_api::session::SessionMode::Interactive)
        && !matches!(request.history, SessionHistory::Temporary)
}

/// Keep open and replacement sessions on the same discovery and override policy.
pub(super) fn options(
    request: &SessionRequest,
    callbacks: Arc<dyn NativeCallbackRouter>,
) -> ThreadOpenOptions {
    let mut resources = request.configuration.resources.clone();
    resources.native_agents = delegation_enabled(request);
    // MCP launches are explicit extras. Copilot owns the native server definitions.
    resources
        .mcp
        .retain(|launch| resources.mcp_overrides.get(&launch.name) != Some(&false));
    for launch in &resources.mcp {
        // The asynchronous extra launch verifies its own startup after the session opens.
        resources.mcp_overrides.remove(&launch.name);
    }
    ThreadOpenOptions {
        isolated_text: matches!(request.history, SessionHistory::Temporary),
        native_session_id: request.history.resume_id().map(|id| id.as_str().to_owned()),
        model: request.configuration.model.model.clone(),
        reasoning_effort: None,
        context_tier: request.configuration.model.context_window.clone(),
        workspace: request.workspace.clone().into(),
        system_message: request.system_instructions.clone(),
        resources,
        tools: request.tools.clone(),
        native_callbacks: Some(callbacks),
    }
}
