//! Drive the scripted provider through the service connection.

pub mod step;
mod turn;

pub use forge_provider_fixtures::{
    EventFixtureProvider, FailedRestart, HeldTurn, MockProvider, activity, address, call_tool,
    catalog, empty_arguments, failed_restart, held_provider, message, native_result,
    recording_provider, scripted, wait_gate,
};
pub(crate) use turn::ProviderTurn;

use forge_provider_api::PromptRequest;

/// Read a structured tool result through the same provider callback as a live turn.
pub async fn query_tool<T: serde::de::DeserializeOwned>(
    request: &PromptRequest,
    name: &str,
    arguments: impl serde::Serialize,
) -> forge_harness::error::Result<T> {
    let reply = call_tool(request, name, arguments).await?;
    forge_harness::ensure!(!reply.is_failure(), "{name} failed: {}", reply.text);
    Ok(serde_json::from_str(&reply.text)?)
}
