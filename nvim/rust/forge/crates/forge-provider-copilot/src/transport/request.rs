use github_copilot_sdk::Client;
use github_copilot_sdk::rpc::{EventLogReadRequest, EventsAgentScope};
use std::future::Future;

/// Identify the session for methods without additional options.
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
pub(crate) struct SessionRequest<'a> {
    pub session_id: &'a str,
}

/// Fork and repair need every persisted event from every agent to follow parent IDs.
pub(crate) fn history_page(cursor: Option<String>) -> EventLogReadRequest {
    EventLogReadRequest {
        cursor,
        agent_scope: Some(EventsAgentScope::All),
        include_ephemeral: Some(false),
        types: Some("*".into()),
        wait_ms: Some(0),
        ..Default::default()
    }
}

/// Keep transport failures distinct from acknowledgements with an invalid payload.
pub(crate) async fn call<Response: serde::de::DeserializeOwned>(
    client: &Client,
    method: &'static str,
    params: Option<impl serde::Serialize>,
) -> github_copilot_sdk::Result<serde_json::Result<Response>> {
    let params = params.map(serde_json::to_value).transpose()?;
    let response = typed(method, client.call(method, params)).await?;
    Ok(serde_json::from_value(response))
}

/// Track one typed SDK request without exposing its request or response values.
#[tracing::instrument(
    target = "forge::record",
    level = "trace",
    skip_all,
    fields(provider = "copilot", method = %method),
)]
pub(crate) async fn typed<T, E>(
    method: &'static str,
    request: impl Future<Output = Result<T, E>>,
) -> Result<T, E> {
    tracing::trace!(
        target: "forge::record",
        event_name = "provider.request",
        direction = "outgoing",
    );
    let started = std::time::Instant::now();
    let response = request.await;
    tracing::trace!(
        target: "forge::record",
        event_name = "provider.response",
        direction = "incoming",
        succeeded = response.is_ok(),
        duration_ms = started.elapsed().as_millis() as u64,
    );
    response
}
