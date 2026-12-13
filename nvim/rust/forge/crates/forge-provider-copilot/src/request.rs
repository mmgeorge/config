use github_copilot_sdk::Client;
use github_copilot_sdk::rpc::{EventLogReadRequest, EventsAgentScope};

/// Identify the session for methods without additional options.
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct SessionRequest<'a> {
    pub session_id: &'a str,
}

/// Fork and repair need every persisted event from every agent to follow parent IDs.
pub(super) fn history_page(cursor: Option<String>) -> EventLogReadRequest {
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
pub(super) async fn call<Response: serde::de::DeserializeOwned>(
    client: &Client,
    method: &'static str,
    params: Option<impl serde::Serialize>,
) -> github_copilot_sdk::Result<serde_json::Result<Response>> {
    let params = params.map(serde_json::to_value).transpose()?;
    client
        .call(method, params)
        .await
        .map(serde_json::from_value)
}
