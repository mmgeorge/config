use std::future::Future;

use github_copilot_sdk::Client;
use serde_json::Value;

/// Observe an SDK operation without inspecting its request, response, or error.
pub(super) trait SdkRequest<Reply, Error>:
    Future<Output = Result<Reply, Error>> + Sized
{
    /// Pair the first poll with completion or abandonment under a fixed method name.
    fn trace_request(self, method: &'static str) -> impl Future<Output = Result<Reply, Error>> {
        forge_provider_runtime::request_trace::observe("copilot", method, self)
    }
}

impl<Reply, Error, Request: Future<Output = Result<Reply, Error>>> SdkRequest<Reply, Error>
    for Request
{
}

/// Identify the session for methods without additional options.
#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct SessionRequest<'a> {
    pub session_id: &'a str,
}

/// Encode method parameters at the raw SDK boundary and trace the native method.
pub(super) async fn call(
    client: &Client,
    method: &'static str,
    params: Option<impl serde::Serialize>,
) -> github_copilot_sdk::Result<Value> {
    let params = params.map(serde_json::to_value).transpose()?;
    client.call(method, params).trace_request(method).await
}
