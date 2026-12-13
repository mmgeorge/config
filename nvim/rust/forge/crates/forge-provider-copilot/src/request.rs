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

/// Use the wire method as the trace label for an untyped SDK call.
pub(super) async fn call(
    client: &Client,
    method: &'static str,
    params: Option<Value>,
) -> github_copilot_sdk::Result<Value> {
    client.call(method, params).trace_request(method).await
}
