//! Inline discussions attached to a comparison, review, or plan.

use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

pub use forge_history::thread::Reservation;
pub use forge_history::thread::SourceAnchor;
pub use forge_history::thread::SourceScope;
pub(crate) use forge_history::thread::ThreadExchange;

/// Reserve a discussion, or reopen the identical reservation on retry.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct OpenThread {
    /// Select the provider for a new standalone discussion.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub provider: Option<String>,
    pub fork_session_id: uuid::Uuid,
    pub source_label: String,
    pub reservation: Reservation,
}

impl RpcRequest for OpenThread {
    const METHOD: &'static str = "thread.open";
    type Response = OpenedThread;
}

/// The session that owns the reserved discussion.
#[derive(Debug, Deserialize, Serialize)]
pub struct OpenedThread {
    pub fork_session_id: String,
}

/// Read visible turns, optionally including opening context for a handoff.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ListThreadExchanges {
    /// Restrict a review thread entry to the exchange opened by this queued input.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub input_id: Option<String>,
    /// Pin an admitted review entry to its recorded exchange.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exchange_id: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub include_handoff: bool,
}

impl RpcRequest for ListThreadExchanges {
    const METHOD: &'static str = "thread.exchange.list";
    type Response = Vec<ThreadExchange>;
}

/// Render the running discussion turn if the session still owns one.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct GetThreadStatus {
    pub(crate) width: forge_buffer::width::WidthProfile,
}

impl RpcRequest for GetThreadStatus {
    const METHOD: &'static str = "thread.status.get";
    type Response = Option<InlineThreadStatus>;
}

/// Rendered status rows tagged with their exchange.
#[derive(Serialize, Deserialize)]
pub struct InlineThreadStatus {
    pub exchange_id: String,
    pub(crate) block: forge_buffer::block::BufferBlock,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub response: Option<InlineResponse>,
}

/// Current answer from the same exchange as the progress row.
#[derive(Serialize, Deserialize)]
pub struct InlineResponse {
    pub stream_id: String,
    pub text: String,
}
