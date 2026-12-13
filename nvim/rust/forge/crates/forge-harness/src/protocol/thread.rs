//! Inline discussions attached to a comparison, review, or plan.

use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

pub use crate::buffer::session::InlineThreadStatus;
pub use forge_harness_storage::thread::{
    Reservation, SourceAnchor, SourceScope, StatusChangeLink, ThreadExchange, ThreadLink,
};

/// Reserve a discussion, or reopen the identical reservation on retry.
#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct OpenThread {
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

/// Find discussion links within one comparison.
#[derive(Deserialize, Serialize)]
#[serde(transparent)]
pub struct ListThreads(pub SourceScope);

impl RpcRequest for ListThreads {
    const METHOD: &'static str = "thread.list";
    type Response = Vec<ThreadLink>;
}

/// Read visible turns, optionally including opening context for a handoff.
#[derive(Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ListThreadExchanges {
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
    pub width: forge_buffer::width::WidthProfile,
}

impl RpcRequest for GetThreadStatus {
    const METHOD: &'static str = "thread.status.get";
    type Response = Option<InlineThreadStatus>;
}

/// Find change requests queued or delivered for a comparison.
#[derive(Deserialize, Serialize)]
#[serde(transparent)]
pub struct ListStatusChanges(pub SourceScope);

impl RpcRequest for ListStatusChanges {
    const METHOD: &'static str = "status.change.list";
    type Response = Vec<StatusChangeLink>;
}
