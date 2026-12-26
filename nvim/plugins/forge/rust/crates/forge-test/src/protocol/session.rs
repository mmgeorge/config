//! Session lifecycle requests and saved session lists.
use forge_harness::protocol::session::{
    ListSessions, SessionPreview, SessionScope, StoppedSession,
};
use forge_harness::session::SessionInfo;
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Unload the addressed session.
#[derive(Serialize)]
pub struct StopSession {}

impl RpcRequest for StopSession {
    const METHOD: &'static str = "session.active.stop";
    type Response = StoppedSession;
}

/// Render a saved session at the default editor width.
#[derive(Serialize)]
pub struct SessionPreviewRequest {
    session_id: String,
    viewport_rows: usize,
}

impl SessionPreviewRequest {
    /// Select the saved session and the height of its viewport.
    pub fn new(session_id: &str, viewport_rows: usize) -> Self {
        Self {
            session_id: session_id.into(),
            viewport_rows,
        }
    }
}

impl RpcRequest for SessionPreviewRequest {
    const METHOD: &'static str = "session.preview";
    type Response = SessionPreview;
}

/// Rename the addressed session.
#[derive(Serialize)]
pub struct RenameSession {
    session_id: String,
    name: String,
    /// Name the caller last observed, which must still match.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expected_name: Option<String>,
    /// Opening exchange that owns an automatic title.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub opening_exchange_id: Option<String>,
}

impl RenameSession {
    /// Rename a session without requiring a previously observed name.
    pub fn new(session_id: impl Into<String>, name: impl Into<String>) -> Self {
        Self {
            session_id: session_id.into(),
            name: name.into(),
            expected_name: None,
            opening_exchange_id: None,
        }
    }
}

impl RpcRequest for RenameSession {
    const METHOD: &'static str = "session.active.rename";
    type Response = SessionInfo;
}

/// List sessions from every workspace.
pub fn all_sessions() -> ListSessions {
    ListSessions {
        scope: SessionScope::All,
        workspace: None,
    }
}

/// List the valid fork boundaries in visible history.
#[derive(Serialize)]
pub struct ListForkTurns {}

impl RpcRequest for ListForkTurns {
    const METHOD: &'static str = "session.fork.turn.list";
    type Response = Vec<ForkTurn>;
}

/// Exchange and checkpoint offered as a fork boundary.
#[derive(Debug, Deserialize, Eq, PartialEq)]
pub struct ForkTurn {
    pub id: String,
    pub turn_id: String,
    pub prompt: String,
}
