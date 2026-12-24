//! The `origin_message` tool, through which an aside session writes to the session it forked from.
//!
//! An aside reads its origin with the session-history tools and has no other way to affect it.
//! This tool is that one write: it queues a message in the origin's input, exactly where the
//! origin's user would have typed it. The origin's model receives it as a `<session_message>` that
//! names the aside, never as the user's own words, so another model's text cannot borrow the
//! origin user's authority.

use super::{ControlToolInvocation, ControlToolResult, ControlToolRuntime, ToolResult};
use crate::error::Context;
use crate::session::{AsideOrigin, SessionInfo};
pub(super) use forge_tools::origin::{NAME, is_tool};
use serde::Deserialize;
use std::sync::{Arc, OnceLock, Weak};

/// Locate an aside's origin without keeping the workspace alive.
pub(crate) type OriginSessions = OnceLock<Weak<dyn OriginInput>>;

#[async_trait::async_trait]
pub(crate) trait OriginInput: Send + Sync {
    /// Admit the aside's input to a live origin session.
    async fn send_to_origin(
        &self,
        target_session_id: &str,
        input_id: &str,
        content: forge_provider_api::forge::SessionMessage,
        mode: OriginMessageMode,
    ) -> crate::error::Result<()>;
}

/// Select when the origin receives an aside's input.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum OriginMessageMode {
    /// Wait behind the target's running turn and queued input.
    #[default]
    Queue,
    /// Enter the target's running turn as steering, or start a turn when it is idle.
    Steer,
}

#[derive(serde::Serialize)]
struct SendReceipt<'a> {
    delivered: bool,
    origin_session_id: &'a str,
    input_id: String,
}

/// Names an aside session's origin and carries its messages there.
pub(crate) struct AsideToolScope {
    origin: AsideOrigin,
    aside_session_id: String,
    aside_session_name: String,
    sessions: Arc<OriginSessions>,
}

impl AsideToolScope {
    /// Build the scope for an aside session, or `None` for every other session.
    pub(crate) fn open(
        session: &SessionInfo,
        sessions: &Arc<OriginSessions>,
    ) -> Option<Arc<Self>> {
        let origin = session.aside.clone()?;
        Some(Arc::new(Self {
            origin,
            aside_session_id: session.id.clone(),
            aside_session_name: session.name.clone(),
            sessions: Arc::clone(sessions),
        }))
    }

    /// Describe the origin as the standing `<aside>` section.
    pub(crate) fn section(&self) -> forge_provider_api::forge::Aside {
        forge_provider_api::forge::Aside {
            origin_session_id: self.origin.session_id.clone(),
            origin_session_name: self.origin.session_name.clone(),
        }
    }

    /// Name this aside as the sender of a message, so the origin's model and user can tell it
    /// from text typed in the origin's own composer.
    fn message(&self, text: &str) -> forge_provider_api::forge::SessionMessage {
        forge_provider_api::forge::SessionMessage {
            from_session_id: self.aside_session_id.clone(),
            from_session_name: self.aside_session_name.clone(),
            text: text.to_owned(),
        }
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct OriginMessage {
    message: String,
    #[serde(default, rename = "delivery")]
    mode: OriginMessageMode,
}

/// Queue the message in the origin session's input.
pub(in crate::session::tools) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let Some(scope) = runtime.context.aside.clone() else {
        return Err(super::ToolError::Rejected(
            forge_tools::toolsets::unavailable_reason(NAME),
        ));
    };
    let input: OriginMessage = super::invocation::decode_arguments(&invocation)?;
    let message = input.message.trim();
    crate::session::tools::error::ensure!(!message.is_empty(), "message must not be empty");
    let input_id = uuid::Uuid::new_v4().to_string();
    let origin = scope.sessions.get()
        .context("this Harness host cannot deliver messages between sessions")?
        .upgrade()
        .context("Harness is shutting down")?;
    origin.send_to_origin(
        &scope.origin.session_id,
        &input_id,
        scope.message(message),
        input.mode,
    ).await?;
    ControlToolResult::structured(SendReceipt {
        delivered: true,
        origin_session_id: &scope.origin.session_id,
        input_id,
    })
}
