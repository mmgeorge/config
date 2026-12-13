//! The `origin_message` tool, through which an aside session writes to the session it forked from.
//!
//! An aside reads its origin with the session-history tools and has no other way to affect it.
//! This tool is that one write: it queues a message in the origin's input, exactly where the
//! origin's user would have typed it. The origin's model receives it as a `<session_message>` that
//! names the aside, never as the user's own words, so another model's text cannot borrow the
//! origin user's authority.

use super::{ControlToolInvocation, ControlToolResult, ToolResult};
use crate::broker::session_message::{
    SessionMessage, SessionMessageDelivery, SessionMessageRouter,
};
use crate::session::{AsideOrigin, HarnessSession};
pub(super) use forge_tools::origin::{NAME, is_tool};
use serde::Deserialize;
#[derive(serde::Serialize)]
struct DeliveryReceipt<'a> {
    delivered: bool,
    origin_session_id: &'a str,
    input_id: String,
}
use std::sync::Arc;

/// Names an aside session's origin and carries its messages there.
pub(crate) struct AsideToolScope {
    origin: AsideOrigin,
    aside_session_id: String,
    aside_session_name: String,
    router: Arc<SessionMessageRouter>,
}

impl AsideToolScope {
    /// Build the scope for an aside session, or `None` for every other session.
    pub(crate) fn open(
        session: &HarnessSession,
        router: &Arc<SessionMessageRouter>,
    ) -> Option<Arc<Self>> {
        let origin = session.aside.clone()?;
        Some(Arc::new(Self {
            origin,
            aside_session_id: session.id.clone(),
            aside_session_name: session.name.clone(),
            router: Arc::clone(router),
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
    #[serde(default)]
    delivery: SessionMessageDelivery,
}

/// Queue the message in the origin session's input.
pub(in crate::tools) async fn execute(
    runtime: &mut super::runtime::ControlToolRuntime,
    invocation: ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> ToolResult<ControlToolResult> {
    let Some(scope) = runtime.context.aside.clone() else {
        return Err(super::ToolError::Rejected(super::unavailable_tool_reason(
            NAME,
        )));
    };
    let input: OriginMessage = super::invocation::decode_arguments(&invocation)?;
    let message = input.message.trim();
    crate::tools::error::ensure!(!message.is_empty(), "message must not be empty");
    let input_id = uuid::Uuid::new_v4().to_string();
    scope
        .router
        .deliver(SessionMessage {
            target_session_id: scope.origin.session_id.clone(),
            input_id: input_id.clone(),
            content: scope.message(message),
            delivery: input.delivery,
        })
        .await?;
    Ok(ControlToolResult {
        invocation: None,
        message: serde_json::to_value(DeliveryReceipt {
            delivered: true,
            origin_session_id: &scope.origin.session_id,
            input_id,
        })
        .expect("serialize origin delivery receipt")
        .to_string(),
    })
}
