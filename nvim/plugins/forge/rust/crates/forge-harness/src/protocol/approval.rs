//! Editor choices for a pending approval.
pub use crate::session::provider::approval::{ApprovalAnswer, ApprovalRequestView};
pub use forge_exchange::approval::{ApprovalScope, PermissionApprovalRequest};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};

/// Apply only the exact choices the user made for this request.
#[derive(Serialize, Deserialize)]
pub struct Resolve {
    pub approval_id: String,
    pub answer_list: Vec<ApprovalAnswer>,
}

impl RpcRequest for Resolve {
    const METHOD: &'static str = "session.active.approval.resolve";
    type Response = Resolution;
}

/// Publish the resolved approval to the editor.
#[derive(Serialize, Deserialize)]
pub struct Resolution {
    pub resolved: bool,
    pub approval: ApprovalRequestView,
}
