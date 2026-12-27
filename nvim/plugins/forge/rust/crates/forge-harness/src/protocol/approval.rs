//! Editor choices for a pending approval.
pub use forge_exchange::approval::{ApprovalScope, PermissionApprovalRequest};
use {
  forge_protocol::RpcRequest,
  serde::{Deserialize, Serialize},
};

/// Select one offered choice for an item in a pending approval.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalAnswer {
  pub item_id: String,
  pub choice_id: String,
}

/// Apply only the exact choices the user made for this request.
#[derive(Serialize, Deserialize)]
pub struct Resolve {
  pub approval_id: String,
  pub answer_list: Vec<ApprovalAnswer>,
}

impl RpcRequest for Resolve {
  type Response = Resolution;

  const METHOD: &'static str = "session.active.approval.resolve";
}

/// Confirm that the approval was resolved.
#[derive(Serialize, Deserialize)]
pub struct Resolution {
  pub(crate) resolved: bool,
}
