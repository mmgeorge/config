//! Harness approval presentation and policy-choice records.
//!
//! Native adapters translate permission requests into semantic targets and receive only the
//! normalized `PermissionResponse`. Titles, offered rule choices, and resolution provenance
//! belong to host policy. The exchange retains the command ranges and deadlines shown to users.
use crate::session::approvals::directory::DirectoryGrant;
use crate::session::{InputDeadline, ResolutionSource};
use serde::{Deserialize, Serialize};

/// Record the host decision selected for one approval item.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ApprovalResolution {
    AllowOnce,
    AllowExact,
    AllowBroad,
    DenyOnce,
    DenyExact,
    DenyBroad,
    /// Automatic denial by saved permissions or filesystem access policy.
    DenyPolicy,
    /// Automatic denial because approval prompts are disabled.
    DenyMode,
    /// Rejects an expired request without recording a persistent rule.
    TimedOut,
    Cancel,
}

/// Offer one host policy decision, with the rules or grant it would persist.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalChoice {
    pub id: String,
    pub label: String,
    pub resolution: ApprovalResolution,
    #[serde(default)]
    pub rule_list: Vec<(String, String)>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub directory: Option<DirectoryGrant>,
}

/// Present one pending host approval with its owner and item choices.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ApprovalRequestView {
    pub id: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub execution_owner: Option<crate::session::provider::ThreadOwner>,
    pub exchange_id: Option<String>,
    pub turn_id: Option<forge_provider_api::TurnId>,
    pub provider: Option<forge_provider_api::ProviderId>,
    pub reason: Option<String>,
    pub item_list: Vec<ApprovalItem>,
    /// Captures the original deadline independently of the active window.
    #[serde(default)]
    pub deadline: Option<InputDeadline>,
    /// Distinguishes automatic rejection from an explicit user decision.
    #[serde(default)]
    pub resolution_source: ResolutionSource,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// One unapproved target with choices scoped to that target.
pub struct ApprovalItem {
    pub id: String,
    pub title: String,
    pub detail: String,
    /// Full source commands containing this target, with all matching executable occurrences.
    pub command_list: Vec<ApprovalCommand>,
    pub choice_list: Vec<ApprovalChoice>,
}

pub use forge_exchange::approval::ApprovalCommand;

#[derive(Clone, Debug, Deserialize, Serialize)]
/// An explicit choice for one item in a pending approval request.
pub struct ApprovalAnswer {
    pub item_id: String,
    pub choice_id: String,
}
