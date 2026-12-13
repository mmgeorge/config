//! Indexed history, content, and lifecycle facts for the next state version.

use forge_harness_storage::activity;
pub(in crate::storage) mod admission;
mod artifact;
pub(crate) use forge_harness_storage::authored_prompt;
mod check;
pub(super) mod checkpoint;
pub(super) use forge_harness_storage::artifact::checkpoint_identity;
use forge_harness_storage::notice;
mod compaction;
pub(super) mod configuration;

use forge_harness_storage::context_growth;
/// Read a continued chat's source lineage into a `<handoff>` and decide whether it is still owed.
mod continuation;
mod delegation;
mod execution;
pub(super) use execution::{
    commit_message, commit_native_start, commit_resident_retained_terminal, commit_terminal,
};
mod exchange;
mod exchange_summary;
pub(super) use exchange::host_effect::record as record_host_file_change;
pub(super) use exchange::report::record as record_implementation_report;
mod fork;
use forge_harness_storage::fork_lineage;
#[cfg(test)]
mod lineage;
use forge_harness_storage::message;
#[cfg(test)]
mod message_tests;
pub(crate) mod pending_messages;
mod plan;
mod projection;
pub use projection::IndexedPlanPatch;
pub(crate) use projection::{
    DocumentBodyPage, DocumentPage, DocumentTextBody, DocumentTextRole, SavedTranscriptTarget,
    render_resident_compaction,
};
mod prompt;
pub(crate) mod question;
mod recovery;
mod retention;
#[cfg(test)]
use forge_harness_storage::schema;
pub use retention::reclaim_idle_objects;
pub(super) mod session;
#[cfg(test)]
pub(super) use schema::REVISION;
#[cfg(test)]
pub(super) mod state_code;
mod steering;
pub(crate) use steering::prepare_pending_steering;
pub(super) use steering::{
    confirm_resumed_steering_at_start, retain_accepted as retain_accepted_steering,
    retain_carried_steering, retain_pending_steering,
};
mod tool;
use forge_harness_storage::admitted_input;
pub use tool::changes::IndexedFileChanges;
mod performance;
mod transcript;
mod turn;
pub(super) mod usage;
