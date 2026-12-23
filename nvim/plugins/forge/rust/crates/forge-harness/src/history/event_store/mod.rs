//! Indexed history, content, and lifecycle facts for the next state version.

use forge_history::activity;
pub(in crate::history) mod admission;
mod artifact;
pub(crate) use forge_history::authored_prompt;
mod check;
pub(super) mod checkpoint;
pub(super) use forge_history::artifact::checkpoint_identity;
use forge_history::notice;
mod compaction;
pub(super) mod configuration;

use forge_history::context_growth;
/// Read a continued chat's source lineage into a `<handoff>` and decide whether it is still owed.
mod continuation;
mod execution;
#[cfg(test)]
pub(super) use execution::commit_message;
#[cfg(test)]
pub(super) use execution::{
    commit_native_start, commit_resident_retained_terminal, commit_terminal,
};
mod exchange;
mod exchange_summary;
pub(super) use exchange::host_effect::record as record_host_file_change;
pub(super) use exchange::report::record as record_implementation_report;
mod fork;
use forge_history::fork_lineage;
use forge_history::message;
pub(crate) use fork::PreparedSessionFork;
pub(crate) mod pending_messages;
mod plan;
mod projection;
pub use projection::IndexedPlanPatch;
pub(crate) use projection::display::fork_notice;
pub(crate) use projection::{
    DocumentBodyPage, DocumentPage, DocumentTextBody, DocumentTextRole, render_resident_compaction,
};
pub use projection::{SavedTranscriptDetail, SavedTranscriptTarget};
mod prompt;
pub(crate) mod question;
mod retention;
pub use retention::prune_history;
pub(super) mod session;
pub(super) mod settlement;
pub(crate) use settlement::{DeferredSteerRow, SettledObservedChild, SettlementPayload};
#[cfg(test)]
pub(super) mod state_code;
mod steering;
pub(crate) use steering::prepare_pending_steering;
pub(super) use steering::retain_accepted as retain_accepted_steering;
#[cfg(test)]
pub(super) use steering::{confirm_resumed_steering_at_start, retain_pending_steering};
pub(super) mod tool;
use forge_history::admitted_input;
pub use tool::changes::IndexedFileChanges;
mod performance;
mod transcript;
mod turn;
pub(super) mod usage;
