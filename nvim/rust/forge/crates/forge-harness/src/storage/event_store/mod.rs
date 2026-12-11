//! Indexed history, content, and lifecycle facts for the next state version.

mod activity;
pub(in crate::storage) mod admission;
mod artifact;
pub(crate) mod authored_prompt;
mod check;
pub(super) mod checklist;
pub(super) mod checkpoint;
mod notice;
pub(super) use artifact::checkpoint_identity;
mod compaction;
pub(super) mod configuration;
mod content;
mod context_growth;
/// Read a continued chat's source lineage into a `<handoff>` and decide whether it is still owed.
mod continuation;
mod delegation;
mod execution;
mod file_paths;
pub(super) use execution::{
    commit_message, commit_native_start, commit_resident_retained_terminal, commit_terminal,
};
mod exchange;
mod exchange_summary;
pub(super) use exchange::host_effect::record as record_host_file_change;
pub(super) use exchange::report::record as record_implementation_report;
mod fork;
mod fork_lineage;
pub(super) mod inspection;
#[cfg(test)]
mod lineage;
mod message;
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
pub use retention::reclaim_idle_objects;
mod schema;
pub(super) mod session;
#[cfg(test)]
pub(super) use schema::REVISION;
pub(super) use schema::{initialize_current, migrate, migration_needed, validate_current};
pub(super) mod state_code;
mod steering;
pub(crate) use steering::prepare_pending_steering;
pub(super) use steering::{
    confirm_resumed_steering_at_start, retain_accepted as retain_accepted_steering,
    retain_carried_steering, retain_pending_steering,
};
mod tool;
pub use tool::changes::IndexedFileChanges;
mod admitted_input;
mod performance;
mod transcript;
mod turn;
pub(super) mod usage;
