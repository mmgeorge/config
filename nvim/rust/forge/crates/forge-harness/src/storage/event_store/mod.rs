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
mod continuation;
mod delegation;
mod delivery;
mod execution;
mod file_paths;
pub(super) use execution::{
    commit_message, commit_message_append, commit_native_start, commit_terminal,
};
mod exchange;
pub(super) use exchange::read_state;
mod exchange_summary;
pub(super) use exchange::host_effect::record as record_host_file_change;
pub(super) use exchange::report::record as record_implementation_report;
pub(super) use exchange::wait::release_accepted_input_wait;
mod fork;
pub(super) mod inspection;
mod item;
mod lineage;
mod message;
mod plan;
mod projection;
pub(crate) use projection::{
    DocumentBodyPage, DocumentPage, DocumentTextBody, DocumentTextRole, IndexedPlanPatch,
};
mod prompt;
pub(crate) mod question;
mod recovery;
mod recovery_packet;
mod retention;
pub use retention::reclaim_idle_objects;
mod schema;
pub(super) mod session;
pub(super) use schema::{initialize_current, validate_current};
pub(crate) use session::InheritedForkCheckpoint;
pub(super) mod state_code;
mod steering;
mod timeline_manifest;
pub(super) use steering::{
    confirm_resumed_steering_at_start, dispatch_source, retain_steering_source_slot,
};
pub(super) use timeline_manifest::capture_terminal_timeline;
mod tool;
pub use tool::changes::IndexedFileChanges;
mod admitted_input;
mod transcript;
mod turn;
mod usage;
