//! Render live and saved transcripts and maintain revisioned editor views.

pub mod action;
pub mod agent;
pub mod checks;
pub mod compaction;
pub mod diff_view;
pub mod entry_document;
pub mod duration;
mod entry;
pub mod event;
mod exchange_layout;
pub mod heading;
pub mod history;
pub mod identity;
mod inline;
mod layout;
pub mod message;
pub mod nodes;
pub mod output_document;
mod paging;
pub mod blocks;
pub mod question;
pub mod render;
pub mod rows;
pub mod saved;
pub mod sections;
pub mod source_excerpt;
mod input_rows;
pub mod status;
mod streaming;
pub mod tool_output;
pub mod tool_group;
pub mod tool_outcome;
mod transcript;
pub mod update;

pub mod error;
pub use input_rows::{PendingInputRows, PresentedInput};
pub use error::TranscriptError;
pub use transcript::{
    InlineOutputChange, NodePage, OpenTimes, PromptNavigation, SavedNode,
    SubmissionStatus, SubmissionUpdate, Transcript,
};
