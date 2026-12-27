//! Render live and saved transcripts and maintain revisioned editor views.

pub mod action;
pub mod agent;
pub mod blocks;
pub mod checks;
pub mod compaction;
pub mod diff_view;
pub mod duration;
mod entry;
pub mod entry_document;
pub mod event;
mod exchange_layout;
pub mod heading;
pub mod history;
pub mod identity;
mod inline;
mod input_rows;
mod layout;
pub mod message;
pub mod nodes;
pub mod output_document;
pub mod question;
pub mod render;
pub mod rows;
pub mod saved;
pub mod sections;
pub mod source_excerpt;
pub mod status;
mod streaming;
pub mod tool_group;
mod tool_outcome;
pub mod tool_output;
mod transcript;
pub mod update;

pub mod error;
pub(crate) use transcript::InlineOutputChange;
pub use {
  error::TranscriptError,
  input_rows::{PendingInputRows, PresentedInput},
  transcript::{NodePage, PromptNavigation, SavedNode, Transcript},
};
