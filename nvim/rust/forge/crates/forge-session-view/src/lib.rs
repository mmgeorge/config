//! Per-view transcript documents, section paging and revision delivery.
pub mod diff_view;
pub mod document;
pub mod entry;
mod failure;
pub mod history;
pub mod identity;
mod limits;
pub mod output;
pub mod presentation;
pub mod sections;
pub mod source_excerpt;
pub mod staging;
pub mod streaming;
mod tool_export;

pub use failure::TranscriptProjectionFailure;

pub mod error;
pub use error::SessionViewError;
