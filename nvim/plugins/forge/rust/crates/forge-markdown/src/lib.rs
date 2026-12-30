//! Render Markdown and suggestion fences as buffer blocks.

pub mod code;
mod error;
pub mod illustration;
pub mod markdown;
pub mod math;
mod preview;
mod service;
mod source_style;
pub mod suggestion;

pub use {
  error::MarkdownError,
  preview::{PreviewRequest, SuggestionContext},
  service::MarkdownService,
  source_style::SourceStyleRequest,
};
