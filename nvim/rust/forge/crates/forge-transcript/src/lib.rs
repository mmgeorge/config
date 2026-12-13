//! Render shared live and saved transcript rows from prepared facts.

pub mod agent;
pub mod checks;
pub mod compaction;
pub mod discussion;
pub mod duration;
pub mod event;
pub mod heading;
pub mod identity;
pub mod inline;
pub mod layout;
pub mod message;
pub mod nodes;
pub mod tool;
pub mod tool_group;
pub mod transcript;

pub mod error;
pub use error::TranscriptError;
