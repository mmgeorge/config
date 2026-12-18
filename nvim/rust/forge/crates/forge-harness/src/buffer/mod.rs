mod changes;
pub(crate) use forge_buffer::check_display;
mod duration;
mod layout;
pub(crate) mod linked_diff;
pub(crate) use forge_transcript::message;
pub(crate) use forge_transcript::nodes;
pub use forge_transcript::nodes::{NodeAction, NodeRequest};
pub mod projection;
mod question;
pub mod session;
mod source_excerpt;
pub use source_excerpt::suggestion_source;
mod status;
mod syntax;
pub use forge_transcript::tool;
pub(crate) mod tool_outcome;
pub use forge_transcript::transcript;

pub use forge_diff_view::code::markdown_code_decorate;
pub use forge_session_view::{TranscriptProjectionFailure, document, identity, output, sections};

pub(crate) mod saved_diff;
