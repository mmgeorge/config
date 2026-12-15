//! Define control tools and validate their inputs without acquiring execution authority.

pub mod agents;
pub mod checks;
pub mod compact;
pub mod config;
mod failure;
pub mod goals;
mod invocation;
pub mod lsp;
pub mod origin;
pub mod plan;
pub mod questions;
mod registry;
pub mod report;
pub mod repository;
mod schema;
pub mod session;
pub mod toolsets;

pub use failure::{ControlToolArgumentError, ControlToolViolation, Expectation, ExpectedType};
pub use forge_provider_api::control::ControlToolDefinition;
pub use invocation::{ArgumentError, LspDecodeError, ToolRequest, decode_arguments};
pub use registry::{Catalog, Eligibility, allows_discussion_tool, is_read_only};

/// Measure tool output against a transport byte budget without allocating the encoded payload.
pub fn encoded_size(value: &(impl serde::Serialize + ?Sized)) -> serde_json::Result<usize> {
    #[derive(Default)]
    struct ByteCounter(usize);

    impl std::io::Write for ByteCounter {
        fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
            self.0 = self
                .0
                .checked_add(bytes.len())
                .ok_or_else(|| std::io::Error::other("encoded byte count overflow"))?;
            Ok(bytes.len())
        }

        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    let mut count = ByteCounter::default();
    serde_json::to_writer(&mut count, value)?;
    Ok(count.0)
}
