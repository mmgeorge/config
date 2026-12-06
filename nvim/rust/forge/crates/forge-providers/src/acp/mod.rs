mod attachments;
mod connection;
mod kind;
mod resources;
pub(crate) use kind::AcpKind;
pub(crate) use resources::mcp_launch_incompatibility;
mod profile;
mod response;

pub use connection::{AcpConnection, AcpConnectionError, AcpHandler, AcpLaunch, AcpRemoteFailure};
pub(crate) use response::PromptOutcome;
pub mod runtime;

pub mod submission;

pub mod permission;
pub mod session;

pub mod conversation;

pub(crate) mod provider;

#[cfg(test)]
mod in_memory_peer;
#[cfg(test)]
mod session_fixture_test;
#[cfg(test)]
mod wire_fixture_test;

mod tool_semantics;
mod transcript;

fn timestamp() -> i64 {
    i64::try_from(
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis(),
    )
    .unwrap_or(i64::MAX)
}
