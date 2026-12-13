//! Antigravity ACP transport and session lifecycle.

mod native_error;
mod registration;
pub use registration::REGISTRATION;

mod attachments;
mod connection;
mod kind;
mod resources;
use kind::AcpKind;
mod profile;
mod response;

use connection::{AcpConnection, AcpConnectionError, AcpHandler, AcpLaunch, AcpRemoteFailure};
use response::PromptOutcome;
mod runtime;

mod submission;
mod wire;

mod permission;
mod session;

mod conversation;

mod provider;
pub use connection::AcpStreams;
pub use provider::AcpProvider;

#[cfg(test)]
mod session_fixture_test;
#[cfg(test)]
#[path = "../tests/support/mod.rs"]
mod support;
#[cfg(test)]
mod wire_fixture_test;

mod tool_semantics;
mod transcript;
