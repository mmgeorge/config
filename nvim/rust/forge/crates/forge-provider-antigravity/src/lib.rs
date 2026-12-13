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

mod permission;
mod session;

mod conversation;

mod provider;

#[cfg(test)]
mod in_memory_peer;
#[cfg(test)]
mod session_fixture_test;
#[cfg(test)]
mod wire_fixture_test;

mod tool_semantics;
mod transcript;
