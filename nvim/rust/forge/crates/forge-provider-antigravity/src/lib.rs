//! Antigravity ACP transport and session lifecycle.

mod attachments;
mod conversation;
mod error;
mod events;
mod input;
mod kind;
mod profile;
mod provider;
mod registration;
mod resources;
mod runtime;
mod session;
mod tools;
mod transport;

use kind::AcpKind;
use transport::response::PromptOutcome;
use transport::{AcpConnection, AcpConnectionError, AcpHandler, AcpLaunch, AcpRemoteFailure};

pub use provider::AcpProvider;
pub use registration::REGISTRATION;
pub use transport::AcpStreams;

#[cfg(test)]
mod session_fixture_test;
#[cfg(test)]
#[path = "../tests/support/mod.rs"]
mod support;
#[cfg(test)]
mod wire_fixture_test;
