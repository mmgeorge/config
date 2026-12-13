//! Claude Code through its native stream-json protocol.
//!
//! Forge launches `claude -p` with stream-json input and output, owns the control channel
//! (permissions, SDK MCP host tools, interrupts, model and mode changes), and decodes the
//! native event stream into provider events.

mod registration;
pub use registration::REGISTRATION;

mod process;
mod profile;
mod provider;
mod recovery;
mod session;
mod tools;
mod transport;

pub use process::{ClaudeCommand, ClaudeLauncher};
pub use provider::ClaudeProvider;
pub use transport::ProcessIo;
