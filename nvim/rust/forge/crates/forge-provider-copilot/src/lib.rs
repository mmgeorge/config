//! GitHub Copilot SDK sessions and native event translation.

#![recursion_limit = "256"]

mod registration;
pub use file_change::SpillDirectory;
pub use provider::CopilotProvider;
pub use registration::REGISTRATION;

mod catalog;
mod client_generation;
mod compaction;
mod control;
mod decode;
mod error;
mod event_decoder;
mod event_stream;
mod file_change;
#[cfg(test)]
mod fixture;
mod handle;
mod history_repair;
mod input;
mod instructions;
mod intake;
mod mcp;
mod message_state;
mod operation;
mod permission;
mod prompt;
mod provider;
mod request;
mod runtime;
mod session;
mod session_directory;
mod sessions;
mod shell_session;
mod shell_tools;
mod task;
mod terminal;
mod turn;
mod usage;
mod wire;

mod compaction_metrics;
mod tool_semantics;
mod workspace_config;

#[cfg(test)]
#[path = "../tests/adapter/test_peer.rs"]
#[expect(
    dead_code,
    reason = "Only integration cases inject deferred notifications through the peer writer"
)]
mod test_peer;

#[cfg(test)]
#[path = "../tests/adapter/support.rs"]
mod support;

#[cfg(test)]
mod test_client {
    use super::test_peer::{SdkPeer, streams};
    /// Connect a real SDK client to a deterministic handler for native protocol requests.
    pub(super) fn client(
        handler: impl FnMut(&crate::test_peer::Request) -> Vec<super::test_peer::Outbound>
        + Send
        + 'static,
    ) -> (github_copilot_sdk::Client, SdkPeer) {
        let (reader, writer, peer) = streams(handler);
        (
            github_copilot_sdk::Client::from_streams(reader, writer, std::env::temp_dir())
                .expect("fixture streams form a client"),
            peer,
        )
    }
}
