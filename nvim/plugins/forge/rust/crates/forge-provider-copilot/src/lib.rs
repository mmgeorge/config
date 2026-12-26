//! GitHub Copilot SDK sessions and native event translation.
//!
//! Start in `provider.rs` for the Forge contract and follow each operation into
//! `provider/`. For example, `provider/steer.rs` decides whether the active turn
//! can accept more input, `input.rs` sends it, and `turn.rs` tracks which inputs
//! Copilot actually consumed.
//!
//! # Connection and session state
//!
//! [CopilotProvider] shares a single SDK client across bindings and discovery.
//! Temporary generation has its own native session and tool policy.
//! [CopilotProvider::attach_streams] accepts a caller-owned SDK transport.
//!
//! `provider/open.rs` registers a `CopilotBinding` before it creates or resumes the
//! Copilot session, so `provider/close.rs` can retire a session at any point of its
//! life. The binding in `provider/binding.rs` owns every resource of its thread:
//! the SDK session, the host's resource lease, terminals, the active turn, and
//! settlements. Copilot discovers its native skills and MCP servers. `thread_open.rs`
//! supplies explicit exclusions before startup, and the binding verifies overrides
//! before it admits prompts. `events/intake.rs` keeps draining the SDK subscription
//! between turns and tells the binding's terminals and compactions what changed, while
//! `provider/callbacks.rs` routes tool and permission requests to the invocation
//! that owns them. Harness makes the permission decision.
//!
//! A resumed event log can contain a tool call without a matching result.
//! `history_repair.rs` follows event ancestry through delegated agents because
//! a root abort can close that call without writing a result. Repair removes
//! only a proven incomplete tail, such as an unanswered request, and reads the
//! log again to verify the retained prefix. Ambiguous history blocks admission.
//!
//! # Turns and input
//!
//! `provider/prompt.rs` starts the turn and drives it to completion.
//! `provider/steer.rs` targets the same invocation with immediate delivery.
//! Both paths pass explicit attachments as file paths and use `session.send`.
//! For tracked input, the adapter records the native history boundary before
//! sending and the message ID when Copilot acknowledges it.
//!
//! Dispatch, acknowledgement and consumption can happen at different times.
//! Unlike an ordinary request in `transport/request.rs`, `input.rs` polls the SDK
//! call once under the turn's send lock. The SDK hands the frame to its writer
//! on that poll, so Forge can report dispatch and admit Stop while the reply
//! is outstanding. Copilot can still discard an acknowledged message from its
//! queue before the root turn starts.
//!
//! # Stop and shell commands
//!
//! When Harness requests withdrawal, `provider/interrupt.rs` first tries
//! `session.queue.withdrawMessage` for an eligible unanswered message, using
//! its ID and expected prompt. If Copilot refuses withdrawal or lacks that
//! method, the adapter follows the normal abort path. An early abort can race
//! a queued turn, so the adapter allows up to two seconds for native start
//! before sending `session.abort`. It then waits for pending sends and the
//! turn to settle. A failed or timed out interruption leaves the shared SDK client
//! running for its other bindings, and Harness decides whether to replace this one.
//!
//! Shell commands run in a private helper session beyond the model session's
//! abort. Steering releases a foreground wait and leaves the command running.
//! Stop also cancels the foreground launch. Because native cancellation can
//! stop only the wrapper, `tools/shell_session.rs` captures its descendants
//! before cancellation and stops verified survivors. Background tasks survive
//! Stop, including commands whose foreground wait already expired. They remain
//! available for explicit termination until they exit or the binding closes.
//!
//! # Capabilities and limitations
//!
//! `definition/src/lib.rs` declares support before runtime restrictions apply.
//! Check the operation module for the conditions that apply to a live session.
//!
//! - `provider/catalog.rs` can discover MCP servers for a workspace. Listing
//!   skills requires a live binding.
//! - `provider/configure.rs` checks explicit reasoning levels against the
//!   selected model. Resetting to the default requires a catalog entry marked
//!   as default.
//! - `provider/compact.rs` and `provider/history.rs` require an idle session for
//!   manual compaction and rewind. Rewind truncates native thread history.
//!   `provider/fork.rs` can instead branch at a verified checkpoint.

#![recursion_limit = "256"]

mod registration;
pub use file_change::SpillDirectory;
pub use provider::CopilotProvider;
pub use registration::REGISTRATION;

mod agent_settings;
mod catalog;
mod client;
mod client_generation;
mod compaction;
mod compaction_metrics;
mod context;
mod error;
mod events;
mod failure;
mod file_change;
mod fork_cut;
mod history_cleanup;
mod history_repair;
mod input;
mod instructions;
mod mcp;
mod provider;
mod runtime;
mod session_directory;
mod task;
mod terminal;
mod thread;
mod thread_open;
mod tools;
mod transport;
mod turn;
mod usage;
mod workspace_config;

use failure::CopilotError;

#[cfg(test)]
mod fixture;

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
    ) -> (copilot_sdk::Client, SdkPeer) {
        let (reader, writer, peer) = streams(handler);
        (
            copilot_sdk::Client::from_streams(
                copilot_sdk::ClientMode::CodingAgent,
                reader,
                writer,
                std::env::temp_dir(),
            )
            .expect("fixture streams form a client"),
            peer,
        )
    }
}
