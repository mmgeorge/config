//! Forge's adapter for the Codex app-server.
//!
//! [`REGISTRATION`] pairs the capabilities in `definition/src/lib.rs` with the
//! adapter factory. Start in `provider.rs` for the provider contract and follow
//! each operation into `provider/`. The adapter keeps three identities separate.
//! A Forge binding owns a live connection and event stream, a native thread
//! identifies resumable history, and a native turn identifies work within it.
//!
//! # Connection and session state
//!
//! Compatible sessions share one managed app-server and keep separate binding sockets.
//! [`local_app_server`] instead connects to a caller-owned server on IPv4 loopback.
//! The caller must keep it running through adapter shutdown. Both paths use
//! WebSocket RPC in `transport/`. On connection, `provider/open.rs` sends
//! `initialize`, validates the reported runtime version and sends `initialized`.
//!
//! Opening reserves the history against concurrent writers and calls
//! `thread/start` or `thread/resume`. Codex can assign a thread ID before it
//! saves its history. If Stop wins that race, a later resume can report
//! that the thread has no saved history. Only that specific resume failure lets
//! the adapter start fresh. Other failures propagate to Harness.
//!
//! Update model defaults and native sandbox policy on the live thread. A loaded
//! thread can ignore settings passed to resume, so release its writer before
//! applying resources that require replacement.
//! A fresh thread can be replaced with a new one only until the first possible
//! input write. After that, even a lost acknowledgement requires preserving
//! its history. During writer release, `provider/close.rs` subscribes to
//! `thread/closed` before unsubscribing and checks loaded threads to handle a
//! writer that already closed. A fork also creates a writer in the source
//! process, which `provider/fork.rs` releases before handing off the copy.
//!
//! # Turns and input
//!
//! Before `turn/start`, `developer_messages.rs` delivers changed Forge context as a
//! developer message through `thread/inject_items`. On runtimes without that
//! method, context travels in user input. A steer carries its own input and
//! attachments without repeating standing context. `provider/steer.rs` sends
//! `turn/steer` with the expected turn ID so late input cannot start a new turn.
//! For tracked input, `provider/input.rs` encodes both submission and attempt
//! IDs in the client message ID so an echo identifies the exact attempt.
//!
//! The adapter confirms handoff after writing the native request. Admission in `provider/prompt.rs`
//! can learn the native turn ID from either the reply or a matching
//! `turn/started` notification. It preserves early notifications for the turn
//! reader, so Stop can target a known turn even if the reply is still pending.
//! The reader in `provider/turn.rs` routes observations through `events/` and
//! native tool and approval requests through `provider/callback.rs`. Harness
//! decides whether to allow the action. `tools/approval.rs` translates its
//! decision into the native response.
//!
//! Stop targets the original invocation. `provider/interrupt.rs` sends
//! `turn/interrupt` for the root and known active descendant turns. Codex can
//! acknowledge a start before the turn becomes interruptible. If it reports
//! no active turn, later root notifications drive retries until Codex accepts the interrupt or the turn ends. Independent background terminals have their own IDs and
//! termination requests in `provider/terminal.rs`.
//!
//! # Capabilities and limitations
//!
//! - Model, reasoning effort and speed controls are available. The adapter
//!   rejects explicit context-window selection. Temporary sessions reject
//!   host tools, tool endpoints, skills and MCP resources.
//! - Manual compaction requires an idle thread. Codex runs
//!   `thread/compact/start` as a native turn, but `provider/compact.rs` assigns
//!   its observations to the compaction operation. The adapter advertises
//!   lifecycle events without a summary, metrics or background compaction.
//! - Thread rewind keeps the checkpoint turn. `provider/history.rs`
//!   calls `thread/revert` before its successor. An injected developer message
//!   preceding the discarded turn can survive that cut, so the adapter tries
//!   to append a note voiding the discarded instructions. Failure to add the
//!   note leaves the completed rewind intact.
//! - Input retraction also removes a whole turn. `provider/retract.rs` requires
//!   an output-free cancellation at the newest boundary and refuses to remove
//!   another input with it. A runtime that rejects the operation without
//!   changing history leaves the cancelled turn in place. If the adapter
//!   cannot verify the result after mutation, it blocks further input.

mod attachments;
mod catalog;
mod error;
mod events;
mod operation;
mod provider;
mod registration;
mod resources;
mod runtime;
mod security;
mod tools;
mod transport;
mod developer_messages;

pub use provider::local_app_server;
pub use registration::REGISTRATION;
