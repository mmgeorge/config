//! Antigravity adapter for the Agent Client Protocol (ACP).
//!
//! [`REGISTRATION`] constructs an [`AntigravityProvider`] without opening a thread.
//! `provider.rs` owns the live bindings and routes Harness operations to files
//! under `provider/`. The ACP requests and their replies meet in `transport/`.
//!
//! # Threads and native sessions
//!
//! The default command is `agy acp --process-per-session`. Each binding gets
//! its own connection. With [`AntigravityProvider::from_connector`], the caller supplies
//! fresh [`AcpStreams`] for each connection and owns the peer's lifetime.
//!
//! `provider/open.rs` reserves native history so two bindings cannot write
//! the same history. `profile.rs` prepares a private CLI profile, linking
//! durable history to Forge's state directory and keeping temporary history
//! inside the profile. `thread.rs` initializes ACP, passes the workspace
//! and MCP servers to `session/new` or `session/resume`, and rejects a resume
//! that returns a different session ID. The shared lifecycle in
//! `forge_provider_runtime::dedicated` collects the transport before releasing
//! history for another writer.
//!
//! Model discovery also needs a session because the session response carries
//! the catalog. Without a live binding, `provider/catalog.rs` opens a disposable
//! session with its own profile, omitting instructions and MCP servers.
//!
//! # Turns and input
//!
//! When the peer supports appending system instructions, the adapter sends
//! them at open. On resume the agent can retain its old system prompt, so
//! ordinary root prompts also carry the current instructions. Peers without
//! append support get this prelude on every ordinary root prompt because
//! compaction can silently remove earlier input. `input.rs` encodes turn-specific
//! Harness context in a `<forge>` block alongside the user's text.
//!
//! One turn can span several `session/prompt` requests. `provider/prompt.rs`
//! starts the turn and `provider/steer.rs` sends follow-up input while it runs.
//! The distinction between acceptance and completion matters for retries.
//!
//! - After dispatch, the first activity for the root turn can confirm receipt
//!   before the agent replies.
//! - When a steer takes over, the agent answers the preceding request. That
//!   reply confirms the steer. The agent continues working on the same turn.
//! - Without an earlier signal, the request's own reply confirms receipt.
//!   The turn waits for every steer and uses the last reply for its outcome
//!   and token counts. `callbacks.rs` tracks when the agent consumes each steer.
//!
//! `provider/session.rs` plugs the thread into that lifecycle, which starts,
//! interrupts and closes it. A stop targets the exact invocation. The transport blocks
//! further sends and issues one `session/cancel` if replies are outstanding.
//! The adapter revokes callbacks and waits for settlement while keeping the
//! binding alive. It cannot withdraw input from the agent.
//!
//! # Capabilities and limitations
//!
//! The definition crate declares initial support. The handshake determines
//! image input and subagent observation, and the session catalog determines
//! reasoning effort choices. `attachments.rs` rejects images before dispatch
//! when the peer lacks image support.
//!
//! - Interactive and child sessions inherit native customizations. Private
//!   manifests point at the original bundles and apply skill exclusions.
//!   ACP accepts explicit MCP launches alongside inherited servers. The
//!   catalog describes configuration because ACP does not report readiness.
//!   Changes apply on the next open. Workspace MCP overrides that would
//!   require editing a native workspace file fail before agent startup.
//! - Enterprise terminal policy can limit permission callbacks. File diffs
//!   can arrive as unstructured text. Forge disables the native scheduler.
//! - The adapter can fork the current history when the agent advertises session
//!   forks. It cannot fork at a checkpoint, rewind native history, request compaction,
//!   or list or terminate background terminals. `events/` can still report
//!   compaction when the agent supplies evidence of it.

mod attachments;
mod callbacks;
mod error;
mod events;
mod input;
mod models;
mod profile;
mod provider;
mod registration;
mod runtime;
mod thread;
mod tools;
mod transport;

use transport::response::PromptOutcome;
use transport::{AcpConnection, AcpConnectionError, AcpHandler, AcpLaunch, AcpRemoteFailure};

pub use provider::AntigravityProvider;
pub use registration::REGISTRATION;
pub use transport::AcpStreams;

#[cfg(test)]
mod session_fixture_test;
#[cfg(test)]
#[path = "../tests/support/mod.rs"]
mod support;
#[cfg(test)]
mod wire_fixture_test;
