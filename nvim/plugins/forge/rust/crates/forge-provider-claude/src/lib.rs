//! Claude Code through its native stream-json protocol.
//!
//! # Connection and session state
//!
//! [`ClaudeProvider`] runs a dedicated `claude -p` process for each live binding. The
//! `transport` module multiplexes user input, control requests and replies over the
//! same stream-json connection. The reader routes output to `session/events` for
//! translation into Forge events. Permission requests and SDK MCP host tool calls
//! travel back to Harness for decisions and execution.
//!
//! `provider/open.rs` reserves the native session ID so another Forge thread cannot
//! resume the same history while its owner still holds it. A binding can outlive
//! its process. Claude discovers native resources at launch. Changing skill or
//! MCP overrides replaces the CLI with process-local settings and resumes the
//! session, while model, effort and permission mode use live controls. Closing a
//! binding collects its process and readers before releasing the history.
//!
//! Temporary generation uses `--no-session-persistence`. Opening a temporary session
//! with host tools, a tool endpoint, selected skills or MCP servers fails admission.
//!
//! # Turns and input
//!
//! `provider/prompt.rs` starts a turn and `provider/steer.rs` addresses an existing
//! invocation. Both use `provider/input.rs` to write a user frame with a fresh UUID.
//! The write confirms dispatch. A CLI `command_lifecycle` acknowledgement such as
//! `queued` establishes acceptance. For tracked steering, Forge also correlates
//! `started` with the submission. Context-only steering has no submission ID.
//! A queued steer can start another CLI step within the same Forge turn, so text
//! emitted while it waits cannot yet be treated as the final answer.
//!
//! Stop sends a native interrupt and keeps the conversation open. The turn driver
//! waits for outstanding steering deliveries and revokes callbacks before releasing
//! the invocation. If the CLI stays silent through the interrupt grace period, the
//! adapter invalidates the binding and reports failure to Harness.
//!
//! Claude can retain an unanswered request next to the next user message and act
//! on both. Before continuing, `provider/interrupt.rs` tries to resume just before
//! that request and append a note to preserve the shortened branch. If the resume
//! point is unknown or the CLI refuses it, a note explicitly withdraws the request.
//! This repair cannot prove the input went unread. `provider/retract.rs` reports
//! `NeverConsumed` only for a recorded rejection of the exact submission attempt.
//!
//! # Capabilities and limitations
//!
//! - Fork copies settled history into a separate session. Rewind needs a retained
//!   checkpoint in the current transcript chain, so it cannot remove the first
//!   interaction or cross a compaction boundary. See `provider/history.rs`.
//! - Manual compaction sends `/compact` on an idle binding. The adapter tracks it
//!   by Forge operation ID and requires explicit completion evidence for success.
//! - Effort levels depend on the selected model's advertised choices. The adapter
//!   rejects custom context windows, nonstandard service tiers, OS sandboxing and
//!   explicit isolation modes. Background terminal listing and termination are
//!   unavailable.
//! - MCP status comes from the live session. MCP launch settings cannot specify a
//!   timeout, a working directory or an allowlist of individual tools.
//! - Forge manages agents, plans, tasks and questions. The adapter disables their
//!   native counterparts and automatic memory writes. See `definition/src/features.rs`.

mod registration;
pub use registration::REGISTRATION;

mod process;
mod profile;
mod provider;

/// The foreground Agent tool accepts family aliases rather than versioned model IDs.
const AGENT_MODELS: &[&str] = &["sonnet", "opus", "haiku", "fable"];
mod recovery;
mod session;
mod tools;
mod transport;

pub use process::{ClaudeCommand, ClaudeLauncher};
pub use provider::ClaudeProvider;
pub use transport::ProcessIo;
