//! Scripted, in-process provider for Forge Harness tests.
//!
//! [`REGISTRATION`] exposes the same provider contract as the native adapters.
//! Mock is excluded from the interactive provider picker. Its constructor returns
//! the adapter and a separate test control so a test can arrange a response
//! while Harness uses the ordinary provider API.
//!
//! # Session state
//!
//! `provider.rs` owns the binding map and delegates operations to `provider/`.
//! An owner identifies a thread across opens. A binding addresses one live
//! session, and a turn has its own invocation scope. Looking up a missing
//! binding never creates a replacement.
//!
//! Checkpoints live in memory on the provider's test control. Fork copies the
//! source history through the requested checkpoint, and rewind truncates the
//! owner's history. Closing a binding leaves that history available to a
//! subsequent open on the same provider. Separately, live instances using the
//! same runtime root share submitted input records so a test can inspect input
//! delivered to managed children. The registry holds weak references to those
//! records and provides no persistence across processes.
//!
//! # Turns and input
//!
//! `provider/prompt.rs` installs cancellation and settlement channels before
//! handing the turn to the shared runtime runner. `provider/script.rs` consumes
//! the owner's queued script. A script can delay acceptance until completion,
//! emit messages and tool calls, or choose a terminal outcome. Without a script,
//! the default response echoes the prompt and any steering received before the
//! response began. Planning and check setup can also invoke host tools.
//!
//! Steering targets the active invocation. The response worker takes the
//! accumulated steering and closes input in one transition. A hold before that
//! transition lets a test deliver steering deterministically. A collection
//! barrier instead keeps the worker's resources outstanding during cleanup.
//! `provider/interrupt.rs` cancels the matching invocation and observes its
//! retained settlement, even when the original caller has stopped waiting.
//!
//! # Test controls and limitations
//!
//! [`held_instance`] arms a response hold before returning the provider. Use
//! the test control to observe a pending response and release or cancel it.
//! `provider/fixtures.rs` also supports targeted failures such as a declined
//! compaction, a failed close, or an interrupt held until binding termination.
//!
//! Mock runs without a CLI or network transport. Terminating a binding drops
//! its ownership in memory. Background terminal listing and termination return
//! unsupported capability errors. The model and resource catalogs describe
//! fixture state. Scripted file edits and tool calls can still reach the host
//! and change the workspace, so use disposable fixture directories.

mod provider;
mod registration;

pub use provider::held_instance;
pub use registration::REGISTRATION;
