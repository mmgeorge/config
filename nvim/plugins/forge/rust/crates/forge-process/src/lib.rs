//! Native executable lookup, process ownership, containment and collection.
//!
//! # Choosing a process lifetime
//!
//! Use [`check::CheckChild`] for a command whose root process decides the
//! outcome. Checks use **cleanup on root exit**. On Windows the root status is
//! preserved, then any remaining members of its own job are terminated and
//! collected. A CLI must join any workers whose output or effects it needs
//! before it exits.
//!
//! Use [`process::spawn_owned`] or [`process::ProcessOwner::spawn`] directly
//! when descendants may legitimately finish work after the root exits. Ordinary
//! `wait()` on Windows waits for the job to empty. A background helper can keep
//! that wait pending even after the root reports success and closes its pipes.
//! The check policy uses `wait_with_cleanup_on_root_exit()` instead. On Unix
//! both waits use the existing process group collector. Neither proves that
//! escaped or reparented processes exited.
//!
//! Drain piped output concurrently with either wait. On cancellation, terminate
//! and collect the owned tree before releasing the operation's repository
//! lease.

pub mod check;
pub mod containment;
pub mod process;
pub mod process_tree;
