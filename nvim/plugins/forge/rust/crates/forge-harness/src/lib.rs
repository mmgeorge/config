// Proving Send for the broker's nested async futures exceeds the default depth.
#![recursion_limit = "256"]
// Tests build fixtures and inject storage faults through handles of their own, which the
// production rule in `clippy.toml` forbids.
#![cfg_attr(test, allow(clippy::disallowed_methods))]

#[cfg(test)]
extern crate self as forge_harness;

mod embedded;
pub use embedded::{Harness, HarnessBuilder, ResourceSession};
pub mod error;
pub use error::HarnessError;

pub mod admission;
pub mod agent;
/// Typed file attachments captured independently of prompt text.
pub mod attachment;
pub mod broker;
pub mod buffer;
pub mod checkpoint;
/// Project check configuration, execution, and recorded results.
pub mod checks;
pub mod generation;
pub(crate) use forge_protocol::codec;
pub mod command;
pub(crate) mod declaration;
pub mod exchange;
pub mod goal;
pub(crate) mod input;
/// Host-side conversion for formulas in generated Markdown documents.
pub mod markdown_math;
/// Global Harper linter configuration.
pub mod harper_settings;
pub mod permissions;
pub mod plan;
pub(crate) mod process;
pub mod protocol;
pub mod provider;
pub(crate) mod question;
pub mod service;
pub mod session;
pub mod settings;
pub mod skill;
pub mod storage;
pub mod task;
pub mod timeline;
pub mod tools;
pub mod trace;
pub mod turn;
pub mod workspace;
pub(crate) mod workspace_lock;
