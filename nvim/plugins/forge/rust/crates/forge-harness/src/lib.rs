// Checking the session registry's Send and Sync bounds exceeds the default depth.
#![recursion_limit = "256"]
// Tests build fixtures and inject storage faults through handles of their own, which the
// production rule in `clippy.toml` forbids.
#![cfg_attr(test, allow(clippy::disallowed_methods))]

#[cfg(test)]
extern crate self as forge_harness;

/// Own global resources and the session registry.
pub mod harness;

/// Provide a common time source without a session dependency.
pub mod clock;

pub use harness::{Harness, HarnessBuilder, ResourceSession};

pub mod error;

pub use error::HarnessError;

/// Typed file attachments captured independently of prompt text.
pub mod attachment;

pub mod background;

pub(crate) use forge_protocol::codec;

pub(crate) mod declaration;

/// Host-side conversion for formulas in generated Markdown documents.
pub mod markdown_math;

/// Global Harper linter configuration.
pub mod harper_settings;


pub mod protocol;

pub mod session;

pub mod session_info;
pub mod task;
pub mod plan;
pub(crate) mod plan_answer;
pub(crate) mod task_selection;

pub mod settings;

pub mod skill;

/// Adapt saved records to live session operations.
pub mod history;

pub mod trace;

pub mod workspace;

pub(crate) mod workspace_lock;
