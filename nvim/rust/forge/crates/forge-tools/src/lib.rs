//! Define control tools and validate their inputs without acquiring execution authority.

pub mod agents;
pub mod checks;
pub mod compact;
pub mod config;
mod failure;
pub mod goals;
mod invocation;
pub mod lsp;
pub mod origin;
pub mod plan;
pub mod questions;
mod registry;
pub mod repository;
mod schema;
pub mod session;
pub mod toolsets;

pub use failure::{ControlToolArgumentError, ControlToolViolation};
pub use forge_provider_api::control::ControlToolDefinition;
pub use invocation::{ArgumentError, decode_arguments, validate_arguments};
pub use registry::{Catalog, Eligibility, allows_discussion_tool, is_read_only};
