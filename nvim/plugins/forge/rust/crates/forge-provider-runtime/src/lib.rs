//! Binding execution, resource ownership and normalization shared by native
//! adapters.

pub mod agent;
pub mod dedicated;
pub mod error;
pub mod instructions;
pub mod operations;
pub mod pending_input;
pub mod profile;
pub mod prompt;
pub mod resource_cleanup;
pub mod retained_task;
pub mod running_operation;
pub mod settlement;
pub mod terminal;
pub mod thread_name;
pub mod tool_display;
pub mod turn_runner;

#[cfg(feature = "test-fixtures")]
pub mod test_fixtures;
