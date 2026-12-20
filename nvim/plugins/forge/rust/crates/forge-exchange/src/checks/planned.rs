//! Validate retained planned test choices against captured check definitions.

mod execution;
pub mod inputs;
mod inventory;
mod resolution;

pub use execution::PlannedTestExecution;
pub use inventory::PlannedInventory;
