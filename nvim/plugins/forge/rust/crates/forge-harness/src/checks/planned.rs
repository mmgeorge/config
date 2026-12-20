//! Resolve authored plan tests through captured adapter inventories.

mod runtime;

pub use forge_exchange::checks::planned::PlannedTestExecution;
pub(super) use forge_exchange::checks::planned::{PlannedInventory, inputs};
pub(super) use runtime::{finish_run, resolve_run, validate_inputs};
