//! Own adapter processes, event decoding and live check output.

mod watchdog;
pub(crate) use forge_checks::adapter::CargoOptions;
pub use {
  forge_checks::{
    LiveCheckOutput, OutputFormat,
    adapter::{AdapterConfig, RustFormatOptions},
  },
  watchdog::CheckWatchdog,
};

mod cargo;
use forge_checks::discovery as contract;
pub mod events;
mod interface;
mod process;
mod rust_format;
mod rust_nextest;
mod vitest;

pub(crate) use contract::TestItem;
pub use {
  cargo::CargoAdapter,
  contract::{AdapterError, PathSelection, RunExit, TestItemId, TestSelection},
  forge_checks::adapter_result::{AdapterProgress, AdapterResult},
  interface::AdapterContext,
  process::{AdapterProcesses, ProcessSpec},
  rust_format::RustFormatAdapter,
  rust_nextest::RustNextestAdapter,
  vitest::VitestAdapter,
};
