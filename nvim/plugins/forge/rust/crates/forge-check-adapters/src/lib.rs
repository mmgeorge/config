//! Own adapter processes, event decoding and live check output.

mod watchdog;
pub use forge_checks::adapter::{
    AdapterConfig, CargoOptions, RustFormatOptions, RustNextestOptions, ScriptAdapterConfig,
};
pub use forge_checks::{LiveCheckOutput, OutputFormat, OutputStream};
pub use watchdog::CheckWatchdog;

mod cargo;
use forge_checks::discovery as contract;
pub mod events;
mod interface;
mod process;
mod rust_format;
mod rust_nextest;
mod vitest;

pub use cargo::CargoAdapter;
pub use contract::{
    AdapterError, PathSelection, RunExit, TestItem, TestItemId, TestSelection,
};
pub use forge_checks::adapter_result::{AdapterProgress, AdapterResult};
pub use interface::AdapterContext;
pub use process::{AdapterProcess, AdapterProcesses, ProcessSpec};
pub use rust_format::RustFormatAdapter;
pub use rust_nextest::RustNextestAdapter;
pub use vitest::VitestAdapter;
