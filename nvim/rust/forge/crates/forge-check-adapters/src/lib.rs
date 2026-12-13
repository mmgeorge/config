//! Own adapter processes, event decoding and live check output.

mod watchdog;
pub use forge_checks::adapter::{
    AdapterConfig, CargoOptions, RustFormatOptions, RustNextestOptions, ScriptAdapterConfig,
};
pub use forge_checks::{LiveCheckOutput, OutputFormat, OutputStream};
pub use watchdog::CheckWatchdog;

mod cargo;
mod catalog;
use forge_checks::discovery as contract;
pub mod events;
mod interface;
mod process;
mod rust_format;
mod rust_nextest;
mod script;
mod vitest;

pub use catalog::{AdapterCatalogEntry, CategoryAdapter, DiagnosticAdapter, build, catalog};
pub use contract::{
    AdapterError, CheckDiscoverRequest, DiscoverMode, DiscoverRequest, Discovery, PathSelection,
    RunExit, TestItem, TestItemId, TestSelection,
};
pub use forge_checks::adapter_result::{AdapterProgress, AdapterResult};
pub use interface::{
    AdapterContext, BuildAdapter, CheckAdapter, FormatAdapter, LintAdapter, TestAdapter,
    TypeCheckAdapter,
};
pub use process::{AdapterProcess, AdapterProcesses, ProcessSpec};
pub use rust_format::RustFormatAdapter;
pub use rust_nextest::RustNextestAdapter;
pub use script::ScriptAdapter;
pub use vitest::VitestAdapter;
