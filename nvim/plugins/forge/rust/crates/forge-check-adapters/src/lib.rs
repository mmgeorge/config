//! Own adapter processes, event decoding and live check output.

mod watchdog;
pub use forge_checks::LiveCheckOutput;
pub use forge_checks::OutputFormat;
pub use forge_checks::adapter::AdapterConfig;
pub(crate) use forge_checks::adapter::CargoOptions;
pub use forge_checks::adapter::RustFormatOptions;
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
pub use contract::AdapterError;
pub use contract::PathSelection;
pub use contract::RunExit;
pub(crate) use contract::TestItem;
pub use contract::TestItemId;
pub use contract::TestSelection;
pub use forge_checks::adapter_result::AdapterProgress;
pub use forge_checks::adapter_result::AdapterResult;
pub use interface::AdapterContext;
pub use process::AdapterProcesses;
pub use process::ProcessSpec;
pub use rust_format::RustFormatAdapter;
pub use rust_nextest::RustNextestAdapter;
pub use vitest::VitestAdapter;
