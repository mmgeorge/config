mod catalog;
mod contract;
pub mod events;
mod interface;
mod process;
mod result;
mod rust_format;
mod rust_nextest;
mod script;
mod vitest;

pub use catalog::{
    AdapterCatalogEntry, AdapterConfig, CategoryAdapter, DiagnosticAdapter, catalog,
};
pub use contract::{
    AdapterError, CheckDiscoverRequest, DiscoverMode, DiscoverRequest, Discovery, PathSelection,
    RunExit, TestItem, TestItemId, TestSelection,
};
pub use interface::{
    AdapterContext, BuildAdapter, CheckAdapter, FormatAdapter, LintAdapter, TestAdapter,
    TypeCheckAdapter,
};
pub use process::{AdapterProcess, AdapterProcesses, OutputFormat, ProcessSpec};
pub use result::{AdapterProgress, AdapterResult};
pub use rust_format::{RustFormatAdapter, RustFormatOptions};
pub use rust_nextest::{RustNextestAdapter, RustNextestOptions};
pub use script::{ScriptAdapter, ScriptAdapterConfig};
pub(super) use vitest::VitestAdapter;
