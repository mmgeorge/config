//! Validate project check definitions and compute selections independently of execution.

#[derive(Clone, Copy, Debug, Default, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
/// Selects the interpreter for accepted local checks independently of provider tools.
pub enum CheckShell {
    #[default]
    System,
    Nushell,
}

pub mod adapter;
pub mod adapter_result;
pub mod applicability;
pub mod config;
pub mod discovery;
pub mod explicit;
pub mod inputs;
pub mod invocation;
mod output;
pub mod preview;
pub mod request;
pub mod results;
pub use output::{LiveCheckOutput, OutputFormat, OutputStream};
mod selection;
pub mod spec;
pub mod targets;

pub use applicability::{ChangeInventory, CheckApplicability, CheckTrigger};
pub use config::{
    CheckCategory, CheckConfig, CheckDefinition, CheckOperation, CheckOverrides, CheckPurpose,
    CheckRunner, CheckScope, CheckState, ConfigSnapshot, DiscoveryInputs,
};
pub use inputs::{CheckInput, CheckInputMap, CheckInputSource, CheckInputType, CheckInputValues};
pub use preview::CheckPreview;
pub use selection::{
    CheckNames, CheckRunRequest, CheckSelection, RunRequest, RunRequestWire, SelectedChecks,
};

pub mod error;
pub use error::CheckError;
