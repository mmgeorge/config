//! Validate project check definitions and compute selections independently of
//! execution.

#[derive(Clone, Copy, Debug, Default, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
/// Selects the interpreter for accepted local checks independently of provider
/// tools.
pub enum CheckShell {
  #[default]
  System,
  Nushell,
}

pub mod adapter;
pub mod adapter_result;
pub mod config;
pub mod discovery;
pub mod explicit;
pub mod invocation;
mod output;
pub mod preview;
pub mod request;
pub mod results;
pub use {
  config::{CheckCategory, CheckState, ConfigSnapshot},
  output::{LiveCheckOutput, OutputFormat, OutputStream},
  preview::CheckPreview,
};

pub mod error;
pub use error::CheckError;
