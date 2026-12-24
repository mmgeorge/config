//! Versioned generated text shared by Forge features and editor replicas.
//!
//! Coordinates use zero-based rows and UTF-8 byte columns. Source-file newline
//! metadata never enters this contract.

pub mod admission;
pub mod block;
pub mod change;
pub mod check_display;
pub mod collapse;
pub mod document;
pub mod edit;
pub mod editable;
pub mod identity;
pub mod input;
pub mod node;
pub mod patch;
pub mod presentation_time;
pub mod region;
pub mod sequence;
pub mod text;
pub mod view;
pub mod width;

use std::fmt;

pub const MAX_COUNTER: u64 = (1 << 53) - 1;

/// Current source body state and its diagnostic when loading fails.
#[derive(Clone, Debug, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(tag = "state", content = "diagnostic", rename_all = "snake_case")]
pub enum BodyState {
    Deferred,
    Loading,
    Partial,
    Ready,
    Unavailable(String),
    Failed(String),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ContractError(pub &'static str);

impl fmt::Display for ContractError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.0)
    }
}

impl std::error::Error for ContractError {}
