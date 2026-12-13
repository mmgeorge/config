//! Delivery states shared by status bodies and standalone source documents.

use serde::{Deserialize, Serialize};

/// Describe the current body and any diagnostic that prevented delivery.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(tag = "state", content = "diagnostic", rename_all = "snake_case")]
pub enum BodyState {
    Deferred,
    Loading,
    Partial,
    Ready,
    Unavailable(String),
    Failed(String),
}
