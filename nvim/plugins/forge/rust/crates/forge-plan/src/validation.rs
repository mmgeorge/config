use serde::{Deserialize, Serialize};

/// A submission problem at a plan path.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanViolation {
    pub path: String,
    pub message: String,
}
