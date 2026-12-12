use serde::{Deserialize, Serialize};

/// Progress reported by the provider for one live todo.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TodoStatus {
    Pending,
    InProgress,
    Completed,
}

/// One row in the provider's current ordered list.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Todo {
    /// Text to show in live status.
    pub text: String,
    /// Current provider-reported progress.
    pub status: TodoStatus,
}
