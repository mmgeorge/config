use crate::error::{Result, ensure};

/// Give an immutable prompt its SQLite identity and global recall order.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct PromptId(i64);

impl PromptId {
    /// Validate a stored or addressed prompt ID.
    pub fn new(value: i64) -> Result<Self> {
        ensure!(value > 0, "prompt ID must be positive");
        Ok(Self(value))
    }

    /// Get the integer used by history references and the recall cursor.
    pub fn get(self) -> i64 {
        self.0
    }
}
