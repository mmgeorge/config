use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};

/// Identify one question without confusing it with an exchange or task.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(try_from = "String", into = "String")]
pub struct QuestionId(String);

impl TryFrom<String> for QuestionId {
    type Error = crate::ExchangeError;

    fn try_from(value: String) -> Result<Self> {
        ensure!(!value.trim().is_empty(), "question identity is empty");
        Ok(Self(value))
    }
}

impl From<QuestionId> for String {
    fn from(value: QuestionId) -> Self {
        value.0
    }
}

impl std::borrow::Borrow<str> for QuestionId {
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

impl QuestionId {
    /// Get the transport representation of this identity.
    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// Get the group and ordinal encoded by a question creation operation.
    pub fn operation_group(&self) -> Option<(&str, usize)> {
        let (group, ordinal) = self.0.rsplit_once(':')?;
        if group.len() == 64 && group.bytes().all(|byte| byte.is_ascii_hexdigit()) {
            return Some((group, ordinal.parse().ok()?));
        }
        None
    }

    /// Derive a question identity from its host-owned operation and position.
    pub fn for_operation(operation_id: &str, index: usize) -> Self {
        Self(format!(
            "{}:{index}",
            forge_plan::digest(operation_id.as_bytes())
        ))
    }
}

/// Distinguish clarification from decisions and later corrections.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum QuestionMessageKind {
    Clarification,
    Reply,
    Answer,
    Correction,
}

impl QuestionMessageKind {
    /// Get the author label shown before the message.
    pub fn label(self) -> &'static str {
        match self {
            Self::Clarification => "You asked",
            Self::Reply => "Explanation",
            Self::Answer => "You answered",
            Self::Correction => "You corrected",
        }
    }
}
