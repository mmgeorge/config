//! Suppress retried question notifications while retaining their original order.

use {
  super::{OutputError, QuestionEventKey},
  std::collections::HashMap,
};

/// Record the question notifications admitted to session output.
#[derive(Default)]
pub(super) struct QuestionEvents {
  revision: Option<(u64, String)>,
  answers: HashMap<String, String>,
}

impl QuestionEvents {
  /// Suppress stale snapshots and reject reusing an identity for different content.
  pub(super) fn already_sent(&self, key: &QuestionEventKey, digest: &str) -> Result<bool, OutputError> {
    let previous = match key {
      QuestionEventKey::Questions(revision) => match &self.revision {
        Some((previous, _)) if revision < previous => return Ok(true),
        Some((previous, digest)) if revision == previous => Some(digest),
        _ => None,
      },
      QuestionEventKey::PlanQuestionAnswer(id) => self.answers.get(id),
    };
    match previous {
      Some(saved) if saved != digest => Err(OutputError::IdentityConflict),
      Some(_) => Ok(true),
      None => Ok(false),
    }
  }

  /// Record an admitted event so the producer can retry safely.
  pub(super) fn record(&mut self, key: QuestionEventKey, digest: String) {
    match key {
      QuestionEventKey::Questions(revision) => self.revision = Some((revision, digest)),
      QuestionEventKey::PlanQuestionAnswer(id) => {
        self.answers.insert(id, digest);
      },
    }
  }
}
