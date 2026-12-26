use std::collections::HashMap;
use std::sync::Arc;

use std::result::Result;

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub(crate) enum CopilotMessageStateError {
    #[error("Copilot message changed phase from {from:?} to {to:?}")]
    PhaseConflict {
        from: CopilotPhaseMetadata,
        to: CopilotPhaseMetadata,
    },
    #[error("Copilot message identity is empty")]
    EmptyIdentity,
    #[error("completed Copilot message rejects a text delta")]
    CompletedDelta,
    #[error("completed Copilot message rejects a conflicting snapshot")]
    ConflictingSnapshot,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum CopilotPhase {
    Commentary,
    FinalAnswer,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(crate) enum CopilotPhaseMetadata {
    #[default]
    Missing,
    Known(CopilotPhase),
    Unknown(String),
}

impl CopilotPhaseMetadata {
    pub(crate) fn parse(value: Option<&str>) -> Self {
        match value {
            None => Self::Missing,
            Some("commentary") => Self::Known(CopilotPhase::Commentary),
            Some("final_answer") => Self::Known(CopilotPhase::FinalAnswer),
            Some(value) => Self::Unknown(value.into()),
        }
    }

    fn reconcile(&mut self, incoming: Self) -> Result<(), CopilotMessageStateError> {
        if incoming == Self::Missing {
            return Ok(());
        }
        if matches!(self, Self::Known(_)) && *self != incoming {
            return Err(CopilotMessageStateError::PhaseConflict {
                from: self.clone(),
                to: incoming,
            });
        }
        *self = incoming;
        Ok(())
    }
}

#[derive(Clone, Debug)]
pub(crate) struct CopilotMessageState {
    pub(crate) phase: CopilotPhaseMetadata,
    pub(crate) text: Arc<String>,
    pub(crate) published: bool,
    pub(crate) completed: bool,
    order: usize,
}

#[derive(Default)]
pub(crate) struct CopilotMessageStore {
    message: HashMap<(String, String), CopilotMessageState>,
    explicit_final_seen: bool,
    fallback_id: Option<String>,
}

impl CopilotMessageStore {
    /// Do not classify a historical preamble as the final reply after later live text.
    pub(super) fn can_recover(&self, thread: &str, id: &str, phase: CopilotPhaseMetadata) -> bool {
        self.message
            .get(&(thread.into(), id.into()))
            .is_some_and(|message| {
                message.published
                    && !message.completed
                    && message.order + 1 == self.message.len()
                    && message.phase.clone().reconcile(phase).is_ok()
            })
    }

    pub(crate) fn has_unfinished_text(&self, thread: Option<&str>) -> bool {
        self.message.iter().any(|((owner, _), message)| {
            thread == Some(owner.as_str()) && message.published && !message.completed
        })
    }

    pub(crate) fn interrupt_open(
        &mut self,
        thread: Option<&str>,
    ) -> Vec<((String, String), Arc<String>)> {
        self.message
            .iter_mut()
            .filter_map(|(key, message)| {
                if thread != Some(key.0.as_str()) || !message.published || message.completed {
                    return None;
                }
                message.completed = true;
                Some((key.clone(), message.text.clone()))
            })
            .collect()
    }

    pub(crate) fn update(
        &mut self,
        thread: &str,
        id: &str,
        phase: CopilotPhaseMetadata,
        root: bool,
    ) -> Result<&mut CopilotMessageState, CopilotMessageStateError> {
        if id.is_empty() {
            return Err(CopilotMessageStateError::EmptyIdentity);
        }
        let order = self.message.len();
        let message = self
            .message
            .entry((thread.into(), id.into()))
            .or_insert_with(|| CopilotMessageState {
                phase: CopilotPhaseMetadata::Missing,
                text: Arc::default(),
                published: false,
                completed: false,
                order,
            });
        message.phase.reconcile(phase)?;
        self.explicit_final_seen |=
            root && message.phase == CopilotPhaseMetadata::Known(CopilotPhase::FinalAnswer);
        Ok(message)
    }

    pub(crate) fn fallback(&mut self, root_thread: &str) -> Option<(String, Arc<String>)> {
        if self.explicit_final_seen || self.fallback_id.is_some() {
            return None;
        }
        let ((_, id), message) = self
            .message
            .iter()
            .filter(|((thread, _), message)| {
                thread == root_thread && !message.text.trim().is_empty()
            })
            .max_by_key(|(_, message)| message.order)?;
        if message.phase != CopilotPhaseMetadata::Known(CopilotPhase::Commentary) {
            return None;
        }
        let id = format!("forge:copilot:response:{}", id);
        let text = message.text.clone();
        self.fallback_id = Some(id.clone());
        Some((id, text))
    }

    pub(crate) fn append(
        message: &mut CopilotMessageState,
        text: &str,
    ) -> Result<(), CopilotMessageStateError> {
        if message.completed {
            return Err(CopilotMessageStateError::CompletedDelta);
        }
        Arc::make_mut(&mut message.text).push_str(text);
        Ok(())
    }

    pub(crate) fn complete(
        message: &mut CopilotMessageState,
        text: &str,
    ) -> Result<(), CopilotMessageStateError> {
        if message.completed && message.text.as_str() != text {
            return Err(CopilotMessageStateError::ConflictingSnapshot);
        }
        if message.text.as_str() != text {
            message.text = Arc::new(text.to_owned());
        }
        message.completed = true;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn interruption_preserves_text_and_checks_late_end_events()
    -> Result<(), CopilotMessageStateError> {
        let mut store = CopilotMessageStore::default();
        let message = store.update("thread", "reply", CopilotPhaseMetadata::Missing, true)?;
        CopilotMessageStore::append(message, "α reply")?;
        message.published = true;

        let interrupted = store.interrupt_open(Some("thread"));
        let [((thread, id), text)] = interrupted.as_slice() else {
            panic!("exactly one open message must settle");
        };
        assert_eq!(thread, "thread");
        assert_eq!(id, "reply");
        assert_eq!(text.as_str(), "α reply");
        assert!(store.interrupt_open(Some("thread")).is_empty());

        let retained = store.update("thread", "reply", CopilotPhaseMetadata::Missing, true)?;
        CopilotMessageStore::complete(retained, "α reply")?;
        assert!(CopilotMessageStore::complete(retained, "conflicting reply").is_err());
        Ok(())
    }
}
