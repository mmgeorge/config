use std::collections::{HashMap, HashSet};

use crate::events::decode::{NativeAddress, NativeAgentLifecycle, NativeField};

/// Track child ownership only after Codex reports a trusted parent relationship.
#[derive(Default)]
pub(crate) struct DescendantTracker {
    active_turn_by_thread: HashMap<String, Option<String>>,
    owned_thread: HashSet<String>,
    observed_turn: HashMap<String, ObservedTurn>,
}

enum ObservedTurn {
    Active(String),
    Completed(String),
}

impl ObservedTurn {
    fn id(&self) -> &str {
        match self {
            Self::Active(id) | Self::Completed(id) => id,
        }
    }
}

impl DescendantTracker {
    /// Retain early turns but admit a child only through an explicit trusted relationship.
    pub(crate) fn observe(
        &mut self,
        method: &str,
        params: &NativeAddress<'_>,
        lifecycle_list: Vec<NativeAgentLifecycle>,
        parent_thread: &str,
    ) {
        let thread_id = params
            .thread_fields()
            .into_iter()
            .reduce(NativeField::or)
            .and_then(NativeField::text);
        let [turn, turn_id, nested] = params.turn_fields();
        let turn_id = nested.or(turn).or(turn_id).text();
        if let (Some(thread), Some(turn)) = (thread_id, turn_id)
            && thread != parent_thread
        {
            match method {
                "turn/started" => {
                    self.observed_turn
                        .insert(thread.into(), ObservedTurn::Active(turn.into()));
                }
                "turn/completed"
                    if self
                        .observed_turn
                        .get(thread)
                        .is_none_or(|old| old.id() == turn) =>
                {
                    self.observed_turn
                        .insert(thread.into(), ObservedTurn::Completed(turn.into()));
                }
                _ => {}
            }
        }

        for lifecycle in lifecycle_list {
            if matches!(lifecycle.status, super::decode::NativeAgentStatus::Interacted) {
                continue;
            }
            if !lifecycle
                .parent_thread_id
                .as_deref()
                .is_some_and(|parent| parent == parent_thread || self.owned_thread.contains(parent))
            {
                continue;
            }
            let Some(thread) = lifecycle.provider_thread_id else {
                continue;
            };
            if thread == parent_thread {
                continue;
            }
            let resumes = lifecycle.status.is_active()
                && lifecycle
                    .tool
                    .is_some_and(crate::events::decode::CollabAgentTool::resumes_child);
            if lifecycle.starts_child || resumes {
                self.owned_thread.insert(thread.clone());
            }
            if !self.owned_thread.contains(&thread) {
                continue;
            }
            if lifecycle.status.is_active() {
                match self.observed_turn.get(&thread) {
                    Some(ObservedTurn::Active(turn)) => {
                        self.active_turn_by_thread
                            .insert(thread, Some(turn.clone()));
                    }
                    Some(ObservedTurn::Completed(_)) if resumes => {
                        self.active_turn_by_thread.insert(thread, None);
                    }
                    Some(ObservedTurn::Completed(_)) => {
                        self.active_turn_by_thread.remove(&thread);
                    }
                    None => {
                        self.active_turn_by_thread.entry(thread).or_default();
                    }
                }
            } else {
                self.active_turn_by_thread.remove(&thread);
            }
        }

        if method == "turn/started"
            && let (Some(thread), Some(turn)) = (thread_id, turn_id)
            && thread != parent_thread
            && self.owned_thread.contains(thread)
        {
            self.active_turn_by_thread
                .insert(thread.into(), Some(turn.into()));
        }
        if method == "turn/completed"
            && let Some(thread) = thread_id.filter(|thread| *thread != parent_thread)
            && self
                .active_turn_by_thread
                .get(thread)
                .is_some_and(|active| active.as_deref().is_none_or(|turn| Some(turn) == turn_id))
        {
            self.active_turn_by_thread.remove(thread);
        }
    }

    pub(crate) fn active_turns(&self) -> Vec<(String, Option<String>)> {
        self.active_turn_by_thread
            .iter()
            .map(|(thread, turn)| (thread.clone(), turn.clone()))
            .collect()
    }
}
