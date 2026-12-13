//! Track which standing sections one native conversation already sees.
//!
//! Each provider binding owns one record. A turn delivers only sections whose value differs from
//! what the record says the conversation last accepted, and the record advances only when the
//! provider accepts the submission that carried them. Any event that may remove earlier context
//! from the model's view, such as compaction, rewind, or retraction, clears the record so the next
//! turn delivers every section again.

use forge_provider_api::forge::{
    Aside, ChildAgent, ExecuteTask, GoalTask, Handoff, PausedTask, Permissions, Task, TurnContext,
};

/// Delivery state for one native binding's standing sections.
#[derive(Debug)]
pub(super) struct ContextDelivery {
    /// Random identity that lets the record ignore context another record selected.
    record: String,
    /// Permissions the conversation last accepted.
    permissions: Option<Permissions>,
    /// Aside origin the conversation last accepted.
    aside: Option<Aside>,
    /// Child agent identity the conversation last accepted.
    agent: Option<ChildAgent>,
    /// Task the conversation last accepted.
    task: Option<Task>,
}

/// Current standing sections for one turn, before delivery filtering.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub(crate) struct StandingSections<'request> {
    pub(crate) permissions: Option<Permissions>,
    /// Present only in an aside session.
    pub(crate) aside: Option<Aside>,
    /// Present only in a child agent's conversation.
    pub(crate) agent: Option<&'request ChildAgent>,
    pub(crate) task: Option<StandingTask<'request>>,
    /// Present only while a continued chat's conversation has not received its source's record.
    /// The record never filters it: saved turns, not acceptance in memory, decide delivery.
    pub(crate) handoff: Option<&'request Handoff>,
}

/// Resolve a task section while borrowing the instructions already owned by the request.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum StandingTask<'request> {
    /// Keep a section newly constructed from the request's mode.
    Owned(Task),
    /// Borrow instructions for active plan execution.
    Execute(&'request ExecuteTask),
    /// Borrow instructions for the active goal.
    Goal(&'request GoalTask),
    /// Borrow the objective and kind of the paused task.
    Paused(&'request PausedTask),
}

impl StandingTask<'_> {
    /// Capture the section only when it differs from the last accepted task.
    pub(crate) fn pending(self, delivered: Option<&Task>) -> Option<Task> {
        match self {
            Self::Owned(task) => (delivered != Some(&task)).then_some(task),
            Self::Execute(task) => {
                (!matches!(delivered, Some(Task::Execute(previous)) if previous == task))
                    .then(|| Task::Execute(task.clone()))
            }
            Self::Goal(task) => {
                (!matches!(delivered, Some(Task::Goal(previous)) if previous == task))
                    .then(|| Task::Goal(task.clone()))
            }
            Self::Paused(task) => {
                (!matches!(delivered, Some(Task::Paused(previous)) if previous == task))
                    .then(|| Task::Paused(task.clone()))
            }
        }
    }
}

impl ContextDelivery {
    /// Start an empty record with a fresh identity.
    pub(super) fn new() -> Self {
        let mut record = uuid::Uuid::new_v4().simple().to_string();
        record.truncate(12);
        Self {
            record,
            permissions: None,
            aside: None,
            agent: None,
            task: None,
        }
    }

    /// Select the sections whose value the conversation has not accepted yet.
    pub(super) fn pending(&self, sections: StandingSections<'_>) -> TurnContext {
        TurnContext {
            record: self.record.clone(),
            permissions: sections
                .permissions
                .filter(|permissions| self.permissions.as_ref() != Some(permissions)),
            aside: sections
                .aside
                .filter(|aside| self.aside.as_ref() != Some(aside)),
            agent: sections
                .agent
                .filter(|agent| self.agent.as_ref() != Some(*agent))
                .cloned(),
            task: sections
                .task
                .and_then(|task| task.pending(self.task.as_ref())),
            // A handoff passes through unfiltered; the broker supplies it only while it is owed.
            handoff: sections.handoff.cloned(),
        }
    }

    /// Select every section when the provider can discard history without reporting it.
    pub(super) fn all(&self, sections: StandingSections<'_>) -> TurnContext {
        let StandingSections {
            permissions,
            aside,
            agent,
            task,
            handoff,
        } = sections;
        TurnContext {
            record: self.record.clone(),
            permissions,
            aside,
            agent: agent.cloned(),
            task: task.and_then(|task| task.pending(None)),
            handoff: handoff.cloned(),
        }
    }

    /// Record the sections of a submission the provider accepted.
    ///
    /// Context another record selected, such as one that existed before a rebind, is ignored.
    pub(super) fn commit(&mut self, context: &TurnContext) {
        if context.record != self.record {
            return;
        }
        if let Some(permissions) = &context.permissions {
            self.permissions = Some(permissions.clone());
        }
        if let Some(aside) = &context.aside {
            self.aside = Some(aside.clone());
        }
        if let Some(agent) = &context.agent {
            self.agent = Some(agent.clone());
        }
        if let Some(task) = &context.task {
            self.task = Some(task.clone());
        }
    }

    /// Replace the record after a history change so acceptance from before it stays stale.
    pub(super) fn clear(&mut self) {
        *self = Self::new();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::forge::PausedTaskKind;

    #[test]
    fn compaction_invalidates_old_receipts_and_restores_unchanged_sections() {
        let agent = ChildAgent {
            forked: false,
            path: "/root/explore-1".into(),
            parent: "/root".into(),
            profile_instructions: "Read only.".into(),
        };
        let task = PausedTask {
            kind: PausedTaskKind::Goal,
            objective: "ship".into(),
        };
        let sections = StandingSections {
            aside: Some(Aside {
                origin_session_id: "origin".into(),
                origin_session_name: "main".into(),
            }),
            agent: Some(&agent),
            task: Some(StandingTask::Paused(&task)),
            ..Default::default()
        };
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(sections.clone());
        delivery.commit(&first);
        assert!(delivery.pending(sections.clone()).is_empty());
        let updated = ChildAgent {
            profile_instructions: "Edit freely.".into(),
            ..agent.clone()
        };
        let changed = PausedTask {
            kind: PausedTaskKind::Plan,
            ..task.clone()
        };
        let changes = delivery.pending(StandingSections {
            agent: Some(&updated),
            task: Some(StandingTask::Paused(&changed)),
            ..sections.clone()
        });
        assert!(changes.aside.is_none());
        assert_eq!(changes.agent, Some(updated));
        assert_eq!(changes.task, Some(Task::Paused(changed)));

        delivery.clear();
        delivery.commit(&first);
        let restored = delivery.pending(sections);
        assert!(restored.aside.is_some());
        assert_eq!(restored.agent, Some(agent));
        assert_eq!(restored.task, Some(Task::Paused(task)));
    }

    #[test]
    fn handoff_remains_pending_until_the_broker_stops_supplying_it() {
        let handoff = Handoff {
            source_session_id: "source".into(),
            source_name: "retry fixes".into(),
            from_provider: "codex".into(),
            from_model: "gpt".into(),
            exchanges: Vec::new(),
            omitted: Vec::new(),
            checks: Vec::new(),
        };
        let sections = StandingSections {
            handoff: Some(&handoff),
            ..Default::default()
        };
        let mut delivery = ContextDelivery::new();
        delivery.commit(&delivery.pending(sections.clone()));
        assert_eq!(delivery.pending(sections).handoff, Some(handoff));
        assert!(delivery.pending(StandingSections::default()).is_empty());
    }
}
