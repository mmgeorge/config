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
    use forge_provider_api::approval::ApprovalMode;
    use forge_provider_api::forge::{GoalTask, ReadAccess, WriteAccess};

    fn sections(objective: &str, approval: ApprovalMode) -> StandingSections<'static> {
        StandingSections {
            permissions: Some(Permissions {
                approval,
                read: ReadAccess::Full,
                write: WriteAccess::Off,
                toolsets: Vec::new(),
                agent_profiles: None,
            }),
            aside: None,
            agent: None,
            task: Some(StandingTask::Owned(Task::Goal(GoalTask {
                objective: objective.into(),
            }))),
            handoff: None,
        }
    }

    fn names(context: &TurnContext) -> (bool, bool) {
        (context.permissions.is_some(), context.task.is_some())
    }

    /// Deliver each section once, then only the sections whose value changed.
    #[test]
    fn accepted_sections_are_not_repeated_until_they_change() {
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(sections("ship", ApprovalMode::Ask));
        assert_eq!(first.record, delivery.record);
        assert_eq!(names(&first), (true, true));
        delivery.commit(&first);
        assert!(
            delivery
                .pending(sections("ship", ApprovalMode::Ask))
                .is_empty()
        );
        assert_eq!(
            names(&delivery.pending(sections("ship", ApprovalMode::Allow))),
            (true, false)
        );
        assert_eq!(
            names(&delivery.pending(sections("test", ApprovalMode::Ask))),
            (false, true)
        );
    }

    /// Keep unaccepted sections pending so a rejected submission's retry carries them again.
    #[test]
    fn unaccepted_sections_remain_pending() {
        let delivery = ContextDelivery::new();
        let rejected = delivery.pending(sections("ship", ApprovalMode::Ask));
        assert_eq!(
            delivery.pending(sections("ship", ApprovalMode::Ask)),
            rejected
        );
    }

    /// Deliver every section again after history may have lost it.
    #[test]
    fn clearing_redelivers_every_section() {
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(sections("ship", ApprovalMode::Ask));
        delivery.commit(&first);
        delivery.clear();
        assert_eq!(
            names(&delivery.pending(sections("ship", ApprovalMode::Ask))),
            (true, true)
        );
    }

    /// Acceptance of a prompt prepared before compaction cannot restore its delivery record.
    #[test]
    fn clearing_rejects_receipts_from_before_compaction() {
        let mut delivery = ContextDelivery::new();
        let original = delivery.pending(sections("ship", ApprovalMode::Ask));
        delivery.clear();
        delivery.commit(&original);
        let current = delivery.pending(sections("ship", ApprovalMode::Ask));
        assert_ne!(current.record, original.record);
        assert_eq!(names(&current), (true, true));
    }

    /// Deliver an aside's origin once, and again after history may have lost it.
    #[test]
    fn aside_origin_is_delivered_once_until_cleared() {
        let aside_sections = || StandingSections {
            aside: Some(Aside {
                origin_session_id: "origin".into(),
                origin_session_name: "main".into(),
            }),
            ..sections("ship", ApprovalMode::Ask)
        };
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(aside_sections());
        assert!(first.aside.is_some());
        delivery.commit(&first);
        assert!(delivery.pending(aside_sections()).is_empty());
        delivery.clear();
        assert!(delivery.pending(aside_sections()).aside.is_some());
    }

    /// Deliver a child's identity and profile once, and again after compaction may have lost them.
    #[test]
    fn child_agent_is_delivered_once_until_cleared() {
        fn agent_sections(agent: &ChildAgent) -> StandingSections<'_> {
            StandingSections {
                agent: Some(agent),
                ..sections("ship", ApprovalMode::Ask)
            }
        }
        let agent = ChildAgent {
            forked: false,
            path: "/root/explore-1".into(),
            parent: "/root".into(),
            profile_instructions: "Read only.".into(),
        };
        let updated = ChildAgent {
            profile_instructions: "Edit freely.".into(),
            ..agent.clone()
        };
        let forked = ChildAgent {
            forked: true,
            ..agent.clone()
        };
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(agent_sections(&agent));
        assert!(first.agent.is_some());
        delivery.commit(&first);
        assert!(delivery.pending(agent_sections(&agent)).is_empty());
        assert!(delivery.pending(agent_sections(&updated)).agent.is_some());
        assert!(delivery.pending(agent_sections(&forked)).agent.is_some());
        delivery.clear();
        assert!(delivery.pending(agent_sections(&agent)).agent.is_some());
    }

    #[test]
    fn paused_task_is_delivered_on_kind_or_objective_change_and_reset() {
        use forge_provider_api::forge::PausedTaskKind;

        fn sections(task: &PausedTask) -> StandingSections<'_> {
            StandingSections {
                task: Some(StandingTask::Paused(task)),
                ..Default::default()
            }
        }

        let paused = PausedTask {
            kind: PausedTaskKind::Goal,
            objective: "ship".into(),
        };
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(sections(&paused));
        assert_eq!(first.task, Some(Task::Paused(paused.clone())));
        delivery.commit(&first);
        assert!(delivery.pending(sections(&paused)).is_empty());

        let changed_kind = PausedTask {
            kind: PausedTaskKind::Plan,
            ..paused.clone()
        };
        let changed_objective = PausedTask {
            objective: "test".into(),
            ..paused.clone()
        };
        assert!(delivery.pending(sections(&changed_kind)).task.is_some());
        assert!(
            delivery
                .pending(sections(&changed_objective))
                .task
                .is_some()
        );
        delivery.clear();
        assert!(delivery.pending(sections(&paused)).task.is_some());
    }

    /// Ignore context selected by another record.
    #[test]
    fn commit_ignores_context_from_another_record() {
        let mut delivery = ContextDelivery::new();
        let mut foreign = delivery.pending(sections("ship", ApprovalMode::Ask));
        foreign.record = "another".into();
        delivery.commit(&foreign);
        assert_eq!(
            names(&delivery.pending(sections("ship", ApprovalMode::Ask))),
            (true, true)
        );
        assert_ne!(ContextDelivery::new().record, delivery.record);
    }

    /// Pass a supplied handoff through on every selection, including after acceptance.
    #[test]
    fn handoff_passes_through_delivery_filtering() {
        let handoff = Handoff {
            source_session_id: "source".into(),
            source_name: "retry fixes".into(),
            from_provider: "codex".into(),
            from_model: "gpt".into(),
            exchanges: Vec::new(),
            omitted: Vec::new(),
            checks: Vec::new(),
        };
        let with_handoff = || StandingSections {
            handoff: Some(&handoff),
            ..sections("ship", ApprovalMode::Ask)
        };
        let mut delivery = ContextDelivery::new();
        let first = delivery.pending(with_handoff());
        assert_eq!(first.handoff.as_ref(), Some(&handoff));
        assert_eq!(delivery.all(with_handoff()).handoff.as_ref(), Some(&handoff));
        delivery.commit(&first);
        let next = delivery.pending(with_handoff());
        assert_eq!(next.handoff.as_ref(), Some(&handoff));
        assert!(!next.is_empty());
        assert!(delivery.pending(sections("ship", ApprovalMode::Ask)).handoff.is_none());
    }
}
