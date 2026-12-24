//! Undo writes from a cancelled prompt without reverting later user changes.
use super::{PlanExecutionRecord, PlanRecord, Session};
use crate::error::Result;

/// Retain only writes from the prompt and the model selection they ran under.
pub(crate) struct PromptControlSnapshot {
    model: String,
    effort: String,
    context_window: Option<String>,
    service_tier: crate::session::provider::ServiceTier,
    resolved_model: Option<String>,
    active_task: Option<crate::session::tasks::Task>,
    pub(super) plan: Vec<PromptArtifactChange<PlanRecord>>,
    pub(super) execution: Vec<PromptArtifactChange<PlanExecutionRecord>>,
}

/// Reverse a provisional write only if its exact resulting content still exists.
pub(super) struct PromptArtifactChange<Record> {
    id: String,
    before: Option<Record>,
    written: Record,
}

impl<Record: PartialEq> PromptArtifactChange<Record> {
    /// Capture changed or created records across a synchronous admission step.
    pub(super) fn capture(before: Vec<Record>, after: Vec<Record>, id: impl Fn(&Record) -> &str) -> Vec<Self> {
        let mut original = before
            .into_iter()
            .map(|record| (id(&record).to_owned(), record))
            .collect::<std::collections::HashMap<_, _>>();
        let mut changes = Vec::new();
        for record in after {
            let id = id(&record).to_owned();
            let before = original.remove(&id);
            if before.as_ref() != Some(&record) {
                changes.push(Self {
                    id,
                    before,
                    written: record,
                });
            }
        }
        changes
    }

    /// Check the recorded write against the current owner's value.
    fn still_owns(&self, current: &Record) -> bool {
        current == &self.written
    }
}


impl Session {
    /// Capture rollback authority before executing the prompt workflow.
    pub(super) fn prompt_control_snapshot(&self) -> Result<PromptControlSnapshot> {
        Ok(PromptControlSnapshot {
            model: self.info.model.clone(),
            effort: self.info.effort.clone(),
            context_window: self.info.context_window.clone(),
            service_tier: self.info.service_tier,
            resolved_model: self.info.resolved_model.clone(),
            active_task: self.tasks.current()?,
            execution: Vec::new(),
            plan: Vec::new(),
        })
    }

    /// Undo provisional writes while task changes are excluded.
    pub(super) fn restore_prompt(&mut self, snapshot: PromptControlSnapshot) -> Result<()> {
        let tasks = self.tasks.clone();
        tasks
            .with_task_snapshot(|current| self.restore_retracted_host_snapshot(snapshot, current))
    }

    /// Restore dependent artifacts while the shared task mutation gate excludes new authority.
    fn restore_retracted_host_snapshot(
        &mut self,
        snapshot: PromptControlSnapshot,
        current: Option<crate::session::tasks::Task>,
    ) -> Result<()> {
        let same_task = match (&current, &snapshot.active_task) {
            (Some(current), Some(original)) => {
                current.revision == original.revision && current.same_contract(original)
            }
            (None, None) => true,
            _ => false,
        };
        if same_task {
            for change in snapshot.execution {
                if let Some(current) = self.store.load_plan_execution(&change.id)?
                    && change.still_owns(&current)
                {
                    if let Some(before) = change.before {
                        self.store.save_plan_execution(&before)?;
                    } else {
                        crate::error::bail!("cannot retract a committed plan execution");
                    }
                }
            }
            for change in snapshot.plan {
                if let Some(current) = self.store.load_plan(&change.id)?
                    && change.still_owns(&current)
                {
                    if let Some(before) = change.before {
                        self.store.save_plan(&before)?;
                    } else {
                        self.observer.plan_file.delete_plan(&self.info.id, &change.id)?;
                        self.store.delete_plan(&change.id)?;
                    }
                }
            }
        }
        // A model observed during provisional execution belongs to the retracted prompt unless
        // a later configuration selected a different execution contract.
        if self.info.model == snapshot.model
            && self.info.effort == snapshot.effort
            && self.info.context_window == snapshot.context_window
            && self.info.service_tier == snapshot.service_tier
        {
            self.retain_resolved_model(snapshot.resolved_model)?;
        }
        Ok(())
    }
}
