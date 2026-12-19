//! Prepare assignment context for plan implementation.

use std::path::Path;

use crate::error::Result;
pub(crate) use forge_exchange::agent::BuiltinAgentId;


use crate::{
    plan::PlanFileStore,
    session::DirectoryScope,
    task::{Task, TaskLifecycle, TaskPermit},
};

mod plan_implementor;

/// Attach the plan context only to an explicitly selected implementation agent.
pub(crate) fn builtin_id(name: &str) -> Option<BuiltinAgentId> {
    (name == "plan-implementor").then_some(BuiltinAgentId::PlanImplementor)
}

/// Give a built-in the parent's workspace, current task, and plan reader.
pub(crate) struct AgentContext<'a> {
    pub(crate) workspace: &'a Path,
    pub(crate) parent_task: Option<&'a TaskLifecycle>,
    pub(crate) plan_files: &'a PlanFileStore,
    pub(crate) read_access: DirectoryScope,
}

/// Prepare a built-in profile's prompt from the current assignment context.
pub(super) trait BuiltinAgent: Sync {
    fn prompt(&self, context: &AgentContext<'_>) -> Result<String>;
}

/// Keep the prompt and the parent task revision for one admitted child assignment.
#[derive(Debug)]
pub(crate) struct BuiltinAssignment {
    prompt: String,
    parent_task: Option<TaskPermit>,
}

impl BuiltinAssignment {
    /// Prepare the prompt before admission, using only Forge's current task context.
    pub(crate) fn prepare(
        id: BuiltinAgentId,
        context: &AgentContext<'_>,
        task: Option<&Task>,
    ) -> Result<Self> {
        let agent = match id {
            BuiltinAgentId::PlanImplementor => plan_implementor::PlanImplementor,
        };
        Ok(Self {
            prompt: agent.prompt(context)?,
            parent_task: task.map(|task| task.permit()),
        })
    }

    /// Refuse queued work whose parent task changed after the prompt was prepared.
    pub(crate) fn validate(&self, task: Option<&Task>) -> Result<()> {
        if let Some(expected) = &self.parent_task {
            expected.validate(task)?;
        }
        Ok(())
    }

    /// Get the prepared text after the broker validates the current task.
    pub(crate) fn into_prompt(self) -> String {
        self.prompt
    }
}
