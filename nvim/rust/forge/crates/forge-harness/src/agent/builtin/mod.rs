//! Define Forge-owned profiles and prepare their assignment prompts.

use std::path::Path;

use crate::error::{Context, Result};
pub(crate) use forge_exchange::agent::BuiltinAgentId;

use super::AgentProfileAccess;
use crate::{
    plan::PlanFileStore,
    session::DirectoryScope,
    task::{Task, TaskLifecycle, TaskPermit},
};

mod plan_implementor;
mod worker;

/// Find the assignment prompt that a named profile needs the broker to prepare.
pub(crate) fn builtin_id(name: &str) -> Option<BuiltinAgentId> {
    CATALOG.iter().find_map(|profile| match profile {
        BuiltinProfile::Assignment(id, agent) if agent.definition().name == name => Some(*id),
        BuiltinProfile::Standing(..) | BuiltinProfile::Assignment(..) => None,
    })
}

/// Describe a built-in in the shared profile catalog.
pub(super) struct BuiltinDefinition {
    pub(super) name: &'static str,
    pub(super) description: &'static str,
    pub(super) default_access: AgentProfileAccess,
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
    fn definition(&self) -> &'static BuiltinDefinition;
    fn prompt(&self, context: &AgentContext<'_>) -> Result<String>;
}

/// Register a profile with standing instructions or per-assignment prompt preparation.
pub(super) enum BuiltinProfile {
    Standing(&'static BuiltinDefinition, &'static str),
    Assignment(BuiltinAgentId, &'static dyn BuiltinAgent),
}

impl BuiltinProfile {
    /// Get catalog metadata shared by both prompt sources.
    pub(super) fn definition(&self) -> &'static BuiltinDefinition {
        match self {
            Self::Standing(definition, _) => definition,
            Self::Assignment(_, agent) => agent.definition(),
        }
    }
}

/// List the profiles supplied by Forge.
pub(super) const CATALOG: &[BuiltinProfile] = &[
    BuiltinProfile::Assignment(
        BuiltinAgentId::PlanImplementor,
        &plan_implementor::PlanImplementor,
    ),
    BuiltinProfile::Standing(&worker::DEFINITION, worker::PROMPT),
];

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
        let agent = CATALOG
            .iter()
            .find_map(|profile| match profile {
                BuiltinProfile::Assignment(candidate, agent) if *candidate == id => Some(*agent),
                BuiltinProfile::Standing(..) | BuiltinProfile::Assignment(..) => None,
            })
            .context("built-in profile is missing from the catalog")?;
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
