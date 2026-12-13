use super::{HARNESS_SYSTEM_MESSAGE, PromptMode, ProviderRequest};

use super::context_delivery::{StandingSections, StandingTask};
use forge_provider_api::forge::{
    ExecuteTask, GoalTask, PausedTask, Permissions, PlanTask, ReadAccess, Task, WriteAccess,
};

/// Workflow material for an active task, delivered as the `<task>` section.
///
/// The broker resolves it from durable task state when it builds a request, because the prompt
/// builder cannot read the plan or goal stores itself.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum TaskInstructions {
    /// A Plan task's original request; the authoring scope supplies its paths.
    Plan { request: String },
    /// An Execute task's phase instructions and accepted design.
    Execute(ExecuteTask),
    /// A Goal task's objective.
    Goal(GoalTask),
    /// The session's task while it is paused, whatever the turn's mode.
    Paused(PausedTask),
}

impl ProviderRequest {
    /// Build the instructions a conversation receives once, when it opens or resumes.
    ///
    /// They hold only text that stays true for the whole conversation: the Harness overview, check
    /// and LSP guidance, the check shell, and the `<forge>` protocol worded for the provider's
    /// context `channel`. Everything that can change travels as standing sections from
    /// [`Self::standing_sections`].
    pub(crate) fn open_instructions(
        &self,
        channel: forge_provider_api::forge::ContextChannel,
    ) -> String {
        if self.mode == PromptMode::Background {
            return super::BACKGROUND_SYSTEM_MESSAGE.to_owned();
        }
        let shell = self
            .control_context
            .as_ref()
            .map_or(Default::default(), |context| context.check_shell);
        let interpreter = match shell {
            crate::session::CheckShell::Nushell => "Nushell",
            crate::session::CheckShell::System if cfg!(windows) => "PowerShell 7 (pwsh)",
            crate::session::CheckShell::System => "the system login shell",
        };
        format!(
            "{}\n\nSaved project checks run in {interpreter}, so setup commands must target that shell.\n\n{}\n\n{}",
            HARNESS_SYSTEM_MESSAGE.trim_end(),
            include_str!("../prompts/lsp.md").trim_end(),
            forge_provider_api::forge::overview(channel)
        )
    }

    /// Build the current standing sections for this turn.
    ///
    /// Summarize the same catalog the invocation accepts, including on providers that
    /// register a stable superset of tools when the thread opens.
    pub(crate) fn standing_sections(
        &self,
        tools: &[crate::tools::ControlToolDefinition],
    ) -> StandingSections<'_> {
        if self.mode == PromptMode::Background {
            return StandingSections::default();
        }
        StandingSections {
            permissions: Some(self.permissions(tools)),
            aside: self
                .control_context
                .as_ref()
                .and_then(|context| context.aside.as_ref())
                .map(|scope| scope.section()),
            agent: self.child_agent.as_ref(),
            task: Some(self.task()),
            // The broker resolves the handoff into the control context only while the continued
            // chat still owes it.
            handoff: self
                .control_context
                .as_ref()
                .and_then(|context| context.handoff.as_deref()),
        }
    }

    /// Describe the active task, or the absence of a task.
    ///
    /// A paused task is named as paused in every mode, so a message sent while it is paused
    /// never reads as a session without a task. Otherwise the turn's interaction mode selects
    /// the task: planning and plan discussion use the editable planning directory and contract,
    /// Execute and Goal turns use the instructions the broker resolved, and every other turn has
    /// no task.
    fn task(&self) -> StandingTask<'_> {
        let context = self.control_context.as_ref();
        let instructions = context.and_then(|context| context.task_instructions.as_ref());
        if let Some(TaskInstructions::Paused(paused)) = instructions {
            return StandingTask::Paused(paused);
        }
        if matches!(self.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
            && let Some(scope) = context.and_then(|context| context.plan_authoring.as_ref())
        {
            let request = match instructions {
                Some(TaskInstructions::Plan { request }) => request.clone(),
                _ => String::new(),
            };
            return StandingTask::Owned(Task::Plan(PlanTask {
                plan_id: scope.plan_id().to_owned(),
                directory: scope.directory().display().to_string(),
                request,
                contract: crate::plan::PlanPrompt::planning_contract().to_owned(),
            }));
        }
        match (self.mode, instructions) {
            (PromptMode::ExecutePlan, Some(TaskInstructions::Execute(task))) => {
                StandingTask::Execute(task)
            }
            (PromptMode::GoalContinuation, Some(TaskInstructions::Goal(task))) => {
                StandingTask::Goal(task)
            }
            _ => StandingTask::Owned(Task::None),
        }
    }

    /// Describe the approval mode, filesystem access, and toggleable toolsets Harness enforces
    /// for this turn.
    ///
    /// An invocation-only write root such as the planning directory replaces the workspace.
    fn permissions(&self, tools: &[crate::tools::ControlToolDefinition]) -> Permissions {
        use forge_provider_api::access::{DirectoryScope, WriteScope};
        let access = self.provider_access();
        let read = match access.read_access {
            DirectoryScope::Full => ReadAccess::Full,
            DirectoryScope::Workspace => {
                let mut directories = access.readable_directory.clone();
                if let Some(roots) = &access.effective_read_roots {
                    for root in roots.iter() {
                        if !directories.contains(root) {
                            directories.push(root.clone());
                        }
                    }
                }
                ReadAccess::Workspace { directories }
            }
        };
        let write = match (access.write_access, access.effective_write_roots.as_deref()) {
            (WriteScope::Off, _) => WriteAccess::Off,
            (_, Some(roots)) => WriteAccess::PlanningDirectory {
                directories: roots.clone(),
            },
            (WriteScope::Full, None) => WriteAccess::Full,
            (WriteScope::Workspace, None) => WriteAccess::Workspace {
                directories: access.writable_directory.clone(),
            },
        };
        Permissions {
            approval: self.approval_mode,
            read,
            write,
            toolsets: crate::tools::toolsets(tools),
            // Reuse this invocation's resolved schema. The binding's tool registration
            // can outlive changes to the enabled profiles or their workspace overrides.
            agent_profiles: tools
                .iter()
                .find(|tool| tool.name == "agent_spawn")
                .map(|tool| {
                    #[derive(serde::Deserialize)]
                    struct Schema {
                        properties: Properties,
                    }
                    #[derive(serde::Deserialize)]
                    struct Properties {
                        profile: Profile,
                    }
                    #[derive(serde::Deserialize)]
                    struct Profile {
                        description: String,
                    }
                    <Schema as serde::Deserialize>::deserialize(tool.input_schema.as_value())
                        .map(|schema| schema.properties.profile.description)
                        .unwrap_or_else(|_| "No profile choices are available.".to_owned())
                }),
        }
    }
}
