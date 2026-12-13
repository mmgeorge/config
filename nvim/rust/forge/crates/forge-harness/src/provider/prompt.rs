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
        let write = match (
            access.write_access,
            access.effective_write_roots.as_deref(),
        ) {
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
            agent_profiles: tools.iter().find(|tool| tool.name == "agent_spawn").map(|tool| {
                tool.input_schema["properties"]["profile"]["description"]
                    .as_str()
                    .unwrap_or("No profile choices are available.")
                    .to_owned()
            }),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::forge::{ContextChannel, TurnContext, TurnInput, render};

    fn request(mode: PromptMode) -> ProviderRequest {
        ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: None,
            harness_session_id: "prompt-test-session".into(),
            workspace: ".".into(),
            input: super::super::ProviderInput::from_user_text("hello"),
            mode,
            model: "default".into(),
            effort: "default".into(),
            context_window: None,
            service_tier: Default::default(),
            access: Default::default(),
            approval_mode: Default::default(),
            provider_session_id: None,
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            recovered_input: Default::default(),
            control_context: None,
            child_agent: None,
        }
    }

    /// Render a request's standing sections the way an adapter would.
    fn rendered(request: &ProviderRequest) -> String {
        let tools = crate::tools::ControlToolRegistry
            .definition_list_for_context(request.control_context.as_ref(), true);
        let sections = request.standing_sections(&tools);
        render(
            &TurnContext {
                record: String::new(),
                permissions: sections.permissions,
                aside: sections.aside,
                agent: sections.agent.cloned(),
                task: sections.task.and_then(|task| task.pending(None)),
                handoff: sections.handoff.cloned(),
            },
            &TurnInput::user(forge_provider_api::PromptInput::Text(String::new())),
            ContextChannel::UserMessage,
        )
        .lead
    }

    /// Keep check and LSP guidance in open-time text and only changeable settings in sections.
    #[test]
    fn open_instructions_hold_static_guidance_and_sections_hold_settings() {
        let request = request(PromptMode::Chat);
        let open = request.open_instructions(ContextChannel::UserMessage);
        assert!(open.starts_with(HARNESS_SYSTEM_MESSAGE.trim_end()));
        assert!(open.contains("Saved project checks run in"));
        assert!(open.contains("Before using any semantic LSP command"));
        assert!(open.contains("When the harness_session_* toolset is on"));
        assert!(open.contains("```rust src/lib.rs#L42-L48"));
        assert!(open.contains("[`foo()`](src/lib.rs#L42)"));
        assert!(open.contains("at the start of a user message, before"));
        assert!(!open.contains("Tool approval:"));
        assert!(
            request
                .open_instructions(ContextChannel::DeveloperMessage)
                .contains("as a developer message")
        );
        let sections = request.standing_sections(&[]);
        assert_eq!(sections.task, Some(StandingTask::Owned(Task::None)));
        assert_eq!(
            rendered(&request),
            "<forge>\n<permissions>\nTool approval: ask.\nRead access: full.\nWrite access: workspace.\nWrite directories: \".\".\nToolsets: lsp_* off, harness_session_* off, agent_* off, check_definition_edit off, plan_* off, goal_* off.\n</permissions>\n<task kind=\"none\">\nNo Harness task is active for this turn. Do not start, clear, or complete a task, and earlier task instructions no longer apply.\n</task>\n</forge>"
        );
    }

    /// Name an aside's origin in a standing section, and only for a session that has one.
    #[test]
    fn aside_turns_name_their_origin_session() {
        let session: crate::session::HarnessSession = serde_json::from_value(serde_json::json!({
            "id": "aside-1", "primary_agent_id": "aside-1/primary", "name": "notes",
            "workspace": ".", "provider": "mock", "model": "default", "effort": "medium",
            "provider_fork_state": {"state": "ready"}, "approval_mode": "ask",
            "created_at_ms": 1, "updated_at_ms": 1,
            "aside": {"session_id": "origin-7", "session_name": "main"},
        }))
        .unwrap();
        let mut request = request(PromptMode::Chat);
        assert!(!rendered(&request).contains("<aside"));
        let mut context = crate::tools::ControlTurnContext::inactive(PromptMode::Chat);
        context.aside = crate::tools::AsideToolScope::open(&session, &Default::default());
        request.control_context = Some(context);
        let text = rendered(&request);
        assert!(
            text.contains(
                "</permissions>\n<aside origin_session_id=\"origin-7\" origin_session_name=\"main\">"
            ),
            "{text}"
        );
    }

    /// Show the planning root in place of the workspace and list read directories when limited.
    #[test]
    fn permissions_name_the_planning_root_and_limited_reads() {
        let mut request = request(PromptMode::Plan);
        request.access.read_access = forge_provider_api::access::DirectoryScope::Workspace;
        request.access.readable_directory = vec!["D:/extra".into()];
        request.access.effective_read_roots = Some(std::sync::Arc::new(vec![
            "D:/plan-workspace".into(),
            "D:/plan-data".into(),
            "D:/extra".into(),
        ]));
        request.access.effective_write_roots =
            Some(std::sync::Arc::new(vec!["D:/plan-workspace".into()]));
        let text = rendered(&request);
        assert!(text.contains(
            "Read access: workspace.\nRead directories: \".\", \"D:/extra\", \"D:/plan-workspace\", \"D:/plan-data\"."
        ));
        assert!(text.contains(
            "Write access: planning directory only.\nWrite directories: \"D:/plan-workspace\"."
        ));
        request.access.write_access = forge_provider_api::access::WriteScope::Off;
        assert!(rendered(&request).contains("Write access: off.\nToolsets:"));
    }

    /// Use broker-resolved Execute and Goal instructions, and no task without them.
    #[test]
    fn execute_and_goal_turns_carry_their_task_instructions() {
        let mut goal = request(PromptMode::GoalContinuation);
        let mut context = crate::tools::ControlTurnContext::inactive(PromptMode::GoalContinuation);
        context.task_instructions = Some(TaskInstructions::Goal(GoalTask {
            objective: "Ship the feature.".into(),
        }));
        goal.control_context = Some(context);
        let prompt = rendered(&goal);
        assert!(prompt.contains("goal_complete on"));
        assert!(prompt.contains("plan_* off"));
        goal.control_context.as_mut().unwrap().question_discussion = true;
        assert!(rendered(&goal).contains("goal_* off"));
        goal.control_context.as_mut().unwrap().question_discussion = false;
        assert_eq!(
            goal.standing_sections(&[])
                .task
                .and_then(|task| task.pending(None)),
            Some(Task::Goal(GoalTask {
                objective: "Ship the feature.".into()
            }))
        );
        assert_eq!(
            request(PromptMode::GoalContinuation)
                .standing_sections(&[])
                .task,
            Some(StandingTask::Owned(Task::None)),
            "a turn without resolved instructions has no task"
        );
    }

    /// Give background generation its own open-time instructions without standing sections.
    #[test]
    fn background_generation_keeps_its_own_instructions() {
        let request = request(PromptMode::Background);
        assert_eq!(request.standing_sections(&[]), StandingSections::default());
        assert_eq!(
            request.open_instructions(Default::default()),
            super::super::BACKGROUND_SYSTEM_MESSAGE
        );
    }

    /// Render a supplied handoff as data after the turn's instructions, and nothing when the
    /// control context carries none.
    #[test]
    fn continued_chat_turns_carry_the_handoff_once_supplied() {
        let mut request = request(PromptMode::Chat);
        assert!(!rendered(&request).contains("<handoff"));
        let mut context = crate::tools::ControlTurnContext::inactive(PromptMode::Chat);
        assert!(context.handoff.is_none());
        context.handoff = Some(std::sync::Arc::new(forge_provider_api::forge::Handoff {
            source_session_id: "source-1".into(),
            source_name: "retry fixes".into(),
            from_provider: "codex".into(),
            from_model: "gpt".into(),
            exchanges: Vec::new(),
            omitted: Vec::new(),
            checks: Vec::new(),
        }));
        request.control_context = Some(context);
        let text = rendered(&request);
        assert!(text.contains("<handoff"), "{text}");
        assert!(text.contains("source_session_id=\"source-1\""), "{text}");
        let handoff = text.find("<handoff").unwrap();
        assert!(text.find("</permissions>").unwrap() < handoff, "{text}");
        assert!(handoff < text.find("<task").unwrap(), "{text}");
    }
}
