use super::{ControlTurnContext, WorkflowPolicy, lsp};
use forge_tools::{Catalog, Eligibility};
pub use forge_tools::{ControlToolDefinition, is_read_only};

/// Capture available capabilities without granting execution authority.
#[derive(Clone, Debug, Default)]
pub struct ControlToolRegistry;

impl ControlToolRegistry {
    /// Register a stable superset without granting invocation authority to disabled tools.
    pub(crate) fn registration_definitions(
        &self,
        owner: &crate::provider::ThreadOwner,
        mode: crate::provider::PromptMode,
    ) -> Vec<ControlToolDefinition> {
        if mode == crate::provider::PromptMode::Background {
            return Vec::new();
        }
        Catalog.registration_definitions(owner.is_root())
    }

    /// Get the canonical definitions for validation and transport setup.
    pub fn definition_list(&self) -> Vec<ControlToolDefinition> {
        Catalog.definition_list()
    }

    /// Select tools from authenticated root ownership and current optional-tool authority.
    pub fn definition_list_for_context(
        &self,
        context: Option<&ControlTurnContext>,
        root: bool,
    ) -> Vec<ControlToolDefinition> {
        if context.is_some_and(|context| context.mode == crate::provider::PromptMode::Background) {
            return Vec::new();
        }
        let agent = context
            .and_then(|turn| turn.agent.as_ref())
            .filter(|scope| root && scope.available());
        let eligibility = Eligibility {
            root,
            discussion: context.is_some_and(|turn| turn.question_discussion),
            plan_authoring: context.is_some_and(|turn| turn.plan_authoring.is_some()),
            repository: context.is_some_and(|turn| turn.repository.is_some()),
            aside: context.is_some_and(|turn| turn.aside.is_some()),
            session: context
                .and_then(|turn| turn.harness.as_ref())
                .map(|scope| scope.enabled()),
            checks: context
                .and_then(|turn| turn.checks.as_ref())
                .map(|scope| scope.editing_enabled()),
            lsp: context
                .and_then(|turn| turn.lsp.as_ref())
                .is_some_and(|scope| scope.available()),
            lsp_mutations: context.is_some_and(|turn| lsp::allowed_mode(turn.mode)),
            agents: agent.is_some(),
            profile_schema: agent.and_then(|scope| scope.profile_schema()),
        };
        Catalog.available(eligibility, |name| {
            context.is_some_and(|turn| turn.allows_task_tool(name))
        })
    }

    /// Advertise optional root tools before a provider transport admits its first turn.
    pub fn definition_list_for_owner(
        &self,
        owner: &crate::provider::ThreadOwner,
        agent_tools: bool,
        lsp_tools: bool,
    ) -> Vec<ControlToolDefinition> {
        Catalog.definition_list_for_owner(owner.is_root(), agent_tools, lsp_tools)
    }

    /// Convert the catalog to the MCP tool-list shape.
    pub fn mcp_tool_list(&self) -> Vec<ControlToolDefinition> {
        Catalog.mcp_tool_list()
    }
}
