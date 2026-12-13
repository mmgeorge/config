use crate::{
    ControlToolDefinition, agents::is_tool as is_agent_tool, checks::is_tool as is_check_tool, lsp,
    session,
};
use serde_json::Value;

/// Describe which tools the turn can advertise. The executor verifies authority again at dispatch.
#[derive(Default)]
pub struct Eligibility {
    pub root: bool,
    pub discussion: bool,
    pub plan_authoring: bool,
    pub repository: bool,
    pub aside: bool,
    /// Presence enables configuration inspection. The value enables history inspection.
    pub session: Option<bool>,
    /// Presence enables checks. The value enables configuration edits.
    pub checks: Option<bool>,
    pub lsp: bool,
    pub lsp_mutations: bool,
    pub agents: bool,
    pub profile_schema: Option<Value>,
}

/// Keep discussion discovery and dispatch restricted to the same operations.
pub fn allows_discussion_tool(name: &str) -> bool {
    matches!(
        name,
        "question_ask"
            | "question_reply"
            | "question_revise"
            | "question_withdraw"
            | "plan_read"
            | "plan_status"
    ) || super::session::is_tool(name)
        || name == super::config::NAME
        || (super::lsp::is_tool(name) && !super::lsp::is_mutation(name))
}
/// Identify inspections that remain available after a terminal request seals mutations.
pub fn is_read_only(name: &str) -> bool {
    super::repository::is_tool(name)
        || super::session::is_tool(name)
        || (super::lsp::is_tool(name) && !super::lsp::is_mutation(name))
        || matches!(
            name,
            "plan_read"
                | "plan_status"
                | "harness_config"
                | "agent_activity"
                | "agent_list"
                | "agent_tool_output"
                | "check_status"
                | "check_list"
                | "check_detail"
                | "check_definition_list"
                | "check_definition_details"
        )
}

/// Exclude trusted replay metadata from provider-visible schemas and state each tool's
/// availability requirement.
fn advertised_definition(mut definition: ControlToolDefinition) -> ControlToolDefinition {
    if definition.name == "plan_submit" {
        remove_harness_submission_fields(&mut definition);
    }
    super::toolsets::with_requirement(definition)
}

/// Hide the plan_submit fields Harness fills in itself.
///
/// The catalog schema keeps them because Harness validates its own recorded invocation against
/// it; the advertised schema is identical in every mode, so a provider that keeps an earlier
/// turn's schema never sees a version requirement that a later turn enforces.
fn remove_harness_submission_fields(definition: &mut ControlToolDefinition) {
    let properties = definition.input_schema["properties"]
        .as_object_mut()
        .expect("plan submit properties are an object");
    properties.remove("authoring_snapshot");
    properties.remove("resolution_remaining");
    properties.remove("expected_version");
}

/// Owns the canonical Harness control-tool catalog for every provider adapter.
#[derive(Clone, Debug, Default)]
pub struct Catalog;

impl Catalog {
    /// Register a stable superset without granting invocation authority to disabled tools.
    pub fn registration_definitions(&self, root: bool) -> Vec<ControlToolDefinition> {
        self.definition_list()
            .into_iter()
            .filter(|definition| {
                root || definition.name.starts_with("repository_") || lsp::is_tool(definition.name)
            })
            .map(advertised_definition)
            .collect()
    }

    /// Build the complete provider-neutral control-tool definition list.
    pub fn definition_list(&self) -> Vec<ControlToolDefinition> {
        [
            super::agents::definitions(),
            super::repository::definitions(),
            super::plan::definitions(),
            super::questions::definitions(),
            super::goals::definitions(),
            super::checks::definitions(),
            super::lsp::definitions(),
            super::session::definitions(),
            super::origin::definitions(),
            vec![super::config::definition()],
        ]
        .into_iter()
        .flatten()
        .collect()
    }

    /// Select definitions from captured availability and the task owner's workflow policy.
    pub fn available(
        &self,
        mut eligibility: Eligibility,
        allows_task: impl Fn(&str) -> bool,
    ) -> Vec<ControlToolDefinition> {
        self.definition_list().into_iter().filter(|definition| {
            let name = definition.name;
            if eligibility.discussion && !allows_discussion_tool(name) {
                return false;
            }
            if super::plan::is_tool(name) || super::goals::is_tool(name) {
                return eligibility.root && allows_task(name);
            }
            if session::is_tool(name) || name == super::config::NAME {
                return eligibility.root && eligibility.session.is_some_and(|enabled| name == super::config::NAME || enabled);
            }
            if super::origin::is_tool(name) {
                return eligibility.root && eligibility.aside;
            }
            if is_check_tool(name) {
                return eligibility.root && eligibility.checks.is_some_and(|editing| name != super::checks::DEFINITION_EDIT || editing);
            }
            if lsp::is_tool(name) {
                return eligibility.lsp && (!lsp::is_mutation(name) || (eligibility.lsp_mutations && !eligibility.discussion));
            }
            if !eligibility.root {
                return name.starts_with("repository_") && eligibility.repository;
            }
            !is_agent_tool(name) || eligibility.agents
        }).map(|mut definition| {
            if definition.name == super::plan::STATUS && eligibility.plan_authoring {
                    definition.description = "Show the active plan ID, its planning directory, proposal inventory, and whether authored files differ from the saved submission. Supply plan_id. Read docs/ and files/ with your usual read tools and edit them with your file-editing tool, not virtual plan tools or shell commands.";
            }
            if definition.name == super::agents::SPAWN && let Some(schema) = eligibility.profile_schema.take() {
                definition.input_schema["properties"]["profile"] = schema;
            }
            advertised_definition(definition)
        }).collect()
    }

    /// Advertise optional root tools before a provider transport admits its first turn.
    pub fn definition_list_for_owner(
        &self,
        root: bool,
        agent_tools: bool,
        lsp_tools: bool,
    ) -> Vec<ControlToolDefinition> {
        self.definition_list()
            .into_iter()
            .filter(|definition| {
                if lsp::is_tool(definition.name) {
                    return lsp_tools;
                }
                root && (!is_agent_tool(definition.name) || agent_tools)
            })
            .map(advertised_definition)
            .collect()
    }

    /// Convert the canonical definitions into the MCP tool-list shape.
    pub fn mcp_tool_list(&self) -> Vec<Value> {
        self.definition_list()
            .into_iter()
            .map(advertised_definition)
            .map(|definition| definition.mcp_value())
            .collect()
    }
}
#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn filesystem_authoring_exposes_submit_without_virtual_edits() {
        let names = Catalog
            .definition_list()
            .into_iter()
            .map(|definition| definition.name)
            .collect::<Vec<_>>();
        assert!(names.contains(&"plan_submit"));
        assert!(!names.contains(&"plan_edit"));
        assert!(!names.contains(&"plan_read"));
    }

    /// Harness owns the submitted version, so no advertised plan_submit schema asks the model
    /// for one: a provider that keeps an earlier turn's schema still calls it correctly.
    #[test]
    fn plan_submit_never_advertises_an_expected_version() {
        let registry = Catalog;
        let advertised = [registry.registration_definitions(true)];
        for list in advertised {
            let submit = list
                .iter()
                .find(|definition| definition.name == "plan_submit")
                .expect("plan_submit is advertised");
            assert!(
                submit.input_schema["properties"]
                    .get("expected_version")
                    .is_none(),
                "{}",
                submit.input_schema
            );
            assert!(
                !submit.description.contains("expected_version"),
                "{}",
                submit.description
            );
        }
    }
}
