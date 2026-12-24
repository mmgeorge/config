use crate::ControlToolDefinition;
use crate::schema::input_schema;

pub const BLOCKED: &str = "goal_blocked";
pub const COMPLETE: &str = "goal_complete";
pub const STATUS: &str = "goal_status";

/// List the goals tools in presentation order.
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    vec![complete(), blocked(), status()]
}

/// Identify a tool owned by the goals family.
pub fn is_tool(name: &str) -> bool {
    [COMPLETE, BLOCKED, STATUS].contains(&name)
}

/// Describe the goal_blocked tool and its accepted inputs.
fn blocked() -> ControlToolDefinition {
    ControlToolDefinition {
        name: BLOCKED,
        description: "Report an active Goal or Implement task blocked when no authorized progress remains, with a \
                concrete cause and what is needed to resume. Do not use for ordinary effort or user \
                cancellation. This records a request for Harness to resolve when the exchange closes.",
        input_schema: input_schema::<Blockage>(),
    }
}

/// Describe the goal_complete tool and its accepted inputs.
fn complete() -> ControlToolDefinition {
    ControlToolDefinition {
        name: COMPLETE,
        description: "Complete an active Goal task only when its objective and all required work are satisfied. Not for \
                Implement tasks, which use plan_complete. This records a request for Harness to resolve when the exchange closes.",
        input_schema: input_schema::<GoalSummary>(),
    }
}

/// Describe the goal_status tool and its accepted inputs.
fn status() -> ControlToolDefinition {
    ControlToolDefinition {
        name: STATUS,
        description: "Report observed nonterminal progress toward an active Goal or Implement task. This does not complete an \
                Execute phase or change permissions.",
        input_schema: input_schema::<Status>(),
    }
}

/// Capture the reported summary for replay after task admission.
#[derive(serde::Deserialize, serde::Serialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct GoalSummary {
    pub summary: String,
}

/// Capture the reported reason for replay after task admission.
#[derive(serde::Deserialize, serde::Serialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct Blockage {
    pub reason: String,
}

/// Report nonterminal progress without requesting a task transition.
#[derive(serde::Deserialize, serde::Serialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct Status {
    pub status: String,
}
