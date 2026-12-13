use crate::ControlToolDefinition;
use crate::schema::{Schema, choices, integer, strict_object_input_schema, string_schema};

/// Restrict child admission to the profiles captured for this turn.
#[derive(Clone, serde::Serialize)]
pub struct ProfileSchema {
    pub r#type: &'static str,
    pub r#enum: Vec<String>,
    pub description: String,
}

pub const ACTIVITY: &str = "agent_activity";
pub const FOLLOWUP: &str = "agent_followup";
pub const INTERRUPT: &str = "agent_interrupt";
pub const LIST: &str = "agent_list";
pub const SEND: &str = "agent_send";
pub const SPAWN: &str = "agent_spawn";
pub const TOOL_OUTPUT: &str = "agent_tool_output";

/// Toolset name shared by every agents tool; `toolsets` tests keep it in step.
pub(crate) const TOOLSET: &str = "agent_*";

/// List the agents tools in presentation order.
pub(crate) fn definitions(profile: Option<ProfileSchema>) -> Vec<ControlToolDefinition> {
    vec![
        spawn(profile),
        send(),
        followup(),
        interrupt(),
        list(),
        activity(),
        tool_output(),
    ]
}

/// Identify a tool owned by the agents family.
pub fn is_tool(name: &str) -> bool {
    [
        SPAWN,
        SEND,
        FOLLOWUP,
        INTERRUPT,
        LIST,
        ACTIVITY,
        TOOL_OUTPUT,
    ]
    .contains(&name)
}

/// Describe the agent_activity tool and its accepted inputs.
fn activity() -> ControlToolDefinition {
    ControlToolDefinition {
        name: ACTIVITY,
        description: "Inspect a child's active run, or its latest run when idle. Returns chronological recent thoughts \
                (up to 4000 characters each) and tool metadata with stable call_ref values, without tool output. \
                Includes elapsed time, last activity, and approval state. Defaults to 5 entries. Pass limit \
                (1–20) to request a different count. Does not message or restart the child.",
        input_schema: strict_object_input_schema(
            vec![
                ("target", string_schema()),
                ("limit", integer(Some(1), Some(20), None)),
            ],
            &["target"],
        )
        .into_schema(),
    }
}

/// Describe the agent_followup tool and its accepted inputs.
fn followup() -> ControlToolDefinition {
    ControlToolDefinition {
        name: FOLLOWUP,
        description: "Send another assignment to an existing child's retained conversation while its profile is enabled. \
                Serializes busy-child follow-ups with at most 32 pending assignments. Retains the child's provider \
                selection and history. Current session delegation and profile settings govern every new assignment.",
        input_schema: strict_object_input_schema(
            vec![("target", string_schema()), ("message", string_schema())],
            &["target", "message"],
        )
        .into_schema(),
    }
}

/// Describe the agent_interrupt tool and its accepted inputs.
fn interrupt() -> ControlToolDefinition {
    ControlToolDefinition {
        name: INTERRUPT,
        description: "Interrupt one child and cancel its queued follow-ups. Retains its identity, history, and \
                informational inbox. Execution capacity remains reserved until cleanup settles.",
        input_schema: strict_object_input_schema(vec![("target", string_schema())], &["target"])
            .into_schema(),
    }
}

/// Describe the agent_list tool and its accepted inputs.
fn list() -> ControlToolDefinition {
    ControlToolDefinition {
        name: LIST,
        description: "List Main and Harness-owned children with execution selections, lifecycle, and latest assignment \
                outcome. Optional path_prefix filters canonical child paths within this root. \
                For a managed child, use agent.id as target in agent tools. To inspect the child's saved \
                timeline when Session history is enabled, pass agent.id as session_id to \
                harness_session_exchange_list, then pass that same session_id and the selected exchange_id \
                to harness_session_exchange. The child's agent.session_id identifies the root session.",
        input_schema: strict_object_input_schema(vec![("path_prefix", string_schema())], &[])
            .into_schema(),
    }
}

/// Describe the agent_send tool and its accepted inputs.
fn send() -> ControlToolDefinition {
    ControlToolDefinition {
        name: SEND,
        description: "Supply information to a child by stable ID, canonical path, or child name. Does not start an idle \
                child. Native steering is used only when supported, otherwise information remains in its durable \
                inbox. The delivery field records admission. The outcome reports whether the provider accepted \
                it (steered), it stayed pending, or acceptance is unconfirmed. Acceptance does not prove action.",
        input_schema: strict_object_input_schema(
            vec![("target", string_schema()), ("message", string_schema())],
            &["target", "message"],
        )
        .into_schema(),
    }
}

/// Describe the agent_spawn tool and its accepted inputs.
fn spawn(profile: Option<ProfileSchema>) -> ControlToolDefinition {
    ControlToolDefinition {
        name: SPAWN,
        description: "Start a child using a profile and an assignment. The profile owns provider, \
                model, thinking, speed, and instructions. Name a built-in profile explicitly. Set access \
                to read for inspection or write for edits. Write requires permission from both the parent and \
                the profile. Omit access to use the profile's setting. The profile controls history. Include current-turn decisions. \
                Checks cannot start while delegated agents are active. Active checks hold new launches. Returns its \
                unique identity without waiting for completion. Child results arrive as separate messages. When \
                only delegated work remains, end your turn. Harness waits for the children and resumes you with \
                their results. New user input can resume you sooner.",
        input_schema: strict_object_input_schema(
            vec![
                (
                    "profile",
                    profile.map(Schema::Profile).unwrap_or_else(string_schema),
                ),
                ("access", choices(&["read", "write"], None)),
                ("text", string_schema()),
            ],
            &["text"],
        )
        .into_schema(),
    }
}

/// Describe the agent_tool_output tool and its accepted inputs.
fn tool_output() -> ControlToolDefinition {
    ControlToolDefinition {
        name: TOOL_OUTPUT,
        description: "Read live output for a call_ref from agent_activity while the original exchange remains resident. \
                Offsets and limits count Unicode characters. Default limit 8000, maximum 32000. \
                Follow next_offset for more currently available output. A running call may produce more later. \
                Never executes the tool again.",
        input_schema: strict_object_input_schema(
            vec![
                ("call_ref", string_schema()),
                ("offset", integer(Some(0), None, None)),
                ("limit", integer(Some(1), Some(32000), None)),
            ],
            &["call_ref"],
        )
        .into_schema(),
    }
}
