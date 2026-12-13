use crate::{
    ControlToolDefinition,
    schema::{strict_object_input_schema, string_schema},
};
use serde_json::json;
pub const NAME: &str = "origin_message";
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    vec![ControlToolDefinition {
        name: NAME,
        description: "Send a message to the origin session this aside was forked from. The message arrives there as a \
                message that names this session. delivery `queue`, the default, starts a turn when the \
                origin is idle and otherwise waits behind its running turn and queued input. delivery `steer` \
                enters the origin's running turn at once, as the user's own steering would. The call returns \
                once the origin has queued the message, not when it answers; read the answer later with \
                harness_session_exchange_list.",
        input_schema: strict_object_input_schema(
            vec![
                ("message", string_schema()),
                (
                    "delivery",
                    json!({ "type": "string", "enum": ["queue", "steer"] }),
                ),
            ],
            &["message"],
        ),
    }]
}

pub fn is_tool(name: &str) -> bool {
    name == NAME
}
