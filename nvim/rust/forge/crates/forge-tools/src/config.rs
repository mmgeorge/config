use crate::{
    ControlToolDefinition,
    schema::{strict_object_input_schema, string_schema},
};
pub const NAME: &str = "harness_config";
/// Describe the harness_config tool and its input.
pub(crate) fn definition() -> ControlToolDefinition {
    ControlToolDefinition {
        name: NAME,
        description: "Read current Harness configuration, approval and access settings, saved permission rules, feature \
                toggles and source/settings locations. Always available in interactive Harness even when session \
                history tools are disabled. No mutation. Follow next_cursor with cursor to retrieve complete \
                configuration.",
        input_schema: strict_object_input_schema(vec![("cursor", string_schema())], &[])
            .into_schema(),
    }
}
