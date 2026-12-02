use super::schema::{cursor, session};
use crate::tools::error::ToolContext;
use crate::tools::{ControlToolDefinition, schema::strict_object_input_schema};
use serde_json::json;
pub(super) const NAME: &str = "harness_session_log";
/// Describe the harness_session_log tool and its input.
pub(super) fn definition() -> ControlToolDefinition {
    let properties = vec![
        session(),
        cursor(),
        (
            "limit",
            json!({"type":"integer","minimum":1,"default":1000,"description":"Maximum matching entries per page. Defaults to 1000."}),
        ),
        (
            "from_ms",
            json!({"type":"integer","description":"Earliest timestamp to include, in Unix milliseconds."}),
        ),
        (
            "to_ms",
            json!({"type":"integer","description":"Latest timestamp to include, in Unix milliseconds."}),
        ),
        (
            "events",
            json!({"type":"array","items":{"type":"string","minLength":1},"minItems":1,
                "description":"Include records matching any of these exact event names."}),
        ),
        (
            "exchange_id",
            json!({"type":"string","description":"Restrict to the exchange's recorded time window across its turns. Includes untagged session events in the window and excludes events tagged to a different exchange. Find IDs by prompt text with harness_session_search."}),
        ),
    ];
    ControlToolDefinition {
        name: NAME,
        description: "Read retained diagnostic metadata newest-first, including rotated logs. Omit session_id for \
                current. Combine time, event and exchange filters. Each page contains up to limit matching \
                entries (default 1000), without byte-budget \
                splitting. Logs exclude raw prompts, credentials, private reasoning and provider transport \
                bodies. Missing logs are explicit. Follow next_cursor with the same arguments to read older \
                entries; later appends are excluded.",
        input_schema: strict_object_input_schema(properties, &[]),
    }
}

/// Execute harness_session_log within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::tools::runtime::ControlToolRuntime,
    invocation: crate::tools::ControlToolInvocation,
    _output: crate::provider::ProviderCompletion,
) -> crate::tools::ToolResult<crate::tools::ControlToolResult> {
    let scope = runtime
        .context
        .harness
        .as_ref()
        .context("Harness inspection requires an authenticated root interaction")?;
    let message = scope.invoke(NAME, invocation.arguments).await?;
    Ok(crate::tools::ControlToolResult {
        invocation: None,
        message,
    })
}
