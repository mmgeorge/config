//! Typed stream-json frames of the Claude Code CLI. These modules hold serde types only.

pub(crate) mod content;
pub(crate) mod control;
pub(crate) mod stdin;
pub(crate) mod stdout;

/// Ignore non-text explanations without losing the operation's outcome.
fn optional_message<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<String>, D::Error> {
    use serde::Deserialize;

    Ok(match serde_json::Value::deserialize(deserializer)? {
        serde_json::Value::String(message) => Some(message),
        _ => None,
    })
}
