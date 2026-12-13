//! Borrow the fields consumed by each Copilot event handler from the SDK's open payload.

use serde::{Deserialize, Deserializer};
use serde_json::Value;

/// Decode independently optional metadata without dropping sibling fields on type errors.
/// Only use this with the SDK's in-memory value deserializer, which isolates each field.
pub(crate) fn optional<'de, D, T>(input: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    Ok(T::deserialize(input).ok())
}

/// Distinguish a present field, even an explicit null, from an absent one.
pub(crate) fn present<'de, D, T>(input: D) -> Result<Option<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    T::deserialize(input).map(Some)
}

/// Decode a single item without letting a malformed entry discard its siblings.
pub(crate) struct Row<T>(pub Option<T>);

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Row<T> {
    fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        optional(input).map(Self)
    }
}

/// Read optional metadata without copying dynamic SDK data.
pub(crate) fn fields<'a, T: Deserialize<'a> + Default>(data: &'a Value) -> T {
    T::deserialize(data).unwrap_or_default()
}

/// Native identifiers that distinguish the root, child executions and late event ownership.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Identity<'a> {
    #[serde(borrow, deserialize_with = "optional")]
    pub turn_id: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub message_id: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub reasoning_id: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub tool_call_id: Option<&'a str>,
    pub parent_tool_call_id: Option<serde::de::IgnoredAny>,
}

/// Text supplied by the user, the assistant or a reasoning stream.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Text<'a> {
    #[serde(borrow, deserialize_with = "optional")]
    pub content: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub delta_content: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub phase: Option<&'a str>,
}

/// Native tool declaration shared by assistant requests and execution starts.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct ToolRequest {
    #[serde(deserialize_with = "optional")]
    pub tool_call_id: Option<String>,
    #[serde(deserialize_with = "optional")]
    pub id: Option<String>,
    #[serde(deserialize_with = "optional")]
    pub name: Option<String>,
    #[serde(deserialize_with = "optional")]
    pub tool_name: Option<String>,
    pub arguments: Value,
}

/// Tool result text and optional detailed output, including an explicit null.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Output<'a> {
    #[serde(borrow, deserialize_with = "present")]
    pub detailed_content: Option<TextField<'a>>,
    #[serde(borrow, deserialize_with = "optional")]
    pub content: Option<&'a str>,
}

/// Preserve field presence even when a wire value is null or of the wrong type.
#[derive(Default)]
pub(crate) struct TextField<'a>(pub Option<&'a str>);

impl<'de: 'a, 'a> Deserialize<'de> for TextField<'a> {
    fn deserialize<D: Deserializer<'de>>(input: D) -> Result<Self, D::Error> {
        optional(input).map(Self)
    }
}

/// Native error details kept separate from the model-facing result.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct Diagnostic<'a> {
    #[serde(borrow, deserialize_with = "optional")]
    pub code: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub message: Option<&'a str>,
}

/// Preserve independent partial output, terminal results and failure diagnostics.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct ToolEvent<'a> {
    #[serde(borrow, deserialize_with = "optional")]
    pub tool_call_id: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub id: Option<&'a str>,
    #[serde(deserialize_with = "optional")]
    pub sequence: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub success: Option<bool>,
    #[serde(borrow, deserialize_with = "optional")]
    pub result: Option<Output<'a>>,
    #[serde(borrow, deserialize_with = "optional")]
    pub error: Option<Diagnostic<'a>>,
    #[serde(borrow, deserialize_with = "optional")]
    pub partial_output: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub progress_message: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub text: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub output: Option<&'a str>,
    #[serde(borrow, deserialize_with = "optional")]
    pub chunk: Option<&'a str>,
}

/// Token evidence from an assistant call or a session usage snapshot.
#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Usage<'a> {
    #[serde(borrow, deserialize_with = "optional")]
    pub api_call_id: Option<&'a str>,
    #[serde(deserialize_with = "optional")]
    pub input_tokens: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub cache_read_tokens: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub reasoning_tokens: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub output_tokens: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub duration: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub current_tokens: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub used: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub token_limit: Option<u64>,
    #[serde(deserialize_with = "optional")]
    pub size: Option<u64>,
}
