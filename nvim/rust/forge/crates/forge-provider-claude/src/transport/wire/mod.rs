//! Typed stream-json frames of the Claude Code CLI. These modules hold serde types only.

pub(crate) mod content;
pub(crate) mod control;
pub(crate) mod stdin;
pub(crate) mod stdout;

/// Read the discriminant for routing and unsupported-frame diagnostics.
#[derive(serde::Deserialize)]
struct TypeTag {
    #[serde(rename = "type")]
    kind: String,
}

/// Identify extensible system and control messages.
#[derive(Default, serde::Deserialize)]
struct Subtype {
    subtype: String,
}

/// Treat a missing native response body as an empty object, preserving explicit nulls.
pub(crate) fn empty_object() -> serde_json::Value {
    serde_json::Value::Object(serde_json::Map::new())
}

/// Keep valid metadata when a newer CLI sends unsupported values alongside it.
#[derive(Clone, Debug, PartialEq, serde::Deserialize)]
#[serde(untagged)]
enum OptionalField<T> {
    Known(T),
    Unsupported(serde::de::IgnoredAny),
}

impl<T> OptionalField<T> {
    fn known(self) -> Option<T> {
        match self {
            Self::Known(value) => Some(value),
            Self::Unsupported(_) => None,
        }
    }
}

/// Ignore a malformed optional field without discarding its valid siblings.
pub(crate) fn optional_field<'de, D, T>(deserializer: D) -> Result<Option<T>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: serde::Deserialize<'de>,
{
    use serde::Deserialize;
    Ok(OptionalField::deserialize(deserializer)?.known())
}

/// Retain recognized list items in the order the provider reported them.
pub(crate) fn optional_rows<'de, D, T>(deserializer: D) -> Result<Vec<T>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: serde::Deserialize<'de>,
{
    Ok(reported_rows(deserializer)?.unwrap_or_default())
}

/// Preserve the difference between an omitted catalog and a reported empty catalog.
pub(crate) fn reported_rows<'de, D, T>(deserializer: D) -> Result<Option<Vec<T>>, D::Error>
where
    D: serde::Deserializer<'de>,
    T: serde::Deserialize<'de>,
{
    let rows: Option<Vec<OptionalField<T>>> = optional_field(deserializer)?;
    Ok(rows.map(|rows| rows.into_iter().filter_map(OptionalField::known).collect()))
}

/// Read a projected string from a borrowed frame without copying large file contents.
/// Use only on a pre-parsed value, which consumes even a mismatched field.
pub(crate) fn optional_text<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<&'de str>, D::Error> {
    use serde::Deserialize;
    Ok(<&str>::deserialize(deserializer).ok())
}
