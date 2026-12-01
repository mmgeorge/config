//! Shorten tool definitions for a provider that drops the large ones.
//!
//! Antigravity's ACP server declares session MCP tools smallest first until one shared budget is
//! full and silently drops the rest, so a tool with a long contract never reaches the model. A
//! shortened definition keeps the tool callable; the model reads the full contract by calling the
//! tool with [`CONTRACT_ARGUMENT`] set.

use super::ControlToolDefinition;
use serde_json::{Map, Value, json};
use std::collections::HashMap;
use std::sync::{LazyLock, Mutex};

/// The largest serialized definition advertised unchanged, in bytes.
///
/// With five other MCP servers selected, Antigravity CLI 1.5 declared every definition under
/// about 950 bytes. Shortened definitions add to the declared total, which lowers that cut-off,
/// so the limit sits well below it.
pub(crate) const DEFINITION_LIMIT: usize = 700;

/// The argument that asks a shortened tool for its full contract instead of running it.
pub(crate) const CONTRACT_ARGUMENT: &str = "contract";

const POINTER: &str = " Shortened listing: call this tool with {\"contract\":true} to read its full description and input schema before first use.";

/// Schema keywords that describe a value without constraining it.
const ANNOTATIONS: [&str; 5] = ["description", "title", "$schema", "default", "examples"];

/// Shorten every definition over [`DEFINITION_LIMIT`] and leave the others unchanged.
pub(crate) fn compact_definitions(
    definitions: &[ControlToolDefinition],
) -> Vec<ControlToolDefinition> {
    definitions.iter().map(compact_definition).collect()
}

/// Report whether `arguments` asks for the contract of a tool this module shortened.
pub(crate) fn requests_contract(definition: &ControlToolDefinition, arguments: &Value) -> bool {
    serialized_size(definition) > DEFINITION_LIMIT
        && arguments
            .as_object()
            .is_some_and(|arguments| arguments.get(CONTRACT_ARGUMENT) == Some(&Value::Bool(true)))
}

/// Render the full description and input schema of one tool for the model.
pub(crate) fn contract(definition: &ControlToolDefinition) -> String {
    format!(
        "Full contract of {}. Call it again with arguments that match the input schema and without \"{CONTRACT_ARGUMENT}\".\n\nDescription:\n{}\n\nInput schema:\n{}",
        definition.name, definition.description, definition.input_schema
    )
}

fn compact_definition(definition: &ControlToolDefinition) -> ControlToolDefinition {
    if serialized_size(definition) <= DEFINITION_LIMIT {
        return definition.clone();
    }
    // The outline is worth its bytes only when the first sentence still fits beside it.
    let fits = |schema: &Value| {
        serialized_size(&with(definition, "", schema.clone()))
            + escaped_size(first_sentence(definition))
            + escaped_size(POINTER)
            <= DEFINITION_LIMIT
    };
    let schema = outline_schema(&definition.input_schema)
        .filter(fits)
        .unwrap_or_else(contract_only_schema);
    let overhead = serialized_size(&with(definition, "", schema.clone()));
    let room = DEFINITION_LIMIT.saturating_sub(overhead + escaped_size(POINTER));
    let description = format!(
        "{}{POINTER}",
        leading_sentences(definition.description, room)
    );
    with(definition, intern(definition.name, description), schema)
}

fn with(
    definition: &ControlToolDefinition,
    description: &'static str,
    input_schema: Value,
) -> ControlToolDefinition {
    ControlToolDefinition {
        name: definition.name,
        description,
        input_schema,
    }
}

fn serialized_size(definition: &ControlToolDefinition) -> usize {
    serde_json::to_string(definition).map_or(usize::MAX, |text| text.len())
}

fn escaped_size(text: &str) -> usize {
    serde_json::to_string(text).map_or(usize::MAX, |text| text.len() - 2)
}

/// Keep the properties, types, enums, and required names, without annotations.
///
/// A schema that refers to shared definitions has no outline, because the outline would carry
/// the definitions it refers to.
fn outline_schema(schema: &Value) -> Option<Value> {
    if schema.to_string().contains("\"$ref\"") {
        return None;
    }
    let mut outline = strip_annotations(schema);
    outline
        .as_object_mut()?
        .entry("properties")
        .or_insert_with(|| Value::Object(Map::new()))
        .as_object_mut()?
        .insert(CONTRACT_ARGUMENT.into(), json!({"type": "boolean"}));
    Some(outline)
}

fn strip_annotations(schema: &Value) -> Value {
    match schema {
        Value::Object(object) => {
            // Inside `properties` every key is a property name, never a keyword.
            Value::Object(
                object
                    .iter()
                    .filter(|(key, _)| !ANNOTATIONS.contains(&key.as_str()))
                    .map(|(key, value)| {
                        let value = match (key.as_str(), value) {
                            ("properties", Value::Object(properties)) => Value::Object(
                                properties
                                    .iter()
                                    .map(|(name, property)| {
                                        (name.clone(), strip_annotations(property))
                                    })
                                    .collect(),
                            ),
                            _ => strip_annotations(value),
                        };
                        (key.clone(), value)
                    })
                    .collect(),
            )
        }
        Value::Array(items) => Value::Array(items.iter().map(strip_annotations).collect()),
        other => other.clone(),
    }
}

fn contract_only_schema() -> Value {
    json!({
        "type": "object",
        "properties": {CONTRACT_ARGUMENT: {"type": "boolean"}},
        "additionalProperties": true,
    })
}

fn first_sentence(definition: &ControlToolDefinition) -> &'static str {
    let description: &'static str = definition.description;
    match description.find(". ") {
        Some(end) => &description[..=end],
        None => description,
    }
}

/// Take whole leading sentences that fit `room` escaped bytes, or a word-bounded cut of the first.
fn leading_sentences(description: &str, room: usize) -> &str {
    let mut end = 0;
    for (index, _) in description.match_indices(". ") {
        if escaped_size(&description[..=index]) > room {
            break;
        }
        end = index + 1;
    }
    if end == 0 && escaped_size(description) <= room {
        return description;
    }
    if end > 0 {
        return &description[..end];
    }
    let mut cut = 0;
    for (index, _) in description.match_indices(' ') {
        if escaped_size(&description[..index]) > room {
            break;
        }
        cut = index;
    }
    &description[..cut]
}

/// Keep one shortened description per tool for the life of the process.
fn intern(name: &'static str, description: String) -> &'static str {
    static DESCRIPTIONS: LazyLock<Mutex<HashMap<(&'static str, String), &'static str>>> =
        LazyLock::new(Default::default);
    let mut descriptions = DESCRIPTIONS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some(interned) = descriptions.get(&(name, description.clone())) {
        return interned;
    }
    let interned: &'static str = Box::leak(description.clone().into_boxed_str());
    descriptions.insert((name, description), interned);
    interned
}

#[cfg(test)]
mod tests {
    use super::*;

    fn advertised() -> Vec<ControlToolDefinition> {
        crate::tools::ControlToolRegistry
            .definition_list()
            .into_iter()
            .map(crate::tools::toolsets::with_requirement)
            .collect()
    }

    /// Every shortened definition fits the limit, keeps its name, and explains how to read the
    /// contract, and a definition already under the limit is advertised unchanged.
    #[test]
    fn every_definition_fits_the_limit_and_small_ones_are_unchanged() {
        let full = advertised();
        let compact = compact_definitions(&full);
        assert_eq!(full.len(), compact.len());
        let mut shortened = 0;
        for (full, compact) in full.iter().zip(&compact) {
            assert_eq!(full.name, compact.name);
            assert!(
                serialized_size(compact) <= DEFINITION_LIMIT,
                "{} is {} bytes",
                compact.name,
                serialized_size(compact)
            );
            if serialized_size(full) <= DEFINITION_LIMIT {
                assert_eq!(full, compact);
                continue;
            }
            shortened += 1;
            assert!(compact.description.ends_with(POINTER), "{}", compact.name);
            assert_eq!(
                compact.input_schema["properties"][CONTRACT_ARGUMENT],
                json!({"type": "boolean"}),
                "{}",
                compact.name
            );
            assert!(!compact.input_schema.to_string().contains("\"$ref\""));
        }
        assert!(shortened > 0, "no definition exceeds the limit");
    }

    /// Only a shortened tool answers a contract request, and the answer carries the whole
    /// description and schema.
    #[test]
    fn a_contract_request_returns_the_full_definition_of_a_shortened_tool() {
        let full = advertised();
        let large = full
            .iter()
            .find(|definition| definition.name == "check_run")
            .unwrap();
        let small = full
            .iter()
            .find(|definition| definition.name == "check_cancel")
            .unwrap();
        assert!(requests_contract(large, &json!({"contract": true})));
        assert!(!requests_contract(large, &json!({"contract": false})));
        assert!(!requests_contract(large, &json!({"check": "unit"})));
        assert!(!requests_contract(small, &json!({"contract": true})));
        let text = contract(large);
        assert!(text.contains(large.description));
        assert!(text.contains(&large.input_schema.to_string()));
    }

    /// An outline keeps what constrains a call and drops what only describes it.
    #[test]
    fn an_outline_keeps_constraints_and_property_names() {
        let outline = outline_schema(&json!({
            "type": "object",
            "title": "Request",
            "properties": {
                "description": {"type": "string", "description": "A field named description."},
                "mode": {"type": "string", "enum": ["a", "b"], "default": "a"},
            },
            "required": ["mode"],
            "additionalProperties": false,
        }))
        .unwrap();
        assert_eq!(
            outline,
            json!({
                "type": "object",
                "properties": {
                    "description": {"type": "string"},
                    "mode": {"type": "string", "enum": ["a", "b"]},
                    "contract": {"type": "boolean"},
                },
                "required": ["mode"],
                "additionalProperties": false,
            })
        );
    }
}
