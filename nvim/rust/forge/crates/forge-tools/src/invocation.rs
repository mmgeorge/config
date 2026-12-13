use crate::{Catalog, ControlToolArgumentError, failure::schema_violation_list};
use serde::Deserialize;
use serde_json::Value;
use std::collections::HashMap;
use std::sync::OnceLock;

/// Distinguish missing catalog entries from malformed input and typed decoding errors.
#[derive(Debug, thiserror::Error)]
pub enum ArgumentError {
    #[error("unknown Harness control tool: {0}")]
    Unknown(String),
    #[error(transparent)]
    Invalid(#[from] ControlToolArgumentError),
    #[error("{0}")]
    Decode(String),
}

struct ControlToolValidator {
    schema: Value,
    validator: jsonschema::Validator,
}

static CONTROL_TOOL_VALIDATOR_MAP: OnceLock<HashMap<&'static str, ControlToolValidator>> =
    OnceLock::new();

/// Validate the advertised schema without applying legacy completion semantics.
pub fn validate_arguments(name: &str, arguments: &Value) -> Result<(), ArgumentError> {
    let validator_map = CONTROL_TOOL_VALIDATOR_MAP.get_or_init(|| {
        Catalog
            .definition_list()
            .into_iter()
            .map(|definition| {
                let schema = definition.input_schema;
                let validator = jsonschema::validator_for(&schema)
                    .expect("Harness control-tool schemas must compile");
                (definition.name, ControlToolValidator { schema, validator })
            })
            .collect()
    });
    let validation = validator_map
        .get(name)
        .ok_or_else(|| ArgumentError::Unknown(name.to_owned()))?;
    let mut violation_list = validation
        .validator
        .iter_errors(arguments)
        .flat_map(|error| schema_violation_list(&error, &validation.schema))
        .collect::<Vec<_>>();
    violation_list.sort_by(|left, right| {
        (&left.path, &left.code, &left.message).cmp(&(&right.path, &right.code, &right.message))
    });
    violation_list.dedup_by(|left, right| {
        left.path == right.path && left.code == right.code && left.message == right.message
    });
    if violation_list.is_empty() {
        return Ok(());
    }
    Err(ControlToolArgumentError {
        violation: violation_list,
    }
    .into())
}

pub(crate) fn json_pointer_to_path(pointer: &str) -> String {
    let mut path = String::new();
    for segment in pointer.split('/').skip(1) {
        let segment = segment.replace("~1", "/").replace("~0", "~");
        if segment.chars().all(|character| character.is_ascii_digit()) {
            path.push('[');
            path.push_str(&segment);
            path.push(']');
        } else {
            if !path.is_empty() {
                path.push('.');
            }
            path.push_str(&segment);
        }
    }
    path
}

/// Decode a typed tool input while retaining the path to any malformed field.
pub fn decode_arguments<T>(arguments: &Value) -> Result<T, ArgumentError>
where
    T: for<'de> Deserialize<'de>,
{
    serde_path_to_error::deserialize(serde_stacker::Deserializer::new(arguments)).map_err(|error| {
        ArgumentError::Decode(format!("{} at JSON path {}", error.inner(), error.path()))
    })
}
