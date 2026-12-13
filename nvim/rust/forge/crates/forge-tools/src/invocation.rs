use crate::{Catalog, ControlToolArgumentError, failure::schema_violation_list};
use forge_provider_api::control::{ToolCall, ToolCallId};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::HashMap;
use std::sync::{Arc, OnceLock};

/// Classify malformed LSP tool requests before dispatch.
#[derive(Debug, thiserror::Error)]
pub enum LspDecodeError {
    #[error("unknown LSP tool")]
    UnknownTool,
    #[error("arguments must be an object")]
    ArgumentsNotObject,
    #[error("operation is selected by the tool name")]
    OperationField,
    #[error(transparent)]
    Query(#[from] crate::lsp::request::QueryError),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
}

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
    schema: schemars::Schema,
    validator: jsonschema::Validator,
}

static CONTROL_TOOL_VALIDATOR_MAP: OnceLock<HashMap<&'static str, ControlToolValidator>> =
    OnceLock::new();

/// The untrusted portion of a tool call, shared by MCP, provider admission,
/// and retry comparison. Only this boundary retains the original JSON instance
/// because JSON Schema must diagnose malformed input before any typed projection.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ToolRequest {
    name: String,
    arguments: Arc<Value>,
}

impl From<ToolCall> for ToolRequest {
    fn from(call: ToolCall) -> Self {
        Self {
            name: call.name,
            arguments: call.arguments,
        }
    }
}

impl ToolRequest {
    /// Attach a transport-authenticated identity without accepting it from the model.
    pub fn into_call(self, id: ToolCallId) -> ToolCall {
        ToolCall {
            id,
            item_id: None,
            name: self.name,
            arguments: self.arguments,
        }
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    /// Decode the selected operation after its owner completes admission.
    pub fn decode<'de, T: Deserialize<'de>>(&'de self) -> Result<T, ArgumentError> {
        decode_arguments(self.arguments.as_ref())
    }

    /// Let agent and check owners authorize a request before decoding its specific input.
    pub fn deserializer(&self) -> impl serde::Deserializer<'_, Error = serde_json::Error> + Send {
        self.arguments.as_ref()
    }

    /// Validate the advertised schema without applying legacy completion semantics.
    pub fn validate(&self) -> Result<(), ArgumentError> {
        let name = self.name();
        let arguments = self.arguments.as_ref();
        let validator_map = CONTROL_TOOL_VALIDATOR_MAP.get_or_init(|| {
            Catalog
                .definition_list()
                .into_iter()
                .map(|definition| {
                    let schema = definition.input_schema;
                    let validator = jsonschema::validator_for(schema.as_value())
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

    /// Select the operation from the registered callback name before validating its query.
    pub fn decode_lsp(&self) -> Result<crate::lsp::request::Arguments, LspDecodeError> {
        let name = self.name();
        let arguments = self.arguments.as_ref();
        use crate::lsp::{self, request::Query};
        let operation = lsp::query_operation(name).ok_or(LspDecodeError::UnknownTool)?;
        let object = arguments
            .as_object()
            .ok_or(LspDecodeError::ArgumentsNotObject)?;
        if object.contains_key("operation") {
            return Err(LspDecodeError::OperationField);
        }
        Query::deserialize(arguments)?
            .select(operation)
            .map_err(LspDecodeError::from)
    }

    /// Decode the two mutation shapes before the host authorizes their paths.
    pub fn decode_rename(
        &self,
    ) -> Result<crate::lsp::rename::Request, crate::lsp::rename::RenameError> {
        let name = self.name();
        let arguments = self.arguments.as_ref();
        use crate::lsp::{
            self,
            rename::{FileInput, RenameError, SymbolInput},
        };
        match name {
            lsp::SYMBOL => SymbolInput::deserialize(arguments)?.try_into(),
            lsp::FILE => FileInput::deserialize(arguments)?.try_into(),
            _ => Err(RenameError::Argument("unknown rename tool")),
        }
    }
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
pub fn decode_arguments<'de, T>(
    arguments: impl serde::Deserializer<'de>,
) -> Result<T, ArgumentError>
where
    T: Deserialize<'de>,
{
    serde_path_to_error::deserialize(serde_stacker::Deserializer::new(arguments)).map_err(|error| {
        ArgumentError::Decode(format!("{} at JSON path {}", error.inner(), error.path()))
    })
}
