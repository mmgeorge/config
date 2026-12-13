use jsonschema::ValidationError;
use jsonschema::error::ValidationErrorKind;
use serde::Serialize;
use serde_json::Value;
use std::fmt;
#[derive(Clone, Debug, Serialize)]
pub struct ControlToolViolation {
    pub path: String,
    pub code: String,
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expected_shape: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
}

#[derive(Clone, Debug)]
pub struct ControlToolArgumentError {
    pub violation: Vec<ControlToolViolation>,
}

impl fmt::Display for ControlToolArgumentError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "control-tool arguments contain {} structural violation(s)",
            self.violation.len()
        )
    }
}

impl std::error::Error for ControlToolArgumentError {}

pub(crate) fn schema_violation_list(
    error: &ValidationError<'_>,
    schema: &Value,
) -> Vec<ControlToolViolation> {
    if let ValidationErrorKind::OneOfNotValid { context } | ValidationErrorKind::AnyOf { context } =
        error.kind()
        && let Some((branch_index, branch_schema)) = relevant_union_branch(error, schema)
        && let Some(branch_error_list) = context.get(branch_index)
        && !branch_error_list.is_empty()
    {
        let branch_hint = resolve_schema(branch_schema, schema)
            .get("description")
            .and_then(Value::as_str)
            .map(str::to_owned);
        let mut violation_list = branch_error_list
            .iter()
            .flat_map(|branch_error| schema_violation_list(branch_error, schema))
            .collect::<Vec<_>>();
        if let Some(branch_hint) = branch_hint {
            for violation in &mut violation_list {
                if violation.hint.is_none() {
                    violation.hint = Some(branch_hint.clone());
                }
            }
        }
        return violation_list;
    }
    vec![schema_violation(error, schema)]
}

fn relevant_union_branch<'a>(
    error: &ValidationError<'_>,
    schema: &'a Value,
) -> Option<(usize, &'a Value)> {
    let instance = error.instance();
    let branch_list = schema
        .pointer(&error.schema_path().to_string())?
        .as_array()?;
    if let Some(instance) = instance.as_object() {
        let discriminated = ["kind"]
            .into_iter()
            .filter_map(|discriminator| {
                instance
                    .get(discriminator)
                    .map(|value| (discriminator, value))
            })
            .chain(instance.iter().map(|(name, value)| (name.as_str(), value)))
            .find_map(|(discriminator, value)| {
                branch_list.iter().enumerate().find(|(_, branch)| {
                    resolve_schema(branch, schema)
                        .pointer(&format!("/properties/{discriminator}/const"))
                        == Some(value)
                })
            });
        if discriminated.is_some() {
            return discriminated;
        }
    }
    let mut matching_branch_list = branch_list
        .iter()
        .enumerate()
        .filter(|(_, branch)| schema_type_matches(resolve_schema(branch, schema), instance));
    let matching_branch = matching_branch_list.next()?;
    matching_branch_list
        .next()
        .is_none()
        .then_some(matching_branch)
}

fn resolve_schema<'a>(candidate: &'a Value, root: &'a Value) -> &'a Value {
    candidate
        .get("$ref")
        .and_then(Value::as_str)
        .and_then(|reference| reference.strip_prefix('#'))
        .and_then(|pointer| root.pointer(pointer))
        .unwrap_or(candidate)
}

fn schema_type_matches(schema: &Value, instance: &Value) -> bool {
    let matches = |expected: &str| match expected {
        "array" => instance.is_array(),
        "boolean" => instance.is_boolean(),
        "integer" => instance.as_i64().is_some() || instance.as_u64().is_some(),
        "null" => instance.is_null(),
        "number" => instance.is_number(),
        "object" => instance.is_object(),
        "string" => instance.is_string(),
        _ => false,
    };
    match schema.get("type") {
        Some(Value::String(expected)) => matches(expected),
        Some(Value::Array(expected_list)) => {
            expected_list.iter().filter_map(Value::as_str).any(matches)
        }
        _ => false,
    }
}

/// Describe the part of the schema that rejected a tool invocation.
#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum Expectation<'a> {
    Required(&'a Value),
    #[serde(rename = "required")]
    Missing([&'a Value; 1]),
    Type(&'a Value),
    Const(&'a Value),
    Enum(&'a Value),
    OneOf(&'a Value),
    Keyword(&'a str),
    AllowedFields(Vec<String>),
}

impl Expectation<'_> {
    fn into_value(self) -> Value {
        serde_json::to_value(self).expect("validation expectations contain only schema values")
    }
}

fn schema_violation(error: &ValidationError<'_>, schema: &Value) -> ControlToolViolation {
    let path = schema_violation_path(error);
    let path = if path.is_empty() {
        "<arguments>".to_owned()
    } else {
        path
    };
    let (code, message, expected_shape) = match error.kind() {
        ValidationErrorKind::AdditionalProperties { unexpected }
        | ValidationErrorKind::UnevaluatedProperties { unexpected } => (
            "unknown_field",
            unexpected_property_message(unexpected),
            allowed_property_shape(error, schema),
        ),
        // Report the object's complete required set, so a model that misses one field does not
        // read the error as a choice between alternative field sets.
        ValidationErrorKind::Required { property } => (
            "missing_field",
            format!("Required field `{property}` is missing."),
            Some(
                keyword_shape(error, schema, Expectation::Required)
                    .unwrap_or_else(|| Expectation::Missing([property]).into_value()),
            ),
        ),
        ValidationErrorKind::Type { .. } => (
            "type_mismatch",
            error.to_string(),
            keyword_shape(error, schema, Expectation::Type),
        ),
        ValidationErrorKind::Constant { expected_value } => (
            "invalid_value",
            error.to_string(),
            Some(Expectation::Const(expected_value).into_value()),
        ),
        ValidationErrorKind::Enum { options } => (
            "invalid_value",
            error.to_string(),
            Some(Expectation::Enum(options).into_value()),
        ),
        ValidationErrorKind::OneOfMultipleValid { .. }
        | ValidationErrorKind::OneOfNotValid { .. } => (
            "invalid_union_shape",
            error.to_string(),
            keyword_shape(error, schema, Expectation::OneOf),
        ),
        _ => (
            "schema_violation",
            error.to_string(),
            Some(Expectation::Keyword(error.kind().keyword()).into_value()),
        ),
    };
    let hint = plan_edit_schema_hint(&path, code, error.kind());
    ControlToolViolation {
        path,
        code: code.to_owned(),
        message,
        expected_shape,
        hint,
    }
}

fn plan_edit_schema_hint(path: &str, code: &str, kind: &ValidationErrorKind) -> Option<String> {
    let edit_path = path.strip_prefix("proposed_changes.").unwrap_or(path);
    if ["tasks", "set.tasks", "rename.tasks", "delete.tasks"]
        .iter()
        .any(|prefix| edit_path == *prefix || edit_path.starts_with(&format!("{prefix}.")))
    {
        return Some("Replace the complete task tree under `stages`, with stable stage and task IDs, task `requires`, and each task's files and subtasks.".into());
    }
    let collection = ["entity_changes", "dependencies", "flows"]
        .into_iter()
        .find(|collection| {
            edit_path == *collection
                || edit_path.starts_with(&format!("rename.{collection}"))
                || edit_path.starts_with(&format!("set.{collection}"))
                || edit_path.starts_with(&format!("delete.{collection}"))
        })?;
    if edit_path == collection && code == "unknown_field" {
        return Some(format!(
            "Move complete resources directly under `set.{collection}`, rename current keys under `rename.{collection}`, or retract current keys under `delete.{collection}`."
        ));
    }
    let uses_key_value_wrapper = match kind {
        ValidationErrorKind::AdditionalProperties { unexpected }
        | ValidationErrorKind::UnevaluatedProperties { unexpected } => unexpected
            .iter()
            .any(|field| field == "key" || field == "value"),
        _ => false,
    };
    if edit_path.starts_with(&format!("set.{collection}"))
        && (edit_path.ends_with(".operation")
            || edit_path.ends_with(".target")
            || edit_path.ends_with(".key")
            || edit_path.ends_with(".value")
            || uses_key_value_wrapper)
    {
        return Some(format!(
            "Place each complete Plan Schema resource directly in `set.{collection}` without a key/value wrapper."
        ));
    }
    if edit_path.starts_with(&format!("set.{collection}"))
        && matches!(kind, ValidationErrorKind::Required { property } if property == "action")
    {
        return Some(
            "Add the required implementation `action` to the complete resource or nested change."
                .to_owned(),
        );
    }
    None
}

fn schema_violation_path(error: &ValidationError<'_>) -> String {
    let mut path = crate::invocation::json_pointer_to_path(&error.instance_path().to_string());
    let unexpected = match error.kind() {
        ValidationErrorKind::AdditionalProperties { unexpected }
        | ValidationErrorKind::UnevaluatedProperties { unexpected }
            if unexpected.len() == 1 =>
        {
            unexpected.first()
        }
        _ => None,
    };
    if let Some(unexpected) = unexpected {
        if !path.is_empty() {
            path.push('.');
        }
        path.push_str(unexpected);
    }
    path
}

fn unexpected_property_message(unexpected: &[String]) -> String {
    match unexpected {
        [property] => format!("Field `{property}` is not allowed by this object shape."),
        _ => format!(
            "Fields {} are not allowed by this object shape.",
            unexpected
                .iter()
                .map(|property| format!("`{property}`"))
                .collect::<Vec<_>>()
                .join(", ")
        ),
    }
}

fn allowed_property_shape(error: &ValidationError<'_>, schema: &Value) -> Option<Value> {
    let schema_path = error.schema_path().to_string();
    let object_path = schema_path
        .strip_suffix("/additionalProperties")
        .or_else(|| schema_path.strip_suffix("/unevaluatedProperties"))?;
    let allowed_field_list = schema
        .pointer(object_path)
        .and_then(|value| value.get("properties"))
        .and_then(Value::as_object)?
        .keys()
        .cloned()
        .collect::<Vec<_>>();
    Some(Expectation::AllowedFields(allowed_field_list).into_value())
}

fn keyword_shape<'a>(
    error: &ValidationError<'_>,
    schema: &'a Value,
    expectation: fn(&'a Value) -> Expectation<'a>,
) -> Option<Value> {
    let keyword_path = error.schema_path().to_string();
    Some(expectation(schema.pointer(&keyword_path)?).into_value())
}
