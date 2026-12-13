//! JSON Schema vocabulary shared by the control tool families.
use serde::Serialize;
use std::collections::BTreeMap;

/// Name each field once while assembling a tool's input contract.
pub(crate) type Properties = BTreeMap<&'static str, Schema>;

#[derive(Clone, Serialize)]
#[serde(
    tag = "type",
    rename_all = "lowercase",
    rename_all_fields = "camelCase"
)]
enum Shape {
    String {
        #[serde(skip_serializing_if = "Option::is_none")]
        min_length: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        pattern: Option<&'static str>,
        #[serde(rename = "enum", skip_serializing_if = "Option::is_none")]
        choices: Option<&'static [&'static str]>,
        #[serde(skip_serializing_if = "Option::is_none")]
        default: Option<&'static str>,
    },
    Integer {
        #[serde(skip_serializing_if = "Option::is_none")]
        minimum: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        maximum: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        default: Option<u64>,
    },
    Boolean {
        #[serde(skip_serializing_if = "Option::is_none")]
        default: Option<bool>,
    },
    Array {
        items: Items,
        #[serde(skip_serializing_if = "Option::is_none")]
        min_items: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        max_items: Option<u64>,
        #[serde(skip_serializing_if = "Option::is_none")]
        unique_items: Option<bool>,
    },
    Object {
        properties: Properties,
        #[serde(skip_serializing_if = "Option::is_none")]
        required: Option<Vec<&'static str>>,
        additional_properties: bool,
    },
}

#[derive(Clone, Serialize)]
#[serde(untagged)]
enum Items {
    Schema(Box<Schema>),
    Choices {
        #[serde(rename = "enum")]
        values: &'static [&'static str],
    },
}

/// Pair a field's shape with its optional model-facing explanation.
#[derive(Clone, Serialize)]
#[serde(untagged)]
pub(crate) enum Schema {
    Generated(schemars::Schema),
    Profile(crate::agents::ProfileSchema),
    Field(Field),
}

#[derive(Clone, Serialize)]
pub(crate) struct Field {
    #[serde(flatten)]
    shape: Shape,
    #[serde(skip_serializing_if = "Option::is_none")]
    description: Option<&'static str>,
}

impl Schema {
    /// Explain how to use this field.
    pub(crate) fn describe(mut self, description: &'static str) -> Self {
        if let Self::Field(field) = &mut self {
            field.description = Some(description);
        }
        self
    }

    /// Serialize only at the provider contract boundary.
    pub(crate) fn into_schema(self) -> schemars::Schema {
        serde_json::to_value(self)
            .expect("tool schema fields always serialize")
            .try_into()
            .expect("a tool schema is an object")
    }

    fn new(shape: Shape) -> Self {
        Self::Field(Field {
            shape,
            description: None,
        })
    }
}

/// Describe an unconstrained string input.
pub(crate) fn string_schema() -> Schema {
    string(None, None, None, None)
}

/// Require at least one character.
pub(crate) fn nonempty() -> Schema {
    string(Some(1), None, None, None)
}

/// Restrict a string by regular expression.
pub(crate) fn pattern(expression: &'static str) -> Schema {
    string(None, Some(expression), None, None)
}

/// Select one of the named alternatives.
pub(crate) fn choices(values: &'static [&'static str], default: Option<&'static str>) -> Schema {
    string(None, None, Some(values), default)
}

/// Describe a count or timestamp with its native bounds.
pub(crate) fn integer(minimum: Option<u64>, maximum: Option<u64>, default: Option<u64>) -> Schema {
    Schema::new(Shape::Integer {
        minimum,
        maximum,
        default,
    })
}

/// Describe a boolean flag.
pub(crate) fn boolean(default: Option<bool>) -> Schema {
    Schema::new(Shape::Boolean { default })
}

/// Accept a list of values matching one schema.
pub(crate) fn array(items: Schema, min_items: Option<u64>) -> Schema {
    Schema::new(Shape::Array {
        items: Items::Schema(Box::new(items)),
        min_items,
        max_items: None,
        unique_items: None,
    })
}

/// Select one or more distinct session fields.
pub(crate) fn selection(values: &'static [&'static str]) -> Schema {
    Schema::new(Shape::Array {
        items: Items::Choices { values },
        min_items: Some(1),
        max_items: None,
        unique_items: Some(true),
    })
}

/// Accept a bounded list of distinct values.
pub(crate) fn unique_list(items: Schema, maximum: u64) -> Schema {
    Schema::new(Shape::Array {
        items: Items::Schema(Box::new(items)),
        min_items: None,
        max_items: Some(maximum),
        unique_items: Some(true),
    })
}

/// Inline references for provider clients that accept only self-contained tool schemas.
pub(crate) fn input_schema<T: schemars::JsonSchema>() -> schemars::Schema {
    let settings = schemars::generate::SchemaSettings::default().with(|settings| {
        settings.inline_subschemas = true;
    });
    let mut schema = settings.into_generator().into_root_schema_for::<T>();
    schema.remove("$schema");
    schema.remove("title");
    schema
}

/// Build a strict object schema with explicit required properties.
pub(crate) fn strict_object_input_schema(
    fields: impl IntoIterator<Item = (&'static str, Schema)>,
    required: &[&'static str],
) -> Schema {
    Schema::new(Shape::Object {
        properties: fields.into_iter().collect(),
        required: Some(required.to_vec()),
        additional_properties: false,
    })
}

fn string(
    min_length: Option<u64>,
    pattern: Option<&'static str>,
    choices: Option<&'static [&'static str]>,
    default: Option<&'static str>,
) -> Schema {
    Schema::new(Shape::String {
        min_length,
        pattern,
        choices,
        default,
    })
}
