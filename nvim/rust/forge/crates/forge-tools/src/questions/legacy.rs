use crate::schema::input_schema;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::Value;

#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
struct Answer {
    question_id: String,
    response: Response,
}

#[derive(Deserialize, Serialize, JsonSchema)]
#[schemars(deny_unknown_fields)]
struct Response {
    kind: ResponseKind,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "String")]
    option: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "String")]
    feedback: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(with = "String")]
    text: Option<String>,
}

#[derive(Deserialize, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
enum ResponseKind {
    Selected,
    Other,
}

/// Preserve the conversational answer schema used by existing clients.
pub fn question_answer_input_schema() -> Value {
    input_schema::<Answer>()
}
