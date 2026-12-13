use crate::ControlToolDefinition;
mod legacy;
use crate::schema::strict_object_input_schema;
use crate::schema::string_schema;
pub use legacy::question_answer_input_schema;
use serde_json::Value;
use serde_json::json;

pub const ASK: &str = "question_ask";
pub const REPLY: &str = "question_reply";
pub const REVISE: &str = "question_revise";
pub const WITHDRAW: &str = "question_withdraw";

/// List the questions tools in presentation order.
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    vec![ask(), reply(), revise(), withdraw()]
}

/// Identify a tool owned by the questions family.
pub fn is_tool(name: &str) -> bool {
    [ASK, REPLY, REVISE, WITHDRAW].contains(&name)
}

/// Describe the question_ask tool and its accepted inputs.
fn ask() -> ControlToolDefinition {
    ControlToolDefinition {
        name: ASK,
        description: "Ask the user one or more concise, self-contained questions for missing information, preferences, \
                constraints, clarification, or approval. Respect requests not to ask questions. By default, \
                returns Harness-generated question_ids immediately without ending the turn; keep working while \
                answers arrive asynchronously as new user messages. Set wait:true only for important decisions \
                that block progress: the tool stays pending and returns the resolved answers instead of sending \
                them separately. While drafting or revising a plan, every question waits this way. When one option is a clear fit, \
                mark it recommended:true and explain why in its description. Omit the recommendation when there is no clear preference. \
                Never invent IDs or treat recommended choices or assumptions as user answers. \
                New questions have revision 1. Use the returned question IDs with question_reply, \
                question_revise, or question_withdraw.",
        input_schema: plan_question_input_schema(),
    }
}
/// Build the waiting and asynchronous question input schema.
pub fn plan_question_input_schema() -> Value {
    json!({
        "type": "object",
        "properties": {
            "wait": { "type": "boolean", "default": false, "description": "Wait for answers only when an important decision blocks progress. Otherwise return IDs immediately and continue work." },
            "questions": {
                "type": "array",
                "minItems": 1,
                "items": {
                    "type": "object",
                    "properties": {
                        "header": { "type": "string" },
                        "question": { "type": "string" },
                        "options": {
                            "type": "array",
                                        "items": {
                                "type": "object",
                                "properties": {
                                    "label": { "type": "string" },
                                    "recommended": { "type": "boolean", "default": false, "description": "Mark the option you recommend, if any. Keep the label free of recommendation markers." },
                                    "description": { "type": "string" }
                                },
                                "required": ["label", "description"],
                                "additionalProperties": false
                            }
                        },
                        "allow_freeform": { "type": "boolean" }
                    },
                    "required": ["header", "question", "options"],
                    "additionalProperties": false
                }
            }
        },
        "required": ["questions"],
        "additionalProperties": false
    })
}
/// Describe the question_reply tool and its accepted inputs.
fn reply() -> ControlToolDefinition {
    ControlToolDefinition {
        name: REPLY,
        description: "Reply to an explicit clarification message on a Harness question using its existing question_id, \
                revision, and message_id. This explains the question without resolving it. Only the user can \
                submit an answer.",
        input_schema: strict_object_input_schema(
            vec![
                ("question_id", string_schema()),
                ("revision", json!({"type":"integer","minimum":1})),
                ("message_id", string_schema()),
                ("text", string_schema()),
            ],
            &["question_id", "revision", "message_id", "text"],
        ),
    }
}

/// Describe the question_revise tool and its accepted inputs.
fn revise() -> ControlToolDefinition {
    ControlToolDefinition {
        name: REVISE,
        description: "Revise a pending question's wording or choices using its existing question_id and revision. \
                Preserve its waiting behavior and discussion. Do not revise an answered question or invent a new \
                ID.",
        input_schema: strict_object_input_schema(
            vec![
                ("question_id", string_schema()),
                ("revision", json!({"type":"integer","minimum":1})),
                (
                    "draft",
                    plan_question_input_schema()["properties"]["questions"]["items"].clone(),
                ),
            ],
            &["question_id", "revision", "draft"],
        ),
    }
}

/// Describe the question_withdraw tool and its accepted inputs.
fn withdraw() -> ControlToolDefinition {
    ControlToolDefinition {
        name: WITHDRAW,
        description: "Withdraw currently pending Harness questions only when no material user decision remains. Never \
                call this while continuing a planning-feedback turn because Harness already resolved that \
                question set.",
        input_schema: question_withdraw_input_schema(),
    }
}
/// Build the pending-question withdrawal input schema.
pub fn question_withdraw_input_schema() -> Value {
    strict_object_input_schema(
        vec![
            ("question_id", string_schema()),
            ("revision", json!({"type":"integer","minimum":1})),
            ("reason", string_schema()),
        ],
        &["question_id", "revision", "reason"],
    )
}
