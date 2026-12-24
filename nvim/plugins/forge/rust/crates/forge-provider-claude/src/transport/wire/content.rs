//! Message content blocks shared by assistant, user, and stream frames.

use serde::{Deserialize, Serialize};
use serde_json::Value;

/// A content block of an assistant or user message.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum ContentBlock {
    Text(TextBlock),
    Thinking(ThinkingBlock),
    RedactedThinking,
    ToolUse(ToolUseBlock),
    ToolResult(ToolResultBlock),
    Image,
    /// A block kind the Messages API defines but this adapter does not interpret, such as server
    /// tool results, citations-only documents, or compaction blocks.
    Other {
        kind: String,
    },
}

/// Text produced by the model.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct TextBlock {
    pub text: String,
}

/// Reasoning text, which is empty unless the CLI runs with a thinking display mode.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct ThinkingBlock {
    #[serde(default)]
    pub thinking: String,
}

/// A client-tool invocation requested by the model.
#[derive(Clone, Debug, Deserialize, PartialEq, Serialize)]
pub(crate) struct ToolUseBlock {
    pub id: String,
    pub name: String,
    #[serde(default)]
    pub input: Value,
}

/// Read the built-in tool fields without copying the arbitrary MCP payload.
#[derive(Default, Deserialize)]
#[serde(default)]
pub(crate) struct ToolInput<'a> {
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub command: Option<&'a str>,
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub file_path: Option<&'a str>,
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub notebook_path: Option<&'a str>,
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub query: Option<&'a str>,
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub url: Option<&'a str>,
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub pattern: Option<&'a str>,
    #[serde(borrow, deserialize_with = "super::optional_text")]
    pub path: Option<&'a str>,
}

impl<'a> ToolInput<'a> {
    pub(crate) fn read(input: &'a Value) -> Self {
        if input.is_object() {
            <Self as serde::Deserialize>::deserialize(input).unwrap_or_default()
        } else {
            Self::default()
        }
    }
}

/// The result of one tool invocation, reported in a CLI-authored user message.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct ToolResultBlock {
    pub tool_use_id: String,
    #[serde(default)]
    content: ToolOutput,
    #[serde(default)]
    pub is_error: Option<bool>,
}

#[derive(Clone, Debug, Default, Deserialize, PartialEq)]
#[serde(untagged)]
enum ToolOutput {
    Text(String),
    Parts(Vec<super::OptionalField<TextBlock>>),
    #[default]
    Empty,
    Other(Value),
}

impl ToolResultBlock {
    /// Flatten tool result content into display text.
    pub(crate) fn into_text(self) -> String {
        match self.content {
            ToolOutput::Text(text) => text,
            ToolOutput::Parts(parts) => parts
                .into_iter()
                .filter_map(super::OptionalField::known)
                .map(|part| part.text)
                .collect::<Vec<_>>()
                .join("\n"),
            ToolOutput::Empty => String::new(),
            ToolOutput::Other(other) => other.to_string(),
        }
    }
}

#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum NativeBlock {
    Text(TextBlock),
    Thinking(ThinkingBlock),
    RedactedThinking {},
    ToolUse(ToolUseBlock),
    ToolResult(ToolResultBlock),
    Image {},
    #[serde(untagged)]
    Other(super::TypeTag),
    #[serde(untagged)]
    Untagged(serde::de::IgnoredAny),
}

impl<'de> Deserialize<'de> for ContentBlock {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Ok(match NativeBlock::deserialize(deserializer)? {
            NativeBlock::Text(block) => Self::Text(block),
            NativeBlock::Thinking(block) => Self::Thinking(block),
            NativeBlock::RedactedThinking {} => Self::RedactedThinking,
            NativeBlock::ToolUse(block) => Self::ToolUse(block),
            NativeBlock::ToolResult(block) => Self::ToolResult(block),
            NativeBlock::Image {} => Self::Image,
            NativeBlock::Untagged(_) => Self::Other {
                kind: String::new(),
            },
            NativeBlock::Other(super::TypeTag { kind }) => {
                if matches!(kind.as_str(), "tool_use" | "tool_result") {
                    return Err(serde::de::Error::custom("malformed Claude content block"));
                }
                Self::Other { kind }
            }
        })
    }
}

/// User message content, which the CLI sends either as plain text or as blocks.
#[derive(Clone, Debug, Deserialize, PartialEq)]
#[serde(untagged)]
pub(crate) enum UserContent {
    Text(String),
    Blocks(Vec<ContentBlock>),
}

/// An assistant API message as the CLI reports it, one content block per frame.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct AssistantMessage {
    pub id: String,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub model: Option<String>,
    #[serde(default)]
    pub content: Vec<ContentBlock>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub stop_reason: Option<String>,
    /// Usage of this API message as of the frame, including a message the client aborted.
    #[serde(default, deserialize_with = "super::optional_field")]
    pub usage: Option<Usage>,
}

/// A user message as the CLI reports it, chiefly tool results it appends itself.
#[derive(Clone, Debug, Deserialize, PartialEq)]
pub(crate) struct UserMessage {
    pub content: UserContent,
}

/// Token accounting reported on results and API message deltas.
#[derive(Clone, Copy, Debug, Default, Deserialize, PartialEq)]
pub(crate) struct Usage {
    #[serde(default, deserialize_with = "super::optional_field")]
    pub input_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub output_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub cache_creation_input_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::optional_field")]
    pub cache_read_input_tokens: Option<u64>,
}

impl Usage {
    /// Apply a later report for the same API message; each reported field is cumulative.
    pub(crate) fn update(&mut self, later: &Self) {
        self.input_tokens = later.input_tokens.or(self.input_tokens);
        self.output_tokens = later.output_tokens.or(self.output_tokens);
        self.cache_creation_input_tokens = later
            .cache_creation_input_tokens
            .or(self.cache_creation_input_tokens);
        self.cache_read_input_tokens = later
            .cache_read_input_tokens
            .or(self.cache_read_input_tokens);
    }

    /// Add another API message's usage, keeping a count only some messages reported.
    pub(crate) fn accumulate(&mut self, other: &Self) {
        let sum = |left: Option<u64>, right: Option<u64>| match (left, right) {
            (Some(left), Some(right)) => left.checked_add(right),
            (left, right) => left.or(right),
        };
        self.input_tokens = sum(self.input_tokens, other.input_tokens);
        self.output_tokens = sum(self.output_tokens, other.output_tokens);
        self.cache_creation_input_tokens = sum(
            self.cache_creation_input_tokens,
            other.cache_creation_input_tokens,
        );
        self.cache_read_input_tokens =
            sum(self.cache_read_input_tokens, other.cache_read_input_tokens);
    }

    /// Report whether no token was counted, as on a result the client aborted mid-stream.
    pub(crate) fn is_empty(&self) -> bool {
        [
            self.input_tokens,
            self.output_tokens,
            self.cache_creation_input_tokens,
            self.cache_read_input_tokens,
        ]
        .into_iter()
        .all(|count| count.unwrap_or(0) == 0)
    }

    /// Get total prompt tokens including cache reads and writes.
    pub(crate) fn total_input(&self) -> Option<u64> {
        self.input_tokens?
            .checked_add(self.cache_creation_input_tokens.unwrap_or(0))?
            .checked_add(self.cache_read_input_tokens.unwrap_or(0))
    }
}

/// Encode user input blocks sent to the CLI.
#[derive(Debug, PartialEq, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub(crate) enum InputBlock {
    Text { text: String },
    Image { source: ImageSource },
}

/// Inline image data for an input block.
#[derive(Debug, PartialEq, Serialize)]
pub(crate) struct ImageSource {
    #[serde(rename = "type")]
    pub kind: &'static str,
    pub media_type: String,
    pub data: String,
}

/// Encode Harness input text and image attachments as user content blocks.
pub(crate) fn input_blocks(
    texts: Vec<String>,
    attachments: &[forge_provider_api::input::FileAttachment],
) -> Vec<InputBlock> {
    use base64::Engine;
    let mut blocks = Vec::new();
    for attachment in attachments {
        blocks.push(InputBlock::Text {
            text: attachment.context.clone(),
        });
        if let Some(contents) = attachment.image_bytes() {
            blocks.push(InputBlock::Image {
                source: ImageSource {
                    kind: "base64",
                    media_type: attachment.media_type.clone(),
                    data: base64::engine::general_purpose::STANDARD.encode(contents),
                },
            });
        }
    }
    blocks.extend(
        texts
            .into_iter()
            .filter(|text| !text.is_empty())
            .map(|text| InputBlock::Text { text }),
    );
    blocks
}
