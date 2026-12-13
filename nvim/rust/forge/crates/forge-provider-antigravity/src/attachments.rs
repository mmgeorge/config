use base64::Engine;
use forge_provider_api::{ProviderError, input::FileAttachment};
use serde_json::{Map, Value, json};

/// Encode admitted content using the negotiated native image capability.
pub(super) fn input(
    text: String,
    attachments: &[FileAttachment],
    supports_images: bool,
) -> Result<Vec<Value>, ProviderError> {
    let mut input = Vec::new();
    for attachment in attachments {
        input.push(json!({"type": "text", "text": attachment.context}));
        if attachment.media_type.starts_with("image/") && !supports_images {
            return Err(ProviderError::Unsupported(
                forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::ImageInput,
                ),
            ));
        }
        if let Some(contents) = attachment.image_bytes() {
            let encoded = base64::engine::general_purpose::STANDARD.encode(contents);
            input.push(Value::Object(Map::from_iter([
                ("type".into(), Value::String("image".into())),
                (
                    "mimeType".into(),
                    Value::String(attachment.media_type.clone()),
                ),
                ("data".into(), Value::String(encoded)),
            ])));
        }
    }
    input.push(Value::Object(Map::from_iter([
        ("type".into(), Value::String("text".into())),
        ("text".into(), Value::String(text)),
    ])));
    Ok(input)
}

/// Move the encoded prompt into the native start or steering request.
pub(super) fn prompt_parameters(session_id: &str, prompt: Vec<Value>) -> Value {
    Value::Object(Map::from_iter([
        ("sessionId".into(), Value::String(session_id.into())),
        ("prompt".into(), Value::Array(prompt)),
    ]))
}
