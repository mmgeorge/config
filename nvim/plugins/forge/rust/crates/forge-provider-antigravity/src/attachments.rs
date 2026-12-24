use agent_client_protocol::v1::schema::{ContentBlock, ImageContent};
use base64::Engine;
use forge_provider_api::{ProviderError, input::FileAttachment};

/// Encode admitted content using the negotiated native image capability.
pub(super) fn input(
    text: String,
    attachments: &[FileAttachment],
    supports_images: bool,
) -> Result<Vec<ContentBlock>, ProviderError> {
    let mut input = Vec::new();
    for attachment in attachments {
        input.push(ContentBlock::from(&attachment.context));
        if attachment.media_type.starts_with("image/") && !supports_images {
            return Err(ProviderError::Unsupported(
                forge_provider_api::capability::UnsupportedCapabilityError(
                    forge_provider_api::capability::ProviderFeature::ImageInput,
                ),
            ));
        }
        if let Some(contents) = attachment.image_bytes() {
            let encoded = base64::engine::general_purpose::STANDARD.encode(contents);
            input.push(ContentBlock::Image(ImageContent::new(
                encoded,
                &attachment.media_type,
            )));
        }
    }
    input.push(ContentBlock::from(text));
    Ok(input)
}
