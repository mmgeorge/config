use forge_provider_api::input::FileAttachment;
use serde::Serialize;

/// Keep each native input item paired with its required payload.
#[derive(Serialize)]
#[serde(tag = "type", rename_all = "camelCase")]
pub(super) enum Input {
    Text { text: String },
    LocalImage { path: std::path::PathBuf },
    Skill { name: String, path: String },
}

/// Encode admitted files without resolving host storage or inspecting prompt text.
pub(super) fn input<'attachment>(
    text: String,
    attachments: impl IntoIterator<Item = &'attachment FileAttachment>,
) -> Vec<Input> {
    let mut input = Vec::new();
    for attachment in attachments {
        input.push(Input::Text {
            text: attachment.context.clone(),
        });
        if attachment.media_type.starts_with("image/") {
            input.push(Input::LocalImage {
                path: attachment.path.clone(),
            });
        }
    }
    input.push(Input::Text { text });
    input
}
