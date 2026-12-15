use crate::error::{Context, Result, ensure};
pub use forge_exchange::input::{AttachmentSelection, InputAttachment, PromptDraft};
use forge_provider_api::input::{AttachmentContents, FileAttachment, ImageAttachmentDelivery};
use std::io::Read;
use std::path::Path;
use std::sync::Arc;

/// Number references in prompt order, independently for each kind of attachment.
#[derive(Default)]
pub(crate) struct AttachmentLabels {
    image_count: usize,
    file_count: usize,
}

impl AttachmentLabels {
    /// Match the editor's path-based label even if the file contents change before dispatch.
    fn next(&mut self, path: &Path) -> String {
        let extension = path.extension().unwrap_or_default().to_ascii_lowercase();
        let (kind, count) = match extension.to_str().unwrap_or_default() {
            "avif" | "bmp" | "gif" | "heic" | "ico" | "jpeg" | "jpg" | "png" | "svg" | "tif"
            | "tiff" | "webp" => ("Image", &mut self.image_count),
            _ => ("File", &mut self.file_count),
        };
        *count += 1;
        format!("[{kind} #{count}]")
    }

    /// Prepare one selected path with the label used in the submitted text.
    pub(crate) fn prepare(
        &mut self,
        attachment: &InputAttachment,
        image_delivery: ImageAttachmentDelivery,
    ) -> Result<FileAttachment> {
        let path = attachment.path();
        let label = path
            .file_name()
            .context("attachment path has no filename")?;
        prepare_source_file(
            path,
            &label.to_string_lossy(),
            &self.next(path),
            image_delivery,
        )
    }
}

/// Check one source independently of its eventual position in a submission.
pub(crate) fn prepare(
    attachment: &InputAttachment,
    image_delivery: ImageAttachmentDelivery,
) -> Result<FileAttachment> {
    AttachmentLabels::default().prepare(attachment, image_delivery)
}

/// Resolve attached paths without opening their files.
pub(crate) fn resolve_selections(
    workspace: &Path,
    selections: Vec<AttachmentSelection>,
) -> Result<Vec<InputAttachment>> {
    selections
        .iter()
        .map(|path| InputAttachment::select(workspace, path).map_err(Into::into))
        .collect()
}

/// Render selected paths for delivery surfaces that carry text.
pub(crate) fn render_source_references(
    workspace: &Path,
    selections: Vec<AttachmentSelection>,
) -> Result<String> {
    let attachments = resolve_selections(workspace, selections)?;
    validate_source_references(&attachments)?;
    Ok(format_source_references(&attachments))
}

/// Verify that each selected path can be opened as a source file.
pub(crate) fn validate_source_references(attachments: &[InputAttachment]) -> Result<()> {
    for attachment in attachments {
        prepare(attachment, ImageAttachmentDelivery::SourcePath)?;
    }
    Ok(())
}

/// Format stable source identities without reading their contents.
pub(crate) fn format_source_references(attachments: &[InputAttachment]) -> String {
    attachments
        .iter()
        .map(|attachment| {
            format!(
                "<file path=\"{}\">\nUse file-reading tools to inspect the attached file.\n</file>",
                escape(&attachment.path().to_string_lossy())
            )
        })
        .collect::<Vec<_>>()
        .join("\n")
}

fn escape(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('"', "&quot;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

fn detect_media_type(header: &[u8]) -> &'static str {
    if header.starts_with(b"\x89PNG\r\n\x1a\n") {
        "image/png"
    } else if header.starts_with(b"\xff\xd8\xff") {
        "image/jpeg"
    } else if header.starts_with(b"GIF87a") || header.starts_with(b"GIF89a") {
        "image/gif"
    } else if header.starts_with(b"RIFF") && header.get(8..12) == Some(b"WEBP") {
        "image/webp"
    } else if header.starts_with(b"BM") {
        "image/bmp"
    } else if header.starts_with(b"II*\0") || header.starts_with(b"MM\0*") {
        "image/tiff"
    } else if header.starts_with(b"%PDF-") {
        "application/pdf"
    } else {
        "application/octet-stream"
    }
}

/// Prepare the source file as it exists at the time of provider handoff.
fn prepare_source_file(
    path: &Path,
    label: &str,
    reference: &str,
    image_delivery: ImageAttachmentDelivery,
) -> Result<FileAttachment> {
    let source = std::fs::metadata(path)
        .with_context(|| format!("inspect attachment {}", path.display()))?;
    ensure!(
        source.is_file(),
        "attachment is not a regular file: {}",
        path.display()
    );
    let mut file =
        std::fs::File::open(path).with_context(|| format!("open attachment {}", path.display()))?;
    let metadata = file
        .metadata()
        .with_context(|| format!("inspect attachment {}", path.display()))?;
    ensure!(
        metadata.is_file(),
        "attachment is not a regular file: {}",
        path.display()
    );
    let mut prefix = Vec::new();
    (&mut file)
        .take(16)
        .read_to_end(&mut prefix)
        .with_context(|| format!("read attachment {}", path.display()))?;
    let media_type = detect_media_type(&prefix);
    let contents =
        if image_delivery == ImageAttachmentDelivery::Inline && media_type.starts_with("image/") {
            file.read_to_end(&mut prefix)
                .with_context(|| format!("read attachment {}", path.display()))?;
            AttachmentContents::InlineImage(Arc::new(prefix))
        } else {
            AttachmentContents::SourcePath
        };
    let tag = if media_type.starts_with("image/") {
        "image"
    } else {
        "file"
    };
    Ok(FileAttachment {
        context: format!(
            "<{tag} name=\"{}\" reference=\"{reference}\" path=\"{}\" media_type=\"{media_type}\">\nUse file-reading tools to inspect the attached file.\n</{tag}>",
            escape(label),
            escape(&path.to_string_lossy())
        ),
        path: path.to_owned(),
        label: label.to_owned(),
        media_type: media_type.to_owned(),
        contents,
    })
}
