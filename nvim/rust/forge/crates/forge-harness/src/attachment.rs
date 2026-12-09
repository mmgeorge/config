use anyhow::{Context, Result, ensure};
use forge_provider_api::input::{AttachmentContents, FileAttachment, ImageAttachmentDelivery};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// The ordered file path selected in the editor.
pub type AttachmentSelection = PathBuf;

/// The authored composer text and independently selected file paths.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct PromptDraft {
    /// Literal text typed in the composer.
    pub text: String,
    /// File paths in the order they were selected.
    #[serde(default)]
    pub attachments: Vec<AttachmentSelection>,
}

/// An absolute file selection that may be recalled even after the file disappears.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "PathBuf", into = "PathBuf")]
pub struct InputAttachment(PathBuf);

impl InputAttachment {
    /// Resolve an editor-supplied path relative to the owning workspace.
    pub(crate) fn select(workspace: &Path, path: &Path) -> Result<Self> {
        ensure!(
            !path.as_os_str().is_empty(),
            "attachment path must be nonempty"
        );
        let path = if path.is_absolute() {
            path.to_owned()
        } else {
            workspace.join(path)
        };
        Self::try_from(path)
    }

    /// Borrow the path for storage and provider dispatch.
    pub(crate) fn path(&self) -> &Path {
        &self.0
    }

    /// Prepare the source file using the selected adapter's delivery mode.
    pub(crate) fn prepare(
        &self,
        image_delivery: ImageAttachmentDelivery,
    ) -> Result<FileAttachment> {
        let label = self
            .0
            .file_name()
            .context("attachment path has no filename")?;
        prepare_source_file(&self.0, &label.to_string_lossy(), image_delivery)
    }
}

impl TryFrom<PathBuf> for InputAttachment {
    type Error = anyhow::Error;

    fn try_from(path: PathBuf) -> Result<Self> {
        ensure!(
            path.is_absolute() && path.file_name().is_some(),
            "attachment path must be an absolute file path: {}",
            path.display()
        );
        Ok(Self(path))
    }
}

impl From<InputAttachment> for PathBuf {
    fn from(path: InputAttachment) -> Self {
        path.0
    }
}

/// Resolve attached paths without opening their files.
pub(crate) fn resolve_selections(
    workspace: &Path,
    selections: Vec<AttachmentSelection>,
) -> Result<Vec<InputAttachment>> {
    selections
        .iter()
        .map(|path| InputAttachment::select(workspace, path))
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
        attachment.prepare(ImageAttachmentDelivery::SourcePath)?;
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

/// Resolve a direct request's selected paths against its workspace.
pub(crate) fn resolve_input(workspace: &Path, params: &Value) -> Result<Vec<InputAttachment>> {
    let selections = params
        .get("attachments")
        .cloned()
        .map(serde_json::from_value)
        .transpose()?
        .unwrap_or_default();
    resolve_selections(workspace, selections)
}

/// Resolve attached paths under the owning history session.
pub(crate) async fn resolve_history_selections(
    history: &crate::storage::writer::HistoryWriter,
    session_id: &str,
    selections: Vec<AttachmentSelection>,
) -> Result<Vec<InputAttachment>> {
    if selections.is_empty() {
        return Ok(Vec::new());
    }
    let history = history.clone();
    let session_id = session_id.to_owned();
    tokio::task::spawn_blocking(move || {
        history.exclusive(|store| store.resolve_steering_attachments(&session_id, selections))?
    })
    .await
    .context("attachment selection worker failed")?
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
            "<{tag} name=\"{}\" path=\"{}\" media_type=\"{media_type}\">\nUse file-reading tools to inspect the attached file.\n</{tag}>",
            escape(label),
            escape(&path.to_string_lossy())
        ),
        path: path.to_owned(),
        label: label.to_owned(),
        media_type: media_type.to_owned(),
        contents,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prepares_current_source_contents_and_reports_the_missing_path() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let path = directory.path().join("attachment.png");
        let attachment = InputAttachment::select(directory.path(), Path::new("attachment.png"))?;
        std::fs::write(&path, b"\x89PNG\r\n\x1a\noriginal")?;
        let prepared = attachment.prepare(ImageAttachmentDelivery::SourcePath)?;
        assert_eq!(prepared.path, path);
        assert!(prepared.image_bytes().is_none());

        let replacement: &[u8] = b"\x89PNG\r\n\x1a\nreplacement";
        std::fs::write(&path, replacement)?;
        let prepared = attachment.prepare(ImageAttachmentDelivery::Inline)?;
        assert_eq!(prepared.image_bytes(), Some(replacement));

        std::fs::remove_file(&path)?;
        let error = attachment
            .prepare(ImageAttachmentDelivery::Inline)
            .unwrap_err();
        assert!(error.to_string().contains(path.to_string_lossy().as_ref()));
        Ok(())
    }
}
