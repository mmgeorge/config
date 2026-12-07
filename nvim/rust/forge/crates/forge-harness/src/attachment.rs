use crate::storage::objects::ObjectStore;
use anyhow::{Context, Result, ensure};
use forge_provider_api::input::{AttachmentContents, FileAttachment, ImageAttachmentDelivery};
use serde::{Deserialize, Serialize};
use serde_json::Value;
#[cfg(test)]
use serde_json::json;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// A composer-owned attachment and its editable label span in UTF-8 bytes.
pub struct AttachmentSelection {
    /// Retained-file metadata identity.
    pub id: String,
    /// Visible reference, independent of the retained filename.
    pub label: String,
    /// Original filename from the import response.
    pub name: String,
    /// Detected content type from the import response.
    pub media_type: String,
    /// Inclusive byte offset of the label in the composer text.
    pub start: usize,
    /// Exclusive byte offset of the label in the composer text.
    pub end: usize,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
/// Complete editable input with attachment ownership separate from literal text.
pub struct PromptDraft {
    /// Literal text, including visible attachment labels.
    pub text: String,
    /// Explicit file selections and their editor spans.
    #[serde(default)]
    pub attachments: Vec<AttachmentSelection>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// A retained file admitted alongside a provider input.
pub struct InputAttachment {
    label: String,
    attachment: Attachment,
    root: PathBuf,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    state_version: Option<u32>,
}

/// Identify which admitted attachment resource could not be prepared.
#[derive(Debug, thiserror::Error)]
pub(crate) enum AttachmentPreparationError {
    #[error("the retained attachment path is unavailable")]
    Path,
    #[error("the retained attachment contents are unavailable")]
    Contents,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Identifies a retained file independently of its source path and display label.
pub(crate) struct Attachment {
    object_id: String,
    name: String,
    media_type: String,
}

impl Attachment {
    /// Capture the complete file before publishing its composer object.
    pub(crate) fn import(root: &Path, source: &Path) -> Result<Self> {
        Self::import_in(&ObjectStore::open(root)?, source)
    }

    /// Capture the file in the same version as the owning history connection.
    pub(crate) fn import_in(objects: &ObjectStore, source: &Path) -> Result<Self> {
        let source = dunce::canonicalize(source)
            .with_context(|| format!("open attachment {}", source.display()))?;
        ensure!(
            std::fs::metadata(&source)?.is_file(),
            "attachment is not a regular file: {}",
            source.display()
        );
        let name = source
            .file_name()
            .and_then(|name| name.to_str())
            .context("attachment filename is not valid UTF-8")?
            .to_owned();
        let object_id = objects.put_file(&source)?;
        let media_type = retained_media_type(objects, &object_id)?;
        let attachment = Self {
            object_id,
            name,
            media_type,
        };
        let directory = objects.attachment_storage().join(attachment.identity()?);
        std::fs::create_dir_all(&directory)?;
        let path = directory.join("file").join(&attachment.name);
        if !path.is_file() {
            objects.restore_file(&attachment.object_id, &path)?;
        }
        let mut metadata = tempfile::NamedTempFile::new_in(&directory)?;
        serde_json::to_writer(&mut metadata, &attachment)?;
        metadata.flush()?;
        metadata.as_file().sync_all()?;
        metadata
            .persist(directory.join("metadata.json"))
            .map_err(|error| error.error)?;
        Ok(attachment)
    }

    /// Return a typed composer object. The visible label carries no file identity.
    pub(crate) fn selection(&self, number: u64) -> Result<AttachmentSelection> {
        let kind = if self.media_type.starts_with("image/") {
            "Image"
        } else if self.media_type == "application/pdf" {
            "PDF"
        } else {
            "File"
        };
        let label = format!("[{kind} #{number}]");
        Ok(AttachmentSelection {
            id: self.identity()?,
            end: label.len(),
            start: 0,
            label,
            name: self.name.clone(),
            media_type: self.media_type.clone(),
        })
    }

    /// Get the immutable object identity used by artifact references.
    pub(crate) fn object_id(&self) -> &str {
        &self.object_id
    }

    fn identity(&self) -> Result<String> {
        Ok(crate::plan::digest(&serde_json::to_vec(self)?))
    }

    fn path(&self, objects: &ObjectStore) -> Result<PathBuf> {
        Ok(objects
            .attachment_storage()
            .join(self.identity()?)
            .join("file")
            .join(&self.name))
    }

    /// Load composer display metadata without opening the retained object or materialized copy.
    pub(crate) fn load_metadata(objects: &ObjectStore, identity: &str) -> Result<Self> {
        ensure!(
            identity.len() == 64 && identity.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "attachment identity is invalid"
        );
        let path = objects
            .attachment_storage()
            .join(identity)
            .join("metadata.json");
        let file = std::fs::File::open(&path)
            .with_context(|| format!("attachment is unavailable: {identity}"))?;
        Self::read_metadata(file, identity)
    }

    /// Decode metadata and verify that it belongs to its selection identity.
    pub(crate) fn read_metadata(reader: impl std::io::Read, identity: &str) -> Result<Self> {
        let attachment: Self = serde_json::from_reader(reader)?;
        ensure!(
            attachment.identity()? == identity,
            "attachment metadata changed: {identity}"
        );
        ensure!(
            Path::new(&attachment.name)
                .file_name()
                .and_then(|name| name.to_str())
                == Some(&attachment.name),
            "attachment filename is invalid"
        );
        Ok(attachment)
    }
}

impl InputAttachment {
    /// Get a journaled object's identity after verifying its version and root.
    pub(crate) fn retained_object_id(&self, root: &Path, version: u32) -> Result<&str> {
        ensure!(
            self.state_version.unwrap_or(version) == version
                && dunce::canonicalize(&self.root)? == root,
            "submission attachment belongs to a different state root or version"
        );
        Ok(self.attachment.object_id())
    }

    /// Verify the stored file and prepare the content needed by the adapter.
    pub(crate) fn prepare(
        &self,
        image_delivery: ImageAttachmentDelivery,
    ) -> std::result::Result<FileAttachment, AttachmentPreparationError> {
        let objects = self
            .objects()
            .map_err(|_| AttachmentPreparationError::Contents)?;
        let path = self
            .attachment
            .path(&objects)
            .map_err(|_| AttachmentPreparationError::Path)?;
        let object_id = &self.attachment.object_id;
        let media_type = retained_media_type(&objects, object_id)
            .map_err(|_| AttachmentPreparationError::Contents)?;
        let contents = if image_delivery == ImageAttachmentDelivery::Inline
            && media_type.starts_with("image/")
        {
            AttachmentContents::InlineImage(Arc::new(
                objects
                    .get(object_id)
                    .map_err(|_| AttachmentPreparationError::Contents)?,
            ))
        } else {
            objects
                .verify(object_id)
                .map_err(|_| AttachmentPreparationError::Contents)?;
            AttachmentContents::RetainedPath
        };
        Ok(FileAttachment {
            context: self.file_context(&path, &media_type),
            path,
            label: self.label.clone(),
            media_type,
            contents,
        })
    }

    /// Resolve the retained file without reading prompt text.
    pub(crate) fn path(&self) -> Result<PathBuf> {
        self.attachment.path(&self.objects()?)
    }
    fn objects(&self) -> Result<ObjectStore> {
        ObjectStore::open_version(
            &self.root,
            self.state_version.unwrap_or(crate::storage::state::VERSION),
        )
    }
    fn file_context(&self, path: &Path, media_type: &str) -> String {
        let tag = if media_type.starts_with("image/") {
            "image"
        } else {
            "file"
        };
        format!(
            "<{tag} name={} path=\"{}\" media_type=\"{}\">\nUse file-reading tools to inspect the complete retained file.\n</{tag}>",
            escape(&self.label),
            escape(&path.to_string_lossy()),
            escape(media_type)
        )
    }
}

pub(crate) fn escape(text: &str) -> String {
    text.replace('&', "&amp;")
        .replace('"', "&quot;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
}

/// Load only explicit attachment objects. Literal prompt text is never inspected for files.
pub(crate) async fn resolve_input(root: &Path, params: &Value) -> Result<Vec<InputAttachment>> {
    resolve_input_in(root, crate::storage::state::VERSION, params).await
}

/// Resolve explicitly selected files under the given history version.
pub(crate) async fn resolve_input_in(
    root: &Path,
    version: u32,
    params: &Value,
) -> Result<Vec<InputAttachment>> {
    let selected: Vec<AttachmentSelection> = params
        .get("attachments")
        .cloned()
        .map(serde_json::from_value)
        .transpose()?
        .unwrap_or_default();
    if selected.is_empty() {
        return Ok(Vec::new());
    }
    let root = root.to_owned();
    tokio::task::spawn_blocking(move || resolve_selections_in(&root, version, selected))
        .await
        .context("attachment admission worker failed")?
}

/// Resolve explicit selections against the retained attachment objects.
pub(crate) fn resolve_selections(
    root: &Path,
    selected: Vec<AttachmentSelection>,
) -> Result<Vec<InputAttachment>> {
    resolve_selections_in(root, crate::storage::state::VERSION, selected)
}

/// Resolve selections in the receiving history's state version.
pub(crate) fn resolve_selections_in(
    root: &Path,
    version: u32,
    selected: Vec<AttachmentSelection>,
) -> Result<Vec<InputAttachment>> {
    if selected.is_empty() {
        return Ok(Vec::new());
    }
    let objects = ObjectStore::open_version(root, version)?;
    selected
        .into_iter()
        .map(|selected| {
            ensure!(
                !selected.label.contains(['\n', '\r']) && !selected.label.is_empty(),
                "attachment label is invalid"
            );
            let attachment = Attachment::load_metadata(&objects, &selected.id)?;
            ensure!(
                attachment.name == selected.name && attachment.media_type == selected.media_type,
                "attachment selection does not match retained metadata"
            );
            ensure!(
                std::fs::metadata(attachment.path(&objects)?)?.is_file(),
                "attachment is unavailable: {}",
                attachment.name
            );
            Ok(InputAttachment {
                label: selected.label,
                attachment,
                root: root.to_owned(),
                state_version: (version != crate::storage::state::VERSION).then_some(version),
            })
        })
        .collect()
}

/// Resolve attachment selections under the history writer's validated object version.
pub(crate) async fn resolve_history_selections(
    history: &crate::storage::writer::HistoryWriter,
    selected: Vec<AttachmentSelection>,
) -> Result<Vec<InputAttachment>> {
    if selected.is_empty() {
        return Ok(Vec::new());
    }
    let history = history.clone();
    tokio::task::spawn_blocking(move || {
        history.exclusive(|store| store.resolve_steering_attachments(selected))?
    })
    .await
    .context("attachment admission worker failed")?
}

fn retained_media_type(objects: &ObjectStore, object_id: &str) -> Result<String> {
    // The content hash identifies the same immutable bytes across state versions.
    static CACHE: OnceLock<Mutex<std::collections::HashMap<String, String>>> = OnceLock::new();
    let cache = CACHE.get_or_init(Mutex::default);
    if let Some(detected) = cache
        .lock()
        .map_err(|_| anyhow::anyhow!("attachment media cache poisoned"))?
        .get(object_id)
        .cloned()
    {
        return Ok(detected);
    }
    let detected = media_type(&objects.path(object_id)?)?;
    cache
        .lock()
        .map_err(|_| anyhow::anyhow!("attachment media cache poisoned"))?
        .insert(object_id.to_owned(), detected.clone());
    Ok(detected)
}

fn media_type(source: &Path) -> Result<String> {
    let mut header = Vec::new();
    std::fs::File::open(source)?
        .take(16)
        .read_to_end(&mut header)?;
    Ok(if header.starts_with(b"\x89PNG\r\n\x1a\n") {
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
    .into())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn preparation_verifies_retained_paths_and_inline_images() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let root = directory.path().join("data");
        let source = directory.path().join("image.png");
        let bytes = b"\x89PNG\r\n\x1a\n";
        std::fs::write(&source, bytes)?;
        let attachment = Attachment::import(&root, &source)?;
        let selected = attachment.selection(1)?;
        let [input]: [InputAttachment; 1] = resolve_selections(&root, vec![selected])?
            .try_into()
            .unwrap();

        let retained = input.prepare(ImageAttachmentDelivery::RetainedPath)?;
        let inline = input.prepare(ImageAttachmentDelivery::Inline)?;
        assert_eq!(retained.path, inline.path);
        assert_eq!(std::fs::read(&retained.path)?, bytes);
        assert_eq!(retained.context, inline.context);
        assert_eq!(retained.image_bytes(), None);
        assert_eq!(inline.image_bytes(), Some(bytes.as_slice()));

        let objects = ObjectStore::open(&root)?;
        std::fs::write(objects.path(&attachment.object_id)?, b"corrupt!")?;
        for delivery in [
            ImageAttachmentDelivery::RetainedPath,
            ImageAttachmentDelivery::Inline,
        ] {
            assert!(matches!(
                input.prepare(delivery),
                Err(AttachmentPreparationError::Contents)
            ));
        }
        Ok(())
    }

    #[test]
    fn reopened_prompt_lists_metadata_and_prepares_attachment_from_cold_bytes() -> Result<()> {
        use crate::session::SessionStore;
        use crate::storage::SqliteStore;

        let directory = tempfile::tempdir()?;
        let root = directory.path();
        let objects = ObjectStore::open(root)?;
        let bytes = b"\x89PNG\r\n\x1a\nreopened prompt attachment";
        let attachment = Attachment {
            object_id: objects.put(bytes)?,
            name: "capture.dat".into(),
            media_type: "application/octet-stream".into(),
        };
        let selected = attachment.selection(1)?;
        let metadata = objects
            .attachment_storage()
            .join(&selected.id)
            .join("metadata.json");
        std::fs::create_dir_all(metadata.parent().context("missing metadata directory")?)?;
        serde_json::to_writer(std::fs::File::create(metadata)?, &attachment)?;
        objects.restore_file(&attachment.object_id, &attachment.path(&objects)?)?;
        let draft = PromptDraft {
            text: selected.label.clone(),
            attachments: vec![selected],
        };
        let mut store = SqliteStore::open(root)?;
        store.save_session(&crate::storage::test::session("session", "."))?;
        store.record_prompt_history("session", &draft, 1)?;
        drop(store);

        let object = objects.path(&attachment.object_id)?;
        let unavailable = root.join("retained-object");
        std::fs::rename(&object, &unavailable)?;
        let reopened = SqliteStore::read_only(root)?;
        let recalled = if reopened.uses_event_history() {
            reopened
                .recall_event_prompt(None)?
                .context("prompt not recalled")?
                .1
        } else {
            reopened
                .list_prompt_history()?
                .pop()
                .context("prompt not recalled")?
        };
        assert_eq!(recalled, draft);
        let inputs = reopened.resolve_steering_attachments(recalled.attachments)?;
        let [input] = inputs.as_slice() else {
            anyhow::bail!("recalled prompt must retain exactly one attachment");
        };
        assert!(matches!(
            input.prepare(ImageAttachmentDelivery::Inline),
            Err(AttachmentPreparationError::Contents)
        ));

        std::fs::rename(&unavailable, &object)?;
        let prepared = input.prepare(ImageAttachmentDelivery::Inline)?;
        assert_eq!(prepared.media_type, "image/png");
        assert_eq!(prepared.image_bytes(), Some(bytes.as_slice()));
        Ok(())
    }

    #[tokio::test]
    async fn literal_text_never_loads_or_creates_attachments() -> Result<()> {
        let text = format!(
            "{}\n[Image #1](forge-attachment:broken)\nC:\\image.png\n<image name=[Image #1] path=\"missing.png\">",
            include_str!("attachment.rs")
        );
        assert_eq!(
            resolve_input(Path::new("missing-root"), &json!({"text":text}))
                .await?
                .len(),
            0
        );
        Ok(())
    }
}
