//! Render paged saved bodies from their retained history records.

use std::sync::Arc;

use crate::error::Result;
use crate::sections::PAGE_BYTES;
use forge_history::timeline::Body;
use forge_history::reader::HistoryReader;
use serde::{Deserialize, Serialize};
use forge_buffer::identity::BlockId;
use forge_history::timeline::body::{AnsweredQuestion, BodyKey, SavedBody};

/// The display role of a saved message.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum DocumentTextRole {
    /// The opening prompt or a steer.
    Prompt,
    /// The exchange response.
    Response,
    /// Text within the working section.
    Commentary,
}

/// A saved message pinned to the byte extent selected by its history snapshot.
#[derive(Clone, Eq, PartialEq)]
pub struct DocumentTextBody {
    stream_id: String,
    byte_end: usize,
    bytes: Arc<[u8]>,
    /// The message's display role.
    pub role: DocumentTextRole,
    /// Access mode shown alongside a prompt.
    pub access_label: Option<String>,
}

impl DocumentTextBody {
    /// Keep the loaded prefix of a saved message and its pinned extent.
    pub fn new(stream_id: &str, byte_end: usize, bytes: Arc<[u8]>, role: DocumentTextRole) -> Self {
        Self {
            stream_id: stream_id.to_owned(),
            byte_end,
            bytes,
            role,
            access_label: None,
        }
    }

    /// Get the retained stream identity for saved message focus.
    pub fn stream_id(&self) -> &str {
        &self.stream_id
    }

    /// Get the exclusive end of the pinned range.
    pub fn byte_end(&self) -> usize {
        self.byte_end
    }

    /// Check whether the text has more bytes in its pinned extent.
    pub fn has_more(&self) -> bool {
        self.bytes.len() < self.byte_end
    }

    /// Read the text through the last complete UTF-8 scalar in the loaded prefix.
    pub fn text(&self) -> Result<&str> {
        DocumentBodyPage::visible_text(&self.bytes, self.has_more())
    }

    /// Reuse a longer prefix when both views pin the same stream and extent.
    pub fn retain_prefix(&mut self, previous: &Self) -> bool {
        if self.stream_id != previous.stream_id
            || self.byte_end != previous.byte_end
            || previous.bytes.len() <= self.bytes.len()
        {
            return false;
        }
        self.bytes = Arc::clone(&previous.bytes);
        true
    }

    /// Release bytes fetched after the first page.
    pub fn release_prefix(&mut self) -> bool {
        if self.bytes.len() <= PAGE_BYTES {
            return false;
        }
        self.bytes = Arc::from(&self.bytes[..PAGE_BYTES]);
        true
    }

    /// Continue the pinned body without reselecting it.
    pub(crate) fn load_more(&self, reader: &HistoryReader<'_>) -> forge_history::Result<Self> {
        let page = reader.text_page(self.body(), self.bytes.len(), PAGE_BYTES)?;
        Ok(self.extend_prefix(&self.bytes, page.content))
    }

    /// Continue from a previously rendered prefix using the caller's saved detail snapshot.
    pub fn load_next(
        &self,
        reader: &HistoryReader<'_>,
        offset: usize,
        prefix: &str,
    ) -> forge_history::Result<Self> {
        let page = reader.text_page(self.body(), offset, PAGE_BYTES)?;
        Ok(self.extend_prefix(prefix.as_bytes(), page.content))
    }

    fn body(&self) -> Body<'_> {
        Body {
            stream_id: &self.stream_id,
            byte_end: Some(self.byte_end),
        }
    }

    fn extend_prefix(&self, prefix: &[u8], page: Vec<u8>) -> Self {
        let mut bytes = prefix.to_vec();
        bytes.extend(page);
        Self {
            stream_id: self.stream_id.clone(),
            byte_end: self.byte_end,
            bytes: bytes.into(),
            role: self.role,
            access_label: self.access_label.clone(),
        }
    }
}

/// A byte window from an explicitly expanded transcript block.
pub struct DocumentBodyPage {
    /// Bytes in this window, possibly ending mid-character.
    pub bytes: Vec<u8>,
    /// Byte offset for continuing the same body.
    pub next_offset: Option<usize>,
}

impl DocumentBodyPage {
    /// Read one bounded page of the summary addressed by this heading.
    pub fn load(
        reader: &HistoryReader<'_>,
        objects: &forge_history::objects::ObjectStore,
        session_id: &str,
        block: &BlockId,
        offset: usize,
        limit: usize,
    ) -> Result<Option<Self>> {
        let Some(source) = body_source(block) else {
            return Ok(None);
        };
        let body = reader.body(objects, session_id, source, offset, limit)?;
        Ok(body.map(|body| Self::render(body, offset, limit)))
    }

    /// Render the retained record and return the requested byte window.
    pub fn render(body: SavedBody, offset: usize, limit: usize) -> Self {
        let markdown = match body {
            SavedBody::Bytes(page) => {
                return Self {
                    bytes: page.content,
                    next_offset: page.next_offset,
                };
            }
            SavedBody::Markdown(markdown) => markdown,
            SavedBody::Answers(answers) => format_answers(answers),
        };
        let bytes = markdown.into_bytes();
        let start = offset.min(bytes.len());
        let end = start.saturating_add(limit).min(bytes.len());
        Self {
            bytes: bytes[start..end].to_vec(),
            next_offset: (end < bytes.len()).then_some(end),
        }
    }

    /// Keep a scalar split across byte pages in the prefix for the next read.
    pub fn visible_text(bytes: &[u8], has_more: bool) -> Result<&str> {
        match std::str::from_utf8(bytes) {
            Ok(text) => Ok(text),
            Err(error) if error.error_len().is_none() && has_more => {
                Ok(std::str::from_utf8(&bytes[..error.valid_up_to()])?)
            }
            Err(error) => Err(error.into()),
        }
    }
}

/// Select the storage address represented by an expandable saved block.
pub fn body_source(block: &BlockId) -> Option<BodyKey> {
    let (source, suffix) = block.0.split_once(':')?;
    match source {
        "notice" => suffix.parse().ok().map(BodyKey::Notice),
        "compaction" => suffix.parse().ok().map(BodyKey::Compaction),
        _ if matches!(suffix, "prompt" | "start" | "origin") => {
            source.parse().ok().map(BodyKey::Opening)
        }
        _ => None,
    }
}

fn format_answers(answers: Vec<AnsweredQuestion>) -> String {
    let mut markdown = String::new();
    for answer in answers {
        markdown.push_str("### ");
        markdown.push_str(&answer.heading);
        markdown.push_str("\n\n");
        markdown.push_str(&answer.wording);
        markdown.push_str("\n\n**Answer**\n\n");
        markdown.push_str(&answer.answer);
        markdown.push_str("\n\n");
    }
    markdown
}
