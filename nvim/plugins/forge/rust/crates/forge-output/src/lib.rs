//! Share UTF-8 chunks across tool output snapshots.

use serde::{Deserialize, Deserializer, Serialize, Serializer};
use sha2_stream::{Digest, Sha256};
use std::{
    fmt,
    ops::Deref,
    sync::{Arc, OnceLock},
};

const CHUNK_BYTES: usize = 16 * 1024;

struct OutputChunk {
    previous: Option<Arc<OutputChunk>>,
    text: String,
}

impl Drop for OutputChunk {
    fn drop(&mut self) {
        // Drain exclusively owned chunks iteratively so a long stream cannot overflow the stack.
        let mut previous = self.previous.take();
        while let Some(mut chunk) = previous.and_then(Arc::into_inner) {
            previous = chunk.previous.take();
        }
    }
}

/// Own a tool stream whose snapshots share every chunk, including the current tail.
/// An append extends the tail only when no other reader holds it.
#[derive(Clone, Default)]
pub struct ToolOutputText {
    tail: Option<Arc<OutputChunk>>,
    text: Arc<OnceLock<String>>,
    digest: Arc<OnceLock<String>>,
    hash: Sha256,
    bytes: usize,
}

impl ToolOutputText {
    /// Get the byte offset for the next append.
    pub fn len(&self) -> usize {
        self.bytes
    }

    /// Check whether the stream contains any bytes without joining its chunks.
    pub fn is_empty(&self) -> bool {
        self.bytes == 0
    }

    /// Get the SHA-256 digest of the current stream.
    pub fn digest(&self) -> &str {
        self.digest
            .get_or_init(|| hex::encode(self.hash.clone().finalize()))
    }

    /// Borrow the saved UTF-8 chunks in stream order without joining their text.
    pub fn chunks(&self) -> impl Iterator<Item = &str> {
        let mut chunks = Vec::new();
        let mut chunk = self.tail.as_deref();
        while let Some(current) = chunk {
            chunks.push(current.text.as_str());
            chunk = current.previous.as_deref();
        }
        chunks.into_iter().rev().flat_map(|mut text| {
            std::iter::from_fn(move || {
                if text.is_empty() {
                    return None;
                }
                let end = text.floor_char_boundary(CHUNK_BYTES);
                let (chunk, rest) = text.split_at(end);
                text = rest;
                Some(chunk)
            })
        })
    }

    /// Borrow a suffix contained in the newest chunk without traversing the prefix.
    pub fn tail_from(&self, offset: usize) -> Option<&str> {
        let tail = self.tail.as_deref()?;
        let start = offset.checked_sub(self.bytes - tail.text.len())?;
        tail.text.get(start..)
    }

    /// Create a new stream for a standalone reader while preserving this snapshot.
    pub fn appended(&self, text: &str) -> Self {
        let mut next = self.clone();
        next.push_str(text);
        next
    }

    /// Append text without copying chunks held by another reader.
    pub fn push_str(&mut self, text: &str) {
        if text.is_empty() {
            return;
        }
        self.text = Default::default();
        self.digest = Default::default();
        self.hash.update(text.as_bytes());
        self.bytes += text.len();
        if let Some(tail) = self.tail.as_mut().and_then(Arc::get_mut)
            && tail.text.len() + text.len() <= CHUNK_BYTES
        {
            tail.text.push_str(text);
            return;
        }
        // Keep each append contiguous so a reader can borrow it from the committed tail.
        self.tail = Some(Arc::new(OutputChunk {
            previous: self.tail.take(),
            text: text.to_owned(),
        }));
    }

    /// Replace the stream only when its text changes.
    pub fn replace(&mut self, text: &str) {
        if !self.matches_text(text) {
            *self = text.into();
        }
    }

    fn matches_text(&self, text: &str) -> bool {
        if self.bytes != text.len() {
            return false;
        }
        let mut prefix = text;
        let mut chunk = self.tail.as_deref();
        while let Some(current) = chunk {
            let Some(previous) = prefix.strip_suffix(&current.text) else {
                return false;
            };
            prefix = previous;
            chunk = current.previous.as_deref();
        }
        prefix.is_empty()
    }
}

impl From<String> for ToolOutputText {
    fn from(text: String) -> Self {
        if text.is_empty() {
            return Self::default();
        }
        Self {
            hash: Sha256::new().chain_update(text.as_bytes()),
            bytes: text.len(),
            tail: Some(Arc::new(OutputChunk {
                previous: None,
                text,
            })),
            ..Self::default()
        }
    }
}

impl From<&str> for ToolOutputText {
    fn from(text: &str) -> Self {
        let mut output = Self::default();
        output.push_str(text);
        output
    }
}

impl Deref for ToolOutputText {
    type Target = str;
    fn deref(&self) -> &str {
        let Some(tail) = self.tail.as_deref() else {
            return "";
        };
        if tail.previous.is_none() {
            return &tail.text;
        }
        self.text.get_or_init(|| {
            let mut text = String::with_capacity(self.bytes);
            for chunk in self.chunks() {
                text.push_str(chunk);
            }
            text
        })
    }
}

impl AsRef<str> for ToolOutputText {
    fn as_ref(&self) -> &str {
        self
    }
}

impl fmt::Display for ToolOutputText {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self)
    }
}

impl fmt::Debug for ToolOutputText {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("ToolOutputText")
            .field("bytes", &self.bytes)
            .finish_non_exhaustive()
    }
}

impl PartialEq for ToolOutputText {
    fn eq(&self, other: &Self) -> bool {
        if let (Some(left), Some(right)) = (&self.tail, &other.tail)
            && Arc::ptr_eq(left, right)
        {
            return true;
        }
        self.bytes == other.bytes && self.as_ref() == other.as_ref()
    }
}

impl PartialEq<&str> for ToolOutputText {
    fn eq(&self, other: &&str) -> bool {
        self.matches_text(other)
    }
}

impl PartialEq<String> for ToolOutputText {
    fn eq(&self, other: &String) -> bool {
        self.matches_text(other)
    }
}

impl Serialize for ToolOutputText {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self)
    }
}

impl<'de> Deserialize<'de> for ToolOutputText {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        String::deserialize(deserializer).map(Into::into)
    }
}
