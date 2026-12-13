//! Share UTF-8 output across snapshots and roll back rejected appends.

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

/// Owns the writable tail of a tool stream and shares sealed chunks with older revisions.
/// An append touches only the tail and new bytes, even while another view holds the prefix.
#[derive(Default)]
pub struct ToolOutputText {
    identity: OnceLock<Arc<()>>,
    sealed: Option<Arc<OutputChunk>>,
    tail: String,
    text: Arc<OnceLock<String>>,
    digest: Arc<OnceLock<String>>,
    hash: Sha256,
    bytes: usize,
    characters: usize,
}

impl Clone for ToolOutputText {
    /// Share immutable chunks and caches while giving the snapshot its own rollback identity.
    fn clone(&self) -> Self {
        Self {
            identity: OnceLock::new(),
            sealed: self.sealed.clone(),
            tail: self.tail.clone(),
            text: self.text.clone(),
            digest: self.digest.clone(),
            hash: self.hash.clone(),
            bytes: self.bytes,
            characters: self.characters,
        }
    }
}

/// The pre-append frontier. Existing bytes remain in the stream until a writer rejects it.
#[derive(Debug)]
pub struct OutputAppendUndo {
    identity: Arc<()>,
    hash: Sha256,
    bytes: usize,
    characters: usize,
}

impl ToolOutputText {
    /// Capture a streaming frontier without copying even the mutable tail.
    pub fn stage_append(&self) -> OutputAppendUndo {
        OutputAppendUndo {
            identity: self.identity.get_or_init(Arc::default).clone(),
            hash: self.hash.clone(),
            bytes: self.bytes,
            characters: self.characters,
        }
    }

    /// Discard newly sealed chunks and recover the old writable tail after a rejected append.
    /// Reject a checkpoint from another stream, a snapshot, or an earlier rollback.
    pub fn restore_append(&mut self, previous: OutputAppendUndo) -> bool {
        if !self
            .identity
            .get()
            .is_some_and(|identity| Arc::ptr_eq(identity, &previous.identity))
        {
            return false;
        }
        self.identity.take();
        while self.bytes - self.tail.len() > previous.bytes {
            self.bytes -= self.tail.len();
            let chunk = self.sealed.take().expect("appended output chunk");
            self.tail.clone_from(&chunk.text);
            self.sealed = chunk.previous.clone();
        }
        self.tail
            .truncate(previous.bytes - (self.bytes - self.tail.len()));
        self.bytes = previous.bytes;
        self.characters = previous.characters;
        self.hash = previous.hash;
        self.text = Default::default();
        self.digest = Default::default();
        true
    }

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

    /// Count Unicode scalar values in the current stream.
    pub fn characters(&self) -> usize {
        self.characters
    }

    /// Borrow the saved UTF-8 chunks in stream order without joining their text.
    pub fn chunks(&self) -> impl Iterator<Item = &str> {
        let mut chunks = Vec::new();
        let mut chunk = self.sealed.as_deref();
        while let Some(sealed) = chunk {
            chunks.push(sealed.text.as_str());
            chunk = sealed.previous.as_deref();
        }
        chunks
            .into_iter()
            .rev()
            .chain(std::iter::once(self.tail.as_str()))
    }

    /// Append text without copying sealed chunks.
    pub fn push_str(&mut self, text: &str) {
        if text.is_empty() {
            return;
        }
        self.text = Default::default();
        self.digest = Default::default();
        self.hash.update(text.as_bytes());
        self.bytes += text.len();
        self.characters += text.chars().count();
        let mut remaining = text;
        while !remaining.is_empty() {
            let mut end = remaining.len().min(CHUNK_BYTES - self.tail.len());
            while !remaining.is_char_boundary(end) {
                end -= 1;
            }
            self.tail.push_str(&remaining[..end]);
            remaining = &remaining[end..];
            if !remaining.is_empty() {
                self.sealed = Some(Arc::new(OutputChunk {
                    previous: self.sealed.take(),
                    text: std::mem::take(&mut self.tail),
                }));
            }
        }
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
        let Some(mut prefix) = text.strip_suffix(&self.tail) else {
            return false;
        };
        let mut chunk = self.sealed.as_deref();
        while let Some(sealed) = chunk {
            let Some(previous) = prefix.strip_suffix(&sealed.text) else {
                return false;
            };
            prefix = previous;
            chunk = sealed.previous.as_deref();
        }
        prefix.is_empty()
    }
}

impl From<String> for ToolOutputText {
    fn from(text: String) -> Self {
        if text.len() <= CHUNK_BYTES {
            return Self {
                hash: Sha256::new().chain_update(text.as_bytes()),
                bytes: text.len(),
                characters: text.chars().count(),
                tail: text,
                ..Self::default()
            };
        }
        Self::from(text.as_str())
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
        if self.sealed.is_none() {
            return &self.tail;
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
            .field("characters", &self.characters)
            .finish_non_exhaustive()
    }
}

impl PartialEq for ToolOutputText {
    fn eq(&self, other: &Self) -> bool {
        if let (Some(left), Some(right)) = (&self.sealed, &other.sealed)
            && Arc::ptr_eq(left, right)
        {
            return self.tail == other.tail;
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rollback_cannot_cross_streams_or_replacements() {
        let mut original = ToolOutputText::from("α");
        let checkpoint = original.stage_append();
        let mut snapshot = original.clone();
        snapshot.push_str("β");
        assert!(!snapshot.restore_append(checkpoint));
        let checkpoint = original.stage_append();
        original.replace("γ");
        assert!(!original.restore_append(checkpoint));
        assert_eq!(original, "γ");
        assert_eq!(serde_json::to_string(&snapshot).unwrap(), "\"αβ\"");
        assert_eq!(
            serde_json::from_str::<ToolOutputText>("\"αβ\"").unwrap(),
            snapshot
        );
    }

    /// Recover both a partial UTF-8 tail and the hash state after crossing several chunks.
    #[test]
    fn rejected_append_restores_output_across_sealed_chunks() {
        let prefix = "a".repeat(CHUNK_BYTES - 1);
        let mut output = ToolOutputText::from(prefix.as_str());
        let previous = output.stage_append();
        output.push_str(&"é".repeat(CHUNK_BYTES));
        let snapshot = output.clone();
        assert!(output.restore_append(previous));
        assert_eq!(output, prefix);
        assert_eq!(output.characters(), CHUNK_BYTES - 1);
        assert_eq!(snapshot.len(), CHUNK_BYTES * 3 - 1);
        output.push_str("λ");
        let expected = prefix + "λ";
        assert_eq!(
            output.digest(),
            hex::encode(Sha256::digest(expected.as_bytes()))
        );
    }

    #[test]
    fn appending_after_a_snapshot_preserves_its_prefix_and_digest() {
        let prefix = "a".repeat(CHUNK_BYTES - 1) + "é";
        let mut output = ToolOutputText::from(prefix.as_str());
        let snapshot = output.clone();
        let prefix_digest = snapshot.digest().to_owned();
        assert_eq!(snapshot.as_ref(), prefix);

        let suffix = "λ".repeat(CHUNK_BYTES);
        output.push_str(&suffix);
        let expected = prefix + &suffix;
        assert_eq!(snapshot.as_ref(), &expected[..CHUNK_BYTES + 1]);
        assert_eq!(snapshot.digest(), prefix_digest);
        assert_eq!(output.as_ref(), expected);
        assert_eq!(output.len(), expected.len());
        assert_eq!(output.characters(), expected.chars().count());
        assert_eq!(
            output.digest(),
            hex::encode(Sha256::digest(expected.as_bytes()))
        );
    }
}
