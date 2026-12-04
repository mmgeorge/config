use serde::{Deserialize, Deserializer, Serialize, Serializer};
use sha2_stream::{
    Digest, Sha256,
    digest::common::hazmat::{SerializableState, SerializedState},
};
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
#[derive(Clone, Default)]
pub struct ToolOutputText {
    sealed: Option<Arc<OutputChunk>>,
    tail: String,
    text: Arc<OnceLock<String>>,
    digest: Arc<OnceLock<String>>,
    hash: Sha256,
    bytes: usize,
    characters: usize,
}

impl ToolOutputText {
    /// Get the byte offset for the next append.
    pub(crate) fn len(&self) -> usize {
        self.bytes
    }

    pub(crate) fn digest(&self) -> &str {
        self.digest
            .get_or_init(|| hex::encode(self.hash.clone().finalize()))
    }

    /// Capture the bounded digest state needed to continue an archived stream.
    pub(crate) fn hash_state(&self) -> Vec<u8> {
        SerializableState::serialize(&self.hash).to_vec()
    }

    /// Extend the stored digest without hydrating the preceding chunks.
    pub(crate) fn extend_digest(state: &[u8], text: &str) -> anyhow::Result<(Vec<u8>, String)> {
        let encoded = SerializedState::<Sha256>::try_from(state)
            .map_err(|_| anyhow::anyhow!("tool output has an invalid hash checkpoint length"))?;
        let mut hash = <Sha256 as SerializableState>::deserialize(&encoded)
            .map_err(|_| anyhow::anyhow!("tool output has an invalid hash checkpoint"))?;
        hash.update(text.as_bytes());
        Ok((
            SerializableState::serialize(&hash).to_vec(),
            hex::encode(hash.finalize()),
        ))
    }

    pub(crate) fn characters(&self) -> usize {
        self.characters
    }

    /// Borrow the saved UTF-8 chunks in stream order without joining their text.
    pub(crate) fn chunks(&self) -> impl Iterator<Item = &str> {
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

    pub(crate) fn push_str(&mut self, text: &str) {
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

    pub(crate) fn replace(&mut self, text: &str) {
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
