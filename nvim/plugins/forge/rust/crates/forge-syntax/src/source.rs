//! Source bytes retain their representation and newline state independently of generated rows.

use std::fmt;
use std::ops::{Deref, Range};
use std::sync::{Arc, OnceLock};

use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum Representation {
    Raw,
    GitCanonical,
    DisplayOnly,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SourceSide {
    Old,
    New,
}

/// Uses a zero-based source line and UTF-8 byte column, excluding line terminators.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SourceCoordinate {
    pub side: SourceSide,
    pub line: usize,
    pub byte_column: usize,
}

/// Counts LF-terminated source lines without adding a row for a terminal newline.
/// `crlf_count` is a subset of `newline_count`. A bare CR remains source content.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct NewlineMetadata {
    pub line_count: usize,
    pub newline_count: usize,
    pub crlf_count: usize,
    pub has_final_newline: bool,
}

/// Content hashes alone do not authorize sharing analyses across text representations.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct SourceIdentity {
    pub content_hash: [u8; 32],
    pub representation: Representation,
}

/// Owns validated immutable UTF-8 content. Clones share the original byte allocation.
#[derive(Clone, Debug)]
pub struct SourceVersion {
    content: Arc<String>,
    identity: Arc<OnceLock<SourceIdentity>>,
    representation: Representation,
    newline: NewlineMetadata,
}

/// Length of the common prefix in bytes, rounded back to a whole scalar.
pub fn common_prefix_bytes(before: &str, after: &str) -> usize {
    let bytes = before.bytes().zip(after.bytes()).take_while(|(a, b)| a == b).count();
    before.floor_char_boundary(bytes)
}

/// Pass the remaining slices after removing the common prefix to prevent overlap.
pub fn common_suffix_bytes(before: &str, after: &str) -> usize {
    let bytes = before.bytes().rev().zip(after.bytes().rev()).take_while(|(a, b)| a == b).count();
    before.len() - before.ceil_char_boundary(before.len() - bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn common_edges_stop_at_complete_scalars() {
        for (left, right, a, b) in [
            ("茶😄尾", "茶😁尾", "😄", "😁"),
            ("aé尾", "a©尾", "é", "©"),
            ("é", "éé", "", "é"),
            ("e\u{301}", "é", "e\u{301}", "é"),
        ] {
            let prefix = common_prefix_bytes(left, right);
            let suffix = common_suffix_bytes(&left[prefix..], &right[prefix..]);
            assert_eq!(&left[prefix..left.len() - suffix], a);
            assert_eq!(&right[prefix..right.len() - suffix], b);
        }
    }
}

/// Immutable text that can outlive a page cursor without copying its source bytes.
/// Equality and debug output describe only the visible slice.
#[derive(Clone)]
pub struct SourceText(TextStorage);

#[derive(Clone)]
enum TextStorage {
    Snapshot(Arc<String>, Range<usize>),
    Fragment(Arc<str>),
}

impl Default for SourceText {
    fn default() -> Self {
        Self(TextStorage::Fragment(Arc::default()))
    }
}

impl SourceText {
    pub fn as_str(&self) -> &str {
        match &self.0 {
            TextStorage::Snapshot(content, bytes) => &content[bytes.clone()],
            TextStorage::Fragment(text) => text,
        }
    }

    /// Keep the prefix in the allocation that supplied the text. A cached syntax
    /// tree may refer to a different allocation of the same source version.
    pub fn truncate(&mut self, len: usize) {
        if len >= self.len() {
            return;
        }
        assert!(self.is_char_boundary(len));
        match &mut self.0 {
            TextStorage::Snapshot(_, bytes) => bytes.end = bytes.start + len,
            TextStorage::Fragment(text) => *text = text[..len].into(),
        }
    }

    /// The comparison cache accounts for shared snapshots separately.
    pub fn fragment_bytes(&self) -> usize {
        match &self.0 {
            TextStorage::Snapshot(..) => 0,
            TextStorage::Fragment(text) => text.len() + 2 * size_of::<usize>(),
        }
    }
}

impl Deref for SourceText {
    type Target = str;

    fn deref(&self) -> &str {
        self.as_str()
    }
}

impl AsRef<str> for SourceText {
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl fmt::Debug for SourceText {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_str(), f)
    }
}

impl PartialEq for SourceText {
    fn eq(&self, other: &Self) -> bool {
        self.as_str() == other.as_str()
    }
}

impl Eq for SourceText {}

impl PartialEq<&str> for SourceText {
    fn eq(&self, other: &&str) -> bool {
        self.as_str() == *other
    }
}

impl From<String> for SourceText {
    fn from(text: String) -> Self {
        let bytes = 0..text.len();
        Self(TextStorage::Snapshot(Arc::new(text), bytes))
    }
}

impl From<&str> for SourceText {
    fn from(text: &str) -> Self {
        Self(TextStorage::Fragment(text.into()))
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SourceError {
    Binary,
    UnsupportedEncoding(std::string::FromUtf8Error),
    InconsistentMetadata,
    InconsistentIdentity,
}

impl fmt::Display for SourceError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Binary => formatter.write_str("source contains binary NUL bytes"),
            Self::UnsupportedEncoding(_) => formatter.write_str("source is not valid UTF-8"),
            Self::InconsistentMetadata => {
                formatter.write_str("source newline metadata does not match its bytes")
            }
            Self::InconsistentIdentity => {
                formatter.write_str("source content identity does not match its bytes")
            }
        }
    }
}

impl std::error::Error for SourceError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::UnsupportedEncoding(source) => Some(source),
            Self::Binary | Self::InconsistentMetadata | Self::InconsistentIdentity => None,
        }
    }
}

impl SourceIdentity {
    /// Hashes acquired bytes independently of text decoding, retaining their representation.
    pub fn from_bytes(content: &[u8], representation: Representation) -> Self {
        Self {
            content_hash: Sha256::digest(content).into(),
            representation,
        }
    }
}

impl SourceVersion {
    /// Admits immutable UTF-8 bytes and preserves line endings without computing a content hash.
    pub fn new(content: Vec<u8>, representation: Representation) -> Result<Self, SourceError> {
        if content.contains(&0) {
            return Err(SourceError::Binary);
        }
        let text = String::from_utf8(content).map_err(SourceError::UnsupportedEncoding)?;
        Ok(Self::from_text(Arc::new(text), representation))
    }

    /// Shares validated content. The first identity request hashes it once across all clones.
    pub fn from_shared(
        content: Arc<String>,
        representation: Representation,
    ) -> Result<Self, SourceError> {
        if content.as_bytes().contains(&0) {
            return Err(SourceError::Binary);
        }
        Ok(Self::from_text(content, representation))
    }

    /// Constructs an empty source without a decoding or binary-content failure path.
    pub fn empty(representation: Representation) -> Self {
        Self::from_text(Arc::new(String::new()), representation)
    }

    fn from_text(content: Arc<String>, representation: Representation) -> Self {
        let newline = newline_metadata(content.as_bytes());
        Self {
            content,
            identity: Arc::new(OnceLock::new()),
            representation,
            newline,
        }
    }

    /// Validates supplied acquisition metadata before allowing it to identify an analysis.
    pub fn from_declared(
        content: Vec<u8>,
        identity: SourceIdentity,
        newline: NewlineMetadata,
    ) -> Result<Self, SourceError> {
        let source = Self::new(content, identity.representation)?;
        if source.identity() != identity {
            return Err(SourceError::InconsistentIdentity);
        }
        if source.newline != newline {
            return Err(SourceError::InconsistentMetadata);
        }
        Ok(source)
    }

    /// Like string indexing, requires a valid UTF-8 byte range in this source.
    pub fn slice(&self, bytes: Range<usize>) -> SourceText {
        let _ = &self.content[bytes.clone()];
        SourceText(TextStorage::Snapshot(Arc::clone(&self.content), bytes))
    }

    /// Retain a substring returned by a parser or line iterator over this snapshot.
    pub fn view(&self, text: &str) -> Option<SourceText> {
        let start = text.as_ptr().addr().checked_sub(self.content.as_ptr().addr())?;
        let bytes = start..start.checked_add(text.len())?;
        self.content.get(bytes.clone())?;
        Some(SourceText(TextStorage::Snapshot(Arc::clone(&self.content), bytes)))
    }

    pub fn bytes(&self) -> &[u8] {
        self.content.as_bytes()
    }

    pub fn text(&self) -> &str {
        self.content.as_str()
    }

    pub fn identity(&self) -> SourceIdentity {
        *self
            .identity
            .get_or_init(|| SourceIdentity::from_bytes(self.bytes(), self.representation))
    }

    pub fn newline(&self) -> NewlineMetadata {
        self.newline
    }

    pub fn retained_bytes(&self) -> usize {
        self.content.capacity()
    }

    /// Check whether both versions retain the same allocation for cache accounting.
    pub fn shares_bytes(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.content, &other.content)
    }
}

fn newline_metadata(content: &[u8]) -> NewlineMetadata {
    let newline_count = memchr::memchr_iter(b'\n', content).count();
    let has_final_newline = content.last() == Some(&b'\n');
    NewlineMetadata {
        line_count: newline_count + usize::from(!content.is_empty() && !has_final_newline),
        newline_count,
        crlf_count: memchr::memchr_iter(b'\r', content)
            .filter(|position| content.get(position + 1) == Some(&b'\n'))
            .count(),
        has_final_newline,
    }
}
