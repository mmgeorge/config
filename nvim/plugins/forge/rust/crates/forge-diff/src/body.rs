//! Preview availability and speculative admission do not change exact raw action targets.
use crate::source::DocumentPair;

/// Describe comparable payloads without assuming how either side is stored.
#[derive(Debug)]
pub enum DiffContent {
    Text(DocumentPair<forge_syntax::source::SourceVersion>),
    Binary { before: usize, after: usize },
    MissingPayload { before: usize, after: usize },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum BodyKind {
    Modified,
    Added,
    Deleted,
}
