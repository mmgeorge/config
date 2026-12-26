//! Immutable inputs. Document keys are scoped to one side of a snapshot.
use std::collections::BTreeMap;
use std::sync::{Arc, LazyLock};

use forge_syntax::source::{Representation, SourceError, SourceSide, SourceVersion};
use forge_syntax::syntax::SyntaxLanguage;

static EMPTY: LazyLock<SourceVersion> = LazyLock::new(|| SourceVersion::empty(Representation::Raw));

/// One logical change, independent of path and file existence.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum DocumentPair<T = DocumentId> {
    Both(T, T),
    Created(T),
    Deleted(T),
}

impl<T> DocumentPair<T> {
    pub fn side(&self, side: SourceSide) -> Option<&T> {
        match (self, side) {
            (Self::Both(old, _) | Self::Deleted(old), SourceSide::Old) => Some(old),
            (Self::Both(_, new) | Self::Created(new), SourceSide::New) => Some(new),
            _ => None,
        }
    }

    pub fn as_ref(&self) -> DocumentPair<&T> {
        match self {
            Self::Both(old, new) => DocumentPair::Both(old, new),
            Self::Created(new) => DocumentPair::Created(new),
            Self::Deleted(old) => DocumentPair::Deleted(old),
        }
    }

    pub(crate) fn map<U>(self, mut map: impl FnMut(T) -> U) -> DocumentPair<U> {
        match self {
            Self::Both(old, new) => DocumentPair::Both(map(old), map(new)),
            Self::Created(new) => DocumentPair::Created(map(new)),
            Self::Deleted(old) => DocumentPair::Deleted(map(old)),
        }
    }
}

use crate::{
    comparison::{Comparison, DiffOptions, MatchingMode},
    engine::DiffEngine,
};
use forge_syntax::syntax::HighlightedSource;

impl DocumentPair<SourceVersion> {
    /// Consume verified sources for exact-only actions with no semantic allocation.
    pub fn exact(self) -> crate::RawDiff {
        crate::raw::compute_hunks(self)
    }

    /// Prepare a single captured pair. Only matching syntax may supply a grammar hint.
    pub fn prepare(
        self,
        engine: &Arc<DiffEngine>,
        syntax: [Option<&HighlightedSource>; 2],
    ) -> Comparison {
        let id = DocumentId(0);
        let document = |source: SourceVersion, parsed: Option<&HighlightedSource>| {
            let language = parsed
                .filter(|root| root.source_identity() == source.identity())
                .map(|root| root.language());
            (id, Document::from_source(source, language))
        };
        let (before, after, membership) = match self {
            Self::Both(a, b) => (
                vec![document(a, syntax[0])],
                vec![document(b, syntax[1])],
                DocumentPair::Both(id, id),
            ),
            Self::Created(b) => (
                vec![],
                vec![document(b, syntax[1])],
                DocumentPair::Created(id),
            ),
            Self::Deleted(a) => (
                vec![document(a, syntax[0])],
                vec![],
                DocumentPair::Deleted(id),
            ),
        };
        let options = DiffOptions {
            mode: if syntax.iter().all(Option::is_none) {
                MatchingMode::Lines
            } else {
                MatchingMode::Automatic
            },
            ..Default::default()
        };
        engine
            .prepare(
                Snapshot::new(before).expect("one loaded baseline"),
                Snapshot::new(after).expect("one loaded revision"),
                vec![(PairId(0), membership)],
                options,
            )
            .expect("pair membership matches the loaded snapshots")
    }
}

impl DocumentPair<SourceVersion> {
    /// Materialize absent sides only when comparing text.
    pub fn old(&self) -> &SourceVersion {
        self.side(SourceSide::Old).unwrap_or(&EMPTY)
    }

    pub fn new_side(&self) -> &SourceVersion {
        self.side(SourceSide::New).unwrap_or(&EMPTY)
    }

    pub fn display_only(&self) -> bool {
        [self.old(), self.new_side()]
            .into_iter()
            .any(|source| source.identity().representation == Representation::DisplayOnly)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LoadError {
    Invalid,
}

impl std::fmt::Display for LoadError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Invalid => formatter.write_str("invalid document membership"),
        }
    }
}

impl std::error::Error for LoadError {}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Ord, PartialOrd)]
pub struct DocumentId(pub u64);

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Ord, PartialOrd)]
pub struct PairId(pub u64);

#[derive(Clone)]
pub struct Document {
    pub(crate) language: Option<SyntaxLanguage>,
    pub(crate) source: SourceVersion,
}

impl Document {
    pub fn from_text(
        text: impl Into<String>,
        language: Option<SyntaxLanguage>,
    ) -> Result<Self, SourceError> {
        Ok(Self::from_source(
            SourceVersion::new(text.into().into_bytes(), Representation::Raw)?,
            language,
        ))
    }

    pub fn from_source(source: SourceVersion, language: Option<SyntaxLanguage>) -> Self {
        Self { language, source }
    }
}

#[derive(Clone)]
pub struct Snapshot {
    documents: Arc<BTreeMap<DocumentId, Document>>,
}

impl Snapshot {
    pub fn new(documents: Vec<(DocumentId, Document)>) -> Result<Self, LoadError> {
        let mut map = BTreeMap::new();
        for (id, document) in documents {
            if map.insert(id, document).is_some() {
                return Err(LoadError::Invalid);
            }
        }
        Ok(Self {
            documents: Arc::new(map),
        })
    }

    pub(crate) fn documents(&self) -> &BTreeMap<DocumentId, Document> {
        &self.documents
    }

    pub(crate) fn load(&self, id: DocumentId) -> Result<SourceVersion, LoadError> {
        self.documents
            .get(&id)
            .map(|document| document.source.clone())
            .ok_or(LoadError::Invalid)
    }
}
