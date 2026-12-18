//! Immutable inputs. Document keys are scoped to one side of a snapshot.
use std::collections::BTreeMap;
use std::future::Future;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::{Arc, LazyLock};

use forge_syntax::source::{Representation, SourceError, SourceIdentity, SourceSide, SourceVersion};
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

    pub fn map<U>(self, mut map: impl FnMut(T) -> U) -> DocumentPair<U> {
        match self {
            Self::Both(old, new) => DocumentPair::Both(map(old), map(new)),
            Self::Created(new) => DocumentPair::Created(map(new)),
            Self::Deleted(old) => DocumentPair::Deleted(map(old)),
        }
    }
}

use crate::{comparison::{Comparison, DiffOptions, MatchingMode}, engine::DiffEngine};
use forge_syntax::syntax::HighlightedSource;

impl DocumentPair<SourceVersion> {
    /// Consume verified sources for exact-only actions with no semantic allocation.
    pub fn exact(self) -> crate::RawDiff {
        crate::raw::compute_hunks(self)
    }

    /// Prepare a single captured pair. Only matching syntax may supply a grammar hint.
    pub fn prepare(self, engine: &Arc<DiffEngine>, syntax: [Option<&HighlightedSource>; 2]) -> Comparison {
        let id = DocumentId(0);
        let document = |source: SourceVersion, parsed: Option<&HighlightedSource>| {
            let language = parsed.filter(|root| root.source_identity() == source.identity())
                .map(|root| root.language());
            (id, Document::from_source(source, language))
        };
        let (before, after, membership) = match self {
            Self::Both(a, b) => (vec![document(a, syntax[0])], vec![document(b, syntax[1])], DocumentPair::Both(id, id)),
            Self::Created(b) => (vec![], vec![document(b, syntax[1])], DocumentPair::Created(id)),
            Self::Deleted(a) => (vec![document(a, syntax[0])], vec![], DocumentPair::Deleted(id)),
        };
        let options = DiffOptions {
            mode: if syntax.iter().all(Option::is_none) { MatchingMode::Lines } else { MatchingMode::Automatic },
            ..Default::default()
        };
        engine.prepare(
            Snapshot::new(before, None).expect("one loaded baseline"),
            Snapshot::new(after, None).expect("one loaded revision"),
            vec![(PairId(0), membership)],
            options,
        ).expect("pair membership matches the loaded snapshots")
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
        [self.old(), self.new_side()].into_iter()
            .any(|source| source.identity().representation == Representation::DisplayOnly)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum LoadError {
    Invalid,
    Stale,
    Unavailable(String),
}

impl std::fmt::Display for LoadError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Invalid => formatter.write_str("invalid document membership or missing reader"),
            Self::Stale => formatter.write_str("document changed since snapshot capture"),
            Self::Unavailable(reason) => formatter.write_str(reason),
        }
    }
}

impl std::error::Error for LoadError {}

#[derive(Clone)]
pub(crate) enum Content {
    Loaded(SourceVersion),
    Deferred(Option<SourceIdentity>),
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Ord, PartialOrd)]
pub struct DocumentId(pub u64);

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Ord, PartialOrd)]
pub struct PairId(pub u64);

/// A reader must pin the requested revision or report a stale snapshot.
pub trait DocumentProvider: Send + Sync {
    fn load(&self, id: DocumentId)
        -> Pin<Box<dyn Future<Output = Result<SourceVersion, LoadError>> + Send + '_>>;
}

#[derive(Clone)]
pub struct Document {
    pub language: Option<SyntaxLanguage>,
    pub path: Option<Arc<PathBuf>>,
    content: Content,
}

impl Document {
    pub fn from_text(text: impl Into<String>, language: Option<SyntaxLanguage>) -> Result<Self, SourceError> {
        Ok(Self::from_source(SourceVersion::new(text.into().into_bytes(), Representation::Raw)?, language))
    }

    pub fn from_source(source: SourceVersion, language: Option<SyntaxLanguage>) -> Self {
        Self { language, path: None, content: Content::Loaded(source) }
    }

    pub fn deferred(identity: Option<SourceIdentity>, language: Option<SyntaxLanguage>) -> Self {
        Self { language, path: None, content: Content::Deferred(identity) }
    }

    pub(crate) fn loaded(&self) -> Result<&SourceVersion, LoadError> {
        match &self.content {
            Content::Loaded(source) => Ok(source),
            Content::Deferred(_) => Err(LoadError::Invalid),
        }
    }
}

#[derive(Clone)]
pub struct Snapshot {
    documents: Arc<BTreeMap<DocumentId, Document>>,
    provider: Option<Arc<dyn DocumentProvider>>,
}

impl Snapshot {
    pub fn new(documents: Vec<(DocumentId, Document)>, provider: Option<Arc<dyn DocumentProvider>>) -> Result<Self, LoadError> {
        let mut map = BTreeMap::new();
        for (id, document) in documents {
            if (provider.is_none() && matches!(document.content, Content::Deferred(_)))
                || map.insert(id, document).is_some()
            {
                return Err(LoadError::Invalid);
            }
        }
        Ok(Self { documents: Arc::new(map), provider })
    }

    pub fn documents(&self) -> &BTreeMap<DocumentId, Document> {
        &self.documents
    }

    pub(crate) async fn load(&self, id: DocumentId) -> Result<SourceVersion, LoadError> {
        let document = self.documents.get(&id).ok_or(LoadError::Invalid)?;
        match &document.content {
            Content::Loaded(source) => Ok(source.clone()),
            Content::Deferred(expected) => {
                let source = self.provider.as_ref().ok_or(LoadError::Invalid)?.load(id).await?;
                if expected.is_some_and(|identity| identity != source.identity()) {
                    return Err(LoadError::Stale);
                }
                Ok(source)
            }
        }
    }
}
