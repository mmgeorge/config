//! Canonical local facts can be reused by unrelated snapshots. Only assembled
//! results know the caller's pair ids or the other candidates in scope.
use std::collections::BTreeMap;
use std::sync::Arc;

use forge_syntax::profile::{Outcome, Profile};
use forge_syntax::source::{SourceIdentity, SourceSide, SourceVersion};
use forge_syntax::syntax::SyntaxLanguage;
use forge_syntax::workers::{WorkBudget, WorkPriority};

use super::{
    Comparison, ComparisonError, Diff, MatchingMode, MatchingScope, Relationship, Span, pipeline,
};
use crate::engine::EngineError;
use crate::source::{Document, DocumentId, DocumentPair, PairId};

type Sources<'a> = (PairId, DocumentPair, DocumentPair<&'a Document>);

/// Distinguish raw-only results from local decisions and snapshot coordinates.
#[derive(Clone, Eq, PartialEq, Hash)]
enum Identity {
    Exact(DocumentPair<SourceIdentity>),
    Local(LocalKey),
    Overlay(Arc<Overlay>),
}

/// Identity shared by active jobs and retained comparisons.
#[derive(Clone, Eq, PartialEq, Hash)]
pub struct ComparisonKey(Identity);

impl ComparisonKey {
    /// Overlay results own coordinates while sharing the local decisions.
    pub(crate) fn is_overlay(&self) -> bool {
        matches!(self.0, Identity::Overlay(_))
    }

    /// Identify one exact comparison independently of interpretation.
    pub(crate) fn exact(source: &DocumentPair<SourceVersion>) -> Self {
        Self(Identity::Exact(source.as_ref().map(SourceVersion::identity)))
    }

    /// Identify a comparison by the sources and capabilities used for local matching.
    pub(crate) fn local(
        source: &DocumentPair<SourceVersion>,
        languages: [Option<SyntaxLanguage>; 2],
        mode: MatchingMode,
    ) -> Self {
        Self(Identity::Local(LocalKey {
            source: source.as_ref().map(SourceVersion::identity),
            languages,
            mode,
        }))
    }
}

#[derive(Clone, Copy, Eq, PartialEq, Hash)]
struct LocalKey {
    source: DocumentPair<SourceIdentity>,
    languages: [Option<SyntaxLanguage>; 2],
    mode: MatchingMode,
}

impl LocalKey {
    fn new(request: &Comparison, documents: DocumentPair<&Document>, profile: &Profile) -> Self {
        let identity = profile.measure("comparison.identity");
        let source = documents.map(|document| document.source.identity());
        let languages = [SourceSide::Old, SourceSide::New]
            .map(|side| documents.side(side).and_then(|document| document.language));
        identity.finish(
            Outcome::Completed,
            if matches!(documents, DocumentPair::Both(..)) { 2 } else { 1 },
            documents.bytes(),
        );
        Self {
            source,
            languages,
            mode: request.options.mode,
        }
    }

    async fn schedule(
        self,
        request: &Comparison,
        documents: DocumentPair<&Document>,
        priority: WorkPriority,
        profile: &Profile,
    ) -> Result<Arc<Diff>, EngineError> {
        let source = documents.map(|document| document.source.clone());
        request
            .engine
            .schedule(
                ComparisonKey(Identity::Local(self)),
                priority,
                request.retention,
                profile,
                move |engine, budget| engine.compare_local(source, self.languages, self.mode, budget),
            )
            .await
    }
}

#[derive(Clone, Eq, PartialEq, Hash)]
struct Overlay {
    scope: MatchingScope,
    members: Vec<(PairId, DocumentPair, LocalKey)>,
}

/// Schedule the canonical comparison directly for a loaded pair.
pub(super) async fn local(
    request: &Comparison,
    documents: DocumentPair<&Document>,
    priority: WorkPriority,
    profile: &Profile,
) -> Result<Arc<Diff>, EngineError> {
    LocalKey::new(request, documents, profile)
        .schedule(request, documents, priority, profile)
        .await
}

/// Reuse local comparisons and bind their coordinates to the requested snapshot.
pub(super) async fn acquire(
    request: &Comparison,
    sources: Vec<Sources<'_>>,
    priority: WorkPriority,
    profile: &Profile,
) -> Result<Diff, ComparisonError> {
    if sources.is_empty() {
        return Ok(Diff::default());
    }
    if let [(PairId(0), pair, documents)] = sources.as_slice()
        && *pair == pair.map(|_| DocumentId(0))
    {
        return Ok((*local(request, *documents, priority, profile).await?).clone());
    }
    let overlay = Arc::new(Overlay {
        scope: request.options.scope,
        members: sources
            .iter()
            .map(|&(id, pair, documents)| (id, pair, LocalKey::new(request, documents, profile)))
            .collect(),
    });
    let key = ComparisonKey(Identity::Overlay(overlay.clone()));
    if let Some(diff) = request.engine.cached(&key)? {
        profile
            .measure("comparison.cache")
            .finish(Outcome::Hit, overlay.members.len(), 0);
        return Ok((*diff).clone());
    }
    let mut locals = Vec::with_capacity(sources.len());
    for ((_, _, documents), (_, _, local)) in sources.into_iter().zip(&overlay.members) {
        locals.push(local.schedule(request, documents, priority, profile).await?);
    }
    let locals: Arc<[_]> = locals.into();
    let result = request
        .engine
        .schedule(
            key,
            priority,
            request.retention,
            profile,
            move |_, budget| assemble(&overlay, &locals, budget),
        )
        .await?;
    Ok((*result).clone())
}

fn assemble(
    key: &Overlay,
    locals: &[Arc<Diff>],
    budget: &WorkBudget,
) -> Result<Diff, EngineError> {
    let mut files = BTreeMap::new();
    let mut membership = BTreeMap::new();
    let mut rows = BTreeMap::new();
    let mut spans = Vec::new();
    let mut relationships = Vec::new();
    for (&(id, pair, _), local) in key.members.iter().zip(locals) {
        budget.check().map_err(super::state::stop)?;
        let canonical = PairId(0);
        files.insert(id, local.files[&canonical].clone());
        membership.insert(id, pair);
        rows.insert(id, local.rows[&canonical].clone());
        let bind = |location: &super::Location| {
            let document = match pair {
                DocumentPair::Both(before, after) => match location.side {
                    SourceSide::Old => before,
                    SourceSide::New => after,
                },
                DocumentPair::Deleted(id) | DocumentPair::Created(id) => id,
            };
            super::Location {
                document,
                ..location.clone()
            }
        };
        spans.extend(local.spans.iter().map(|span| match span {
            Span::Added(a) => Span::Added(bind(a)),
            Span::Removed(a, b) => Span::Removed(bind(a), b.as_ref().map(bind)),
            Span::Retained(a, b) => Span::Retained(bind(a), bind(b)),
        }));
        relationships.extend(local.relationships.iter().map(|link| match link {
            Relationship::Move(a, b) => Relationship::Move(bind(a), bind(b)),
            Relationship::Rename(a, b) => Relationship::Rename(bind(a), bind(b)),
            Relationship::Extraction(a, b, c) => {
                Relationship::Extraction(bind(a), bind(b), bind(c))
            }
        }));
    }
    let mut result = Diff {
        files: Arc::new(files),
        membership: Arc::new(membership),
        rows: Arc::new(rows),
        spans: spans.into(),
        relationships: relationships.into(),
    };
    if key.scope == MatchingScope::Snapshot && locals.len() > 1 {
        pipeline::resolve_snapshot(&mut result, budget)?;
    }
    Ok(result)
}
