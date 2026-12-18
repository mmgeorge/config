//! Canonical local facts can be reused by unrelated snapshots. Only assembled
//! results know the caller's pair ids or the other candidates in scope.
use std::collections::BTreeMap;
use std::sync::Arc;

use forge_syntax::profile::{Outcome, Profile};
use forge_syntax::source::{SourceIdentity, SourceSide, SourceVersion};
use forge_syntax::syntax::SyntaxLanguage;
use forge_syntax::workers::{WorkBudget, WorkPriority};

use super::{Comparison, ComparisonError, Diff, DiffOptions, MatchingScope, Relationship, Span, pipeline};
use crate::cache::AnalysisStore;
use crate::engine::{DiffRequest, EngineError};
use crate::source::{DocumentId, DocumentPair, PairId};

pub(crate) type Sources = (PairId, DocumentPair, DocumentPair<SourceVersion>, [Option<SyntaxLanguage>; 2]);
type Member = (PairId, DocumentPair, Option<SourceIdentity>, Option<SourceIdentity>);

pub(crate) struct ComparisonStore {
    // The budget owner also owns both LRU tables, so raw and derived entries
    // compete under one lock, including when several engines share the store.
    pub(crate) budget: Arc<AnalysisStore>,
}

#[derive(Clone, Eq, PartialEq, Hash)]
pub(crate) struct ComparisonKey {
    pub(crate) options: DiffOptions,
    pub(crate) members: Vec<Member>,
    pub(crate) languages: Vec<Option<SyntaxLanguage>>,
}

pub(crate) async fn acquire(
    request: &Comparison,
    sources: Vec<Sources>,
    priority: WorkPriority,
    profile: &Profile,
) -> Result<Diff, ComparisonError> {
    let mut locals = Vec::with_capacity(sources.len());
    let mut keys = ComparisonKey {
        options: request.options,
        members: Vec::with_capacity(sources.len()),
        languages: Vec::with_capacity(sources.len() * 2),
    };
    let options = DiffOptions { scope: MatchingScope::Document, ..request.options };
    for (id, pair, source, languages) in &sources {
        let identity = profile.measure("comparison.identity");
        let old = source.side(SourceSide::Old).map(SourceVersion::identity);
        let new = source.side(SourceSide::New).map(SourceVersion::identity);
        identity.finish(Outcome::Completed, usize::from(old.is_some()) + usize::from(new.is_some()),
            source.old().bytes().len() + source.new_side().bytes().len());
        keys.members.push((*id, *pair, old, new));
        keys.languages.extend(languages);
    }
    let canonical = matches!(&keys.members[..], [(PairId(0), pair, _, _)] if *pair == pair.map(|_| DocumentId(0)));
    if !canonical && let Some(diff) = request.engine.cached(&keys)? {
        profile.measure("comparison.cache").finish(Outcome::Hit, keys.members.len(), 0);
        let mut roots = request.roots.lock().expect("comparison roots poisoned");
        roots.extend(diff.files.iter().map(|(&id, handle)| (id, handle.roots())));
        return Ok((*diff).clone());
    }
    for ((id, pair, source, languages), &(_, _, old, new)) in sources.into_iter().zip(&keys.members) {
        let key = ComparisonKey {
            options,
            members: vec![(PairId(0), pair.map(|_| DocumentId(0)), old, new)],
            languages: languages.to_vec(),
        };
        let prior = request.roots.lock().expect("comparison roots poisoned").get(&id).cloned();
        if let Some(prior) = prior && source.old().identity().content_hash != source.new_side().identity().content_hash {
            for (index, side) in [SourceSide::Old, SourceSide::New].into_iter().enumerate() {
                if let (Some(root), Some(version)) = (prior[index].upgrade(), source.side(side))
                    && Some(root.language()) == languages[index]
                    && root.source_identity() != version.identity()
                    && root.source_identity().representation == version.identity().representation
                {
                    request.engine.refresh_root(root, version, priority).await?;
                }
            }
        }
        let diff = request.engine.schedule(
            Arc::new(key),
            DiffRequest::Local(source),
            priority,
            request.retention,
            profile,
        ).await?;
        request.roots.lock().expect("comparison roots poisoned")
            .insert(id, diff.files[&PairId(0)].roots());
        locals.push(diff);
    }
    if canonical {
        return Ok((*locals.pop().unwrap()).clone());
    }
    if locals.is_empty() {
        return Ok(Diff::default());
    }
    let result = request.engine.schedule(
        Arc::new(keys), DiffRequest::Overlay(locals.into()), priority, request.retention, profile,
    ).await?;
    Ok((*result).clone())
}

pub(crate) fn assemble(
    key: &ComparisonKey,
    locals: &[Arc<Diff>],
    budget: &WorkBudget,
) -> Result<Diff, EngineError> {
    let mut files = BTreeMap::new();
    let mut membership = BTreeMap::new();
    let mut rows = BTreeMap::new();
    let mut locations = Vec::new();
    let mut matches = Vec::new();
    let mut spans = Vec::new();
    let mut relationships = Vec::new();
    for (&(id, pair, _, _), local) in key.members.iter().zip(locals) {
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
            super::Location { document, ..location.clone() }
        };
        let offset = locations.len();
        let parent = matches.len();
        locations.extend(local.locations.iter().map(bind));
        for item in local.matches.iter() {
            matches.push(super::Correspondence {
                before: offset + item.before.start..offset + item.before.end,
                after: offset + item.after.start..offset + item.after.end,
                kind: item.kind,
                subtree_end: parent + item.subtree_end,
            });
        }
        spans.extend(local.spans.iter().map(|span| match span {
            Span::Added(a) => Span::Added(bind(a)),
            Span::Removed(a, b) => Span::Removed(bind(a), b.as_ref().map(bind)),
            Span::Retained(a, b) => Span::Retained(bind(a), bind(b)),
        }));
        relationships.extend(local.relationships.iter().map(|link| match link {
            Relationship::Move(a, b) => Relationship::Move(bind(a), bind(b)),
            Relationship::Rename(a, b, references) => Relationship::Rename(bind(a), bind(b),
                references.iter().map(|(a,b)| (bind(a), bind(b))).collect()),
            Relationship::Extraction(a, b, c) => Relationship::Extraction(bind(a), bind(b), bind(c)),
        }));
    }
    let mut result = Diff {
        files: Arc::new(files), membership: Arc::new(membership), rows: Arc::new(rows),
        locations: locations.into(), matches: matches.into(), spans: spans.into(),
        relationships: relationships.into(),
    };
    if key.options.scope == MatchingScope::Snapshot && locals.len() > 1 {
        pipeline::resolve_snapshot(&mut result, budget)?;
    }
    Ok(result)
}
