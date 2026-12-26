use super::{
    ComparisonError, Diff,
    state::{ComparisonContext, ComparisonState, Decisions, HunkDecision},
};
use crate::{
    cache::AnalysisHandle,
    declaration_change::DeclarationPartition,
    engine::{DiffMatcher, EngineError},
    intraline::{IntralinePolicy, IntralineResult, Replacement},
    matching,
    raw::{PartitionError, RawDiff, compute_hunks, compute_partitioned_hunks},
    relationships,
    source::{DocumentPair, PairId},
};
use forge_syntax::{
    profile::Outcome,
    source::SourceVersion,
    syntax::SyntaxError,
    workers::{WorkBudget, WorkStop},
};
use std::{collections::BTreeMap, sync::Arc};

mod expressions;

pub(crate) fn exact(
    source: DocumentPair<&SourceVersion>,
    matcher: DiffMatcher,
    budget: &WorkBudget,
) -> Result<RawDiff, EngineError> {
    let measurement = budget.profile().measure("comparison.exact");
    let stop = |reason| match reason {
        WorkStop::Cancelled => EngineError::Cancelled,
        WorkStop::Deadline => EngineError::Deadline,
    };
    budget.check().map_err(stop)?;
    let source = source.map(Clone::clone);
    let empty_side = source.old().bytes().is_empty() || source.new_side().bytes().is_empty();
    let partition = match matcher {
        DiffMatcher::Lines => None,
        DiffMatcher::Syntax { .. } if empty_side => None,
        DiffMatcher::Syntax { old, new } => DeclarationPartition::for_sources(&old, &new, budget)
            .map_err(|error| match error {
            SyntaxError::Cancelled => EngineError::Cancelled,
            SyntaxError::Deadline => EngineError::Deadline,
            _ => EngineError::WorkerFailed,
        })?,
    };
    budget.check().map_err(stop)?;
    let raw = match partition {
        Some(partition) => {
            compute_partitioned_hunks(source, &partition, budget).map_err(|error| match error {
                PartitionError::Source(error) => EngineError::Partition(error),
                PartitionError::Stopped(reason) => stop(reason),
            })?
        }
        None => compute_hunks(source),
    };
    budget.check().map_err(stop)?;
    measurement.finish(
        Outcome::Completed,
        raw.hunks().len(),
        raw.retained_source_bytes(),
    );
    Ok(raw)
}

pub(crate) fn analyze(
    context: &ComparisonContext<'_>,
    raw: AnalysisHandle,
) -> Result<Diff, ComparisonError> {
    context.check()?;
    let old_len = raw.source().old().bytes().len();
    let new_len = raw.source().new_side().bytes().len();
    if old_len == 0 || new_len == 0 {
        use forge_syntax::source::SourceSide::{New, Old};
        let decisions = Decisions {
            languages: context
                .syntax
                .map(|root| root.map(|source| source.language())),
            hunks: raw
                .hunks()
                .iter()
                .map(|_| HunkDecision::default())
                .collect(),
            ..Default::default()
        };
        let mut state = ComparisonState {
            affected: super::affected::AffectedRegions::default(),
            raw,
            decisions,
            paired_units: Vec::new(),
            unresolved: Vec::new(),
            displaced: Vec::new(),
            spans: Vec::new(),
            relationships: Vec::new(),
        };
        if old_len > 0 {
            let point = context.pair.side(New).map(|_| context.location(New, 0..0));
            state.spans.push(super::Span::Removed(
                context.location(Old, 0..old_len),
                point,
            ));
        } else if new_len > 0 {
            state
                .spans
                .push(super::Span::Added(context.location(New, 0..new_len)));
        } else if matches!(context.pair, DocumentPair::Both(_, _)) {
            state.spans.push(super::Span::Retained(
                context.location(Old, 0..0),
                context.location(New, 0..0),
            ));
        }
        return finish(context, state);
    }
    let affected = super::affected::identify(context, &raw)?;
    let decisions = Decisions {
        languages: context
            .syntax
            .map(|root| root.map(|source| source.language())),
        hunks: raw
            .hunks()
            .iter()
            .map(|_| HunkDecision::default())
            .collect(),
        ..Default::default()
    };
    let mut state = ComparisonState {
        affected,
        raw,
        decisions,
        paired_units: Vec::new(),
        unresolved: Vec::new(),
        displaced: Vec::new(),
        spans: Vec::new(),
        relationships: Vec::new(),
    };
    if !state.affected.gaps.is_empty() {
        let profile = context.budget.profile();
        let _metrics = matching::metrics::collect(&profile);
        matching::structural::run(context, &mut state)?;
        matching::line::run(context, &mut state)?;
        matching::token::run(context, &mut state)?;
        expressions::resolve(context, &mut state)?;
        relationships::resolve(context, &mut state)?;
        expressions::retained::resolve(context, &mut state)?;
    } else if matches!(context.pair, DocumentPair::Both(_, _)) {
        use forge_syntax::source::SourceSide::{New, Old};
        state.spans.push(super::Span::Retained(
            context.location(Old, 0..state.raw.source().old().bytes().len()),
            context.location(New, 0..state.raw.source().new_side().bytes().len()),
        ));
    }
    finish(context, state)
}

pub(crate) fn resolve_snapshot(
    diff: &mut Diff,
    budget: &WorkBudget,
) -> Result<(), ComparisonError> {
    relationships::cross_document(diff, budget)
}

pub(crate) fn fragments(before: &[&str], after: &[&str], policy: IntralinePolicy) -> Replacement {
    match matching::line::align(before, after, policy) {
        Ok(pairs) => crate::intraline::emphasized_pairs(policy, None, before, after, pairs),
        Err(reason) => Replacement {
            removal: Vec::new(),
            pairs: Vec::new(),
            emphasis: IntralineResult::LineStyle(reason),
        },
    }
}

fn finish(
    context: &ComparisonContext<'_>,
    mut state: ComparisonState,
) -> Result<Diff, ComparisonError> {
    context.check()?;
    let shared_cost = state
        .decisions
        .hunks
        .iter()
        .filter(|h| h.displaced)
        .flat_map(|h| h.structural.iter().chain(&h.renamed))
        .flatten()
        .map(|row| row.spans.len() + row.inline.as_ref().map_or(0, Vec::len))
        .max()
        .unwrap_or_default();
    for hunk in state.decisions.hunks.iter_mut().filter(|h| h.displaced) {
        hunk.shared_cost = shared_cost;
    }
    let id = PairId(0);
    Ok(Diff {
        files: Arc::new(BTreeMap::from([(id, state.raw)])),
        membership: Arc::new(BTreeMap::from([(id, context.pair)])),
        rows: Arc::new(BTreeMap::from([(id, Arc::new(state.decisions))])),
        relationships: state.relationships.into(),
        spans: state.spans.into(),
    })
}
