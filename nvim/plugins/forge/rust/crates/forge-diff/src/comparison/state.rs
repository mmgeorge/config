use super::{ComparisonError, Location, Relationship, Span};
use crate::{
    cache::AnalysisHandle,
    intraline::{LineComparison, Replacement},
    source::DocumentPair,
};
use forge_syntax::{
    source::SourceSide,
    syntax::ParsedSource,
    workers::{WorkBudget, WorkStop},
};
use std::{collections::BTreeMap, ops::Range};

#[derive(Default)]
pub(crate) struct Decisions {
    pub(crate) hunks: Vec<HunkDecision>,
    pub(crate) extractions: Vec<crate::extraction::Extraction>,
    pub languages: [Option<forge_syntax::syntax::SyntaxLanguage>; 2],
    pub(crate) declarations: Vec<(SourceSide, Range<usize>, Range<usize>)>,
    pub(crate) comments: BTreeMap<usize, LineComparison>,
}

#[derive(Default)]
pub(crate) struct HunkDecision {
    pub(crate) displaced: bool,
    pub(crate) shared_cost: usize,
    pub(crate) renamed: Option<Vec<LineComparison>>,
    pub(crate) structural: Option<Vec<LineComparison>>,
    pub(crate) replacement: Option<Replacement>,
}

/// Unclaimed row offsets relative to the original edit.
pub(crate) struct LineGap {
    pub(crate) hunk: usize,
    pub(crate) old: Range<usize>,
    pub(crate) new: Range<usize>,
    pub(crate) pairs: Vec<crate::line_matching::LinePair>,
}

pub(crate) struct ComparisonState {
    pub(crate) affected: super::affected::AffectedRegions,
    pub(crate) raw: AnalysisHandle,
    /// Same-name units that stayed in order, whose hunks can be refined by token.
    pub(crate) paired_units: Vec<(Range<usize>, Range<usize>)>,
    pub(crate) unresolved: Vec<LineGap>,
    pub(crate) displaced: Vec<(Location, Location)>,
    pub(crate) spans: Vec<Span>,
    pub(crate) relationships: Vec<Relationship>,
    pub(crate) decisions: Decisions,
}

pub struct ComparisonContext<'a> {
    pub(crate) engine: Option<&'a crate::engine::DiffEngine>,
    pub container: Option<forge_syntax::syntax::normalized::Text>,
    pub(crate) syntax: [Option<&'a ParsedSource>; 2],
    pub(crate) budget: &'a WorkBudget,
    pub(crate) options: super::DiffOptions,
    pub(crate) pair: DocumentPair,
}

impl ComparisonContext<'_> {
    pub fn check(&self) -> Result<(), ComparisonError> {
        self.budget.check().map_err(stop)
    }

    pub(crate) fn roots(&self) -> Option<[&ParsedSource; 2]> {
        let [Some(left), Some(right)] = self.syntax else {
            return None;
        };
        (self.options.mode == super::MatchingMode::Automatic && left.language() == right.language())
            .then_some([left, right])
    }

    pub(crate) fn location(&self, side: SourceSide, bytes: Range<usize>) -> Location {
        let document = match (self.pair, side) {
            (DocumentPair::Both(id, _), SourceSide::Old)
            | (DocumentPair::Both(_, id), SourceSide::New)
            | (DocumentPair::Created(id) | DocumentPair::Deleted(id), _) => id,
        };
        Location {
            side,
            document,
            bytes,
        }
    }
}

pub fn stop(reason: WorkStop) -> ComparisonError {
    use crate::engine::EngineError;
    ComparisonError::Analysis(match reason {
        WorkStop::Cancelled => EngineError::Cancelled,
        WorkStop::Deadline => EngineError::Deadline,
    })
}
