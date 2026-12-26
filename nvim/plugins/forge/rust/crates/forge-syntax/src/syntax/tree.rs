use once_cell::sync::OnceCell;
use std::ops::ControlFlow;
use std::sync::Arc;
use tree_sitter::{InputEdit, ParseOptions, Parser, Point, Range, Tree};

use crate::profile::Outcome;

use crate::source::{SourceIdentity, SourceVersion};
use crate::workers::WorkBudget;

use super::service::stop_error;
use super::{SyntaxError, SyntaxLanguage};

/// Immutable full-document parse and its cached declaration analysis.
pub struct ParsedSource {
    normalized: OnceCell<Arc<[super::normalized::Unit]>>,
    pub(super) references: OnceCell<Arc<[super::normalized::Reference]>>,
    pub(super) scopes: OnceCell<Box<[super::rename::ScopeRecord]>>,
    pub(super) declaration_cache: Arc<super::declaration_cache::DeclarationCache>,
    source: SourceVersion,
    language: SyntaxLanguage,
    pub(super) tree: Tree,
    pub(super) protected: OnceCell<Vec<std::ops::Range<usize>>>,
    pub(super) layout: OnceCell<Arc<super::declaration::LayoutTokenMap>>,
    pub(super) overview_facts: super::evidence::Evidence,
    pub(super) facts: super::evidence::Evidence,
    pub(super) imports: super::evidence::Evidence,
    pub(super) repair: OnceCell<Option<Arc<ParsedSource>>>,
    pub(super) line: Vec<usize>,
    pub(super) signatures: OnceCell<Arc<[super::SourceDeclaration]>>,
    pub(super) declaration: OnceCell<Arc<[super::SourceDeclaration]>>,
    pub(super) outline: OnceCell<Arc<super::SourceOutline>>,
    pub(super) highlights: OnceCell<Arc<super::highlight::Highlights>>,
    pub(super) scoped_highlights: OnceCell<Arc<super::highlight::ScopedHighlights>>,
    pub(super) scoped_context: OnceCell<Arc<super::highlight::ScopedHighlights>>,
}

impl ParsedSource {
    /// Includes both unexpected text and missing tokens inserted by parser recovery.
    pub fn has_errors(&self) -> bool {
        self.root_node().has_error()
    }

    /// Query semantic units once per successful full-document analysis.
    pub fn units(
        &self,
        budget: &WorkBudget,
    ) -> Result<Arc<[super::normalized::Unit]>, SyntaxError> {
        budget.check().map_err(stop_error)?;
        let timer = budget.profile.measure("syntax.cache.units");
        let mut status = if self.normalized.get().is_some() {
            Outcome::Hit
        } else {
            Outcome::Joined
        };
        let units = self.normalized.get_or_try_init(|| {
            status = Outcome::Completed;
            super::normalized::collect(self, budget)
        })?;
        budget.check().map_err(stop_error)?;
        timer.finish(status, units.len(), 0);
        Ok(Arc::clone(units))
    }

    /// Parse directly for a standalone caller without a runtime.
    pub fn standalone(
        source: SourceVersion,
        language: SyntaxLanguage,
        budget: &WorkBudget,
    ) -> Result<Arc<Self>, SyntaxError> {
        parse(source, language, budget).map(Arc::new)
    }

    pub(super) fn account(&self, usage: &mut super::SyntaxUsage) {
        usage.root_trees += 1;
        usage.normalized_units += self.normalized.get().map_or(0, |units| units.len());
        usage.references += self.references.get().map_or(0, |uses| uses.len());
        usage.outlines += usize::from(self.outline.get().is_some());
        usage.highlights += usize::from(self.highlights.get().is_some());
        usage.signatures += usize::from(self.signatures.get().is_some());
        usage.declarations += usize::from(self.declaration.get().is_some());
        usage.layouts += usize::from(self.layout.get().is_some());
        usage.protected_ranges += usize::from(self.protected.get().is_some());
        self.declaration_cache.account(usage);
        if let Some(highlights) = self.highlights.get() {
            usage.injected_trees += highlights.tree.len();
            usage.captures += highlights.capture.len();
        } else if let Some(scoped) = self.scoped_highlights.get() {
            let (trees, captures, windows) = scoped.account();
            usage.highlights += usize::from(windows > 0);
            usage.injected_trees += trees;
            usage.captures += captures;
        }
        usage.declaration_indexes += usize::from(self.declaration_cache.index.get().is_some());
        usage.evidence_sets += [&self.facts, &self.imports, &self.overview_facts]
            .into_iter()
            .filter(|slot| slot.ready())
            .count();
        if let Some(Some(repaired)) = self.repair.get() {
            repaired.account(usage);
            usage.root_trees -= 1;
            usage.repaired_trees += 1;
        }
    }

    pub(super) fn root_node(&self) -> tree_sitter::Node<'_> {
        self.tree.root_node()
    }

    /// Attach a private, position-restored tree to the original parser input.
    pub(super) fn repaired(&self, tree: Tree) -> Arc<Self> {
        Arc::new(from_tree(self.source.clone(), self.language, tree))
    }

    pub fn source_identity(&self) -> SourceIdentity {
        self.source.identity()
    }
    pub fn language(&self) -> SyntaxLanguage {
        self.language
    }
    pub fn source(&self) -> &SourceVersion {
        &self.source
    }

    /// Get one zero-based source row without its line terminator.
    pub fn source_row(&self, row: usize) -> Option<&str> {
        let start = *self.line.get(row)?;
        let text = self.source.text();
        if start >= text.len() {
            return None;
        }
        let end = self.line.get(row + 1).copied().unwrap_or(text.len());
        Some(text[start..end].trim_end_matches(['\n', '\r']))
    }
}

pub(super) fn parse(
    source: SourceVersion,
    language: SyntaxLanguage,
    budget: &WorkBudget,
) -> Result<ParsedSource, SyntaxError> {
    budget.check().map_err(stop_error)?;
    let tree = parse_tree(&source, language, &[], budget)?;
    let root = from_tree(source, language, tree);
    budget.check().map_err(stop_error)?;
    Ok(root)
}

fn from_tree(source: SourceVersion, language: SyntaxLanguage, tree: Tree) -> ParsedSource {
    let line = std::iter::once(0)
        .chain(
            source
                .bytes()
                .iter()
                .enumerate()
                .filter_map(|(index, byte)| (*byte == b'\n').then_some(index + 1)),
        )
        .collect();
    ParsedSource {
        normalized: OnceCell::new(),
        references: OnceCell::new(),
        scopes: OnceCell::new(),
        declaration_cache: Arc::default(),
        overview_facts: Default::default(),
        protected: OnceCell::new(),
        layout: OnceCell::new(),
        facts: Default::default(),
        imports: Default::default(),
        repair: OnceCell::new(),
        source,
        language,
        tree,
        line,
        signatures: OnceCell::new(),
        declaration: OnceCell::new(),
        outline: OnceCell::new(),
        highlights: OnceCell::new(),
        scoped_highlights: OnceCell::new(),
        scoped_context: OnceCell::new(),
    }
}

/// Parse a full document or the included ranges of one embedded language.
pub(super) fn parse_tree(
    source: &SourceVersion,
    language: SyntaxLanguage,
    included: &[Range],
    budget: &WorkBudget,
) -> Result<Tree, SyntaxError> {
    parse_native(source, language, included, None, budget)
}

/// Parse an embedded language while reusing a caller-owned Tree-sitter parser.
pub(super) fn parse_tree_with_parser(
    parser: &mut Parser,
    parser_language: &mut Option<SyntaxLanguage>,
    source: &SourceVersion,
    language: SyntaxLanguage,
    included: &[Range],
    budget: &WorkBudget,
) -> Result<Tree, SyntaxError> {
    let timer = budget.profile.measure("syntax.embedded");
    if *parser_language != Some(language) {
        parser
            .set_language(&language.grammar())
            .map_err(|error| SyntaxError::Language(error.to_string()))?;
        *parser_language = Some(language);
    }
    parser
        .set_included_ranges(included)
        .map_err(|error| SyntaxError::Language(error.to_string()))?;
    let mut progress = |_: &tree_sitter::ParseState| {
        if budget.check().is_ok() {
            ControlFlow::Continue(())
        } else {
            ControlFlow::Break(())
        }
    };
    let bytes = source.bytes();
    let tree = parser
        .parse_with_options(
            &mut |offset, _| bytes.get(offset..).unwrap_or_default(),
            None,
            Some(ParseOptions::new().progress_callback(&mut progress)),
        )
        .ok_or_else(|| {
            budget
                .check()
                .err()
                .map(stop_error)
                .unwrap_or(SyntaxError::WorkerFailed)
        })?;
    if budget.profile.enabled() {
        let bytes = included
            .iter()
            .map(|range| range.end_byte - range.start_byte)
            .sum();
        timer.finish(
            Outcome::Completed,
            tree.root_node().descendant_count(),
            bytes,
        );
    }
    Ok(tree)
}

/// Compute a single contiguous edit and apply it only to a private tree.
pub(super) fn reparse(
    previous: &ParsedSource,
    source: SourceVersion,
    budget: &WorkBudget,
) -> Result<ParsedSource, SyntaxError> {
    budget.check().map_err(stop_error)?;
    let timer = budget.profile.measure("syntax.edit");
    let before = previous.source().text();
    let after = source.text();
    let start = crate::source::common_prefix_bytes(before, after);
    budget.check().map_err(stop_error)?;
    let suffix = crate::source::common_suffix_bytes(&before[start..], &after[start..]);
    let end = before.len() - suffix;
    let new_end = after.len() - suffix;
    let point = |offset| {
        let row = previous.line.partition_point(|&line| line <= offset) - 1;
        Point::new(row, offset - previous.line[row])
    };
    let start_position = point(start);
    let inserted = &after[start..new_end];
    let new_end_position = match inserted.rfind('\n') {
        Some(last) => Point::new(
            start_position.row + inserted.bytes().filter(|&b| b == b'\n').count(),
            inserted.len() - last - 1,
        ),
        None => Point::new(start_position.row, start_position.column + inserted.len()),
    };
    let mut edited = previous.tree.clone();
    edited.edit(&InputEdit {
        start_byte: start,
        old_end_byte: end,
        new_end_byte: new_end,
        start_position,
        old_end_position: point(end),
        new_end_position,
    });
    timer.finish(Outcome::Completed, 1, end - start + inserted.len());
    budget.check().map_err(stop_error)?;
    let tree = parse_native(&source, previous.language, &[], Some(&edited), budget)?;
    budget.check().map_err(stop_error)?;
    Ok(from_tree(source, previous.language, tree))
}

fn parse_native(
    source: &SourceVersion,
    language: SyntaxLanguage,
    included: &[Range],
    previous: Option<&Tree>,
    budget: &WorkBudget,
) -> Result<Tree, SyntaxError> {
    let timer = budget.profile.measure(if previous.is_some() {
        "syntax.reparse"
    } else if included.is_empty() {
        "syntax.parse"
    } else {
        "syntax.embedded"
    });
    let mut parser = Parser::new();
    parser
        .set_language(&language.grammar())
        .map_err(|error| SyntaxError::Language(error.to_string()))?;
    parser
        .set_included_ranges(included)
        .map_err(|error| SyntaxError::Language(error.to_string()))?;
    let mut progress = |_: &tree_sitter::ParseState| {
        if budget.check().is_ok() {
            ControlFlow::Continue(())
        } else {
            ControlFlow::Break(())
        }
    };
    let bytes = source.bytes();
    let tree = parser
        .parse_with_options(
            &mut |offset, _| bytes.get(offset..).unwrap_or_default(),
            previous,
            Some(ParseOptions::new().progress_callback(&mut progress)),
        )
        .ok_or_else(|| {
            budget
                .check()
                .err()
                .map(stop_error)
                .unwrap_or(SyntaxError::WorkerFailed)
        })?;
    if budget.profile.enabled() {
        let bytes = if included.is_empty() {
            bytes.len()
        } else {
            included
                .iter()
                .map(|range| range.end_byte - range.start_byte)
                .sum()
        };
        timer.finish(
            if previous.is_some() {
                Outcome::Incremental
            } else {
                Outcome::Completed
            },
            tree.root_node().descendant_count(),
            bytes,
        );
    }
    Ok(tree)
}

/// Share source versions and the current worker budget to nested transformations.
pub trait SourceProvider: Send + Sync {
    /// Get the current worker's cancellation and deadline policy.
    fn budget(&self) -> WorkBudget;

    /// Acquire one immutable input without queueing another job.
    fn acquire(
        &self,
        language: SyntaxLanguage,
        text: &str,
    ) -> Result<Arc<ParsedSource>, SyntaxError>;
}

tokio::task_local! {
    pub static INPUTS: Arc<dyn SourceProvider>;
}

/// Resolve a newly discovered parser input in the active source view.
pub(super) fn acquire(
    language: SyntaxLanguage,
    text: &str,
) -> Result<Arc<ParsedSource>, SyntaxError> {
    if let Ok(provider) = INPUTS.try_with(Arc::clone) {
        return provider.acquire(language, text);
    }
    let source = SourceVersion::new(text.as_bytes().to_vec(), crate::source::Representation::Raw)
        .map_err(|error| SyntaxError::Language(error.to_string()))?;
    parse(source, language, &WorkBudget::new(None)).map(Arc::new)
}

pub(super) fn budget() -> WorkBudget {
    INPUTS
        .try_with(|provider| provider.budget())
        .unwrap_or_else(|_| WorkBudget::new(None))
}
