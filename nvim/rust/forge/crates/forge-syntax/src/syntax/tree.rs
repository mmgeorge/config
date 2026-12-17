use once_cell::sync::OnceCell;
use std::ops::ControlFlow;
use std::sync::Arc;
use tree_sitter::{ParseOptions, Parser, Range, Tree};

use crate::source::{SourceIdentity, SourceVersion};
use crate::workers::WorkBudget;

use super::service::stop_error;
use super::{SyntaxError, SyntaxLanguage};

/// Immutable full-document parse and its successful projections.
pub struct ParsedSource {
    pub(super) projections: Arc<super::projections::Projections>,
    source: SourceVersion,
    language: SyntaxLanguage,
    pub(super) tree: Tree,
    pub(super) protected: OnceCell<Vec<std::ops::Range<usize>>>,
    pub(super) layout: OnceCell<Arc<super::declaration::LayoutTokenMap>>,
    pub(super) projection: super::evidence::Evidence,
    pub(super) facts: super::evidence::Evidence,
    pub(super) imports: super::evidence::Evidence,
    pub(super) repair: OnceCell<Option<Arc<ParsedSource>>>,
    pub(super) line: Vec<usize>,
    pub(super) signatures: OnceCell<Arc<[super::SourceDeclaration]>>,
    pub(super) declaration: OnceCell<Arc<[super::SourceDeclaration]>>,
    pub(super) outline: OnceCell<Arc<super::SourceOutline>>,
    pub(super) call_graph: OnceCell<Arc<super::call_graph::CallGraph>>,
    pub(super) call_modules: OnceCell<Arc<[String]>>,
    pub(super) highlights: OnceCell<Arc<super::highlight::Highlights>>,
}

impl ParsedSource {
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
        usage.outlines += usize::from(self.outline.get().is_some());
        usage.call_graphs += usize::from(self.call_graph.get().is_some());
        usage.call_modules += usize::from(self.call_modules.get().is_some());
        usage.highlights += usize::from(self.highlights.get().is_some());
        usage.signatures += usize::from(self.signatures.get().is_some());
        usage.declarations += usize::from(self.declaration.get().is_some());
        usage.layouts += usize::from(self.layout.get().is_some());
        usage.protected_ranges += usize::from(self.protected.get().is_some());
        self.projections.account(usage);
        if let Some(highlights) = self.highlights.get() {
            usage.injected_trees += highlights.tree.len().saturating_sub(1);
            usage.captures += highlights.capture.len();
        }
        usage.declaration_indexes += usize::from(self.projections.index.get().is_some());
        usage.evidence_sets += [&self.facts, &self.imports, &self.projection]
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
        projections: Arc::default(),
        projection: Default::default(),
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
        call_graph: OnceCell::new(),
        call_modules: OnceCell::new(),
        highlights: OnceCell::new(),
    }
}

/// Parse a full document or the included ranges of one embedded language.
pub(super) fn parse_tree(
    source: &SourceVersion,
    language: SyntaxLanguage,
    included: &[Range],
    budget: &WorkBudget,
) -> Result<Tree, SyntaxError> {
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
    Ok(tree)
}

/// Supply observed versions and the current worker budget to nested transformations.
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
    parse(source, language, &WorkBudget::new(0, None)).map(Arc::new)
}

pub(super) fn budget() -> WorkBudget {
    INPUTS
        .try_with(|provider| provider.budget())
        .unwrap_or_else(|_| WorkBudget::new(0, None))
}
