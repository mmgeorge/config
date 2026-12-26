use std::sync::Arc;

use super::{LanguageSpec, SourceDeclarationRole, SyntaxError};
use crate::workers::WorkBudget;

use super::{DeclarationCalls, DeclarationOverview, ParsedSource};

/// Names a declaration and its inclusive, one-based range in a plan signature document.
#[derive(Debug)]
pub struct ReviewSymbol {
    /// Qualified name, including the callable ordinal when signatures repeat.
    pub name: String,
    /// First attached documentation, attribute, or declaration row.
    pub start: usize,
    /// First row of the declaration itself.
    pub signature: usize,
    /// Last row of the declaration.
    pub end: usize,
}

impl DeclarationOverview {
    /// Get type and callable anchors in source order using the plan's declaration grammar.
    pub fn review_symbols(path: &str, overview: &str) -> Option<Vec<ReviewSymbol>> {
        if super::ConfigurationFormat::for_path(path).is_some() {
            return Some(Vec::new());
        }
        let language = Self::language(path)?;
        let source = super::declaration::declaration_surrogate(language, overview).ok()?;
        let tree = super::plan_surrogate::declaration_tree(language, &source).ok()?;
        let root = tree.root_node();
        if root.has_error() {
            return None;
        }
        let entries = tree.signatures().ok()?;
        let separator = LanguageSpec::of(language)?.path_separator.as_str();
        let mut symbols = Vec::new();
        for entry in entries
            .iter()
            .filter(|entry| entry.role.is_review_type() || entry.review)
        {
            let mut names = vec![entry.name.as_str()];
            let mut parent = entry.parent;
            while let Some(index) = parent {
                let entry = &entries[index];
                if entry.callable || entry.role.is_review_type() || entry.container {
                    names.push(entry.name.as_str());
                }
                parent = entry.parent;
            }
            names.reverse();
            symbols.push(ReviewSymbol {
                name: names.join(separator),
                start: entry.start_line,
                signature: entry.range_start_line,
                end: entry.end_line,
            });
        }
        for callable in DeclarationCalls::from_tree(&source, language, &tree).ok()? {
            symbols.push(ReviewSymbol {
                name: callable.owner,
                start: callable.heading_line as usize,
                signature: callable.line as usize,
                end: callable.end_line as usize,
            });
        }
        symbols.sort_by_key(|symbol| symbol.start);
        Some(symbols)
    }
}

/// Names a declaration in a complete source snapshot by the zero-based rows a review anchors to.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SourceSymbol {
    /// Name qualified by its enclosing declarations, with a `#N` ordinal when an earlier
    /// declaration already has that name.
    pub name: String,
    /// First row, including attached documentation and attributes.
    pub first: usize,
    /// Last row of the signature, before any body or initializer.
    pub signature_last: usize,
    /// Last row of the declaration.
    pub last: usize,
}

impl ParsedSource {
    /// Get the named declarations of this snapshot in source order, except implementation
    /// blocks and modules.
    ///
    /// Unlike [`DeclarationOverview::review_symbols`], this reads real source with bodies, so a
    /// declaration's rows cover its whole extent.
    pub fn symbols(&self) -> Vec<SourceSymbol> {
        let declarations = self.declarations();
        let Some(spec) = LanguageSpec::of(self.language()) else {
            return Vec::new();
        };
        let separator = spec.path_separator.as_str();
        let line = &self.line;
        let source = self.source().text();
        let mut repeats = std::collections::HashMap::<String, usize>::new();
        declarations
            .iter()
            // An implementation block or module only qualifies its members. Several blocks
            // share one name, so none of them is an anchor an author could name.
            .filter(|declaration| !declaration.container)
            .map(|declaration| {
                let mut names = vec![declaration.name.as_str()];
                let mut parent = declaration.parent;
                while let Some(index) = parent {
                    names.push(declarations[index].name.as_str());
                    parent = declarations[index].parent;
                }
                names.reverse();
                let mut name = names.join(separator);
                let repeat = repeats.entry(name.clone()).or_default();
                *repeat += 1;
                if *repeat > 1 {
                    name = format!("{name}#{repeat}");
                }
                let signature_end = source[..declaration.signature_bytes.end].trim_end().len();
                let first = declaration.start_line - 1;
                SourceSymbol {
                    name,
                    first,
                    signature_last: line
                        .partition_point(|start| *start < signature_end)
                        .saturating_sub(1)
                        .max(first),
                    last: declaration.end_line.max(declaration.start_line) - 1,
                }
            })
            .collect()
    }
}

/// Find the declaration an authored name refers to.
///
/// An exact qualified name wins when one declaration has it. Otherwise the name must equal the
/// final segment of exactly one declaration, ignoring a `#N` repeat ordinal.
pub fn resolve_symbol<'symbol, Symbol>(
    symbols: &'symbol [Symbol],
    name: &str,
    qualified: impl Fn(&Symbol) -> &str,
) -> Option<&'symbol Symbol> {
    let mut exact = symbols.iter().filter(|symbol| qualified(symbol) == name);
    if let Some(symbol) = exact.next() {
        return exact.next().is_none().then_some(symbol);
    }
    let mut matches = symbols.iter().filter(|symbol| {
        let short = qualified(symbol)
            .rsplit([':', '.'])
            .next()
            .unwrap_or_default();
        let short = short
            .rsplit_once('#')
            .filter(|(_, ordinal)| {
                !ordinal.is_empty() && ordinal.bytes().all(|byte| byte.is_ascii_digit())
            })
            .map_or(short, |(name, _)| name);
        short == name
    });
    let symbol = matches.next()?;
    matches.next().is_none().then_some(symbol)
}

impl SourceDeclarationRole {
    /// Identify types and interfaces that supply plan review anchors.
    fn is_review_type(self) -> bool {
        matches!(self, Self::Type | Self::Interface)
    }
}

/// One declaration in an exact source snapshot. Coordinates count Unicode code points from one.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SourceDeclaration {
    /// Initial fold state for a Semantic heading, absent for detail-only nodes.
    pub diff_fold_closed: Option<bool>,
    /// Query role used for structure and filtering.
    pub role: SourceDeclarationRole,
    /// Body extent used for declaration folds.
    pub(crate) body_bytes: Option<std::ops::Range<usize>>,
    /// Namespace that qualifies members without producing a review anchor.
    pub(crate) container: bool,
    /// Entry point visible even when its language has private defaults.
    pub entry: bool,
    /// Declaration gated by the language's test marker.
    pub(crate) test: bool,
    /// Include the declaration in review anchors in addition to the callable list.
    pub(crate) review: bool,
    /// Use normalized signature tokens as the declaration identity.
    pub(crate) signature_identity: bool,
    /// Fold a multiline body, initially closed when true.
    pub(crate) fold_closed: Option<bool>,
    /// Name of the declaration that controls visibility in the Public filter.
    pub(crate) visibility_of: Option<String>,
    /// A field whose parent binding makes it ineligible as an executable-body anchor.
    pub nested_binding: bool,
    /// Exact UTF-8 byte extent, including attached documentation and attributes.
    pub source_bytes: std::ops::Range<usize>,
    /// Signature bytes before the executable body or initializer.
    pub signature_bytes: std::ops::Range<usize>,
    /// Body or initializer bytes, including delimiters belonging to this declaration.
    pub detail_bytes: std::ops::Range<usize>,
    /// Native syntax identifies a function or a binding whose value is a function.
    pub callable: bool,
    /// False when parser recovery leaves malformed or missing syntax in this declaration.
    pub syntax_valid: bool,
    pub name: String,
    pub kind: String,
    pub signature: String,
    pub visibility: String,
    pub line: usize,
    pub column: usize,
    pub start_line: usize,
    pub end_line: usize,
    pub range_start_line: usize,
    pub range_start_column: usize,
    pub range_end_line: usize,
    pub range_end_column: usize,
    pub parent: Option<usize>,
    pub depth: usize,
}

impl ParsedSource {
    /// Get the cached declaration list for the complete source snapshot.
    pub fn declarations(&self) -> Arc<[SourceDeclaration]> {
        self.declarations_with_budget(&WorkBudget::new(None))
            .expect("unbounded declaration extraction cannot be stopped")
    }

    pub(super) fn declaration_slice(&self) -> &[SourceDeclaration] {
        self.declaration.get().unwrap_or_else(|| {
            self.extract_list(false, &WorkBudget::new(None))
                .expect("unbounded declaration extraction cannot be stopped")
        })
    }

    /// Extract declarations under the current worker budget and publish only complete results.
    pub fn declarations_with_budget(
        &self,
        budget: &WorkBudget,
    ) -> Result<Arc<[SourceDeclaration]>, SyntaxError> {
        let timer = budget.profile.measure("syntax.declarations");
        let hit = self.declaration.get().is_some();
        let declarations = self.extract_list(false, budget)?;
        use crate::profile::Outcome;
        timer.finish(
            if hit {
                Outcome::Hit
            } else {
                Outcome::Completed
            },
            declarations.len(),
            0,
        );
        Ok(Arc::clone(declarations))
    }

    /// Include the plan-only patterns without changing the source declaration list.
    pub(super) fn signatures(&self) -> Result<Arc<[SourceDeclaration]>, SyntaxError> {
        self.extract_list(true, &super::tree::budget()).cloned()
    }

    fn extract_list(
        &self,
        signatures: bool,
        budget: &WorkBudget,
    ) -> Result<&Arc<[SourceDeclaration]>, SyntaxError> {
        budget.check().map_err(super::service::stop_error)?;
        let slot = if signatures {
            &self.signatures
        } else {
            &self.declaration
        };
        let entries = slot.get_or_try_init(|| {
            let declarations = super::extract::extract_declarations(
                self,
                self.source().text(),
                self.language(),
                &self.line,
                signatures,
                budget,
            )?;
            budget.check().map_err(super::service::stop_error)?;
            Ok::<_, SyntaxError>(declarations.into())
        })?;
        budget.check().map_err(super::service::stop_error)?;
        Ok(entries)
    }
}
