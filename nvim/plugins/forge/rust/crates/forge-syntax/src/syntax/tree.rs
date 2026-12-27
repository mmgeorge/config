use once_cell::sync::OnceCell;
use std::collections::HashMap;
use std::ops::{ControlFlow, Range};
use std::sync::Arc;
use tree_sitter::{InputEdit, Node, ParseOptions, Parser, Point, QueryCursor, Range as NativeRange, StreamingIterator, Tree};

use crate::profile::Outcome;

use crate::source::{SourceIdentity, SourceVersion};
use crate::workers::WorkBudget;

use super::service::stop_error;
use super::diff::StatementPair;
use super::language::LanguageQueries;
use super::{
    DiffUnit, ExtractionCandidate, LanguageCapability, LanguageSpec,
    SourceDeclaration, SourceOutline, SourceSymbol, SyntaxError, SyntaxLanguage, delimiters_only,
};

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
    /// Get the named declarations of this snapshot in source order, except implementation
    /// blocks and modules.
    ///
    /// Unlike [`super::DeclarationOverview::review_symbols`], this reads real source with bodies, so a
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
        self.extract_list(true, &budget()).cloned()
    }

    fn extract_list(
        &self,
        signatures: bool,
        budget: &WorkBudget,
    ) -> Result<&Arc<[SourceDeclaration]>, SyntaxError> {
        budget.check().map_err(stop_error)?;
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
            budget.check().map_err(stop_error)?;
            Ok::<_, SyntaxError>(declarations.into())
        })?;
        budget.check().map_err(stop_error)?;
        Ok(entries)
    }

    /// Locate declaration and import rows without language-specific rendering rules.
    /// Malformed declarations retain ordinary diff rows without disabling valid siblings.
    pub fn outline(&self) -> Arc<SourceOutline> {
        self.outline
            .get_or_init(|| Arc::new(super::outline::build_outline(self)))
            .clone()
    }

    /// Simple arguments supplied to an extracted helper, keyed by parameter
    /// rather than by the order in which inputs occurred in the old body.
    pub fn extraction_inputs<'a>(
        &'a self,
        helper: &DiffUnit<'_>,
        invocation: &DiffUnit<'_>,
    ) -> Option<HashMap<&'a str, &'a str>> {
        let text = self.source().text();
        let parameters = self
            .extraction_node(helper)?
            .child_by_field_name("parameters")?;
        let site = self.extraction_node(invocation)?;
        let query = LanguageQueries::of(self.language()).get(LanguageCapability::Extractions)?;
        let mut cursor = QueryCursor::new();
        let mut matches = cursor.matches(&query.query, site, text.as_bytes());
        while let Some(found) = matches.next() {
            let capture = |name| {
                found
                    .captures()
                    .iter()
                    .find(|c| query.query.capture_names()[c.index as usize] == name)
                    .map(|c| c.node)
            };
            if !capture("call.name").is_some_and(|name| &text[name.byte_range()] == helper.subject)
            {
                continue;
            }
            let mut inputs = HashMap::new();
            if let Some(call) = capture("call") {
                if invocation.initializer_call.as_deref()? != [helper.subject] {
                    return None;
                }
                let arguments = call.child_by_field_name("arguments")?;
                if parameters.named_child_count() != arguments.named_child_count() {
                    return None;
                }
                for i in 0..arguments.named_child_count() {
                    let argument = arguments.named_child(i as u32)?;
                    let parameter = parameters.named_child(i as u32)?;
                    let key = parameter
                        .child_by_field_name("pattern")
                        .unwrap_or(parameter);
                    if argument.kind() != "identifier"
                        || key.kind() != "identifier"
                        || inputs
                            .insert(&text[key.byte_range()], &text[argument.byte_range()])
                            .is_some()
                    {
                        return None;
                    }
                }
            } else if capture("call.component") == Some(site) {
                // Only direct, fully specified props. Spreads, aliases and
                // default values need more than a spelling substitution.
                if !helper.subject.starts_with(char::is_uppercase)
                    || parameters.named_child_count() != 1
                {
                    return None;
                }
                let pattern = parameters.named_child(0)?.child_by_field_name("pattern")?;
                if pattern.kind() != "object_pattern" {
                    return None;
                }
                let mut children = site.walk();
                for property in site.named_children(&mut children).skip(1) {
                    if property.kind() != "jsx_attribute" || property.named_child_count() != 2 {
                        return None;
                    }
                    let key = property.named_child(0)?;
                    let value = property.named_child(1)?;
                    let argument = value.named_child(0)?;
                    if value.kind() != "jsx_expression"
                        || value.named_child_count() != 1
                        || argument.kind() != "identifier"
                        || inputs
                            .insert(&text[key.byte_range()], &text[argument.byte_range()])
                            .is_some()
                    {
                        return None;
                    }
                }
                let mut fields = pattern.walk();
                if inputs.len() != pattern.named_child_count()
                    || !pattern.named_children(&mut fields).all(|field| {
                        field.kind() == "shorthand_property_identifier_pattern"
                            && inputs.contains_key(&text[field.byte_range()])
                    })
                {
                    return None;
                }
            } else {
                continue;
            }
            return Some(inputs);
        }
        None
    }

    /// An unterminated final expression supplies a block's value. A final
    /// expression statement in a statement block does not.
    pub fn is_tail_expression(&self, unit: &DiffUnit<'_>) -> bool {
        self.extraction_node(unit).is_some_and(|node| {
            node.parent().is_some_and(|parent| parent.kind() == "block")
                && node.next_named_sibling().is_none()
                && node.kind() != "expression_statement"
        })
    }

    /// Return the smallest named syntax node containing both matched leaves.
    /// A shared prefix of a larger expression is insufficient evidence.
    pub fn enclosing_expression(
        &self,
        row: usize,
        columns: Range<usize>,
    ) -> Option<(u16, Range<usize>)> {
        let offset = *self.line.get(row)?;
        let node = self
            .root_node()
            .named_descendant_for_byte_range(offset + columns.start, offset + columns.end)?;
        if node.start_position().row != row || node.end_position().row != row || node.has_error() {
            return None;
        }
        Some((
            node.kind_id(),
            node.start_position().column..node.end_position().column,
        ))
    }

    /// Only complete comments and whitespace can accompany a linked insertion.
    pub fn only_comments(&self, lines: Range<usize>) -> bool {
        let Some(&start) = self.line.get(lines.start) else {
            return lines.is_empty();
        };
        let text = self.source().text();
        let end = self.line.get(lines.end).copied().unwrap_or(text.len());
        let mut rest = &text[start..end];
        while !rest.trim_start().is_empty() {
            let next = end - rest.trim_start().len();
            let Some(node) = self
                .root_node()
                .named_descendant_for_byte_range(next, next + 1)
            else {
                return false;
            };
            if !matches!(node.kind(), "comment" | "line_comment" | "block_comment")
                || node.start_byte() != next
                || node.end_byte() > end
            {
                return false;
            }
            rest = &text[node.end_byte()..end];
        }
        true
    }

    /// Ambiguous bindings, overloads and calls on unknown receivers stay ordinary edits.
    pub fn extraction_candidates<'a>(&'a self, after: &'a Self) -> Vec<ExtractionCandidate<'a>> {
        if self.language() != after.language() {
            return Vec::new();
        }
        super::extraction::candidates(self, after)
    }

    fn extraction_node(&self, unit: &DiffUnit<'_>) -> Option<Node<'_>> {
        let first = unit.tokens.first()?;
        let last = unit.tokens.last()?;
        let start = self.line.get(first.row)?.checked_add(first.columns.start)?;
        let end = self.line.get(last.row)?.checked_add(last.columns.end)?;
        let node = self
            .root_node()
            .named_descendant_for_byte_range(start, end)?;
        (node.byte_range() == (start..end) && !node.has_error()).then_some(node)
    }

    fn callable_at(&self, row: usize) -> Option<&SourceDeclaration> {
        let declarations = self.declaration_slice();
        let first = declarations.partition_point(|entry| entry.range_start_line <= row);
        let mut candidates = declarations[first..]
            .iter()
            .take_while(|entry| entry.range_start_line == row + 1)
            .filter(|entry| entry.callable && entry.syntax_valid);
        let entry = candidates.next()?;
        candidates.next().is_none().then_some(entry)
    }

    /// Get the name and final signature row of an unambiguous multiline callable starting here.
    pub fn callable_signature_tail(&self, row: usize) -> Option<(&str, usize)> {
        let entry = self.callable_at(row)?;
        let body = entry.body_bytes.as_ref()?;
        let last = self.line.partition_point(|offset| *offset <= body.start) - 1;
        (last > row).then_some((entry.name.as_str(), last))
    }

    /// Locate a named field's value starting on the same row as its key.
    pub fn field_value_start(&self, row: usize) -> Option<(usize, u16, usize)> {
        let line = self.source_row(row)?;
        let start = self.line[row] + line.len() - line.trim_start().len();
        let mut node = self
            .root_node()
            .descendant_for_byte_range(start, start + 1)?;
        while node.start_byte() == start {
            if let Some(value) = node.child_by_field_name("value")
                && let Some(key) = node
                    .child_by_field_name("key")
                    .or_else(|| node.child_by_field_name("field"))
                && key.start_byte() == start
                && value.start_position().row == row
                && self
                    .source()
                    .text()
                    .get(key.end_byte()..value.start_byte())?
                    .trim()
                    == ":"
                && !value.has_error()
                && !value.is_missing()
            {
                return Some((
                    value.start_position().column,
                    value.kind_id(),
                    value.end_position().row,
                ));
            }
            node = node.parent()?;
        }
        None
    }

    /// Find a value of the specified syntax kind at the first token of a bare row.
    pub fn bare_value_end(&self, row: usize, kind: u16) -> Option<usize> {
        let line = self.source_row(row)?;
        let start = self.line[row] + line.len() - line.trim_start().len();
        let mut node = self
            .root_node()
            .descendant_for_byte_range(start, start + 1)?;
        while node.start_byte() == start {
            if node.kind_id() == kind && !node.has_error() {
                return Some(node.end_position().row);
            }
            node = node.parent()?;
        }
        None
    }

    /// Identify a line whose leading whitespace is outside its first syntax token.
    pub fn unindented_code(&self, row: usize) -> Option<&str> {
        if !self.outline().indentation_trivia {
            return None;
        }
        let line = self.source_row(row)?;
        let code = line.trim_start_matches([' ', '\t']);
        if code.is_empty() {
            return None;
        }
        let start = self.line[row] + line.len() - code.len();
        let token = self
            .root_node()
            .descendant_for_byte_range(start, start + 1)?;
        (token.start_byte() == start && !token.is_error() && !token.has_error()).then_some(code)
    }

    /// Get the row extent and opening indentation of a standalone multiline comment.
    pub fn block_comment_layout(&self, row: usize) -> Option<(Range<usize>, &str)> {
        let line = self.source_row(row)?;
        let offset = self.line[row] + line.len() - line.trim_start_matches([' ', '\t']).len();
        let mut node = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        while !matches!(node.kind(), "comment" | "line_comment" | "block_comment") {
            node = node.parent()?;
        }
        let start = node.start_position();
        let end = node.end_position();
        if start.row == end.row || end.column == 0 || node.has_error() {
            return None;
        }
        let indent = self.source_row(start.row)?.get(..start.column)?;
        let tail = self.source_row(end.row)?.get(end.column..)?;
        (indent.trim_matches([' ', '\t']).is_empty() && tail.trim().is_empty())
            .then_some((start.row..end.row + 1, indent))
    }

    /// Byte columns of the wording in a standalone, single-line comment.
    pub fn comment_body(&self, row: usize) -> Option<Range<usize>> {
        let line = self.source_row(row)?;
        let text = line.trim();
        let prefix = if text.starts_with("///") || text.starts_with("/**") {
            3
        } else if text.starts_with("//") || text.starts_with("/*") {
            2
        } else {
            return None;
        };
        let column = line.len() - line.trim_start().len();
        let start = self.line[row] + column;
        let end = start + text.len();
        let node = self.root_node().descendant_for_byte_range(start, end)?;
        if !matches!(node.kind(), "comment" | "line_comment" | "block_comment")
            || node.start_byte() != start
            || node.has_error()
            || !self
                .source()
                .text()
                .get(end..node.end_byte())?
                .trim()
                .is_empty()
        {
            return None;
        }
        let body = if text.starts_with("/*") {
            text.strip_suffix("*/")?
        } else {
            text
        };
        let content = body.get(prefix..)?;
        let first = column + prefix + content.len() - content.trim_start().len();
        Some(first..first + content.trim().len())
    }

    /// Find contiguous standalone comment siblings at the owner's indentation.
    pub(super) fn leading_comments(&self, node: Node<'_>) -> Range<usize> {
        let owner = node.start_position();
        let mut start = owner.row;
        let Some(indent) = self
            .source_row(start)
            .and_then(|line| line.get(..owner.column))
        else {
            return start..start;
        };
        if !indent.trim().is_empty() {
            return start..start;
        }
        let mut previous = node.prev_sibling();
        while let Some(comment) = previous {
            let first = comment.start_position();
            let last = comment.end_position();
            if !matches!(comment.kind(), "comment" | "line_comment" | "block_comment")
                || comment.has_error()
                || last.row + usize::from(last.column != 0) != start
                || self
                    .source_row(first.row)
                    .and_then(|line| line.get(..first.column))
                    != Some(indent)
                || last.column != 0
                    && !self.source().text()[comment.end_byte()..]
                        .split('\n')
                        .next()
                        .is_some_and(|tail| tail.trim().is_empty())
            {
                break;
            }
            start = first.row;
            previous = comment.prev_sibling();
        }
        start..owner.row
    }

    /// Align siblings before line matching so a blank line cannot split a
    /// replacement. Never search another function for a missing sibling.
    pub fn statement_pairs(
        &self,
        after: &Self,
        budget: &WorkBudget,
    ) -> Result<Vec<StatementPair>, SyntaxError> {
        if self.language() != after.language() {
            return Ok(Vec::new());
        }
        if !self
            .language()
            .supports(LanguageCapability::Declarations)
        {
            return super::normalized::anchors::pairs(self, after, budget);
        }
        let mut pairs = Vec::new();
        super::diff::visit_pairs(self, after, budget, |a, b, unchanged| {
            if !unchanged
                && (a.kind().ends_with("_statement")
                    || a.kind().ends_with("_declaration")
                        && a.child_by_field_name("body").is_none())
                && let (Some(old), Some(new)) = (self.statement_lines(a), after.statement_lines(b))
            {
                pairs.push(StatementPair { old, new });
            }
        })?;
        Ok(pairs)
    }

    /// Pair unique, unchanged methods inside corresponding class bodies.
    /// Include the full attached comment so a documentation edit stays visible.
    pub fn unchanged_methods(
        &self,
        after: &Self,
    ) -> Result<Vec<StatementPair>, SyntaxError> {
        let mut pairs = Vec::new();
        let outline = self.outline();
        if outline.movable_methods.is_empty() {
            return Ok(pairs);
        }
        super::diff::visit_pairs(self, after, &budget(), |a, b, unchanged| {
            if !unchanged || !outline.movable_methods.contains(&a.id()) {
                return;
            }
            let (Some(mut old), Some(mut new)) =
                (self.statement_lines(a), after.statement_lines(b))
            else {
                return;
            };
            old.start = self.leading_comments(a).start;
            new.start = after.leading_comments(b).start;
            if old.len() == new.len()
                && old
                    .clone()
                    .zip(new.clone())
                    .all(|(left, right)| self.source_row(left) == after.source_row(right))
            {
                pairs.push(StatementPair { old, new });
            }
        })?;
        Ok(pairs)
    }

    /// Match complete adjacent comments by their owners, even after reordering.
    /// The first line after each range belongs to the owner.
    pub fn comment_pairs(&self, after: &Self) -> Result<Vec<StatementPair>, SyntaxError> {
        let mut pairs = Vec::new();
        super::diff::visit_pairs(self, after, &budget(), |a, b, _| {
            if a.has_error() || b.has_error() {
                return;
            }
            let old = self.leading_comments(a);
            if old.is_empty() {
                return;
            }
            let new = after.leading_comments(b);
            if !new.is_empty() {
                pairs.push(StatementPair { old, new })
            }
        })?;
        Ok(pairs)
    }

    /// The innermost multiline construct owning a standalone delimiter.
    /// Include the opening column so a preserved prefix on that line does
    /// not count as preserved content inside the construct.
    pub fn delimiter_owner(&self, row: usize) -> Option<Range<(usize, usize)>> {
        let text = self.source_row(row)?;
        let trimmed = text.trim_start();
        if !trimmed.starts_with(['{', '}', '(', ')', '[', ']']) || !delimiters_only(trimmed) {
            return None;
        }
        let offset = self.line[row] + text.len() - trimmed.len();
        let leaf = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        let owner = leaf.parent()?;
        let start = owner.start_position();
        let end = owner.end_position();
        (!leaf.is_named()
            && !owner.has_error()
            && start.row < end.row
            && owner.named_child_count() > 0)
            .then_some((start.row, start.column)..(end.row, end.column))
    }

    /// Identify the outermost list closed on a delimiter row by its opener's row,
    /// grammar kind and source prefix. Bare openers do not identify a construct.
    pub fn closing_list_anchor(&self, row: usize) -> Option<(usize, u16, &str)> {
        let line = self.source_row(row)?;
        if !delimiters_only(line) {
            return None;
        }
        let column = line.rfind([')', ']', '}'])?;
        let offset = self.line[row] + column;
        let token = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        let owner = token.parent()?;
        let open = owner.child(0)?;
        if token.is_named()
            || open.is_named()
            || owner.has_error()
            || token.byte_range() != (offset..offset + 1)
            || owner.end_byte() != token.end_byte()
            || open.start_position().row >= row
            || !matches!(
                (open.kind(), token.kind()),
                ("(", ")") | ("[", "]") | ("{", "}")
            )
        {
            return None;
        }
        let end = open.end_position();
        let prefix = self.source_row(end.row)?.get(..end.column)?.trim_start();
        prefix
            .chars()
            .any(|c| c.is_alphanumeric() || c == '_')
            .then_some((end.row, owner.kind_id(), prefix))
    }

    /// Visit the opposite rows of multiline delimiter pairs on this source row.
    /// Only concrete anonymous tokens belonging to the same syntax node form a pair.
    pub fn delimiter_partners(&self, row: usize) -> impl Iterator<Item = usize> + '_ {
        self.source_row(row).into_iter().flat_map(move |text| {
            text.match_indices(['(', ')', '[', ']', '{', '}'])
                .filter_map(move |(column, _)| {
                    self.delimiter_partner(row, column)
                        .map(|p| p.0)
                        .filter(|&other| other != row)
                })
        })
    }

    /// Find the source position of the matching delimiter in the same syntax node.
    pub fn delimiter_partner(&self, row: usize, column: usize) -> Option<(usize, usize)> {
        self.source_row(row)?.as_bytes().get(column)?;
        let offset = self.line[row] + column;
        let token = self
            .root_node()
            .descendant_for_byte_range(offset, offset + 1)?;
        if token.is_named() || token.byte_range() != (offset..offset + 1) {
            return None;
        }
        let owner = token.parent()?;
        if owner.has_error() {
            return None;
        }
        let (mate, forward) = match token.kind() {
            "(" => (")", true),
            "[" => ("]", true),
            "{" => ("}", true),
            ")" => ("(", false),
            "]" => ("[", false),
            "}" => ("{", false),
            _ => return None,
        };
        fn sibling_of(node: Node<'_>, forward: bool) -> Option<Node<'_>> {
            if forward {
                node.next_sibling()
            } else {
                node.prev_sibling()
            }
        }
        let mut depth = 0;
        let mut sibling = sibling_of(token, forward);
        while let Some(node) = sibling {
            if !node.is_named() && !node.is_missing() {
                if node.kind() == token.kind() {
                    depth += 1;
                } else if node.kind() == mate {
                    if depth == 0 {
                        let point = node.start_position();
                        return Some((point.row, point.column));
                    }
                    depth -= 1;
                }
            }
            sibling = sibling_of(node, forward);
        }
        None
    }

    /// Find the actual opening token paired with the first closer on a punctuation-only row.
    pub fn matching_opener_line(&self, row: usize) -> Option<usize> {
        let line = self.source_row(row)?;
        let text = line.trim_start();
        if !text.starts_with(['}', ')', ']']) || !delimiters_only(text) {
            return None;
        }
        self.delimiter_partner(row, line.len() - text.len())
            .map(|p| p.0)
    }

    pub(super) fn statement_lines(&self, node: Node<'_>) -> Option<Range<usize>> {
        let first = node.start_position();
        let last = node.end_position();
        (!node.has_error()
            && self
                .source_row(first.row)?
                .get(..first.column)?
                .trim()
                .is_empty()
            && self
                .source_row(last.row)?
                .get(last.column..)?
                .trim()
                .is_empty())
        .then_some(first.row..last.row + 1)
    }

    /// Visit only complete nodes in the requested byte interval. Reject partial
    /// statements, recovery nodes and multiline literals rather than losing text.
    pub fn diff_units(&self, bytes: Range<usize>) -> Option<Vec<DiffUnit<'_>>> {
        super::diff::collect_diff_units(self, bytes, false)
    }

    /// Get the complete signature through its body opener, without consuming a body statement.
    pub fn signature_unit(&self, row: usize, limit: usize) -> Option<DiffUnit<'_>> {
        let declaration = self.callable_at(row)?;
        let start = *self.line.get(row)?;
        let body = declaration.body_bytes.as_ref()?.start;
        if body >= limit {
            return None;
        }
        let opener = self.root_node().descendant_for_byte_range(body, body + 1)?;
        if opener.is_named() || opener.is_missing() || opener.start_byte() != body {
            return None;
        }
        let end = opener.end_position();
        if !self
            .source_row(end.row)?
            .get(end.column..)?
            .trim()
            .is_empty()
        {
            return None;
        }
        let mut units = super::diff::collect_diff_units(self, start..opener.end_byte(), true)?;
        let unit = units.pop()?;
        (units.is_empty() && unit.subject == declaration.name).then_some(unit)
    }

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
    included: &[NativeRange],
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
    included: &[NativeRange],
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
    included: &[NativeRange],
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
