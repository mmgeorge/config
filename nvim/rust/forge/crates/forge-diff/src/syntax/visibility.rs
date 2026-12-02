use std::collections::{HashMap, HashSet};

use tree_sitter::{Node, Parser};

use super::declaration::{DeclarationOverview, declaration_surrogate};
use super::extract::{DeclarationFacts, attached_row};
use super::imports::ImportSet;
use super::{ConfigurationFormat, LanguageCapability, LanguageSpec, SyntaxError, SyntaxLanguage};

/// Independent declaration review filters. The default shows all declarations.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct DeclarationFilter {
    pub public_only: bool,
    pub show_imports: bool,
    pub show_tests: bool,
}

impl DeclarationFilter {
    /// Include all categories when resolving a reference outside the current view.
    pub const ALL: Self = Self {
        public_only: false,
        show_imports: true,
        show_tests: true,
    };

    /// Enumerate filter combinations in their cache index order.
    pub fn modes() -> [Self; 8] {
        std::array::from_fn(|index| Self {
            public_only: index & 1 != 0,
            show_imports: index & 2 != 0,
            show_tests: index & 4 != 0,
        })
    }

    /// Locate this filter's result in a cache of all combinations.
    pub fn index(self) -> usize {
        usize::from(self.public_only)
            | (usize::from(self.show_imports) << 1)
            | (usize::from(self.show_tests) << 2)
    }
}

/// Classifies formatted declaration rows without changing saved declaration coordinates.
#[derive(Clone)]
pub struct DeclarationVisibility {
    /// Row admission flags in the original formatted declaration document.
    pub rows: Vec<bool>,
    /// Display replacements for containers whose members are all hidden.
    pub replacement: HashMap<usize, String>,
}

impl DeclarationVisibility {
    /// Select exact source rows using the retained syntax tree.
    /// Unsupported languages and malformed regions retain their complete source rows.
    pub fn from_source(syntax: &super::SyntaxHandle, public_only: bool) -> Self {
        let text = syntax.source().text();
        let language = syntax.language();
        let Some(tree) = syntax.0.tree.first() else {
            return Self {
                rows: vec![true; text.lines().count()],
                replacement: HashMap::new(),
            };
        };
        if !public_only || !language.supports(LanguageCapability::Declarations) {
            return Self {
                rows: vec![true; text.lines().count()],
                replacement: HashMap::new(),
            };
        }
        let root = tree.root_node();
        let mut visibility = Visibility::new(root, text, text, language, true);
        visibility.group(root, Scope::Top);
        Self {
            rows: visibility.rows,
            replacement: HashMap::new(),
        }
    }

    /// Select inspection rows and abbreviate trait implementations without changing stored declarations.
    ///
    /// Public-only inspection includes public declarations and their attached documentation.
    ///
    /// Rust includes explicit public visibility, including crate and parent scopes.
    /// Trait members and enum variants inherit
    /// their owner's visibility. TypeScript exports expose members except private and
    /// protected members. Lua exposes nonlocal bindings and the returned table.
    pub fn analyze_modes(path: &str, text: &str) -> Result<[Self; 8], SyntaxError> {
        if ConfigurationFormat::for_path(path).is_some() {
            DeclarationOverview::parse(path, text)?;
            return Ok(std::array::from_fn(|_| Self {
                rows: vec![true; text.lines().count()],
                replacement: HashMap::new(),
            }));
        }
        let language = DeclarationOverview::language(path)
            .ok_or_else(|| SyntaxError::Language(path.into()))?;
        let surrogate = declaration_surrogate(language, text)?;
        let mut parser = Parser::new();
        parser
            .set_language(&language.grammar())
            .map_err(|error| SyntaxError::Query(error.to_string()))?;
        let tree = parser
            .parse(&surrogate, None)
            .ok_or_else(|| SyntaxError::Query("visibility parsing was cancelled".into()))?;
        if tree.root_node().has_error() {
            return Err(SyntaxError::Query(
                "invalid declaration visibility syntax".into(),
            ));
        }
        let root = tree.root_node();
        let mut visibility = Visibility::new(root, &surrogate, text, language, false);
        Ok(DeclarationFilter::modes()
            .map(|filter| Self::inspection(path, text, root, filter, &mut visibility)))
    }

    fn inspection(
        path: &str,
        text: &str,
        root: Node<'_>,
        filter: DeclarationFilter,
        visibility: &mut Visibility<'_>,
    ) -> Self {
        visibility.rows.fill(!filter.public_only);
        visibility.replacement.clear();
        if filter.public_only {
            visibility.group(root, Scope::Top);
        }
        if !filter.show_tests && visibility.file_is_test(path, root) {
            visibility.rows.fill(false);
        } else if filter != DeclarationFilter::ALL {
            visibility.filter_items(root, filter);
        }
        let lines: Vec<_> = text.lines().collect();
        let mut preceding = false;
        let mut before = Vec::with_capacity(lines.len());
        for (row, line) in lines.iter().enumerate() {
            before.push(preceding);
            if !line.trim().is_empty() {
                preceding |= visibility.rows[row];
            }
        }
        let mut following = false;
        for (row, line) in lines.iter().enumerate().rev() {
            if line.trim().is_empty() {
                visibility.rows[row] |= before[row] && following;
            } else {
                following |= visibility.rows[row];
            }
        }
        visibility.elide_trait_implementations(root);
        Self {
            rows: visibility.rows.clone(),
            replacement: std::mem::take(&mut visibility.replacement),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Scope {
    Top,
    Explicit,
    Inherited,
    Tuple,
}

struct Visibility<'tree> {
    source: bool,
    text: &'tree str,
    rows: Vec<bool>,
    facts: DeclarationFacts<'static, 'tree>,
    imports: HashSet<usize>,
    types: HashMap<&'tree str, bool>,
    replacement: HashMap<usize, String>,
    lines: Vec<&'tree str>,
    spec: &'static LanguageSpec,
}

impl<'tree> Visibility<'tree> {
    fn new(
        root: Node<'tree>,
        text: &'tree str,
        display: &'tree str,
        language: SyntaxLanguage,
        source: bool,
    ) -> Self {
        let spec = LanguageSpec::of(language).expect("a declaration grammar has a language spec");
        let facts = DeclarationFacts::read(root, text, language);
        let imports = ImportSet::extract(root, text, language)
            .statement
            .into_iter()
            .filter(|entry| !entry.export)
            .map(|entry| entry.node.id())
            .collect();
        let mut declared_types = facts
            .node
            .values()
            .filter(|entry| entry.flag("inspection.owner_type"))
            .filter_map(|entry| {
                let name = entry.name()?;
                Some((name, entry.flag("inspection.visible")))
            })
            .collect::<Vec<_>>();
        declared_types.sort_unstable_by_key(|(name, _)| name.start_byte());
        let types = declared_types
            .into_iter()
            .map(|(name, visible)| (&text[name.byte_range()], visible))
            .collect();
        Self {
            source,
            text,
            rows: vec![false; display.lines().count()],
            facts,
            imports,
            types,
            replacement: HashMap::new(),
            lines: display.lines().collect(),
            spec,
        }
    }

    fn filter_items(&mut self, node: Node<'_>, filter: DeclarationFilter) {
        let mut test = false;
        let mut cursor = node.walk();
        for child in node.named_children(&mut cursor) {
            if let Some(facts) = self
                .facts
                .node
                .get(&child.id())
                .filter(|entry| entry.flag("trivia"))
            {
                test |= facts.flag("inspection.test");
                continue;
            }
            let tested = std::mem::take(&mut test);
            let show = if tested && !filter.show_tests {
                Some(false)
            } else if self.imports.contains(&child.id()) {
                Some(
                    filter.show_imports
                        && (node.parent().is_none()
                            || self.rows.get(node.start_position().row) == Some(&true)),
                )
            } else {
                None
            };
            if let Some(show) = show {
                self.mark(child, show);
            } else {
                self.filter_items(child, filter);
            }
        }
    }

    fn file_is_test(&self, path: &str, root: Node<'_>) -> bool {
        self.spec
            .test_path_component
            .as_ref()
            .is_some_and(|component| path.split('/').any(|part| part == component))
            || root.named_children(&mut root.walk()).any(|child| {
                self.facts
                    .node
                    .get(&child.id())
                    .is_some_and(|facts| facts.flag("inspection.file_test"))
            })
    }

    fn elide_trait_implementations(&mut self, root: Node<'_>) {
        let mut cursor = root.walk();
        for node in root.named_children(&mut cursor) {
            if let Some(body) = self.facts.node.get(&node.id()).and_then(|facts| {
                facts.capture("inspection.trait")?;
                facts.capture("inspection.body")
            }) {
                let opening = body.start_position().row;
                let closing = body.end_position().row;
                if opening < closing && closing < self.rows.len() && self.rows[opening] {
                    self.rows[opening + 1..closing].fill(false);
                    self.collapse(opening, closing);
                }
            } else {
                self.elide_trait_implementations(node);
            }
        }
    }

    fn mark(&mut self, node: Node<'_>, visible: bool) {
        let start = attached_row(node, self.text, self.spec);
        let end = node.end_position();
        let boundary = (end.row + usize::from(end.column > 0)).min(self.rows.len());
        if start < boundary {
            self.rows[start..boundary].fill(visible);
        }
    }

    fn group(&mut self, owner: Node<'_>, scope: Scope) -> bool {
        let mut cursor = owner.walk();
        let mut any = false;
        for node in owner.named_children(&mut cursor) {
            any |= self.item(node, scope);
        }
        any
    }

    fn container(
        &mut self,
        node: Node<'_>,
        body: Node<'_>,
        scope: Scope,
        allow_empty: bool,
        collapse_empty: bool,
    ) -> bool {
        let any = self.group(body, scope);
        if !any && !allow_empty {
            return false;
        }
        let opening = body.start_position().row;
        let closing = body.end_position().row;
        let start = attached_row(node, self.text, self.spec);
        let boundary = (opening + 1).min(self.rows.len());
        if start < boundary {
            self.rows[start..boundary].fill(true);
        }
        if let Some(row) = self.rows.get_mut(closing) {
            *row = true;
        }
        if !any && collapse_empty && opening != closing && closing < self.rows.len() {
            self.collapse(opening, closing);
        }
        any || allow_empty
    }

    fn collapse(&mut self, opening: usize, closing: usize) {
        self.replacement.insert(
            opening,
            format!(
                "{}{}",
                self.lines[opening].trim_end(),
                self.lines[closing].trim_start()
            ),
        );
        self.replacement.insert(closing, String::new());
    }

    fn item(&mut self, node: Node<'_>, scope: Scope) -> bool {
        let facts = self.facts.node.get(&node.id());
        let flag = |key| facts.is_some_and(|entry| entry.flag(key));
        let capture = |key| facts.and_then(|entry| entry.capture(key));
        if flag("trivia") {
            return false;
        }
        if scope == Scope::Tuple {
            let public = flag("inspection.visible");
            if public {
                self.mark(node, true);
            }
            return public;
        }
        if self.source && (node.has_error() || !flag("inspection.known")) {
            self.mark(node, true);
            return true;
        }
        if let Some(wrapped) = capture("inspection.wrapper") {
            return self.item(wrapped, Scope::Inherited);
        }
        if let Some(owner) = capture("inspection.type") {
            let hidden_owner = [Some(owner), capture("inspection.trait")]
                .into_iter()
                .flatten()
                .any(|name| {
                    let text = self.text[name.byte_range()]
                        .split('<')
                        .next()
                        .unwrap_or_default();
                    self.types.get(text.trim()) == Some(&false)
                });
            if hidden_owner {
                return false;
            }
        } else {
            let exported = self
                .facts
                .inspection_bindings
                .get(&node.id())
                .is_some_and(|names| {
                    names
                        .iter()
                        .any(|name| self.facts.inspection_exports.contains(name))
                });
            let public = exported
                || !flag("inspection.restricted")
                    && (scope == Scope::Inherited
                        || flag("inspection.visible")
                        || flag("entry") && scope == Scope::Top
                        || self.spec.inspection_public_by_default);
            if !public {
                return false;
            }
        }
        if let Some(body) =
            capture("inspection.body").filter(|_| !(self.source && flag("inspection.source_whole")))
        {
            let member_scope = match facts.and_then(|entry| entry.property("inspection.members")) {
                _ if capture("inspection.trait").is_some() => Scope::Inherited,
                Some("inherit") => Scope::Inherited,
                Some("tuple") => Scope::Tuple,
                _ => Scope::Explicit,
            };
            return self.container(
                node,
                body,
                member_scope,
                !flag("inspection.require_members"),
                flag("inspection.collapse_empty"),
            );
        }
        self.mark(node, true);
        true
    }
}
