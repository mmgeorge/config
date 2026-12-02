use std::collections::{HashMap, HashSet};
use std::ops::{ControlFlow, Range};

use tree_sitter::{Node, QueryCursor, QueryCursorOptions, StreamingIterator};

use crate::workers::WorkBudget;

use super::language::LanguageQueries;
use super::query::CompiledQuery;
use super::service::stop_error;
use super::{LanguageCapability, LanguageSpec, SourceDeclaration, SyntaxError, SyntaxLanguage};

/// Describe a declaration's structural role independently of its grammar's node kind.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SourceDeclarationRole {
    /// Function.
    Function,
    /// Method.
    Method,
    /// Nominal or aliased type.
    Type,
    /// Interface or trait.
    Interface,
    /// Implementation block.
    Implementation,
    /// Module or namespace.
    Module,
    /// Named member.
    Field,
    /// Enum variant.
    Variant,
    /// Constant or static value.
    Constant,
    /// Value binding.
    Binding,
    /// Macro definition.
    Macro,
}

impl SourceDeclarationRole {
    fn from_query(role: &str) -> Option<Self> {
        Some(match role {
            "function" => Self::Function,
            "method" => Self::Method,
            "type" => Self::Type,
            "interface" => Self::Interface,
            "implementation" => Self::Implementation,
            "module" => Self::Module,
            "field" => Self::Field,
            "variant" => Self::Variant,
            "constant" => Self::Constant,
            "binding" => Self::Binding,
            "macro" => Self::Macro,
            _ => return None,
        })
    }
}

#[derive(Default)]
pub(super) struct Facts<'query, 'tree> {
    node: Option<Node<'tree>>,
    name: Option<Ordered<Node<'tree>>>,
    body: Option<Ordered<Node<'tree>>>,
    value: Option<Ordered<Node<'tree>>>,
    prefix: Option<Ordered<Node<'tree>>>,
    visibility_of: Option<Ordered<Node<'tree>>>,
    owner: Option<Node<'tree>>,
    captures: HashMap<&'query str, Ordered<Node<'tree>>>,
    properties: HashMap<&'query str, Ordered<Option<&'query str>>>,
}

struct Ordered<T> {
    pattern: usize,
    value: T,
}

impl<T> Ordered<T> {
    fn merge(slot: &mut Option<Self>, pattern: usize, value: T) {
        if slot
            .as_ref()
            .is_none_or(|previous| previous.pattern <= pattern)
        {
            *slot = Some(Self { pattern, value });
        }
    }
}

impl<'query, 'tree> Facts<'query, 'tree> {
    pub(super) fn property(&self, key: &str) -> Option<&'query str> {
        self.properties.get(key).and_then(|property| property.value)
    }

    pub(super) fn flag(&self, key: &str) -> bool {
        self.properties.contains_key(key)
    }

    pub(super) fn capture(&self, key: &str) -> Option<Node<'tree>> {
        self.captures.get(key).map(|capture| capture.value)
    }

    pub(super) fn name(&self) -> Option<Node<'tree>> {
        self.name.as_ref().map(|capture| capture.value)
    }

    pub(super) fn declaration(&self) -> Option<Node<'tree>> {
        self.node
    }

    fn merge(
        &mut self,
        query: &'query CompiledQuery,
        matched: &tree_sitter::QueryMatch<'_, 'tree>,
    ) {
        let pattern = matched.pattern_index;
        for property in query.query.property_settings(pattern) {
            let key = property.key.as_ref();
            let value = property.value.as_deref();
            if self
                .properties
                .get(key)
                .is_none_or(|previous| previous.pattern <= pattern)
            {
                self.properties.insert(key, Ordered { pattern, value });
            }
        }
        for capture in matched.captures() {
            let node = capture.node;
            match query.query.capture_names()[capture.index as usize] {
                "declaration.name" => Ordered::merge(&mut self.name, pattern, node),
                "declaration.body" => Ordered::merge(&mut self.body, pattern, node),
                "declaration.value" => Ordered::merge(&mut self.value, pattern, node),
                "declaration.prefix" => Ordered::merge(&mut self.prefix, pattern, node),
                "visibility.of" => Ordered::merge(&mut self.visibility_of, pattern, node),
                "declaration.owner"
                    if self.owner.is_none_or(|owner| {
                        node.start_byte() <= owner.start_byte()
                            && node.end_byte() >= owner.end_byte()
                    }) =>
                {
                    self.owner = Some(node)
                }
                name if name.contains('.')
                    && !name.starts_with('_')
                    && name != "declaration.owner"
                    && self
                        .captures
                        .get(name)
                        .is_none_or(|existing| existing.pattern <= pattern) =>
                {
                    self.captures.insert(
                        name,
                        Ordered {
                            pattern,
                            value: node,
                        },
                    );
                }
                _ => {}
            }
        }
    }
}

/// Query evidence keyed by syntax node, including annotations for presentation-only nodes.
#[derive(Default)]
pub(super) struct DeclarationFacts<'query, 'tree> {
    pub(super) node: HashMap<usize, Facts<'query, 'tree>>,
    exports: HashSet<&'tree str>,
    pub(super) inspection_exports: HashSet<&'tree str>,
    pub(super) inspection_bindings: HashMap<usize, Vec<&'tree str>>,
}

impl<'tree> DeclarationFacts<'static, 'tree> {
    /// Read all declaration evidence for a synchronous consumer.
    pub(super) fn read(root: Node<'tree>, source: &'tree str, language: SyntaxLanguage) -> Self {
        let Some(query) = LanguageQueries::of(language).get(LanguageCapability::Declarations)
        else {
            return Self::default();
        };
        collect_facts(root, source, query, true, &WorkBudget::new(0, None))
            .expect("synchronous declaration extraction has no work deadline")
    }
}

/// Extract declarations in source order using the registered root grammar's query.
pub(super) fn extract_declarations(
    root: Node<'_>,
    source: &str,
    language: SyntaxLanguage,
    lines: &[usize],
    plan_signatures: bool,
    budget: &WorkBudget,
) -> Result<Vec<SourceDeclaration>, SyntaxError> {
    budget.check().map_err(stop_error)?;
    let registry = LanguageQueries::of(language);
    let (Some(query), Some(spec)) = (
        registry.get(LanguageCapability::Declarations),
        LanguageSpec::of(language),
    ) else {
        return Ok(Vec::new());
    };
    extract(root, source, query, spec, lines, plan_signatures, budget)
}

fn extract(
    root: Node<'_>,
    source: &str,
    query: &CompiledQuery,
    spec: &LanguageSpec,
    lines: &[usize],
    plan_signatures: bool,
    budget: &WorkBudget,
) -> Result<Vec<SourceDeclaration>, SyntaxError> {
    let DeclarationFacts {
        node: records,
        exports,
        ..
    } = collect_facts(root, source, query, plan_signatures, budget)?;
    resolve_records(records, &exports, source, spec, lines, budget)
}

fn collect_facts<'query, 'tree>(
    root: Node<'tree>,
    source: &'tree str,
    query: &'query CompiledQuery,
    plan_signatures: bool,
    budget: &WorkBudget,
) -> Result<DeclarationFacts<'query, 'tree>, SyntaxError> {
    let mut facts = DeclarationFacts::default();
    let mut cursor = QueryCursor::new();
    cursor.set_match_limit(u32::MAX);
    let mut progress = |_: &tree_sitter::QueryCursorState| {
        if budget.check().is_ok() {
            ControlFlow::Continue(())
        } else {
            ControlFlow::Break(())
        }
    };
    let mut matches = cursor.matches_with_options(
        &query.query,
        root,
        source.as_bytes(),
        QueryCursorOptions::new().progress_callback(&mut progress),
    );
    while let Some(matched) = matches.next() {
        budget.check().map_err(stop_error)?;
        if !query.accepts(matched, source.as_bytes())
            || !plan_signatures
                && query
                    .query
                    .property_settings(matched.pattern_index)
                    .iter()
                    .any(|property| property.key.as_ref() == "plan")
        {
            continue;
        }
        for capture in matched.captures() {
            let node = capture.node;
            match query.query.capture_names()[capture.index as usize] {
                "declaration" => {
                    let record = facts.node.entry(node.id()).or_default();
                    record.node = Some(node);
                    record.merge(query, matched);
                }
                "annotate" | "inspect" | "structure" => {
                    facts
                        .node
                        .entry(node.id())
                        .or_default()
                        .merge(query, matched);
                }
                "module.export" => {
                    facts.exports.insert(&source[node.byte_range()]);
                }
                "inspection.export" => {
                    facts.inspection_exports.insert(&source[node.byte_range()]);
                }
                "inspection.binding" => {
                    if let Some(owner) = matched.captures().iter().find(|capture| {
                        query.query.capture_names()[capture.index as usize] == "inspect"
                    }) {
                        facts
                            .inspection_bindings
                            .entry(owner.node.id())
                            .or_default()
                            .push(&source[node.byte_range()]);
                    }
                }
                _ => {}
            }
        }
    }
    budget.check().map_err(stop_error)?;
    Ok(facts)
}

fn resolve_records(
    records: HashMap<usize, Facts<'_, '_>>,
    exports: &HashSet<&str>,
    source: &str,
    spec: &LanguageSpec,
    lines: &[usize],
    budget: &WorkBudget,
) -> Result<Vec<SourceDeclaration>, SyntaxError> {
    // Restore tree order before assigning parents and resolving inherited visibility.
    let mut ordered = records
        .into_values()
        .filter_map(|facts| Some((facts.node?, facts.name.as_ref()?.value, facts)))
        .collect::<Vec<_>>();
    ordered.sort_unstable_by_key(|(node, _, _)| {
        (node.start_byte(), std::cmp::Reverse(node.end_byte()))
    });

    let mut result: Vec<SourceDeclaration> = Vec::with_capacity(ordered.len());
    let mut enclosing: Vec<(usize, Range<usize>, Option<&str>)> = Vec::new();
    for (node, name_node, facts) in ordered {
        budget.check().map_err(stop_error)?;
        let Some(role) = facts
            .property("role")
            .and_then(SourceDeclarationRole::from_query)
        else {
            continue;
        };
        while enclosing.last().is_some_and(|(_, range, _)| {
            range.end <= node.start_byte() || range.end < node.end_byte()
        }) {
            enclosing.pop();
        }
        let parent = enclosing.last().map(|(index, _, _)| *index);
        let member_visibility = enclosing.last().and_then(|(_, _, members)| *members);
        let name = &source[name_node.byte_range()];
        let visibility = resolve_visibility(
            name,
            &facts,
            parent.map(|index| &result[index]),
            member_visibility,
            exports,
            spec,
        );
        let owner = facts.owner.unwrap_or(node);
        let start_line = attached_row(owner, source, spec) + 1;
        let signature_end = facts
            .body
            .as_ref()
            .or(facts.value.as_ref())
            .map_or(node.end_byte(), |capture| capture.value.start_byte());
        let mut signature = source[node.start_byte()..signature_end]
            .trim()
            .trim_end_matches([';', ',', '=', ' '])
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        if let Some(prefix) = &facts.prefix {
            signature.insert_str(0, &source[prefix.value.start_byte()..node.start_byte()]);
        }
        if facts.flag("callable") {
            for suffix in &spec.signature_trim_suffix {
                if let Some(stripped) = signature.strip_suffix(suffix) {
                    signature = stripped.trim_end().to_owned();
                    break;
                }
            }
        }
        let start = if start_line < node.start_position().row + 1 {
            lines[start_line - 1]
        } else {
            owner.start_byte()
        };
        enclosing.push((result.len(), node.byte_range(), facts.property("members")));
        result.push(SourceDeclaration {
            source_bytes: start..owner.end_byte(),
            signature_bytes: start..signature_end,
            detail_bytes: signature_end..owner.end_byte(),
            body_bytes: facts
                .body
                .as_ref()
                .map(|capture| capture.value.byte_range()),
            callable: facts.flag("callable"),
            syntax_valid: !owner.has_error() && !owner.is_missing(),
            name: name.to_owned(),
            kind: node.kind().to_owned(),
            role,
            container: facts.flag("container"),
            entry: facts.flag("entry"),
            test: facts.flag("test"),
            review: facts.flag("review"),
            signature_identity: facts.property("identity") == Some("signature"),
            fold_closed: facts.property("fold").map(|value| value == "closed"),
            visibility_of: facts
                .visibility_of
                .as_ref()
                .map(|capture| source[capture.value.byte_range()].to_owned()),
            nested_binding: facts.flag("nested_binding"),
            signature,
            visibility,
            line: name_node.start_position().row + 1,
            column: unicode_column(source, name_node.start_byte()),
            start_line,
            end_line: node.end_position().row + usize::from(node.end_position().column > 0),
            range_start_line: node.start_position().row + 1,
            range_start_column: unicode_column(source, node.start_byte()),
            range_end_line: node.end_position().row + 1,
            range_end_column: unicode_column(source, node.end_byte()),
            parent,
            depth: parent.map_or(1, |index| result[index].depth + 1),
        });
    }
    Ok(result)
}

/// Find the first line assigned to the node by the language's documentation rule.
pub(super) fn attached_row(node: Node<'_>, source: &str, spec: &LanguageSpec) -> usize {
    let documentation = source[..node.start_byte()]
        .lines()
        .rev()
        .skip(usize::from(node.start_position().column > 0))
        .take_while(|line| {
            spec.doc_line_prefix
                .iter()
                .any(|prefix| line.trim().starts_with(prefix))
        })
        .count();
    node.start_position().row.saturating_sub(documentation)
}

fn resolve_visibility(
    name: &str,
    facts: &Facts<'_, '_>,
    parent: Option<&SourceDeclaration>,
    members: Option<&str>,
    exports: &HashSet<&str>,
    spec: &LanguageSpec,
) -> String {
    let first_segment = spec.name_separator.iter().fold(name, |name, separator| {
        name.split_once(separator).map_or(name, |(first, _)| first)
    });
    let visibility = match (facts.property("visibility"), parent, members) {
        _ if exports.contains(first_segment) => "public",
        (Some("inherit"), Some(parent), _) => parent.visibility.as_str(),
        (Some(explicit), _, _) if explicit != "inherit" => explicit,
        (_, Some(_), Some("public")) => "public",
        (_, Some(parent), Some("inherit")) => parent.visibility.as_str(),
        _ => &spec.default_visibility,
    };
    visibility.to_owned()
}

fn unicode_column(source: &str, byte: usize) -> usize {
    let start = source[..byte].rfind('\n').map_or(0, |index| index + 1);
    source[start..byte].chars().count() + 1
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;
    use std::path::Path;

    fn extracted(
        source: &str,
        language: SyntaxLanguage,
        plan: bool,
        query: Option<&str>,
    ) -> Vec<SourceDeclaration> {
        let mut parser = tree_sitter::Parser::new();
        let grammar = language.grammar();
        parser.set_language(&grammar).unwrap();
        let tree = parser.parse(source, None).unwrap();
        let lines = std::iter::once(0)
            .chain(source.match_indices('\n').map(|(offset, _)| offset + 1))
            .collect::<Vec<_>>();
        let budget = WorkBudget::new(0, None);
        if let Some(query) = query {
            let query = CompiledQuery::new(&grammar, query).unwrap();
            extract(
                tree.root_node(),
                source,
                &query,
                LanguageSpec::of(language).unwrap(),
                &lines,
                plan,
                &budget,
            )
        } else {
            extract_declarations(tree.root_node(), source, language, &lines, plan, &budget)
        }
        .unwrap()
    }

    #[test]
    fn reference_bindings_stay_out_of_the_source_declaration_list() {
        let source = "export type Keys<T> = { [K in keyof T]: T[K] };";
        let index = crate::syntax::DeclarationIndex::extract("keys.ts", source).unwrap();
        for name in ["T", "K"] {
            assert!(
                index
                    .symbol
                    .iter()
                    .any(|symbol| symbol.name == name && symbol.parameter)
            );
        }
        let declarations = extracted(source, SyntaxLanguage::Typescript, false, None);
        assert_eq!(
            declarations
                .iter()
                .map(|declaration| declaration.name.as_str())
                .collect::<Vec<_>>(),
            ["Keys"]
        );
    }

    #[test]
    fn declarations_match_recording() {
        let fixtures = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/declarations");
        let mut candidate = None;
        for (language, name) in [
            (SyntaxLanguage::Rust, "sample.rs"),
            (SyntaxLanguage::Typescript, "sample.ts"),
            (SyntaxLanguage::Tsx, "sample.tsx"),
            (SyntaxLanguage::Javascript, "sample.js"),
            (SyntaxLanguage::Lua, "sample.lua"),
        ] {
            let directory = fixtures.join(language.name());
            let source = std::fs::read_to_string(directory.join(name)).unwrap();
            let recorded = directory.join("declarations.txt");
            let mut actual = String::new();
            for (mode, plan) in [("source", false), ("plan signatures", true)] {
                actual.push_str(mode);
                actual.push('\n');
                for entry in extracted(&source, language, plan, None) {
                    use std::fmt::Write as _;
                    writeln!(actual, "{entry:?}").unwrap();
                }
            }
            if std::fs::read_to_string(&recorded).is_ok_and(|expected| expected == actual) {
                continue;
            }
            let path = candidate.get_or_insert_with(|| tempfile::tempdir().unwrap().keep());
            let mut file =
                std::fs::File::create(path.join(format!("{}.txt", language.name()))).unwrap();
            file.write_all(actual.as_bytes()).unwrap();
        }
        if let Some(candidate) = candidate {
            panic!(
                "Declaration recordings differ: review candidates in {}",
                candidate.display()
            );
        }
    }

    #[test]
    fn later_pattern_overrides_property() {
        let rows = extracted(
            "fn item() {}",
            SyntaxLanguage::Rust,
            false,
            Some(
                r#"
            (function_item name: (_) @declaration.name (#set! role "function")
                           (#set! visibility "internal")) @declaration
            (function_item (#set! visibility "public")) @annotate
        "#,
            ),
        );
        assert_eq!(rows[0].visibility, "public");
    }

    #[test]
    fn annotation_without_declaration_is_ignored() {
        let rows = extracted(
            "fn item() {}",
            SyntaxLanguage::Rust,
            false,
            Some(
                r#"
            (function_item (#set! visibility "public")) @annotate
        "#,
            ),
        );
        assert!(rows.is_empty());
    }

    #[test]
    fn widest_owner_wins() {
        let source = "export const value = 1;";
        let rows = extracted(source, SyntaxLanguage::Typescript, false, None);
        assert_eq!(rows[0].source_bytes, 0..source.len());
        assert_eq!(rows[0].signature, "const value");
    }

    #[test]
    fn export_capture_makes_a_private_binding_public() {
        let rows = extracted(
            "local M = {}\nreturn { item = M }\n",
            SyntaxLanguage::Lua,
            false,
            None,
        );
        assert_eq!(rows[0].visibility, "public");
    }

    #[test]
    fn plan_patterns_need_plan_signatures() {
        let source = "trait Collector { type Item; }";
        assert_eq!(
            extracted(source, SyntaxLanguage::Rust, false, None).len(),
            1
        );
        assert_eq!(extracted(source, SyntaxLanguage::Rust, true, None).len(), 2);
    }
}
