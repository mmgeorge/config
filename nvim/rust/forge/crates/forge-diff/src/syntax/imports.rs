use std::collections::{HashMap, HashSet};

use tree_sitter::{Node, QueryCursor, StreamingIterator};

use super::language::LanguageQueries;
use super::{DeclarationPosition, LanguageCapability, LanguageSpec, SyntaxLanguage};

/// Lexical imports from the language's registered import query.
pub(super) struct ImportSet<'tree> {
    /// Statements and their source-ordered imported paths.
    pub statement: Vec<ImportStatement<'tree>>,
    /// Module owners captured independently of imports.
    pub module: Vec<ModuleStatement<'tree>>,
}

/// One statement and the normalized bindings that it introduces.
pub(super) struct ImportStatement<'tree> {
    pub node: Node<'tree>,
    pub origin: Option<String>,
    pub visibility: Option<String>,
    pub export: bool,
    pub qualified: bool,
    pub indexed_literal: bool,
    pub display_only: bool,
    pub skip_summary: bool,
    pub projection_group: bool,
    pub skip_contract: bool,
    pub public_contract: bool,
    pub leaf: Vec<ImportLeaf>,
}

/// A leaf keeps its original token position even when its path was composed from groups.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct ImportLeaf {
    pub path: Vec<String>,
    pub alias: Option<String>,
    pub glob: bool,
    pub namespace: bool,
    pub position: DeclarationPosition,
}

/// One module owner with its name token and optional inline body.
pub(super) struct ModuleStatement<'tree> {
    pub node: Node<'tree>,
    pub name: Node<'tree>,
    pub body: Option<Node<'tree>>,
}

#[derive(Default)]
struct ImportFacts<'tree> {
    node: Option<Node<'tree>>,
    source: Option<Node<'tree>>,
    visibility: Option<Node<'tree>>,
    alias: Option<Node<'tree>>,
    export: bool,
    qualified: bool,
    indexed_literal: bool,
    expression: Option<Node<'tree>>,
    imported_value: HashSet<usize>,
    glob_if_empty: bool,
    display_only: bool,
    skip_summary: bool,
    projection_group: bool,
    skip_contract: bool,
    public_contract: bool,
    group_self: Option<&'static str>,
}

struct LeafFacts<'tree> {
    node: Node<'tree>,
    name: Option<Node<'tree>>,
    alias: Option<Node<'tree>>,
    default_name: Option<&'static str>,
    default_alias: Option<&'static str>,
    glob: bool,
    namespace: bool,
    position: Node<'tree>,
}

impl<'tree> ImportSet<'tree> {
    /// Read import roots, group prefixes and leaves before composing paths in source order.
    pub fn extract(root: Node<'tree>, source: &str, language: SyntaxLanguage) -> Self {
        let Some(query) = LanguageQueries::of(language).get(LanguageCapability::Imports) else {
            return Self {
                statement: Vec::new(),
                module: Vec::new(),
            };
        };
        let separator = LanguageSpec::of(language).map_or("", |spec| spec.path_separator.as_str());
        let mut statement = HashMap::<usize, ImportFacts>::new();
        let mut group = HashMap::new();
        let mut leaves = HashMap::<usize, LeafFacts>::new();
        let mut module = HashMap::new();
        let mut cursor = QueryCursor::new();
        cursor.set_match_limit(u32::MAX);
        let mut matches = cursor.matches(&query.query, root, source.as_bytes());
        while let Some(matched) = matches.next() {
            if !query.accepts(matched, source.as_bytes()) {
                continue;
            }
            let capture = |name| {
                matched
                    .captures()
                    .iter()
                    .find(|capture| query.query.capture_names()[capture.index as usize] == name)
                    .map(|capture| capture.node)
            };
            let properties = query.query.property_settings(matched.pattern_index);
            let has = |key| {
                properties
                    .iter()
                    .any(|property| property.key.as_ref() == key)
            };
            let property = |key| {
                properties
                    .iter()
                    .find(|property| property.key.as_ref() == key)
                    .and_then(|property| property.value.as_deref())
            };
            if let Some(node) = capture("import") {
                let facts = statement.entry(node.id()).or_default();
                facts.node = Some(node);
                facts.source = capture("import.source").or(facts.source);
                facts.visibility = capture("import.visibility").or(facts.visibility);
                facts.alias = capture("import.alias").or(facts.alias);
                facts.export |= has("export");
                facts.qualified |= has("qualified");
                facts.indexed_literal |= has("index.literal");
                facts.expression = capture("import.expressions").or(facts.expression);
                facts
                    .imported_value
                    .extend(capture("import.require").map(|node| node.id()));
                facts.glob_if_empty |= has("glob_if_empty");
                facts.display_only |= has("display_only");
                facts.skip_summary |= has("summary.ignore");
                facts.projection_group |= has("projection.group");
                facts.skip_contract |= has("contract.ignore");
                facts.public_contract |= has("contract.public_only");
                facts.group_self = property("group_self").or(facts.group_self);
            }
            if let Some(node) = capture("import.group") {
                group.insert(node.id(), capture("import.path"));
            }
            if let (Some(node), Some(name)) = (capture("module"), capture("module.name")) {
                module.insert(
                    node.id(),
                    ModuleStatement {
                        node,
                        name,
                        body: capture("module.body"),
                    },
                );
            }
            let name = capture("import.name");
            let glob = capture("import.glob");
            let namespace = capture("import.namespace");
            if let Some(node) = capture("import.leaf").or(glob).or(namespace).or(name) {
                leaves.insert(
                    node.id(),
                    LeafFacts {
                        node,
                        name,
                        alias: capture("import.alias"),
                        default_name: property("name"),
                        default_alias: property("alias"),
                        glob: glob.is_some(),
                        namespace: namespace.is_some() || has("index.namespace"),
                        position: capture("import.position").unwrap_or(node),
                    },
                );
            }
        }
        let mut by_statement: HashMap<usize, Vec<ImportLeaf>> = HashMap::new();
        let mut leaves: Vec<_> = leaves.into_values().collect();
        leaves.sort_unstable_by_key(|leaf| leaf.node.start_byte());
        for leaf in leaves {
            let mut node = Some(leaf.node);
            let mut paths = Vec::new();
            while let Some(owner) = node {
                if let Some(statement) = statement.get(&owner.id()) {
                    let name = leaf
                        .name
                        .map(|name| &source[name.byte_range()])
                        .or(leaf.default_name);
                    let mut path = Vec::new();
                    if statement.qualified {
                        for prefix in paths.into_iter().rev().chain(name) {
                            path.extend(
                                prefix
                                    .split(separator)
                                    .filter(|segment| !segment.is_empty())
                                    .map(str::to_owned),
                            );
                        }
                        if leaf.glob && path.last().is_some_and(|part| part == "*")
                            || path.len() > 1
                                && path
                                    .last()
                                    .is_some_and(|part| Some(part.as_str()) == statement.group_self)
                        {
                            path.pop();
                        }
                    } else if let Some(name) = name {
                        path.push(name.to_owned());
                    }
                    let alias = leaf
                        .alias
                        .map(|alias| &source[alias.byte_range()])
                        .or(leaf.default_alias)
                        .map(str::to_owned)
                        .or_else(|| {
                            (!leaf.glob && (!leaf.namespace || !path.is_empty()))
                                .then(|| path.last().cloned())
                                .flatten()
                        });
                    by_statement
                        .entry(owner.id())
                        .or_default()
                        .push(ImportLeaf {
                            path,
                            alias,
                            glob: leaf.glob,
                            namespace: leaf.namespace,
                            position: position(leaf.position),
                        });
                    break;
                }
                if let Some(Some(prefix)) = group.get(&owner.id()) {
                    paths.push(&source[prefix.byte_range()]);
                }
                node = owner.parent();
            }
        }
        let mut statement: Vec<_> = statement
            .into_values()
            .filter_map(|facts| {
                let node = facts.node?;
                if facts.expression.is_some_and(|expression| {
                    expression
                        .named_children(&mut expression.walk())
                        .any(|child| {
                            !child.is_extra() && !facts.imported_value.contains(&child.id())
                        })
                }) {
                    return None;
                }
                let mut leaf = by_statement.remove(&node.id()).unwrap_or_default();
                if leaf.is_empty() && facts.source.is_some() {
                    leaf.push(ImportLeaf {
                        path: Vec::new(),
                        alias: facts
                            .alias
                            .filter(|_| {
                                !source[node.byte_range()]
                                    .split('=')
                                    .next()
                                    .unwrap_or_default()
                                    .contains(',')
                            })
                            .map(|alias| source[alias.byte_range()].to_owned()),
                        glob: facts.glob_if_empty,
                        namespace: false,
                        position: position(node),
                    });
                }
                Some(ImportStatement {
                    node,
                    origin: facts.source.map(|origin| {
                        source[origin.byte_range()]
                            .trim_matches(['\'', '"'])
                            .to_owned()
                    }),
                    visibility: facts
                        .visibility
                        .map(|visibility| source[visibility.byte_range()].trim().to_owned()),
                    export: facts.export,
                    qualified: facts.qualified,
                    indexed_literal: facts.indexed_literal,
                    display_only: facts.display_only,
                    skip_summary: facts.skip_summary,
                    projection_group: facts.projection_group,
                    skip_contract: facts.skip_contract,
                    public_contract: facts.public_contract,
                    leaf,
                })
            })
            .collect();
        statement.sort_unstable_by_key(|entry| entry.node.start_byte());
        let mut module: Vec<_> = module.into_values().collect();
        module.sort_unstable_by_key(|entry| entry.node.start_byte());
        Self { statement, module }
    }
}

fn position(node: Node<'_>) -> DeclarationPosition {
    let position = node.start_position();
    DeclarationPosition {
        line: position.row as u32 + 1,
        column: position.column as u32,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rust_import_leaves_keep_paths_aliases_globs_and_positions() {
        let source = "use root::Direct;\nuse a::{b, c};\nuse a::{b, c::{d as e, self}, *};\n";
        let mut parser = tree_sitter::Parser::new();
        parser
            .set_language(&SyntaxLanguage::Rust.grammar())
            .unwrap();
        let tree = parser.parse(source, None).unwrap();
        let imports = ImportSet::extract(tree.root_node(), source, SyntaxLanguage::Rust);
        let leaves: Vec<_> = imports
            .statement
            .iter()
            .flat_map(|item| &item.leaf)
            .map(|leaf| {
                (
                    leaf.path.join("::"),
                    leaf.alias.as_deref(),
                    leaf.glob,
                    leaf.position,
                )
            })
            .collect();
        let expected: Vec<_> = [
            ("root::Direct", Some("Direct"), false, 1, 4),
            ("a::b", Some("b"), false, 2, 8),
            ("a::c", Some("c"), false, 2, 11),
            ("a::b", Some("b"), false, 3, 8),
            ("a::c::d", Some("e"), false, 3, 15),
            ("a::c", Some("c"), false, 3, 23),
            ("a", None, true, 3, 30),
        ]
        .into_iter()
        .map(|(path, alias, glob, line, column)| {
            (
                path.to_owned(),
                alias,
                glob,
                DeclarationPosition { line, column },
            )
        })
        .collect();
        assert_eq!(leaves, expected);
    }
}
