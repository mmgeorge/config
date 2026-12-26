use std::ops::Range;
use std::sync::Arc;

use super::ParsedSource;
use tree_sitter::{Node, QueryCursor, StreamingIterator};

/// Source-line regions used to select excerpts from an exact parsed source.
#[derive(Clone, Debug, Default)]
pub struct SourceOutline {
    /// Whitespace before a complete token does not establish a lexical scope.
    pub(crate) indentation_trivia: bool,
    /// Optional terminator for a body-free declaration signature.
    pub signature_suffix: Option<Box<str>>,
    pub(super) movable_methods: std::collections::HashSet<usize>,
    /// Nested declaration scopes in source order. Ranges are zero-based and end-exclusive.
    pub scope: Vec<SourceScope>,
    /// Recognized import statements, including multiline imports.
    pub import: Vec<Range<usize>>,
    /// Import groups, including attached comments and blank lines between imports.
    pub import_groups: Vec<Range<usize>>,
    /// Outer source extents of type aliases and interfaces, excluding executable classes.
    pub type_declarations: Vec<Range<usize>>,
}

/// A declaration's complete extent and its signature and closing-delimiter rows.
#[derive(Clone, Debug)]
pub struct SourceScope {
    /// Syntactic kind and qualified lexical name used to pair old and new declarations.
    pub identity: String,
    /// Complete declaration, including its body.
    pub extent: Range<usize>,
    /// Attached attributes/documentation and signature through the opening delimiter.
    pub signature: Range<usize>,
    /// UTF-8 byte column after the signature on its final row.
    pub signature_end_column: usize,
    /// Whether the declaration represents a named or bound callable.
    pub is_callable: bool,
    /// Closing delimiter when it occupies a separate source row.
    pub closing: Option<usize>,
}

impl ParsedSource {
    /// Locate declaration and import rows without language-specific rendering rules.
    /// Malformed declarations retain ordinary diff rows without disabling valid siblings.
    pub fn outline(&self) -> Arc<SourceOutline> {
        self.outline
            .get_or_init(|| Arc::new(self.build_outline()))
            .clone()
    }

    fn build_outline(&self) -> SourceOutline {
        let mut outline = SourceOutline::default();
        let tree = &self.tree;
        let source = self.source().text();
        let source_lines: Vec<_> = source.lines().collect();
        self.collect_filter_ranges(&mut outline, &source_lines);
        let mut pending = vec![tree.root_node()];
        while let Some(node) = pending.pop() {
            let kind = node.kind();
            if let Some(body) = node.child_by_field_name("body")
                && let Some((declaration_node, name)) = declaration(node, source)
            {
                let prefix = declaration_prefix(declaration_node, source);
                let extent = prefix.start_position().row..extent(declaration_node).end;
                let mut signature_byte_end = body.start_byte();
                let mut cursor = node.walk();
                let children: Vec<_> = node.children(&mut cursor).collect();
                for child in children.into_iter().rev() {
                    if child.start_byte() >= body.start_byte() {
                        continue;
                    }
                    if child.kind().contains("comment") {
                        signature_byte_end = child.start_byte();
                    } else {
                        break;
                    }
                }
                if source.as_bytes().get(body.start_byte()) == Some(&b'{') {
                    signature_byte_end = body.start_byte() + 1;
                }
                let header = source[prefix.start_byte()..signature_byte_end].trim_end();
                let signature_end =
                    extent.start + header.bytes().filter(|byte| *byte == b'\n').count() + 1;
                let last = extent.end - 1;
                let closing = source_lines.get(last).and_then(|line| {
                    (line.trim() == "end"
                        || (source.as_bytes().get(body.start_byte()) == Some(&b'{')
                            && matches!(line.trim(), "}" | "};" | ");" | "];")))
                    .then_some(last)
                });
                outline.scope.push(SourceScope {
                    identity: lexical_identity(declaration_node, kind, name, source),
                    signature: extent.start..signature_end.max(extent.start + 1),
                    signature_end_column: source[..prefix.start_byte() + header.len()]
                        .rsplit('\n')
                        .next()
                        .unwrap_or_default()
                        .len(),
                    is_callable: node.child_by_field_name("parameters").is_some()
                        || node.child_by_field_name("parameter").is_some()
                        || matches!(kind, "lambda" | "lambda_expression" | "function_definition"),
                    extent,
                    closing,
                });
            }
            let mut cursor = node.walk();
            let children: Vec<_> = node.named_children(&mut cursor).collect();
            pending.extend(children.into_iter().rev());
        }
        outline
    }

    fn collect_filter_ranges(&self, outline: &mut SourceOutline, lines: &[&str]) {
        use super::language::{LanguageCapability, LanguageQueries};
        let Some(query) = LanguageQueries::of(self.language()).get(LanguageCapability::Filters)
        else {
            return;
        };
        let source = self.source().text();
        let mut cursor = QueryCursor::new();
        let mut matches = cursor.matches(&query.query, self.root_node(), source.as_bytes());
        while let Some(found) = matches.next() {
            for capture in found.captures() {
                let node = capture.node;
                let import = match query.query.capture_names()[capture.index as usize] {
                    "diff.policy" => {
                        for property in query.query.property_settings(found.pattern_index) {
                            match property.key.as_ref() {
                                "diff.indentation.trivia" => outline.indentation_trivia = true,
                                "diff.signature.suffix" => {
                                    outline.signature_suffix = property.value.clone()
                                }
                                _ => {}
                            }
                        }
                        continue;
                    }
                    "diff.movable_method" => {
                        outline.movable_methods.insert(node.id());
                        continue;
                    }
                    "filter.type" => {
                        let start = declaration_prefix(declaration_owner(node), source)
                            .start_position()
                            .row;
                        if let Some(last) = outline.type_declarations.last_mut()
                            && last.end > start
                        {
                            last.end = last.end.max(extent(node).end);
                        } else {
                            outline.type_declarations.push(start..extent(node).end);
                        }
                        continue;
                    }
                    "filter.import" => node,
                    _ => continue,
                };
                if import.has_error() || !complete_lines(import, source) {
                    continue;
                }
                let rows = extent(import);
                if outline
                    .import
                    .last()
                    .is_some_and(|outer| outer.end > rows.start)
                {
                    continue;
                }
                let start = self.leading_comments(import).start;
                if let Some(group) = outline.import_groups.last_mut()
                    && lines
                        .get(group.end..start)
                        .is_some_and(|gap| gap.iter().all(|line| line.trim().is_empty()))
                {
                    group.end = rows.end;
                } else {
                    outline.import_groups.push(start..rows.end);
                }
                outline.import.push(rows);
            }
        }
    }
}

fn extent(node: Node<'_>) -> Range<usize> {
    node.start_position().row..node.end_position().row + usize::from(node.end_position().column > 0)
}

fn declaration_prefix<'tree>(node: Node<'tree>, source: &str) -> Node<'tree> {
    let mut prefix = node;
    let mut previous = node.prev_named_sibling();
    while let Some(sibling) = previous {
        let comment = sibling.kind().contains("comment");
        let text = &source[sibling.byte_range()];
        let documentation = comment
            && ((text.starts_with("///") && !text.starts_with("////"))
                || (text.starts_with("/**") && !text.starts_with("/***")));
        if matches!(sibling.kind(), "attribute_item" | "decorator") || documentation {
            prefix = sibling;
        } else if !comment {
            break;
        }
        previous = sibling.prev_named_sibling();
    }
    prefix
}

pub(super) fn declaration_owner(mut node: Node<'_>) -> Node<'_> {
    while let Some(parent) = node.parent() {
        let wrapper = parent.child_by_field_name("definition") == Some(node)
            || parent.child_by_field_name("declaration") == Some(node)
            || (parent.kind() == "template_declaration"
                && parent.named_children(&mut parent.walk()).last() == Some(node))
            || (parent.kind() == "declaration"
                && node.kind() == "init_declarator"
                && parent
                    .children_by_field_name("declarator", &mut parent.walk())
                    .count()
                    == 1)
            || (matches!(
                parent.kind(),
                "lexical_declaration" | "variable_declaration"
            ) && parent.named_child_count() == 1);
        if !wrapper {
            break;
        }
        node = parent;
    }
    node
}

fn binding(node: Node<'_>) -> Option<(Node<'_>, Node<'_>)> {
    let mut value = node;
    while let Some(parent) = value.parent() {
        if !matches!(parent.kind(), "parenthesized_expression" | "parenthesized") {
            break;
        }
        value = parent;
    }
    let parent = value.parent()?;
    if parent.kind() == "assignment" && parent.child_by_field_name("right") == Some(value) {
        return Some((
            declaration_owner(parent),
            parent.child_by_field_name("left")?,
        ));
    }
    if parent.kind() == "init_declarator" && parent.child_by_field_name("value") == Some(value) {
        return Some((declaration_owner(parent), declarator_name(parent)?));
    }
    if matches!(
        parent.kind(),
        "variable_declarator"
            | "let_declaration"
            | "pair"
            | "public_field_definition"
            | "field_definition"
    ) && parent.child_by_field_name("value") == Some(value)
        && let Some(name) = parent
            .child_by_field_name("name")
            .or_else(|| parent.child_by_field_name("pattern"))
            .or_else(|| parent.child_by_field_name("key"))
    {
        return Some((declaration_owner(parent), name));
    }
    if parent.kind() != "expression_list" || parent.named_child_count() != 1 {
        return None;
    }
    let assignment = parent.parent()?;
    if assignment.kind() != "assignment_statement" {
        return None;
    }
    let variables = assignment.named_child(0)?;
    if variables.kind() != "variable_list" || variables.named_child_count() != 1 {
        return None;
    }
    Some((
        declaration_owner(assignment),
        variables.child_by_field_name("name")?,
    ))
}

fn declaration<'tree, 'source>(
    node: Node<'tree>,
    source: &'source str,
) -> Option<(Node<'tree>, &'source str)> {
    if node.has_error() {
        return None;
    }
    let kind = node.kind();
    if kind == "function_definition"
        && let Some(name) = declarator_name(node)
    {
        let owner = declaration_owner(node);
        return (!owner.has_error()).then_some((owner, source.get(name.byte_range())?));
    }
    let expression = matches!(
        kind,
        "closure_expression" | "arrow_function" | "function_expression" | "lambda"
    ) || kind.contains("lambda")
        || (kind == "function_definition" && node.child_by_field_name("name").is_none());
    let (owner, name) = if expression {
        binding(node)?
    } else {
        (declaration_owner(node), node.child_by_field_name("name")?)
    };
    (!owner.has_error()).then_some((owner, source.get(name.byte_range())?))
}

fn declarator_name(mut node: Node<'_>) -> Option<Node<'_>> {
    loop {
        if matches!(
            node.kind(),
            "identifier"
                | "field_identifier"
                | "qualified_identifier"
                | "operator_name"
                | "destructor_name"
                | "operator_cast"
        ) {
            return Some(node);
        }
        node = node.child_by_field_name("declarator").or_else(|| {
            matches!(
                node.kind(),
                "parenthesized_declarator" | "reference_declarator"
            )
            .then(|| node.named_child(0))
            .flatten()
        })?;
    }
}

fn lexical_identity(node: Node<'_>, kind: &str, name: &str, source: &str) -> String {
    let mut path = vec![format!("{kind}:{name}")];
    let mut ancestor = node.parent();
    while let Some(parent) = ancestor {
        if parent.child_by_field_name("body").is_some() {
            if let Some(name) = parent.child_by_field_name("name").or_else(|| {
                (parent.kind() == "function_definition")
                    .then(|| declarator_name(parent))
                    .flatten()
            }) {
                path.push(format!("{}:{}", parent.kind(), &source[name.byte_range()]));
            } else if parent.kind() == "impl_item"
                && let Some(owner) = parent.child_by_field_name("type")
            {
                let contract = parent
                    .child_by_field_name("trait")
                    .map(|contract| &source[contract.byte_range()])
                    .unwrap_or("");
                path.push(format!("impl:{contract}:{}", &source[owner.byte_range()]));
            }
        }
        ancestor = parent.parent();
    }
    path.reverse();
    path.join("/")
}

fn complete_lines(node: Node<'_>, source: &str) -> bool {
    let start = node.start_byte();
    let end = node.end_byte();
    let line_start = source[..start]
        .rfind('\n')
        .map_or(0, |position| position + 1);
    let line_end = source[end..]
        .find('\n')
        .map_or(source.len(), |position| end + position);
    source[line_start..start].trim().is_empty()
        && (source[..end].ends_with('\n') || source[end..line_end].trim().is_empty())
}
