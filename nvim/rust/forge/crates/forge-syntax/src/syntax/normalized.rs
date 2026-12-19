//! Query-owned syntax roles, stored in source order without native node handles.
use super::{LanguageCapability, ParsedSource, SyntaxError, language::LanguageQueries};
use crate::profile::Outcome;
use crate::workers::WorkBudget;
use std::collections::HashMap;
use std::ops::{ControlFlow, Range};
use std::sync::Arc;
use tree_sitter::{Node, QueryCursor, QueryCursorOptions, StreamingIterator};

pub(super) mod anchors;

/// Grammar-independent syntax categories.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum Kind {
    /// Callable declaration.
    Function,
    /// Named type.
    Type,
    /// Declared name and initializer.
    Binding,
    /// Write to an existing target.
    Assignment,
    /// Returned expression.
    Return,
    /// Invocation.
    Call,
    /// Record or struct value.
    Object,
    /// Named entry.
    Field,
    /// Ordered elements.
    Sequence,
    /// Loop or branch.
    Control,
    /// Remaining supported expression.
    Expression,
    /// Comment including documentation.
    Comment,
    /// Identifier leaf.
    Identifier,
    /// Literal token.
    Literal,
    /// Operator or delimiter.
    Punctuation,
    /// Unresolved source.
    Unknown,
}

/// Relationship to the parent.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum Role {
    /// Bound name.
    Name,
    /// Callable parameter.
    Parameter,
    /// Scope or statement block.
    Body,
    /// Receiver or assignment target.
    Target,
    /// Initializer or field value.
    Value,
    /// Positional call operand.
    Argument,
    /// Control expression.
    Condition,
    /// Stable record key.
    Key,
    /// Unspecified role.
    Other,
}

/// Text boundaries used for matching and extracting embedded documents.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Text {
    Prose,
    Heading,
    Header,
    Row,
    Cell,
    Documentation,
    Code,
}

/// Source lines inside a single parent, with their original UTF-8 column offsets.
pub struct Embedded {
    pub kind: Text,
    pub language: super::SyntaxLanguage,
    pub first: usize,
    pub columns: Vec<usize>,
    pub source: String,
}

impl Embedded {
    /// Extract complete fences and consecutive documentation lines without their outer markers.
    pub fn collect(root: &ParsedSource, units: &[Unit], rustdoc: bool) -> Vec<Self> {
        use super::SyntaxLanguage;
        let mut result = Vec::new();
        let mut docs: Option<Self> = None;
        let mut marker = "";
        for unit in units {
            let Some(kind @ (Text::Documentation | Text::Code)) = unit.text else { continue };
            let first = root.line.partition_point(|&start| start <= unit.bytes.start).saturating_sub(1);
            let Some(line) = root.source_row(first) else { continue };
            if kind == Text::Documentation {
                let body = line.trim_start();
                let Some(prefix @ ("///" | "//!")) = body.get(..3) else { continue };
                if docs.as_ref().is_some_and(|doc| doc.first + doc.columns.len() != first || marker != prefix)
                    && let Some(previous) = docs.take()
                {
                    result.push(previous);
                }
                marker = prefix;
                let doc = docs.get_or_insert_with(|| Self {
                    kind, language: SyntaxLanguage::Markdown, first, columns: Vec::new(), source: String::new(),
                });
                let content = body[3..].strip_prefix(' ').unwrap_or(&body[3..]);
                doc.columns.push(line.len() - content.len());
                doc.source.push_str(content);
                doc.source.push('\n');
                continue;
            }
            let Some(open) = first.checked_sub(1).and_then(|row| root.source_row(row)) else { continue };
            let Some(delimiter) = open.find(['`', '~']) else { continue };
            let label = open[delimiter..].trim_start_matches(['`', '~']).trim()
                .split([',', ' ', '\t']).next().unwrap_or("");
            let language = match label {
                "" | "no_run" | "compile_fail" | "ignore" | "should_panic" | "edition2015"
                | "edition2018" | "edition2021" | "edition2024" if rustdoc => SyntaxLanguage::Rust,
                _ => {
                    let Some(language) = SyntaxLanguage::from_name(label) else { continue };
                    language
                }
            };
            let mut child = Self { kind, language, first, columns: Vec::new(), source: String::new() };
            let count = root.source().text()[unit.bytes.clone()].lines().count();
            for row in first..first + count {
                let Some(line) = root.source_row(row) else { break };
                let indent = line.bytes().take(delimiter).take_while(|&b| b == b' ').count();
                let hidden = rustdoc && language == SyntaxLanguage::Rust && line[indent..].starts_with("# ");
                let column = indent + if hidden { 2 } else { 0 };
                child.columns.push(column);
                child.source.push_str(&line[column..]);
                child.source.push('\n');
            }
            result.push(child);
        }
        result.extend(docs);
        result
    }
}

/// Source-relative node in a flat traversal.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Unit {
    /// Text role supplied by the language query.
    pub text: Option<Text>,
    /// Semantic category.
    pub kind: Kind,
    /// Parent relationship.
    pub role: Role,
    /// Index of an earlier enclosing node.
    pub parent: Option<usize>,
    /// Original half-open byte range.
    pub bytes: Range<usize>,
    /// Identity fragment if unambiguous.
    pub subject: Option<Range<usize>>,
    /// Exclusive preorder end to skip all descendants without visiting them.
    pub subtree_end: usize,
}

/// Store source-relative reference facts without borrowing parser nodes.
pub(super) struct Reference {
    /// Index of the enclosing normalized scope.
    pub(super) owner: usize,
    /// Reference spelling in the original bytes.
    pub(super) bytes: Range<usize>,
    /// Resolved local declaration when unambiguous.
    pub(super) declaration: Option<usize>,
    /// Separate value, type and member namespaces.
    pub(super) namespace: Namespace,
    pub(super) shorthand: bool,
}

/// Namespace used when resolving a binding.
#[derive(Clone, Copy, Eq, PartialEq, Hash)]
pub(super) enum Namespace {
    /// Type name.
    Type,
    /// Local or module value.
    Value,
    /// Member of a known owner.
    Member,
}

#[derive(Default)]
struct Capture {
    text: Option<Text>,
    kind: Option<Kind>,
    role: Option<Role>,
    subject: Option<Range<usize>>,
}

/// Resolve roles within each match so nested names stay with their owner.
pub(super) fn collect(
    source: &ParsedSource,
    budget: &WorkBudget,
) -> Result<Arc<[Unit]>, SyntaxError> {
    let timer = budget.profile.measure("syntax.normalize");
    let registry = LanguageQueries::of(source.language());
    let Some(query) = registry.measured(LanguageCapability::Units, budget) else {
        timer.finish(Outcome::Fallback, 0, source.source().bytes().len());
        return Ok(Arc::from([]));
    };
    let mut captures = HashMap::<usize, Capture>::new();
    let mut cursor = QueryCursor::new();
    let root = source.root_node();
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
        source.source().bytes(),
        QueryCursorOptions::new().progress_callback(&mut progress),
    );
    while let Some(m) = matches.next() {
        budget.check().map_err(super::service::stop_error)?;
        if !query.accepts(m, source.source().bytes()) {
            continue;
        }
        let mut owner = None;
        let mut subject = None;
        for capture in m.captures() {
            let node = capture.node;
            let name = query.query.capture_names()[capture.index as usize];
            let entry = captures.entry(node.id()).or_default();
            if name.starts_with("text.") {
                entry.text = match name {
                    "text.prose" => Some(Text::Prose),
                    "text.heading" => Some(Text::Heading),
                    "text.header" => Some(Text::Header),
                    "text.row" => Some(Text::Row),
                    "text.cell" => Some(Text::Cell),
                    "text.rustdoc" => Some(Text::Documentation),
                    "text.code" => Some(Text::Code),
                    _ => None,
                };
                entry.kind.get_or_insert(if entry.text == Some(Text::Documentation) {
                    Kind::Comment
                } else {
                    Kind::Expression
                });
                continue;
            }
            let kind = match name {
                "unit.function" => Kind::Function,
                "unit.type" => Kind::Type,
                "unit.binding" => Kind::Binding,
                "unit.assignment" => Kind::Assignment,
                "unit.return" => Kind::Return,
                "unit.call" => Kind::Call,
                "unit.object" => Kind::Object,
                "unit.field" => Kind::Field,
                "unit.sequence" => Kind::Sequence,
                "unit.expression" => Kind::Expression,
                "unit.control" => Kind::Control,
                "unit.comment" => Kind::Comment,
                _ => {
                    let role = match name {
                        "unit.name" => Role::Name,
                        "unit.body" => Role::Body,
                        "unit.target" => Role::Target,
                        "unit.key" => Role::Key,
                        "unit.condition" => Role::Condition,
                        "unit.value" => Role::Value,
                        "unit.arguments" => Role::Argument,
                        _ => continue,
                    };
                    if matches!(role, Role::Name | Role::Key | Role::Target | Role::Condition) {
                        subject = Some(node.byte_range());
                    }
                    entry.role = Some(role);
                    continue;
                }
            };
            owner = Some(node.id());
            entry.kind = Some(kind);
        }
        if let Some(owner) = owner {
            captures.entry(owner).or_default().subject = subject;
        }
    }
    let mut units: Vec<Unit> = Vec::new();
    let mut stack: Vec<Option<usize>> = Vec::new();
    let mut parent = None;
    let mut walk = root.walk();
    loop {
        budget.check().map_err(super::service::stop_error)?;
        let node = walk.node();
        let capture = captures.remove(&node.id()).unwrap_or_default();
        let damaged = node.is_error() || node.is_missing();
        let kind = if damaged {
            Kind::Unknown
        } else {
            capture.kind.unwrap_or_else(|| classify(node))
        };
        let role = capture.role.unwrap_or_else(|| role(node, walk.field_name()));
        stack.push(parent);
        // Wrappers with no semantic role contribute only their children.
        if damaged || capture.kind.is_some() || role != Role::Other
            || node.child_count() == 0 || matches!(kind, Kind::Literal | Kind::Type | Kind::Control)
        {
            let index = units.len();
            units.push(Unit {
                text: capture.text.filter(|_| !node.has_error()),
                kind,
                role,
                parent,
                bytes: node.byte_range(),
                subject: capture.subject.or_else(|| {
                    matches!(kind, Kind::Binding | Kind::Field | Kind::Type | Kind::Assignment)
                        .then(|| super::diff::subject(node).map(|n| n.byte_range())).flatten()
                }),
                subtree_end: index + 1,
            });
            parent = Some(index);
        }
        if !damaged && !matches!(kind, Kind::Comment | Kind::Literal) && walk.goto_first_child() {
            continue;
        }
        loop {
            let outer = stack.pop().expect("one frame per entered node");
            if parent != outer && let Some(index) = parent {
                units[index].subtree_end = units.len();
            }
            parent = outer;
            if walk.goto_next_sibling() {
                break;
            }
            if !walk.goto_parent() {
                budget.check().map_err(super::service::stop_error)?;
                timer.finish(Outcome::Completed, units.len(), source.source().bytes().len());
                return Ok(units.into());
            }
        }
    }
}

fn role(node: Node<'_>, field: Option<&str>) -> Role {
    if node.is_named() && let Some(parent) = node.parent() {
        match parent.kind() {
            "parameters" | "formal_parameters" => return Role::Parameter,
            "arguments" => return Role::Argument,
            "variable_list" => return Role::Name,
            "expression_list" => return Role::Value,
            _ => {}
        }
    }
    match field {
        Some("name" | "pattern") => Role::Name,
        Some("left" | "function") => Role::Target,
        Some("value" | "right") => Role::Value,
        Some("field" | "key") => Role::Key,
        Some("body") => Role::Body,
        Some("condition") => Role::Condition,
        _ => Role::Other,
    }
}

/// Normalize non-captured grammar leaves and transparent statement wrappers.
pub(super) fn classify(node: Node<'_>) -> Kind {
    match node.kind() {
        "function_item" | "function_declaration" | "method_definition"
        | "function_signature_item" | "arrow_function" | "function_expression" => Kind::Function,
        "class_declaration" | "interface_declaration" | "type_alias_declaration"
        | "impl_item" | "trait_item" | "struct_item" | "enum_item" | "type_item" => Kind::Type,
        "let_declaration" | "lexical_declaration" | "variable_declaration"
        | "variable_declarator" | "const_item" | "static_item" => Kind::Binding,
        "assignment_expression" | "assignment_statement" | "augmented_assignment_expression" => Kind::Assignment,
        "return_statement" | "return_expression" => Kind::Return,
        "call_expression" | "function_call" | "new_expression" => Kind::Call,
        "object" | "struct_expression" | "table_constructor" => Kind::Object,
        "pair" | "field" | "field_initializer" | "field_declaration"
        | "property_signature" | "public_field_definition" => Kind::Field,
        "array" | "array_expression" | "tuple_expression" | "arguments" => Kind::Sequence,
        "if_statement" | "if_expression" | "for_statement" | "for_expression"
        | "for_in_statement" | "while_statement" | "while_expression"
        | "match_expression" | "switch_statement" | "loop_expression" => Kind::Control,
        "comment" | "line_comment" | "block_comment" => Kind::Comment,
        "string" | "string_literal" | "raw_string_literal" | "number" | "true" | "false"
        | "nil" | "null" | "char_literal" | "integer_literal" | "float_literal"
        | "boolean_literal" => Kind::Literal,
        "statement_block" | "block" | "class_body" | "declaration_list"
        | "formal_parameters" | "parameters" | "parameter" | "required_parameter"
        | "optional_parameter" | "expression_statement" | "export_statement" => Kind::Expression,
        kind if kind.ends_with("identifier") || kind == "shorthand_property_identifier_pattern" => Kind::Identifier,
        kind if kind.ends_with("_expression") => Kind::Expression,
        _ if !node.is_named() => Kind::Punctuation,
        _ => Kind::Unknown,
    }
}
