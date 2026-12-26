//! Query-owned syntax roles, stored in source order without native node handles.
use super::{ParsedSource, SyntaxError, language::LanguageQueries, query::CompiledQuery};
use crate::profile::Outcome;
use crate::workers::WorkBudget;
use std::collections::HashMap;
use std::num::NonZeroU16;
use std::ops::{ControlFlow, Range};
use std::sync::Arc;
use tree_sitter::{Language, Node, QueryCursor, QueryCursorOptions, StreamingIterator};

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
            let Some(kind @ (Text::Documentation | Text::Code)) = unit.text else {
                continue;
            };
            let first = root
                .line
                .partition_point(|&start| start <= unit.bytes.start)
                .saturating_sub(1);
            let Some(line) = root.source_row(first) else {
                continue;
            };
            if kind == Text::Documentation {
                let body = line.trim_start();
                let Some(prefix @ ("///" | "//!")) = body.get(..3) else {
                    continue;
                };
                if docs
                    .as_ref()
                    .is_some_and(|doc| doc.first + doc.columns.len() != first || marker != prefix)
                    && let Some(previous) = docs.take()
                {
                    result.push(previous);
                }
                marker = prefix;
                let doc = docs.get_or_insert_with(|| Self {
                    kind,
                    language: SyntaxLanguage::Markdown,
                    first,
                    columns: Vec::new(),
                    source: String::new(),
                });
                let content = body[3..].strip_prefix(' ').unwrap_or(&body[3..]);
                doc.columns.push(line.len() - content.len());
                doc.source.push_str(content);
                doc.source.push('\n');
                continue;
            }
            let Some(open) = first.checked_sub(1).and_then(|row| root.source_row(row)) else {
                continue;
            };
            let Some(delimiter) = open.find(['`', '~']) else {
                continue;
            };
            let label = open[delimiter..]
                .trim_start_matches(['`', '~'])
                .trim()
                .split([',', ' ', '\t'])
                .next()
                .unwrap_or("");
            let language = match label {
                "" | "no_run" | "compile_fail" | "ignore" | "should_panic" | "edition2015"
                | "edition2018" | "edition2021" | "edition2024"
                    if rustdoc =>
                {
                    SyntaxLanguage::Rust
                }
                _ => {
                    let Some(language) = SyntaxLanguage::from_name(label) else {
                        continue;
                    };
                    language
                }
            };
            let mut child = Self {
                kind,
                language,
                first,
                columns: Vec::new(),
                source: String::new(),
            };
            let count = root.source().text()[unit.bytes.clone()].lines().count();
            for row in first..first + count {
                let Some(line) = root.source_row(row) else {
                    break;
                };
                let indent = line
                    .bytes()
                    .take(delimiter)
                    .take_while(|&b| b == b' ')
                    .count();
                let hidden =
                    rustdoc && language == SyntaxLanguage::Rust && line[indent..].starts_with("# ");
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

#[derive(Clone, Default)]
struct Capture {
    text: Option<Text>,
    kind: Option<Kind>,
    role: Option<Role>,
    subject: Option<Range<usize>>,
}

#[derive(Clone, Copy)]
enum CaptureTag {
    Text(Text),
    Kind(Kind),
    Role(Role),
    Ignore,
}

#[derive(Clone)]
struct FieldRule {
    field_id: NonZeroU16,
    child_kind: Option<u16>,
    role: Role,
    is_subject: bool,
}

#[derive(Clone)]
struct KindRule {
    kind: Option<Kind>,
    text: Option<Text>,
    fields: Vec<FieldRule>,
}

/// Precompiled per-language normalization table indexed by `kind_id` and `field_id`.
///
/// Simple single-node and parent-field patterns from `units.scm` resolve in O(1) without
/// running a Tree-sitter query. Only patterns with predicates or nested children fall back
/// to `complex_query`.
pub(super) struct UnitsTable {
    classify_by_id: Box<[Kind]>,
    parent_role_by_id: Box<[Role]>,
    field_role_by_id: Box<[Role]>,
    kind_rules: Box<[Vec<KindRule>]>,
    complex_query: Option<CompiledQuery>,
    complex_tags: Vec<CaptureTag>,
}

fn parse_capture_tag(name: &str) -> CaptureTag {
    match name {
        "text.prose" => CaptureTag::Text(Text::Prose),
        "text.heading" => CaptureTag::Text(Text::Heading),
        "text.header" => CaptureTag::Text(Text::Header),
        "text.row" => CaptureTag::Text(Text::Row),
        "text.cell" => CaptureTag::Text(Text::Cell),
        "text.rustdoc" => CaptureTag::Text(Text::Documentation),
        "text.code" => CaptureTag::Text(Text::Code),
        "unit.function" => CaptureTag::Kind(Kind::Function),
        "unit.type" => CaptureTag::Kind(Kind::Type),
        "unit.binding" => CaptureTag::Kind(Kind::Binding),
        "unit.assignment" => CaptureTag::Kind(Kind::Assignment),
        "unit.return" => CaptureTag::Kind(Kind::Return),
        "unit.call" => CaptureTag::Kind(Kind::Call),
        "unit.object" => CaptureTag::Kind(Kind::Object),
        "unit.field" => CaptureTag::Kind(Kind::Field),
        "unit.sequence" => CaptureTag::Kind(Kind::Sequence),
        "unit.expression" => CaptureTag::Kind(Kind::Expression),
        "unit.control" => CaptureTag::Kind(Kind::Control),
        "unit.comment" => CaptureTag::Kind(Kind::Comment),
        "unit.name" => CaptureTag::Role(Role::Name),
        "unit.body" => CaptureTag::Role(Role::Body),
        "unit.target" => CaptureTag::Role(Role::Target),
        "unit.key" => CaptureTag::Role(Role::Key),
        "unit.condition" => CaptureTag::Role(Role::Condition),
        "unit.value" => CaptureTag::Role(Role::Value),
        "unit.arguments" => CaptureTag::Role(Role::Argument),
        _ => CaptureTag::Ignore,
    }
}

fn split_top_level_forms(source: &str) -> Vec<&str> {
    let mut forms = Vec::new();
    let bytes = source.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        while i < bytes.len() && bytes[i].is_ascii_whitespace() {
            i += 1;
        }
        if i >= bytes.len() {
            break;
        }
        if bytes[i] == b';' {
            while i < bytes.len() && bytes[i] != b'\n' {
                i += 1;
            }
            continue;
        }
        let start = i;
        let mut depth = 0i32;
        let mut in_string = false;
        while i < bytes.len() {
            let b = bytes[i];
            if in_string {
                if b == b'\\' {
                    i += 2;
                    continue;
                }
                if b == b'"' {
                    in_string = false;
                }
                i += 1;
                continue;
            }
            match b {
                b'"' => in_string = true,
                b';' => {
                    while i < bytes.len() && bytes[i] != b'\n' {
                        i += 1;
                    }
                    continue;
                }
                b'(' | b'[' => depth += 1,
                b')' | b']' => {
                    depth -= 1;
                    if depth == 0 {
                        i += 1;
                        // Consume trailing `@capture` tags on the same form.
                        while i < bytes.len() {
                            let ws = i;
                            while i < bytes.len() && bytes[i].is_ascii_whitespace() {
                                i += 1;
                            }
                            if i < bytes.len() && bytes[i] == b'@' {
                                i += 1;
                                while i < bytes.len()
                                    && (bytes[i].is_ascii_alphanumeric()
                                        || bytes[i] == b'_'
                                        || bytes[i] == b'.'
                                        || bytes[i] == b'-')
                                {
                                    i += 1;
                                }
                            } else {
                                i = ws;
                                break;
                            }
                        }
                        break;
                    }
                }
                _ => {}
            }
            i += 1;
        }
        forms.push(source[start..i].trim());
    }
    forms
}

/// Try to compile a single top-level S-expression into `kind_rules`.
/// Returns `false` if the pattern is complex (predicates, nested children, etc.).
fn try_compile_simple_form(
    grammar: &Language,
    form: &str,
    kind_rules: &mut [Vec<KindRule>],
) -> bool {
    if form.contains('#') || form.contains('"') {
        return false;
    }
    // Split trailing `@capture`
    let Some(at_pos) = form.rfind('@') else {
        return false;
    };
    let head = form[..at_pos].trim();
    let cap_name = form[at_pos + 1..].trim();
    if cap_name.contains(char::is_whitespace) || head.is_empty() {
        return false;
    }
    let (owner_kind, owner_text) = match parse_capture_tag(cap_name) {
        CaptureTag::Kind(kind) => (Some(kind), None),
        CaptureTag::Text(text) => (
            Some(if text == Text::Documentation {
                Kind::Comment
            } else {
                Kind::Expression
            }),
            Some(text),
        ),
        _ => return false,
    };
    // Case A: Alternation `[(a) (b) ...] @cap`
    if head.starts_with('[') && head.ends_with(']') {
        let inner = head[1..head.len() - 1].trim();
        let items = split_top_level_forms(inner);
        if items.is_empty() {
            return false;
        }
        let mut ids = Vec::with_capacity(items.len());
        for item in items {
            if !item.starts_with('(') || !item.ends_with(')') {
                return false;
            }
            let name = item[1..item.len() - 1].trim();
            if name.is_empty()
                || name.contains(char::is_whitespace)
                || name.contains('(')
                || name.contains(':')
            {
                return false;
            }
            let id = grammar.id_for_node_kind(name, true);
            if id == 0 {
                return false;
            }
            ids.push(id as usize);
        }
        for id in ids {
            kind_rules[id].push(KindRule {
                kind: owner_kind,
                text: owner_text,
                fields: Vec::new(),
            });
        }
        return true;
    }
    // Case B: `(node_kind)` or `(node_kind field: (_) @role ...)`
    if !head.starts_with('(') || !head.ends_with(')') {
        return false;
    }
    let inner = head[1..head.len() - 1].trim();
    let mut rest = inner;
    let node_name_end = rest
        .find(|c: char| c.is_ascii_whitespace() || c == '(' || c == ')')
        .unwrap_or(rest.len());
    let node_name = &rest[..node_name_end];
    if node_name.is_empty() {
        return false;
    }
    let node_id = grammar.id_for_node_kind(node_name, true);
    if node_id == 0 {
        return false;
    }
    rest = rest[node_name_end..].trim_start();
    let mut fields = Vec::new();
    while !rest.is_empty() {
        let Some(colon) = rest.find(':') else {
            return false;
        };
        let field_name = rest[..colon].trim();
        if field_name.is_empty() || field_name.contains(char::is_whitespace) {
            return false;
        }
        let Some(field_id) = grammar.field_id_for_name(field_name) else {
            return false;
        };
        rest = rest[colon + 1..].trim_start();
        if !rest.starts_with('(') {
            return false;
        }
        let Some(close) = rest.find(')') else {
            return false;
        };
        let child_spec = rest[1..close].trim();
        if child_spec.contains('(') || child_spec.contains(char::is_whitespace) {
            return false;
        }
        let child_kind = if child_spec == "_" {
            None
        } else {
            let cid = grammar.id_for_node_kind(child_spec, true);
            if cid == 0 {
                return false;
            }
            Some(cid)
        };
        rest = rest[close + 1..].trim_start();
        if !rest.starts_with('@') {
            return false;
        }
        rest = &rest[1..];
        let cap_end = rest
            .find(|c: char| c.is_ascii_whitespace())
            .unwrap_or(rest.len());
        let field_cap = &rest[..cap_end];
        rest = rest[cap_end..].trim_start();
        let CaptureTag::Role(role) = parse_capture_tag(field_cap) else {
            return false;
        };
        let is_subject = matches!(
            role,
            Role::Name | Role::Key | Role::Target | Role::Condition
        );
        fields.push(FieldRule {
            field_id,
            child_kind,
            role,
            is_subject,
        });
    }
    kind_rules[node_id as usize].push(KindRule {
        kind: owner_kind,
        text: owner_text,
        fields,
    });
    true
}

impl UnitsTable {
    pub(super) fn compile(grammar: &Language, source: &str) -> Option<Self> {
        let kind_count = grammar.node_kind_count();
        let mut classify_by_id = vec![Kind::Unknown; kind_count].into_boxed_slice();
        let mut parent_role_by_id = vec![Role::Other; kind_count].into_boxed_slice();
        for id in 0..kind_count {
            let is_named = grammar.node_kind_is_named(id as u16);
            let name = grammar.node_kind_for_id(id as u16).unwrap_or("");
            classify_by_id[id] = classify_name(name, is_named);
            parent_role_by_id[id] = match name {
                "parameters" | "formal_parameters" => Role::Parameter,
                "arguments" => Role::Argument,
                "variable_list" => Role::Name,
                "expression_list" => Role::Value,
                _ => Role::Other,
            };
        }
        let field_count = grammar.field_count();
        let mut field_role_by_id = vec![Role::Other; field_count + 1].into_boxed_slice();
        for id in 1..=field_count {
            let name = grammar.field_name_for_id(id as u16).unwrap_or("");
            field_role_by_id[id] = match name {
                "name" | "pattern" => Role::Name,
                "left" | "function" => Role::Target,
                "value" | "right" => Role::Value,
                "field" | "key" => Role::Key,
                "body" => Role::Body,
                "condition" => Role::Condition,
                _ => Role::Other,
            };
        }
        let mut kind_rules = vec![Vec::new(); kind_count].into_boxed_slice();
        let mut complex_source = String::new();
        for form in split_top_level_forms(source) {
            if !try_compile_simple_form(grammar, form, &mut kind_rules) {
                complex_source.push_str(form);
                complex_source.push('\n');
            }
        }
        let (complex_query, complex_tags) = if complex_source.is_empty() {
            (None, Vec::new())
        } else {
            let compiled = CompiledQuery::new(grammar, &complex_source).ok()?;
            let tags = compiled
                .query
                .capture_names()
                .iter()
                .map(|name| parse_capture_tag(name))
                .collect();
            (Some(compiled), tags)
        };
        Some(Self {
            classify_by_id,
            parent_role_by_id,
            field_role_by_id,
            kind_rules,
            complex_query,
            complex_tags,
        })
    }

    fn match_rule(&self, node: Node<'_>) -> Option<&KindRule> {
        let rules = self.kind_rules.get(node.kind_id() as usize)?;
        let mut matched = None;
        for rule in rules {
            if rule.fields.iter().all(|f| {
                node.child_by_field_id(f.field_id.get())
                    .is_some_and(|child| f.child_kind.is_none_or(|k| child.kind_id() == k))
            }) {
                matched = Some(rule);
            }
        }
        matched
    }

    fn run_complex_query(
        &self,
        source: &ParsedSource,
        byte_range: Option<Range<usize>>,
        budget: &WorkBudget,
    ) -> Result<HashMap<usize, Capture>, SyntaxError> {
        let Some(query) = &self.complex_query else {
            return Ok(HashMap::new());
        };
        let mut captures = HashMap::<usize, Capture>::new();
        let mut cursor = QueryCursor::new();
        cursor.set_match_limit(u32::MAX);
        if let Some(range) = byte_range {
            cursor.set_byte_range(range);
        }
        let mut progress = |_: &tree_sitter::QueryCursorState| {
            if budget.check().is_ok() {
                ControlFlow::Continue(())
            } else {
                ControlFlow::Break(())
            }
        };
        let mut matches = cursor.matches_with_options(
            &query.query,
            source.root_node(),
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
                let tag = self.complex_tags[capture.index as usize];
                let entry = captures.entry(node.id()).or_default();
                match tag {
                    CaptureTag::Text(text) => {
                        entry.text = Some(text);
                        entry.kind.get_or_insert(if text == Text::Documentation {
                            Kind::Comment
                        } else {
                            Kind::Expression
                        });
                    }
                    CaptureTag::Kind(kind) => {
                        owner = Some(node.id());
                        entry.kind = Some(kind);
                    }
                    CaptureTag::Role(role) => {
                        if matches!(
                            role,
                            Role::Name | Role::Key | Role::Target | Role::Condition
                        ) {
                            subject = Some(node.byte_range());
                        }
                        entry.role = Some(role);
                    }
                    CaptureTag::Ignore => {}
                }
            }
            if let Some(owner) = owner {
                captures.entry(owner).or_default().subject = subject;
            }
        }
        Ok(captures)
    }
}

/// Zero-cost view over a `ParsedSource` resolving normalized roles via precompiled `kind_id`
/// tables and optional range-scoped complex query overlays.
pub struct SyntaxView<'tree> {
    source: &'tree ParsedSource,
    table: &'static UnitsTable,
    overlays: HashMap<usize, Capture>,
}

/// Zero-cost `Copy` wrapper around `tree_sitter::Node<'tree>` with normalized semantics.
#[derive(Clone, Copy)]
pub struct SyntaxNode<'tree> {
    node: Node<'tree>,
    field_id: Option<NonZeroU16>,
    view: &'tree SyntaxView<'tree>,
}

impl<'tree> SyntaxView<'tree> {
    /// Open a zero-cost view over `source`. Runs `complex_query` only if `source`'s language
    /// has predicate or nested patterns (none for JSON, TypeScript, Lua, Python, Go, etc.).
    pub fn new(
        source: &'tree ParsedSource,
        byte_range: Option<Range<usize>>,
        budget: &WorkBudget,
    ) -> Result<Option<Self>, SyntaxError> {
        let Some(table) = LanguageQueries::of(source.language()).units_table() else {
            return Ok(None);
        };
        let overlays = table.run_complex_query(source, byte_range, budget)?;
        Ok(Some(Self {
            source,
            table,
            overlays,
        }))
    }

    pub fn root(&'tree self) -> SyntaxNode<'tree> {
        SyntaxNode {
            node: self.source.root_node(),
            field_id: None,
            view: self,
        }
    }

    fn resolve_node(
        &self,
        node: Node<'_>,
        parent_rule: Option<&KindRule>,
        parent_kind_id: Option<u16>,
        field_id: Option<NonZeroU16>,
    ) -> (
        Kind,
        Role,
        Option<Text>,
        Option<Range<usize>>,
        bool,
        Option<&KindRule>,
    ) {
        let overlay = if self.overlays.is_empty() {
            None
        } else {
            self.overlays.get(&node.id())
        };
        let damaged = node.is_error() || node.is_missing();
        let rule = if damaged {
            None
        } else {
            self.table.match_rule(node)
        };
        let has_explicit_kind =
            overlay.is_some_and(|c| c.kind.is_some()) || rule.is_some_and(|r| r.kind.is_some());
        let kind = if damaged {
            Kind::Unknown
        } else if let Some(k) = overlay.and_then(|c| c.kind) {
            k
        } else if let Some(k) = rule.and_then(|r| r.kind) {
            k
        } else {
            self.table
                .classify_by_id
                .get(node.kind_id() as usize)
                .copied()
                .unwrap_or(Kind::Unknown)
        };
        let rule_role = field_id.and_then(|fid| {
            parent_rule?.fields.iter().find_map(|f| {
                (f.field_id == fid && f.child_kind.is_none_or(|k| node.kind_id() == k))
                    .then_some(f.role)
            })
        });
        let role = overlay
            .and_then(|c| c.role)
            .or(rule_role)
            .unwrap_or_else(|| {
                if node.is_named()
                    && let Some(pk) = parent_kind_id
                {
                    let pr = self
                        .table
                        .parent_role_by_id
                        .get(pk as usize)
                        .copied()
                        .unwrap_or(Role::Other);
                    if pr != Role::Other {
                        return pr;
                    }
                }
                field_id
                    .and_then(|fid| self.table.field_role_by_id.get(fid.get() as usize).copied())
                    .unwrap_or(Role::Other)
            });
        let text = overlay
            .and_then(|c| c.text)
            .or_else(|| rule.and_then(|r| r.text))
            .filter(|_| !node.has_error());
        let subject = overlay
            .and_then(|c| c.subject.clone())
            .or_else(|| {
                rule.and_then(|r| {
                    let mut found = None;
                    for f in &r.fields {
                        if f.is_subject
                            && let Some(child) = node.child_by_field_id(f.field_id.get())
                            && f.child_kind.is_none_or(|k| child.kind_id() == k)
                        {
                            found = Some(child.byte_range());
                        }
                    }
                    found
                })
            })
            .or_else(|| {
                matches!(
                    kind,
                    Kind::Binding | Kind::Field | Kind::Type | Kind::Assignment
                )
                .then(|| super::diff::subject(node).map(|n| n.byte_range()))
                .flatten()
            });
        let emitted = damaged
            || has_explicit_kind
            || role != Role::Other
            || node.child_count() == 0
            || matches!(kind, Kind::Literal | Kind::Type | Kind::Control);
        (kind, role, text, subject, emitted, rule)
    }
}

impl<'tree> SyntaxNode<'tree> {
    pub fn bytes(self) -> Range<usize> {
        self.node.byte_range()
    }

    pub fn kind(self) -> Kind {
        let parent = self.node.parent();
        let parent_rule = parent.and_then(|p| self.view.table.match_rule(p));
        let (kind, _, _, _, _, _) = self.view.resolve_node(
            self.node,
            parent_rule,
            parent.map(|p| p.kind_id()),
            self.field_id,
        );
        kind
    }

    pub fn subject(self) -> Option<Range<usize>> {
        let parent = self.node.parent();
        let parent_rule = parent.and_then(|p| self.view.table.match_rule(p));
        let (_, _, _, subject, _, _) = self.view.resolve_node(
            self.node,
            parent_rule,
            parent.map(|p| p.kind_id()),
            self.field_id,
        );
        subject
    }

    /// Resolve `(kind, role, subject, is_emitted)` in a single pass.
    pub fn summary(self) -> (Kind, Role, Option<Range<usize>>, bool) {
        let parent = self.node.parent();
        let parent_rule = parent.and_then(|p| self.view.table.match_rule(p));
        let (kind, role, _, subject, emitted, _) = self.view.resolve_node(
            self.node,
            parent_rule,
            parent.map(|p| p.kind_id()),
            self.field_id,
        );
        (kind, role, subject, emitted)
    }

    /// Visit immediate semantic children, stepping transparently through wrapper nodes.
    pub fn visit_semantic_children(self, mut visitor: impl FnMut(SyntaxNode<'tree>)) {
        let mut stack = vec![self.node];
        while let Some(current) = stack.pop() {
            let mut cursor = current.walk();
            if !cursor.goto_first_child() {
                continue;
            }
            let mut children = Vec::new();
            loop {
                let child = cursor.node();
                let fid = cursor.field_id();
                children.push((child, fid));
                if !cursor.goto_next_sibling() {
                    break;
                }
            }
            for (child, fid) in children.into_iter().rev() {
                let syn = SyntaxNode {
                    node: child,
                    field_id: fid,
                    view: self.view,
                };
                let (kind, _, _, emitted) = syn.summary();
                if emitted {
                    visitor(syn);
                } else if !child.is_error()
                    && !child.is_missing()
                    && !matches!(kind, Kind::Comment | Kind::Literal)
                {
                    stack.push(child);
                }
            }
        }
    }
}

/// Resolve roles using the precompiled `kind_id` / `field_id` table and optional complex query.
pub(super) fn collect(
    source: &ParsedSource,
    budget: &WorkBudget,
) -> Result<Arc<[Unit]>, SyntaxError> {
    let timer = budget.profile.measure("syntax.normalize");
    let Some(view) = SyntaxView::new(source, None, budget)? else {
        timer.finish(Outcome::Fallback, 0, source.source().bytes().len());
        return Ok(Arc::from([]));
    };
    let root = source.root_node();
    let mut units: Vec<Unit> = Vec::new();
    let mut stack: Vec<(Option<usize>, Option<&KindRule>, Option<u16>)> = Vec::new();
    let mut parent: Option<usize> = None;
    let mut parent_rule: Option<&KindRule> = None;
    let mut parent_kind_id: Option<u16> = None;
    let mut walk = root.walk();
    loop {
        budget.check().map_err(super::service::stop_error)?;
        let node = walk.node();
        let damaged = node.is_error() || node.is_missing();
        let (kind, role, text, subject, emitted, rule) =
            view.resolve_node(node, parent_rule, parent_kind_id, walk.field_id());
        stack.push((parent, parent_rule, parent_kind_id));
        if emitted {
            let index = units.len();
            units.push(Unit {
                text,
                kind,
                role,
                parent,
                bytes: node.byte_range(),
                subject,
                subtree_end: index + 1,
            });
            parent = Some(index);
        }
        parent_rule = rule;
        parent_kind_id = Some(node.kind_id());
        if !damaged && !matches!(kind, Kind::Comment | Kind::Literal) && walk.goto_first_child() {
            continue;
        }
        loop {
            let (outer_parent, outer_rule, outer_kind_id) =
                stack.pop().expect("one frame per entered node");
            if parent != outer_parent
                && let Some(index) = parent
            {
                units[index].subtree_end = units.len();
            }
            parent = outer_parent;
            parent_rule = outer_rule;
            parent_kind_id = outer_kind_id;
            if walk.goto_next_sibling() {
                break;
            }
            if !walk.goto_parent() {
                budget.check().map_err(super::service::stop_error)?;
                timer.finish(
                    Outcome::Completed,
                    units.len(),
                    source.source().bytes().len(),
                );
                return Ok(units.into());
            }
        }
    }
}

/// Normalize non-captured grammar leaves and transparent statement wrappers.
pub(super) fn classify(node: Node<'_>) -> Kind {
    classify_name(node.kind(), node.is_named())
}

fn classify_name(name: &str, is_named: bool) -> Kind {
    match name {
        "function_item"
        | "function_declaration"
        | "method_definition"
        | "function_signature_item"
        | "arrow_function"
        | "function_expression" => Kind::Function,
        "class_declaration"
        | "interface_declaration"
        | "type_alias_declaration"
        | "impl_item"
        | "trait_item"
        | "struct_item"
        | "enum_item"
        | "type_item" => Kind::Type,
        "let_declaration"
        | "lexical_declaration"
        | "variable_declaration"
        | "variable_declarator"
        | "const_item"
        | "static_item" => Kind::Binding,
        "assignment_expression" | "assignment_statement" | "augmented_assignment_expression" => {
            Kind::Assignment
        }
        "return_statement" | "return_expression" => Kind::Return,
        "call_expression" | "function_call" | "new_expression" => Kind::Call,
        "object" | "struct_expression" | "table_constructor" => Kind::Object,
        "pair"
        | "field"
        | "field_initializer"
        | "field_declaration"
        | "property_signature"
        | "public_field_definition" => Kind::Field,
        "array" | "array_expression" | "tuple_expression" | "arguments" => Kind::Sequence,
        "if_statement" | "if_expression" | "for_statement" | "for_expression"
        | "for_in_statement" | "while_statement" | "while_expression" | "match_expression"
        | "switch_statement" | "loop_expression" => Kind::Control,
        "comment" | "line_comment" | "block_comment" => Kind::Comment,
        "string" | "string_literal" | "raw_string_literal" | "number" | "true" | "false"
        | "nil" | "null" | "char_literal" | "integer_literal" | "float_literal"
        | "boolean_literal" => Kind::Literal,
        "statement_block"
        | "block"
        | "class_body"
        | "declaration_list"
        | "formal_parameters"
        | "parameters"
        | "parameter"
        | "required_parameter"
        | "optional_parameter"
        | "expression_statement"
        | "export_statement" => Kind::Expression,
        kind if kind.ends_with("identifier") || kind == "shorthand_property_identifier_pattern" => {
            Kind::Identifier
        }
        kind if kind.ends_with("_expression") => Kind::Expression,
        _ if !is_named => Kind::Punctuation,
        _ => Kind::Unknown,
    }
}
