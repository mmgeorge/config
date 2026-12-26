//! Syntax evidence for a newly introduced helper replacing an inline initializer.
use super::{DiffUnit, LanguageCapability, ParsedSource, language::LanguageQueries};
use crate::source::{SourceCoordinate, SourceSide};
use std::{collections::HashMap, ops::Range};
use tree_sitter::{Node, QueryCursor, StreamingIterator};

pub struct ExtractionCandidate<'a> {
    pub original: DiffUnit<'a>,
    pub call: usize,
    pub expression: Range<usize>,
    pub original_column: usize,
    pub destination: DiffUnit<'a>,
    pub destination_name: SourceCoordinate,
    pub arguments: HashMap<&'a str, &'a str>,
}

type Scope<'a> = (Option<&'a str>, &'a str);
type Bindings<'a> = HashMap<(Scope<'a>, &'a str), Option<Node<'a>>>;

#[derive(Clone, Copy, PartialEq, Eq)]
enum CallKind {
    Free,
    Member,
    Receiver,
}

#[derive(Default)]
struct Index<'a> {
    functions: HashMap<Scope<'a>, Option<Node<'a>>>,
    bindings: Bindings<'a>,
    values: HashMap<usize, Node<'a>>,
    calls: HashMap<usize, (&'a str, CallKind)>,
    receiver_parameters: std::collections::HashSet<usize>,
}

impl<'a> Index<'a> {
    fn scan(source: &'a ParsedSource) -> Option<Self> {
        let query = LanguageQueries::of(source.language()).get(LanguageCapability::Extractions)?;
        let text = source.source().text();
        let mut index = Self::default();
        let mut containers = HashMap::new();
        let mut functions = HashMap::new();
        let mut boundaries = std::collections::HashSet::new();
        let mut bindings = Vec::new();
        let mut cursor = QueryCursor::new();
        let mut matches = cursor.matches(&query.query, source.root_node(), text.as_bytes());
        while let Some(m) = matches.next() {
            let capture = |name| {
                m.captures()
                    .iter()
                    .find(|c| query.query.capture_names()[c.index as usize] == name)
                    .map(|c| c.node)
            };
            let name = |n| capture(n).map(|node| &text[node.byte_range()]);
            if let Some(node) = capture("boundary") {
                boundaries.insert(node.id());
            } else if let (Some(node), Some(name)) = (capture("container"), name("container.name"))
            {
                containers.insert(node.id(), name);
            } else if let (Some(node), Some(name)) = (capture("function"), name("function.name")) {
                functions.insert(node.id(), (node, name));
            } else if let (Some(node), Some(name), Some(value)) = (
                capture("binding"),
                name("binding.name"),
                capture("binding.value"),
            ) {
                bindings.push((node, name));
                index.values.insert(node.id(), value);
            } else if let Some(node) = capture("receiver.parameter") {
                index.receiver_parameters.insert(node.id());
            } else if let Some(name) = name("call.name") {
                for (capture_name, kind) in [
                    ("call", CallKind::Free),
                    ("call.member", CallKind::Member),
                    ("call.receiver", CallKind::Receiver),
                ] {
                    if let Some(node) = capture(capture_name) {
                        index.calls.insert(node.id(), (name, kind));
                    }
                }
            }
        }
        let scope = |node: Node<'a>| {
            let mut function = None;
            let mut parent = node.parent();
            while let Some(owner) = parent {
                if boundaries.contains(&owner.id()) {
                    return None;
                }
                if let Some(&class) = containers.get(&owner.id()) {
                    return Some((Some(class), function));
                }
                if let Some((_, name)) = functions.get(&owner.id())
                    && function.replace(*name).is_some()
                {
                    return None;
                }
                parent = owner.parent();
            }
            Some((None, function))
        };
        for &(node, name) in functions.values() {
            if let Some((class, None)) = scope(node) {
                index
                    .functions
                    .entry((class, name))
                    .and_modify(|v| *v = None)
                    .or_insert(Some(node));
            }
        }
        for (node, name) in bindings {
            if let Some((class, Some(function))) = scope(node) {
                index
                    .bindings
                    .entry(((class, function), name))
                    .and_modify(|v| *v = None)
                    .or_insert(Some(node));
            }
        }
        Some(index)
    }
}

impl ParsedSource {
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
        let (Some(old), Some(new)) = (Index::scan(self), Index::scan(after)) else {
            return Vec::new();
        };
        let text = after.source().text();
        new.bindings
            .iter()
            .filter_map(|(key, statement)| {
                let &(scope, _) = key;
                let statement = (*statement)?;
                let original = (*old.bindings.get(key)?)?;
                old.functions.get(&scope)?.as_ref()?;
                let caller = (*new.functions.get(&scope)?)?;
                if original.start_position().row == original.end_position().row
                    || statement.start_position().row != statement.end_position().row
                {
                    return None;
                }
                let call = *new.values.get(&statement.id())?;
                let previous = *old.values.get(&original.id())?;
                let &(name, kind) = new.calls.get(&call.id())?;
                if previous.start_position().row != original.start_position().row
                    || previous.end_position().row != original.end_position().row
                    || self.source().text()[original.start_byte()..previous.start_byte()].trim()
                        != text[statement.start_byte()..call.start_byte()].trim()
                    || self.source().text()[previous.end_byte()..original.end_byte()].trim()
                        != text[call.end_byte()..statement.end_byte()].trim()
                {
                    return None;
                }
                if scope.0.is_none() != (kind == CallKind::Free) {
                    return None;
                }
                let helper = (scope.0, name);
                if old.functions.contains_key(&helper) {
                    return None;
                }
                let method = (*new.functions.get(&helper)?)?;
                // Resolve only siblings. A local or parameter can shadow a free
                // function even when a new function with that name exists.
                if caller.parent() != method.parent() {
                    return None;
                }
                if helper.0.is_none() {
                    if new.bindings.contains_key(&(scope, name)) {
                        return None;
                    }
                    let parameters = caller.child_by_field_name("parameters")?;
                    let mut cursor = parameters.walk();
                    if parameters.named_children(&mut cursor).any(|param| {
                        let key = param.child_by_field_name("pattern").unwrap_or(param);
                        &text[key.byte_range()] == name
                    }) {
                        return None;
                    }
                }
                if method.has_error() || statement.has_error() || original.has_error() {
                    return None;
                }
                let parameters = method.child_by_field_name("parameters")?;
                let args = call.child_by_field_name("arguments")?;
                let receiver = parameters
                    .named_child(0)
                    .is_some_and(|p| new.receiver_parameters.contains(&p.id()));
                if receiver != (kind == CallKind::Receiver)
                    || parameters.named_child_count()
                        != args.named_child_count() + usize::from(receiver)
                {
                    return None;
                }
                let mut arguments = HashMap::new();
                for i in 0..args.named_child_count() {
                    let argument = args.named_child(i as u32)?;
                    let param = parameters.named_child(i as u32 + u32::from(receiver))?;
                    let name = param.child_by_field_name("pattern").unwrap_or(param);
                    if argument.kind() == "identifier" && name.kind() == "identifier" {
                        arguments.insert(&text[name.byte_range()], &text[argument.byte_range()]);
                    }
                }
                let call_line = after.statement_lines(statement)?.start;
                self.statement_lines(original)?;
                after.statement_lines(method)?;
                let name = method.child_by_field_name("name")?.start_position();
                Some(ExtractionCandidate {
                    original: self.diff_units(original.byte_range())?.pop()?,
                    call: call_line,
                    expression: call.start_position().column..call.end_position().column,
                    original_column: previous.start_position().column,
                    destination: after.diff_units(method.byte_range())?.pop()?,
                    destination_name: SourceCoordinate {
                        side: SourceSide::New,
                        line: name.row,
                        byte_column: name.column,
                    },
                    arguments,
                })
            })
            .collect()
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
}
