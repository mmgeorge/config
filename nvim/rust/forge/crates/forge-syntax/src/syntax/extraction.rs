//! Syntax evidence for a newly introduced helper replacing an inline initializer.
use super::{DiffUnit, ParsedSource, SyntaxLanguage};
use crate::source::{SourceCoordinate, SourceSide};
use std::{collections::HashMap, ops::Range};
use tree_sitter::Node;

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

#[derive(Default)]
struct Index<'a> {
    functions: HashMap<Scope<'a>, Option<Node<'a>>>,
    bindings: Bindings<'a>,
}

impl<'a> Index<'a> {
    fn scan(source: &'a ParsedSource) -> Self {
        let text = source.source().text();
        let mut index = Self::default();
        let mut stack = vec![(source.root_node(), None, None)];
        while let Some((node, mut class, mut function)) = stack.pop() {
            let name = || {
                node.child_by_field_name("name")
                    .map(|key| &text[key.byte_range()])
            };
            match node.kind() {
                "impl_item" => {
                    if node.child_by_field_name("trait").is_some() {
                        continue;
                    }
                    class = node
                        .child_by_field_name("type")
                        .map(|name| &text[name.byte_range()]);
                    function = None;
                }
                "class_declaration" | "class" => {
                    class = name();
                    function = None;
                }
                "method_definition" | "function_declaration" | "function_item" => {
                    if function.is_some() {
                        continue;
                    }
                    let Some(name) = name() else { continue };
                    let key = (class, name);
                    index
                        .functions
                        .entry(key)
                        .and_modify(|item| *item = None)
                        .or_insert(Some(node));
                    function = Some(key);
                }
                "let_declaration" => {
                    if let (Some(scope), Some(key)) =
                        (function, node.child_by_field_name("pattern"))
                        && key.kind() == "identifier"
                    {
                        index
                            .bindings
                            .entry((scope, &text[key.byte_range()]))
                            .and_modify(|item| *item = None)
                            .or_insert(Some(node));
                    }
                }
                "lexical_declaration" | "variable_declaration" if node.named_child_count() == 1 => {
                    if let (Some(scope), Some(key)) = (
                        function,
                        node.named_child(0)
                            .and_then(|child| child.child_by_field_name("name")),
                    ) {
                        index
                            .bindings
                            .entry((scope, &text[key.byte_range()]))
                            .and_modify(|item| *item = None)
                            .or_insert(Some(node));
                    }
                }
                "closure_expression" | "arrow_function" | "function_expression" => continue,
                _ => {}
            }
            let mut cursor = node.walk();
            stack.extend(
                node.named_children(&mut cursor)
                    .filter(|c| c.named_child_count() > 0)
                    .map(|child| (child, class, function)),
            );
        }
        index
    }
}

impl ParsedSource {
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
        if self.language() != after.language()
            || !matches!(
                self.language(),
                SyntaxLanguage::Rust
                    | SyntaxLanguage::Javascript
                    | SyntaxLanguage::Typescript
                    | SyntaxLanguage::Tsx
            )
        {
            return Vec::new();
        }
        let old = Index::scan(self);
        let new = Index::scan(after);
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
                let rust = self.language() == SyntaxLanguage::Rust;
                let value = |node: Node<'a>| {
                    let declaration = if rust { node } else { node.named_child(0)? };
                    declaration.child_by_field_name("value")
                };
                let call = value(statement)?;
                let previous = value(original)?;
                if call.kind() != "call_expression"
                    || previous.start_position().row != original.start_position().row
                    || previous.end_position().row != original.end_position().row
                    || self.source().text()[original.start_byte()..previous.start_byte()].trim()
                        != text[statement.start_byte()..call.start_byte()].trim()
                    || self.source().text()[previous.end_byte()..original.end_byte()].trim()
                        != text[call.end_byte()..statement.end_byte()].trim()
                {
                    return None;
                }
                let target = call.child_by_field_name("function")?;
                let name = &text[target.byte_range()];
                let helper = match scope.0 {
                    Some(class) if rust => (
                        Some(class),
                        name.strip_prefix("self.")
                            .or_else(|| name.strip_prefix("Self::"))?,
                    ),
                    Some(class) => (Some(class), name.strip_prefix("this.")?),
                    None => (None, name),
                };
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
                    .is_some_and(|p| p.kind() == "self_parameter");
                if receiver != name.starts_with("self.")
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
}
