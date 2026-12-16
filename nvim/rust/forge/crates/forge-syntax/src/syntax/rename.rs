//! Lexical evidence for renamed references in two complete versions of a file.
use super::{ParsedSource, SyntaxLanguage};
use crate::source::SourceSide;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::ops::Range;
use tree_sitter::Node;

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Space {
    Type,
    Value,
    Member,
}

/// One use of a paired declaration. Both versions share the old declaration's byte offset.
#[derive(Clone, Debug)]
pub struct RenameReference {
    /// UTF-8 byte range on this source line.
    pub columns: Range<usize>,
    /// Comparison-local identity, independent of spelling.
    pub declaration: usize,
}

/// Resolved uses by zero-based source row. Declaration names never appear here.
#[derive(Default, Debug)]
pub struct RenameReferences {
    old: BTreeMap<usize, Vec<RenameReference>>,
    new: BTreeMap<usize, Vec<RenameReference>>,
}

impl RenameReferences {
    /// Match lexical owners before pairing bindings. Leave unsupported syntax visible.
    pub fn between(before: &ParsedSource, after: &ParsedSource) -> Self {
        if before.language() != after.language()
            || !matches!(
                before.language(),
                SyntaxLanguage::Rust | SyntaxLanguage::Typescript | SyntaxLanguage::Tsx
            )
            || before.root_node().has_error()
            || after.root_node().has_error()
        {
            return Self::default();
        }
        let left = Index::scan(before);
        let right = Index::scan(after);
        let mut old = HashMap::new();
        let mut new = HashMap::new();
        let mut pending = vec![(0, 0)];
        while let Some((a, b)) = pending.pop() {
            let l = &left.scopes[a];
            let r = &right.scopes[b];
            for (key, child) in &l.anonymous {
                if let (Some(i), Some(Some(j))) = (child, r.anonymous.get(key)) {
                    pending.push((*i, *j));
                }
            }
            let removed = l.unmatched(r, left.text);
            let added = r.unmatched(l, right.text);
            for (key, entry) in &l.declarations {
                let Some(first) = entry else { continue };
                let Some(Some(second)) = r.declarations.get(key) else {
                    continue;
                };
                if first.node.kind() == second.node.kind()
                    && let (Some(i), Some(j)) = (first.inner, second.inner)
                {
                    pending.push((i, j))
                }
            }
            for (shape, first) in removed {
                let (Some(first), Some(Some(second))) = (first, added.get(&shape)) else {
                    continue;
                };
                old.insert(first.name.id(), first.name.start_byte());
                new.insert(second.name.id(), first.name.start_byte());
                if let (Some(i), Some(j)) = (first.inner, second.inner) {
                    pending.push((i, j))
                }
            }
        }
        if old.is_empty() {
            return Self::default();
        }
        Self {
            old: left.references(&old),
            new: right.references(&new),
        }
    }

    /// Get the uses on a zero-based line in source order.
    pub fn line(&self, side: SourceSide, line: usize) -> &[RenameReference] {
        let rows = match side {
            SourceSide::Old => &self.old,
            SourceSide::New => &self.new,
        };
        rows.get(&line).map_or(&[], Vec::as_slice)
    }

    /// Check whether both sides of a raw edit have candidate references.
    pub fn intersects(&self, old: Range<usize>, new: Range<usize>) -> bool {
        self.old.range(old).next().is_some() && self.new.range(new).next().is_some()
    }
}

#[derive(Clone, Copy)]
struct Declaration<'a> {
    name: Node<'a>,
    node: Node<'a>,
    inner: Option<usize>,
    space: Space,
}

#[derive(Eq, PartialEq, Hash)]
struct Shape<'a> {
    kind: u16,
    space: Space,
    prefix: &'a str,
    suffix: Vec<&'a str>,
    callback: Option<(&'a str, &'a str)>,
}

impl<'a> Declaration<'a> {
    fn shape(&self, text: &'a str) -> Shape<'a> {
        let callback = super::diff::callback(self.node, text);
        let mut suffix = Vec::new();
        if callback.is_none() {
            let mut start = self.name.end_byte();
            // A recursive type mentions its own name in the definition. Keep all other
            // tokens, including identically spelled property names and string literals.
            if self.space == Space::Type {
                let name = &text[self.name.byte_range()];
                let mut pending = vec![self.node];
                while let Some(node) = pending.pop() {
                    if node.start_byte() >= start
                        && node.kind() == "type_identifier"
                        && &text[node.byte_range()] == name
                    {
                        suffix.push(&text[start..node.start_byte()]);
                        start = node.end_byte();
                    } else {
                        let mut cursor = node.walk();
                        let offset = pending.len();
                        pending.extend(node.named_children(&mut cursor));
                        pending[offset..].reverse();
                    }
                }
            }
            suffix.push(&text[start..self.node.end_byte()]);
        }
        Shape {
            kind: self.node.kind_id(),
            space: self.space,
            prefix: &text[self.node.start_byte()..self.name.start_byte()],
            suffix,
            callback,
        }
    }
}

#[derive(Default)]
struct Scope<'a> {
    parent: Option<usize>,
    receiver: Option<usize>,
    implemented_type: Option<&'a str>,
    declarations: HashMap<(Space, &'a str), Option<Declaration<'a>>>,
    anonymous: HashMap<(u16, &'a str), Option<usize>>,
}

impl<'a> Scope<'a> {
    // Keep collisions as explicit blockers so lookup cannot fall through to an outer name.
    fn unmatched(
        &self,
        other: &Scope<'a>,
        text: &'a str,
    ) -> HashMap<Shape<'a>, Option<Declaration<'a>>> {
        let mut shapes = HashMap::new();
        for (key, entry) in &self.declarations {
            if !other.declarations.contains_key(key)
                && let Some(decl) = entry
            {
                unique(&mut shapes, decl.shape(text), *decl)
            }
        }
        shapes
    }
}

struct Index<'a> {
    text: &'a str,
    rust: bool,
    scopes: Vec<Scope<'a>>,
    names: HashSet<usize>,
    uses: Vec<(Node<'a>, usize)>,
    implementations: HashMap<(usize, &'a str), Option<usize>>,
}

impl<'a> Index<'a> {
    fn scan(source: &'a ParsedSource) -> Self {
        let text = source.source().text();
        let mut index = Self {
            text,
            rust: source.language() == SyntaxLanguage::Rust,
            scopes: vec![Scope::default()],
            names: HashSet::new(),
            uses: Vec::new(),
            implementations: HashMap::new(),
        };
        let mut work = vec![(source.root_node(), 0)];
        while let Some((node, scope)) = work.pop() {
            let kind = node.kind();
            if matches!(
                kind,
                "macro_invocation"
                    | "macro_definition"
                    | "attribute_item"
                    | "string"
                    | "comment"
                    | "line_comment"
                    | "block_comment"
                    | "export_clause"
                    | "import_statement"
            ) {
                continue;
            }
            // A local use can shadow a file-level type or value. Its alias and
            // import path are not uses of an enclosing lexical declaration.
            if kind == "use_declaration" {
                index.block_pattern(node, scope);
                continue;
            }
            let inner = index.enter(node, scope);
            if matches!(
                kind,
                "identifier" | "type_identifier" | "field_identifier" | "property_identifier"
            ) && !index.names.contains(&node.id())
            {
                index.uses.push((node, scope));
            }
            let mut cursor = node.walk();
            work.extend(node.named_children(&mut cursor).map(|child| (child, inner)));
        }
        index
    }

    fn enter(&mut self, node: Node<'a>, scope: usize) -> usize {
        use Space::*;
        let kind = node.kind();
        let parent = node.parent().map(|n| n.kind());
        let member = matches!(
            parent,
            Some(
                "class_body"
                    | "interface_body"
                    | "declaration_list"
                    | "field_declaration_list"
                    | "enum_body"
                    | "enum_variant_list"
            )
        );
        let declaration = match kind {
            "variable_declarator" | "const_item" | "static_item" => Some(("name", Value)),
            "let_declaration" | "parameter" | "required_parameter" | "optional_parameter" => {
                Some(("pattern", Value))
            }
            "function_declaration"
            | "generator_function_declaration"
            | "function_item"
            | "function_signature_item" => Some(("name", if member { Member } else { Value })),
            "type_parameter"
            | "type_alias_declaration"
            | "interface_declaration"
            | "class_declaration"
            | "abstract_class_declaration"
            | "enum_declaration"
            | "struct_item"
            | "enum_item"
            | "type_item"
            | "trait_item"
            | "union_item" => Some(("name", Type)),
            "method_definition"
            | "method_signature"
            | "public_field_definition"
            | "field_declaration"
            | "enum_variant"
            | "enum_assignment"
            | "property_signature"
                if member =>
            {
                Some(("name", Member))
            }
            "property_identifier" if parent == Some("enum_body") => Some(("", Member)),
            "identifier"
                if parent == Some("closure_parameters")
                    || parent == Some("arrow_function")
                        && node
                            .parent()
                            .and_then(|p| p.child_by_field_name("parameter"))
                            == Some(node) =>
            {
                Some(("", Value))
            }
            _ => None,
        };
        let name = declaration.and_then(|(field, space)| {
            let name = if field.is_empty() {
                node
            } else {
                node.child_by_field_name(field)?
            };
            Some((name, space))
        });
        let receiver = matches!(
            kind,
            "class_declaration" | "abstract_class_declaration" | "impl_item"
        );
        let boundary = receiver
            || matches!(
                kind,
                "block"
                    | "statement_block"
                    | "arrow_function"
                    | "closure_expression"
                    | "function_expression"
                    | "method_definition"
                    | "method_signature"
                    | "function_declaration"
                    | "generator_function_declaration"
                    | "function_item"
                    | "function_signature_item"
                    | "interface_declaration"
                    | "type_alias_declaration"
                    | "enum_declaration"
                    | "struct_item"
                    | "enum_item"
                    | "type_item"
                    | "trait_item"
                    | "union_item"
                    | "catch_clause"
                    | "for_statement"
                    | "for_in_statement"
                    | "for_expression"
                    | "match_arm"
                    | "mod_item"
            );
        let inner = if boundary {
            let id = self.scopes.len();
            let receiver = if receiver {
                Some(id)
            } else if matches!(kind, "function_expression" | "function_declaration") {
                None
            } else {
                self.scopes[scope].receiver
            };
            self.scopes.push(Scope {
                parent: Some(scope),
                receiver,
                ..Default::default()
            });
            if name.is_none() {
                let key = if kind == "impl_item" {
                    let ty = node
                        .child_by_field_name("type")
                        .map_or("", |n| &self.text[n.byte_range()]);
                    self.scopes[id].implemented_type = Some(ty);
                    if node.child_by_field_name("trait").is_none() {
                        unique(&mut self.implementations, (scope, ty), id);
                    }
                    &self.text[node.start_byte()
                        ..node
                            .child_by_field_name("body")
                            .map_or(node.end_byte(), |n| n.start_byte())]
                } else {
                    ""
                };
                unique(&mut self.scopes[scope].anonymous, (node.kind_id(), key), id)
            }
            id
        } else {
            scope
        };
        if let Some((key, space)) = name {
            if matches!(
                key.kind(),
                "identifier" | "type_identifier" | "property_identifier" | "field_identifier"
            ) {
                self.names.insert(key.id());
                let decl = Declaration {
                    node,
                    name: key,
                    space,
                    inner: boundary.then_some(inner),
                };
                let name = &self.text[key.byte_range()];
                unique(&mut self.scopes[scope].declarations, (space, name), decl);
            } else {
                self.block_pattern(key, scope)
            }
        }
        match kind {
            "catch_clause" => {
                if let Some(n) = node.child_by_field_name("parameter") {
                    self.block_pattern(n, inner)
                }
            }
            "for_in_statement" => {
                if let Some(n) = node.child_by_field_name("left") {
                    self.block_pattern(n, inner)
                }
            }
            "for_expression" | "match_arm" | "let_condition" => {
                if let Some(n) = node.child_by_field_name("pattern") {
                    self.block_pattern(n, inner)
                }
            }
            _ => {}
        }
        inner
    }

    fn block_pattern(&mut self, pattern: Node<'a>, scope: usize) {
        let mut stack = vec![pattern];
        while let Some(n) = stack.pop() {
            if matches!(
                n.kind(),
                "identifier" | "shorthand_property_identifier_pattern"
            ) {
                self.names.insert(n.id());
                self.scopes[scope]
                    .declarations
                    .insert((Space::Value, &self.text[n.byte_range()]), None);
                if pattern.kind() == "use_declaration" {
                    self.scopes[scope]
                        .declarations
                        .insert((Space::Type, &self.text[n.byte_range()]), None);
                }
            }
            let mut cursor = n.walk();
            stack.extend(n.named_children(&mut cursor))
        }
    }

    fn references(&self, paired: &HashMap<usize, usize>) -> BTreeMap<usize, Vec<RenameReference>> {
        let mut rows = BTreeMap::<usize, Vec<RenameReference>>::new();
        let names: HashSet<_> = self
            .scopes
            .iter()
            .flat_map(|scope| scope.declarations.values().flatten())
            .filter(|d| paired.contains_key(&d.name.id()))
            .map(|d| &self.text[d.name.byte_range()])
            .collect();
        for &(node, scope) in self.uses.iter().rev() {
            if names.contains(&self.text[node.byte_range()])
                && let Some(symbol) = self.resolve(node, scope)
                && let Some(&declaration) = paired.get(&symbol.name.id())
            {
                let point = node.start_position();
                rows.entry(point.row).or_default().push(RenameReference {
                    columns: point.column..node.end_position().column,
                    declaration,
                })
            }
        }
        rows
    }

    fn lookup(
        &self,
        mut scope: usize,
        name: &str,
        space: Space,
    ) -> Option<(usize, Declaration<'a>)> {
        loop {
            let current = &self.scopes[scope];
            if let Some(entry) = current.declarations.get(&(space, name)) {
                return Some((scope, (*entry)?));
            }
            if space == Space::Value
                && let Some(Some(decl)) = current.declarations.get(&(Space::Type, name))
                && matches!(
                    decl.node.kind(),
                    "class_declaration"
                        | "abstract_class_declaration"
                        | "enum_declaration"
                        | "struct_item"
                )
            {
                return Some((scope, *decl));
            }
            scope = current.parent?;
        }
    }

    fn resolve(&self, node: Node<'a>, scope: usize) -> Option<Declaration<'a>> {
        let name = &self.text[node.byte_range()];
        let parent = node.parent()?;
        let kind = parent.kind();
        if matches!(
            kind,
            "shorthand_field_initializer"
                | "field_pattern"
                | "object_pattern"
                | "pair_pattern"
                | "break_statement"
                | "continue_statement"
                | "labeled_statement"
                | "jsx_attribute"
                | "nested_type_identifier"
                | "meta_property"
        ) {
            return None;
        }
        let field = |key| parent.child_by_field_name(key);
        let qualified = matches!(kind, "scoped_identifier" | "scoped_type_identifier");
        if matches!(node.kind(), "field_identifier" | "property_identifier")
            || qualified && field("name") == Some(node)
        {
            let receiver = match kind {
                "member_expression" => field("object")?,
                "field_expression" => field("value")?,
                "scoped_identifier" | "scoped_type_identifier" => field("path")?,
                "field_initializer" => parent.parent()?.parent()?.child_by_field_name("name")?,
                _ => return None,
            };
            let owner = &self.text[receiver.byte_range()];
            if self.rust && matches!(owner, "self" | "Self") || !self.rust && owner == "this" {
                let id = self.scopes[scope].receiver?;
                if let Some(entry) = self.scopes[id].declarations.get(&(Space::Member, name)) {
                    return *entry;
                }
                let receiver = &self.scopes[id];
                let (_, decl) =
                    self.lookup(receiver.parent?, receiver.implemented_type?, Space::Type)?;
                return *self.scopes[decl.inner?]
                    .declarations
                    .get(&(Space::Member, name))?;
            }
            let space = if self.rust && (qualified || kind == "field_initializer") {
                Space::Type
            } else {
                Space::Value
            };
            let (mut container, mut decl) = self.lookup(scope, owner, space)?;
            if decl.space == Space::Value {
                let ty = decl.node.child_by_field_name("type")?;
                let ty = if matches!(ty.kind(), "type_annotation" | "reference_type") {
                    ty.named_child(0)?
                } else {
                    ty
                };
                (container, decl) =
                    self.lookup(container, &self.text[ty.byte_range()], Space::Type)?;
            }
            let members = &self.scopes[decl.inner?].declarations;
            if let Some(entry) = members.get(&(Space::Member, name)) {
                return *entry;
            }
            let implementation = (*self
                .implementations
                .get(&(container, &self.text[decl.name.byte_range()]))?)?;
            return *self.scopes[implementation]
                .declarations
                .get(&(Space::Member, name))?;
        }
        let space = if node.kind() == "type_identifier"
            || self.rust && qualified && field("path") == Some(node)
        {
            Space::Type
        } else {
            Space::Value
        };
        let (_, decl) = self.lookup(scope, name, space)?;
        // An initializer can read an earlier binding, including an outer name in Rust.
        if matches!(decl.node.kind(), "let_declaration" | "variable_declarator")
            && node.start_byte() < decl.node.end_byte()
        {
            return None;
        }
        Some(decl)
    }
}

fn unique<K: std::hash::Hash + Eq, V>(map: &mut HashMap<K, Option<V>>, key: K, value: V) {
    map.entry(key)
        .and_modify(|entry| *entry = None)
        .or_insert(Some(value));
}
