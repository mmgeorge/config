//! Executable relationships in one immutable source. Local IDs index `CallGraph.callables`.

mod lua;
mod rust;

use super::imports::ImportSet;
use super::service::stop_error;
use super::{ParsedSource, SyntaxError, SyntaxLanguage};
use crate::workers::WorkBudget;
use std::collections::{BTreeMap, HashMap};
use std::ops::Range;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use tree_sitter::Node;

/// Exact UTF-8 source coordinates with a one-based line and zero-based byte column.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Span {
    pub bytes: Range<usize>,
    pub line: usize,
    pub column: usize,
}

/// Source-level operation at one site.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum CallKind {
    Call,
    Construct,
}

/// Binding evidence for a call. Imported names already account for local aliases.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub enum CallTarget {
    /// File-local index into `CallGraph.callables`.
    Local(usize),
    /// Exported value and optional static member, resolved by the snapshot reader.
    Import {
        source: String,
        name: String,
        member: Option<String>,
    },
    /// Unbound identifier, possibly a global.
    Unknown,
    /// Receiver, shadowed binding or overload with no unique destination.
    Ambiguous,
    /// Computed or otherwise unsupported expression.
    Unsupported,
}

/// One executable site, in source order within its lexical owner.
#[derive(Clone, Debug)]
pub struct CallSite {
    pub kind: CallKind,
    pub expression: String,
    pub span: Span,
    pub target: CallTarget,
}

/// One definition. Pair only unique identities on both sides.
#[derive(Clone, Debug)]
pub struct Callable {
    pub identity: String,
    pub name: String,
    pub definition: Span,
    /// Exact declaration content, independent of position. An implicit class
    /// constructor has no authored declaration to compare.
    pub fingerprint: Option<[u8; 32]>,
    pub calls: Vec<CallSite>,
}

fn fingerprint(text: &str, node: Node<'_>) -> [u8; 32] {
    use sha2::{Digest, Sha256};
    Sha256::digest(&text.as_bytes()[node.byte_range()]).into()
}

/// An export of a runtime value.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Export {
    /// Exported name or "*" for a star re-export.
    pub name: String,
    /// Static method on an exported class, if applicable.
    pub member: Option<String>,
    pub target: CallTarget,
}

/// File-local graph. A class maps to its constructor or the class name if implicit.
#[derive(Clone, Debug, Default)]
pub struct CallGraph {
    pub callables: Vec<Callable>,
    pub exports: Vec<Export>,
}

impl ParsedSource {
    /// Extract executable calls from a shared syntax root.
    pub fn call_graph(&self, budget: &WorkBudget) -> Result<Arc<CallGraph>, SyntaxError> {
        validate(self, budget)?;
        self.call_graph
            .get_or_try_init(|| extract(self, budget).map(Arc::new))
            .cloned()
    }

    /// Discover module dependencies for the source language.
    pub fn call_modules(&self, budget: &WorkBudget) -> Result<Arc<[String]>, SyntaxError> {
        validate(self, budget)?;
        self.call_modules
            .get_or_try_init(|| modules(self, budget))
            .cloned()
    }
}

/// Enumerate TypeScript lookup candidates for a joined, normalized path.
pub fn typescript_candidates(path: &Path) -> Vec<PathBuf> {
    let extension = path.extension().and_then(|extension| extension.to_str());
    let mut candidates = Vec::new();
    if matches!(extension, Some("js" | "jsx" | "mjs" | "cjs")) {
        let base = path.with_extension("");
        let extensions: &[&str] = match extension {
            Some("mjs") => &["mts", "d.mts"],
            Some("cjs") => &["cts", "d.cts"],
            _ => &["ts", "tsx", "d.ts"],
        };
        for extension in extensions {
            candidates.push(base.with_extension(extension));
        }
    } else if extension.is_none() {
        for extension in ["ts", "tsx", "d.ts"] {
            candidates.push(path.with_extension(extension));
        }
    } else if matches!(extension, Some("ts" | "tsx" | "mts" | "cts")) {
        candidates.push(path.to_owned());
    }
    for file in ["index.ts", "index.tsx", "index.d.ts"] {
        candidates.push(path.join(file));
    }
    candidates
}

/// Languages with a call extractor and module discovery.
pub fn supported(language: SyntaxLanguage) -> bool {
    matches!(
        language,
        SyntaxLanguage::Rust
            | SyntaxLanguage::Lua
            | SyntaxLanguage::Javascript
            | SyntaxLanguage::Typescript
            | SyntaxLanguage::Tsx
    )
}

fn validate(tree: &ParsedSource, budget: &WorkBudget) -> Result<(), SyntaxError> {
    budget.check().map_err(stop_error)?;
    if !supported(tree.language()) {
        return Err(SyntaxError::Language(tree.language().name().to_owned()));
    }
    if tree.root_node().has_error() {
        return Err(SyntaxError::Query(format!(
            "incomplete {} syntax",
            tree.language().name()
        )));
    }
    Ok(())
}

fn modules(tree: &ParsedSource, budget: &WorkBudget) -> Result<Arc<[String]>, SyntaxError> {
    match tree.language() {
        SyntaxLanguage::Rust => return rust::modules(tree, budget),
        SyntaxLanguage::Lua => return lua::modules(tree, budget),
        _ => {}
    }
    let mut modules = Vec::new();
    let root = tree.root_node();
    for node in root.named_children(&mut root.walk()) {
        budget.check().map_err(stop_error)?;
        if matches!(node.kind(), "import_statement" | "export_statement")
            && let Some(source) = node.child_by_field_name("source")
        {
            let text = &tree.source().text()[source.byte_range()];
            modules.push(text.trim_matches(['\'', '"']).to_owned());
        }
    }
    Ok(modules.into())
}

fn span(node: Node<'_>) -> Span {
    Span {
        bytes: node.byte_range(),
        line: node.start_position().row + 1,
        column: node.start_position().column,
    }
}

fn has_token(node: Node<'_>, token: &str) -> bool {
    node.children(&mut node.walk())
        .any(|child| child.kind() == token)
}

#[derive(Clone, Copy, Default)]
struct Context {
    scope: usize,
    function_scope: usize,
    owner: Option<usize>,
    receiver: Option<(usize, bool)>,
}

#[derive(Default)]
struct Scope {
    parent: Option<usize>,
    values: HashMap<String, CallTarget>,
    collections: HashMap<String, Collection>,
}

impl Scope {
    fn bind(&mut self, name: &str, target: CallTarget) {
        self.collections.remove(name);
        self.values
            .entry(name.to_owned())
            .and_modify(|existing| *existing = CallTarget::Ambiguous)
            .or_insert(target);
    }

    fn collection(&mut self, name: Node<'_>, declaration: Node<'_>, text: &str) {
        if name.kind() != "identifier" {
            return;
        }
        let value = declaration.child_by_field_name("value");
        let annotation = declaration
            .child_by_field_name("type")
            .and_then(|node| node.named_child(0));
        let collection = if value.is_some_and(|node| node.kind() == "array")
            || annotation.is_some_and(|node| node.kind() == "array_type")
        {
            Collection::Array
        } else if let Some(constructor) = value
            .filter(|node| node.kind() == "new_expression")
            .and_then(|node| node.child_by_field_name("constructor"))
        {
            match &text[constructor.byte_range()] {
                "Map" => Collection::Map,
                "Set" => Collection::Set,
                _ => return,
            }
        } else {
            return;
        };
        self.collections.insert(text[name.byte_range()].to_owned(), collection);
    }

    fn shadow(&mut self, pattern: Node<'_>, text: &str) {
        let mut pending = vec![pattern];
        while let Some(node) = pending.pop() {
            match node.kind() {
                "identifier" | "shorthand_property_identifier_pattern" => {
                    self.bind(&text[node.byte_range()], CallTarget::Ambiguous);
                }
                "pair_pattern" => pending.extend(node.child_by_field_name("value")),
                "assignment_pattern" | "object_assignment_pattern" => {
                    pending.extend(node.child_by_field_name("left"));
                }
                "required_parameter" | "optional_parameter" => {
                    if let Some(name) = node.child_by_field_name("pattern")
                        && name.kind() == "identifier"
                    {
                        self.bind(&text[name.byte_range()], CallTarget::Ambiguous);
                        self.collection(name, node, text);
                        continue;
                    }
                    pending.extend(node.child_by_field_name("pattern"));
                }
                "rest_pattern" | "object_pattern" | "array_pattern" | "formal_parameters" => {
                    pending.extend(node.named_children(&mut node.walk()));
                }
                _ => {}
            }
        }
    }
}

#[derive(Clone, Copy)]
enum Collection {
    Array,
    Map,
    Set,
}

impl Collection {
    fn contains(self, property: &str) -> bool {
        match self {
            Self::Array => matches!(
                property,
                "map" | "flatMap" | "filter" | "reduce" | "reduceRight" | "find"
                    | "findIndex" | "forEach" | "sort" | "some" | "every" | "push"
                    | "pop" | "shift" | "unshift" | "slice" | "splice" | "concat"
                    | "includes" | "indexOf" | "join" | "reverse" | "flat" | "at"
                    | "entries" | "keys" | "values"
            ),
            Self::Map => matches!(property, "get" | "set" | "has" | "delete" | "clear"
                | "forEach" | "entries" | "keys" | "values"),
            Self::Set => matches!(property, "add" | "has" | "delete" | "clear"
                | "forEach" | "entries" | "keys" | "values"),
        }
    }
}

struct Index<'tree> {
    text: &'tree str,
    scopes: Vec<Scope>,
    members: BTreeMap<(usize, bool), BTreeMap<&'tree str, CallTarget>>,
    graph: CallGraph,
}

impl<'tree> Index<'tree> {
    fn class(&mut self, context: &mut Context, node: Node<'tree>) {
        let name = node.child_by_field_name("name");
        let label = name.map(|name| self.text(name)).unwrap_or("default");
        let class = self.callable(
            self.qualify(context.owner, label),
            label.to_owned(),
            span(name.unwrap_or(node)),
        );
        if name.is_some() && node.kind() != "class" {
            self.scopes[context.scope].bind(label, CallTarget::Local(class));
        }
        if let Some(export) = node
            .parent()
            .filter(|parent| parent.kind() == "export_statement")
        {
            let name = if has_token(export, "default") {
                "default"
            } else {
                label
            };
            self.export(name.to_owned(), CallTarget::Local(class));
        }
        context.scope = self.scope(context.scope);
        context.owner = Some(class);
        context.receiver = Some((class, false));
        self.scopes[context.scope].bind(label, CallTarget::Local(class));
    }

    fn function(&mut self, context: &mut Context, node: Node<'tree>) {
        let parent = node.parent().expect("callable has an enclosing source");
        let field = matches!(parent.kind(), "public_field_definition" | "field_definition");
        let bound = parent.kind() == "variable_declarator" || field;
        let declaration = matches!(
            node.kind(),
            "function_declaration" | "generator_function_declaration"
        );
        let method = node.kind() == "method_definition" && parent.kind() == "class_body";
        let static_member = has_token(if field { parent } else { node }, "static");
        let receiver = context.receiver.filter(|_| method || field);
        let name = if bound {
            parent.child_by_field_name("name").or_else(|| parent.child_by_field_name("property"))
        } else {
            None
        }
        .or_else(|| node.child_by_field_name("name"));
        let default = parent.kind() == "export_statement" && has_token(parent, "default");
        // A callback has a lexical scope but no independent matching identity.
        // In particular, a property key on an object literal is not a binding.
        if name.is_none() && !default {
            self.function_scope(context, node);
            if node.kind() != "arrow_function" {
                context.receiver = None;
            }
            return;
        }
        let label = name.map(|name| self.text(name)).unwrap_or("default").to_owned();
        let id = if let Some((class, _)) = receiver
            && method
            && !static_member
            && label == "constructor"
        {
            self.graph.callables[class].definition = span(name.unwrap_or(node));
            class
        } else {
            let identity = if receiver.is_some() && static_member {
                self.qualify(context.owner, &format!("static {label}"))
            } else {
                self.qualify(context.owner, &label)
            };
            let definition = name
                .or_else(|| {
                    node.children(&mut node.walk())
                        .find(|child| matches!(child.kind(), "=>" | "function"))
                })
                .unwrap_or(node);
            self.callable(identity, label, span(definition))
        };
        self.graph.callables[id].fingerprint = Some(fingerprint(self.text, if bound { parent } else { node }));
        if let Some(name) = name {
            let local = self.text(name);
            if let Some((class, _)) = receiver {
                if !has_token(node, "get") && !has_token(node, "set") {
                    self.members
                        .entry((class, static_member))
                        .or_default()
                        .entry(local)
                        .and_modify(|previous| *previous = CallTarget::Ambiguous)
                        .or_insert(CallTarget::Local(id));
                }
            } else if declaration || parent.kind() == "variable_declarator" {
                let scope = if bound && is_var(parent) {
                    context.function_scope
                } else {
                    context.scope
                };
                self.scopes[scope].bind(local, CallTarget::Local(id));
            }
        }
        let exported = if bound {
            parent.parent().and_then(|statement| statement.parent())
        } else {
            Some(parent)
        };
        if exported.is_some_and(|node| node.kind() == "export_statement") {
            let label = if default {
                "default".into()
            } else {
                self.graph.callables[id].name.clone()
            };
            self.export(label, CallTarget::Local(id));
        }
        self.function_scope(context, node);
        context.owner = Some(id);
        if method || field {
            context.receiver = receiver.map(|(class, _)| (class, static_member));
        } else if node.kind() != "arrow_function" {
            context.receiver = None;
        }
        if node.kind() == "function_expression"
            && let Some(name) = node.child_by_field_name("name")
        {
            let local = self.text(name);
            self.scopes[context.scope].bind(local, CallTarget::Local(id));
        }
    }

    fn function_scope(&mut self, context: &mut Context, node: Node<'tree>) {
        context.scope = self.scope(context.scope);
        context.function_scope = context.scope;
        if let Some(parameters) = node
            .child_by_field_name("parameters")
            .or_else(|| node.child_by_field_name("parameter"))
        {
            self.scopes[context.scope].shadow(parameters, self.text);
        }
    }

    fn text(&self, node: Node<'tree>) -> &'tree str {
        &self.text[node.byte_range()]
    }

    fn scope(&mut self, parent: usize) -> usize {
        let index = self.scopes.len();
        self.scopes.push(Scope {
            parent: Some(parent),
            values: HashMap::new(),
            collections: Default::default(),
        });
        index
    }

    fn lookup(&self, mut scope: usize, name: &str) -> CallTarget {
        loop {
            let current = &self.scopes[scope];
            if let Some(found) = current.values.get(name) {
                return found.clone();
            }
            let Some(parent) = current.parent else {
                return CallTarget::Unknown;
            };
            scope = parent;
        }
    }

    fn member(&self, receiver: (usize, bool), name: &str) -> CallTarget {
        self.members
            .get(&receiver)
            .and_then(|members| members.get(name))
            .cloned()
            .unwrap_or(CallTarget::Ambiguous)
    }

    // Never infer a built-in from a method name alone. A parameter or import
    // named Map, Error, etc. takes precedence over the global.
    fn builtin(&self, mut scope: usize, callee: Node<'tree>) -> bool {
        let global = |scope, name| self.lookup(scope, name) == CallTarget::Unknown;
        if callee.kind() == "identifier" {
            let name = self.text(callee);
            return matches!(
                name,
                "Array" | "Object" | "String" | "Number" | "Boolean" | "BigInt"
                    | "Symbol" | "Map" | "Set" | "WeakMap" | "WeakSet" | "Date"
                    | "Promise" | "RegExp" | "Error" | "RangeError" | "TypeError"
                    | "SyntaxError" | "ReferenceError" | "parseInt" | "parseFloat"
                    | "isNaN" | "isFinite"
            ) && global(scope, name);
        }
        let (Some(mut object), Some(property)) = (
            callee.child_by_field_name("object"),
            callee.child_by_field_name("property"),
        ) else {
            return false;
        };
        let property = self.text(property);
        // Array-preserving chains still need a known array at their base.
        // An application method named map or filter is insufficient evidence.
        let mut chained = false;
        while object.kind() == "call_expression" {
            let Some(method) = object.child_by_field_name("function") else { return false };
            let (Some(base), Some(name)) = (
                method.child_by_field_name("object"),
                method.child_by_field_name("property"),
            ) else { return false };
            if !matches!(self.text(name), "map" | "flatMap" | "filter" | "slice"
                | "concat" | "sort" | "reverse" | "flat" | "splice")
            {
                return false;
            }
            chained = true;
            object = base;
        }
        if object.kind() == "array" {
            return Collection::Array.contains(property);
        }
        if object.kind() != "identifier" {
            return false;
        }
        let name = self.text(object);
        loop {
            let current = &self.scopes[scope];
            if let Some(collection) = current.collections.get(name) {
                if chained && !matches!(collection, Collection::Array) {
                    return false;
                }
                return collection.contains(property) && match collection {
                    Collection::Array => true,
                    Collection::Map => global(scope, "Map"),
                    Collection::Set => global(scope, "Set"),
                };
            }
            if current.values.contains_key(name) {
                return false;
            }
            let Some(parent) = current.parent else { break };
            scope = parent;
        }
        !chained && matches!(
            name,
            "Math" | "JSON" | "Array" | "Object" | "Number" | "String" | "Date"
                | "Promise" | "Reflect" | "console"
        )
    }

    fn resolve(&self, context: Context, node: Node<'tree>) -> CallTarget {
        if node.kind() == "identifier" {
            return self.lookup(context.scope, self.text(node));
        }
        if node.kind() != "member_expression" {
            return CallTarget::Unsupported;
        }
        let (Some(object), Some(property)) = (
            node.child_by_field_name("object"),
            node.child_by_field_name("property"),
        ) else {
            return CallTarget::Unsupported;
        };
        let property = self.text(property);
        match object.kind() {
            "this" => context
                .receiver
                .map(|receiver| self.member(receiver, property))
                .unwrap_or(CallTarget::Ambiguous),
            "identifier" => match self.lookup(context.scope, self.text(object)) {
                CallTarget::Local(class) => self.member((class, true), property),
                CallTarget::Import { source, name, .. } if name == "*" => CallTarget::Import {
                    source,
                    name: property.to_owned(),
                    member: None,
                },
                CallTarget::Import { source, name, .. } => CallTarget::Import {
                    source,
                    name,
                    member: Some(property.to_owned()),
                },
                _ => CallTarget::Ambiguous,
            },
            _ => CallTarget::Ambiguous,
        }
    }

    fn callable(&mut self, identity: String, name: String, definition: Span) -> usize {
        let index = self.graph.callables.len();
        self.graph.callables.push(Callable {
            identity,
            name,
            definition,
            fingerprint: None,
            calls: Vec::new(),
        });
        index
    }

    fn qualify(&self, owner: Option<usize>, name: &str) -> String {
        match owner {
            Some(parent) => format!("{}.{name}", self.graph.callables[parent].identity),
            None => name.to_owned(),
        }
    }

    fn export(&mut self, name: String, target: CallTarget) {
        self.graph.exports.push(Export {
            name,
            member: None,
            target,
        });
    }

    fn link_modules(&mut self, tree: &ParsedSource, budget: &WorkBudget) -> Result<(), SyntaxError> {
        let imports = ImportSet::extract(tree, self.text, tree.language(), budget)?;
        let mut local_exports = Vec::new();
        for statement in imports.statement {
            budget.check().map_err(stop_error)?;
            if statement.display_only
                || statement.node.parent() != Some(tree.root_node())
                || has_token(statement.node, "type")
                || statement.node.child_by_field_name("declaration").is_some()
            {
                continue;
            }
            for leaf in statement.leaf {
                budget.check().map_err(stop_error)?;
                let point = tree_sitter::Point::new(
                    leaf.position.line as usize - 1,
                    leaf.position.column as usize,
                );
                if statement
                    .node
                    .descendant_for_point_range(point, point)
                    .and_then(|node| node.parent())
                    .is_some_and(|parent| {
                        matches!(parent.kind(), "import_specifier" | "export_specifier")
                            && has_token(parent, "type")
                    })
                {
                    continue;
                }
                let name = if leaf.glob || leaf.namespace {
                    "*".to_owned()
                } else if let Some(name) = leaf.path.first() {
                    name.clone()
                } else {
                    continue;
                };
                let alias = leaf.alias.unwrap_or_else(|| name.clone());
                if let Some(source) = &statement.origin {
                    let target = CallTarget::Import {
                        source: source.clone(),
                        name,
                        member: None,
                    };
                    if statement.export {
                        self.export(alias, target);
                    } else {
                        self.scopes[0].bind(&alias, target);
                    }
                } else if statement.export {
                    local_exports.push((alias, name));
                }
            }
        }
        for (alias, local) in local_exports {
            self.export(alias, self.lookup(0, &local));
        }
        let mut methods = Vec::new();
        for export in &self.graph.exports {
            if let CallTarget::Local(class) = &export.target
                && let Some(members) = self.members.get(&(*class, true))
            {
                for (member, target) in members {
                    methods.push(Export {
                        name: export.name.clone(),
                        member: Some((*member).to_owned()),
                        target: target.clone(),
                    });
                }
            }
        }
        self.graph.exports.extend(methods);
        Ok(())
    }
}

fn is_var(node: Node<'_>) -> bool {
    node.parent()
        .is_some_and(|parent| parent.kind() == "variable_declaration")
}

fn extract(tree: &ParsedSource, budget: &WorkBudget) -> Result<CallGraph, SyntaxError> {
    match tree.language() {
        SyntaxLanguage::Rust => return rust::extract(tree, budget),
        SyntaxLanguage::Lua => return lua::extract(tree, budget),
        _ => {}
    }
    let text = tree.source().text();
    let mut index = Index {
        text,
        scopes: vec![Scope::default()],
        members: BTreeMap::new(),
        graph: CallGraph::default(),
    };
    let mut pending = vec![(tree.root_node(), Context::default())];
    let mut sites = Vec::new();
    while let Some((node, mut context)) = pending.pop() {
        budget.check().map_err(stop_error)?;
        match node.kind() {
            "class_declaration" | "abstract_class_declaration" | "class" => {
                index.class(&mut context, node);
            }
            "function_declaration" | "generator_function_declaration" | "generator_function"
            | "method_definition" | "function_expression" | "arrow_function" => {
                index.function(&mut context, node);
            }
            "statement_block" | "for_statement" | "for_in_statement" | "catch_clause"
            | "switch_body" => {
                context.scope = index.scope(context.scope);
                if let Some(pattern) = node
                    .child_by_field_name("parameter")
                    .or_else(|| node.child_by_field_name("left"))
                {
                    index.scopes[context.scope].shadow(pattern, text);
                }
            }
            "variable_declarator" => {
                if let Some(name) = node.child_by_field_name("name")
                    && !node.child_by_field_name("value").is_some_and(|value| {
                        matches!(
                            value.kind(),
                            "arrow_function" | "function_expression" | "generator_function"
                        )
                    })
                {
                    let scope = if is_var(node) {
                        context.function_scope
                    } else {
                        context.scope
                    };
                    index.scopes[scope].shadow(name, text);
                    index.scopes[scope].collection(name, node, text);
                }
            }
            "call_expression" | "new_expression" => {
                let (kind, field) = if node.kind() == "new_expression" {
                    (CallKind::Construct, "constructor")
                } else {
                    (CallKind::Call, "function")
                };
                if let Some(owner) = context.owner
                    && let Some(callee) = node.child_by_field_name(field)
                {
                    sites.push((owner, context, kind, callee, span(node)));
                }
            }
            "type_annotation" | "type_arguments" | "type_parameters" | "interface_declaration"
            | "type_alias_declaration" | "ambient_declaration" | "import_statement" => continue,
            _ => {}
        }
        let start = pending.len();
        pending.extend(
            node.named_children(&mut node.walk())
                .map(|child| (child, context)),
        );
        pending[start..].reverse();
    }
    index.link_modules(tree, budget)?;
    // Bind after collecting every declaration, including hoisted functions and
    // block bindings that shadow an outer name before their first assignment.
    for (owner, context, kind, callee, span) in sites {
        budget.check().map_err(stop_error)?;
        let target = index.resolve(context, callee);
        if target == CallTarget::Unsupported || index.builtin(context.scope, callee) {
            continue;
        }
        index.graph.callables[owner].calls.push(CallSite {
            kind,
            expression: text[callee.byte_range()].replace(['\r', '\n'], " "),
            span,
            target,
        });
    }
    Ok(index.graph)
}
