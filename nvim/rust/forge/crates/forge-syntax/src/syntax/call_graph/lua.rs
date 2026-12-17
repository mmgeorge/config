//! Lua functions, table methods and literal module bindings.

use super::{
    Arc, CallGraph, CallKind, CallSite, CallTarget, Callable, Export, HashMap, Node, ParsedSource,
    SyntaxError, WorkBudget, span, stop_error,
};

#[derive(Clone, Copy, Default)]
struct Context {
    scope: usize,
    owner: Option<usize>,
}

#[derive(Default)]
struct Scope {
    parent: Option<usize>,
    bindings: HashMap<String, Vec<(usize, CallTarget)>>,
    receiver: Option<String>,
}

struct Index<'a> {
    text: &'a str,
    scopes: Vec<Scope>,
    graph: CallGraph,
}

impl Index<'_> {
    fn bind(&mut self, scope: usize, name: String, start: usize, target: CallTarget) {
        self.scopes[scope].bindings.entry(name).or_default().push((start, target));
    }

    fn function(&mut self, node: Node<'_>, context: &mut Context) {
        let mut scope = Scope { parent: Some(context.scope), ..Scope::default() };
        if let Some((name, position)) = function_name(node, self.text) {
            let identity = match context.owner {
                Some(owner) => format!("{}.{name}", self.graph.callables[owner].identity),
                None => name.clone(),
            };
            let key = name.replace(':', ".");
            let index = self.graph.callables.len();
            self.graph.callables.push(Callable {
                identity,
                name: key.rsplit('.').next().unwrap().to_owned(),
                definition: span(position),
                fingerprint: Some(super::fingerprint(self.text, node)),
                calls: Vec::new(),
            });
            // A method may call a sibling installed later on the same module.
            let start = if key.contains('.') { 0 } else { position.start_byte() };
            self.bind(context.scope, key, start, CallTarget::Local(index));
            scope.receiver = name.rsplit_once(':').map(|(table, _)| table.to_owned());
            context.owner = Some(index);
        }
        // Anonymous closures inherit ownership but their parameters still shadow outer bindings.
        if let Some(parameters) = node.child_by_field_name("parameters") {
            for name in parameters.named_children(&mut parameters.walk()) {
                if name.kind() == "identifier" {
                    scope.bindings.insert(
                        self.text[name.byte_range()].to_owned(),
                        vec![(0, CallTarget::Ambiguous)],
                    );
                }
            }
        }
        context.scope = self.scopes.len();
        self.scopes.push(scope);
    }

    fn variables(&mut self, list: Node<'_>, scope: usize) {
        let values = list.next_named_sibling().filter(|next| next.kind() == "expression_list");
        for (i, name) in list.named_children(&mut list.walk()).enumerate() {
            if name.kind() != "identifier" {
                continue;
            }
            let value = values.and_then(|values| values.named_child(u32::try_from(i).ok()?));
            if value.is_some_and(|value| value.kind() == "function_definition") {
                continue;
            }
            let target = value
                .and_then(|value| self.resolve(value, scope))
                .filter(|target| matches!(target, CallTarget::Import { .. } | CallTarget::Local(_)))
                .unwrap_or(CallTarget::Ambiguous);
            self.bind(
                scope,
                self.text[name.byte_range()].to_owned(),
                values.unwrap_or(list).end_byte(),
                target,
            );
        }
    }

    fn resolve(&self, node: Node<'_>, scope: usize) -> Option<CallTarget> {
        if let Some(source) = module(node, self.text) {
            return Some(import(source, "default"));
        }
        let field = member(node);
        if let Some(field) = field
            && let Some(table) = node.child_by_field_name("table")
            && let Some(source) = module(table, self.text)
        {
            return Some(import(source, &self.text[field.byte_range()]));
        }
        if field.is_none() && node.kind() != "identifier" {
            return None;
        }
        let mut key = self.text[node.byte_range()].replace(':', ".");
        let mut current = Some(scope);
        while let Some(index) = current {
            let scope = &self.scopes[index];
            let binding = |name: &str| {
                scope.bindings.get(name)?.iter().rev()
                    .find(|(start, _)| *start <= node.start_byte())
                    .map(|(_, target)| target.clone())
            };
            if let Some(target) = binding(&key) {
                return Some(target);
            }
            if let Some((table, name)) = key.split_once('.') {
                if let Some(target) = binding(table) {
                    return Some(match target {
                        CallTarget::Import { source, name: alias, .. } if alias == "default" => {
                            import(&source, name)
                        }
                        _ => CallTarget::Ambiguous,
                    });
                }
                if table == "self" && let Some(receiver) = &scope.receiver {
                    key = format!("{receiver}.{name}");
                }
            }
            current = scope.parent;
        }
        (!builtin(&key)).then_some(CallTarget::Unknown)
    }

    fn exports(&mut self, value: Node<'_>) {
        match value.kind() {
            "identifier" => {
                let name = &self.text[value.byte_range()];
                let prefix = format!("{name}.");
                for key in self.scopes[0].bindings.keys() {
                    let Some(export) = key.strip_prefix(&prefix) else { continue };
                    if let [(_, target)] = self.scopes[0].bindings[key].as_slice() {
                        self.graph.exports.push(Export {
                            name: export.to_owned(),
                            member: None,
                            target: target.clone(),
                        });
                    }
                }
                if let Some(target @ CallTarget::Local(_)) = self.resolve(value, 0) {
                    self.graph.exports.push(Export { name: "default".into(), member: None, target });
                }
            }
            "table_constructor" => {
                for field in value.named_children(&mut value.walk()) {
                    let Some(name) = field.child_by_field_name("name") else { continue };
                    let Some(value) = field.child_by_field_name("value") else { continue };
                    let target = if value.kind() == "function_definition" {
                        self.resolve(name, 0)
                    } else {
                        self.resolve(value, 0)
                    };
                    if let Some(target) = target {
                        self.graph.exports.push(Export {
                            name: self.text[name.byte_range()].to_owned(),
                            member: None,
                            target,
                        });
                    }
                }
            }
            _ => {}
        }
    }
}

pub(super) fn extract(tree: &ParsedSource, budget: &WorkBudget) -> Result<CallGraph, SyntaxError> {
    let text = tree.source().text();
    let mut index = Index { text, scopes: vec![Scope::default()], graph: CallGraph::default() };
    let mut pending = vec![(tree.root_node(), Context::default())];
    let mut sites = Vec::new();
    let mut returned = None;
    while let Some((node, mut context)) = pending.pop() {
        budget.check().map_err(stop_error)?;
        match node.kind() {
            "function_declaration" | "function_definition" => index.function(node, &mut context),
            "block" => {
                index.scopes.push(Scope { parent: Some(context.scope), ..Scope::default() });
                context.scope = index.scopes.len() - 1;
            }
            "variable_list" => index.variables(node, context.scope),
            "function_call" => {
                if let Some(owner) = context.owner
                    && let Some(name) = node.child_by_field_name("name")
                    && (name.kind() == "identifier" || member(name).is_some())
                {
                    sites.push((owner, context.scope, name, node));
                }
            }
            "return_statement" if context.scope == 0 => {
                returned = node.named_child(0).and_then(|list| list.named_child(0));
            }
            _ => {}
        }
        let start = pending.len();
        pending.extend(node.named_children(&mut node.walk()).map(|child| (child, context)));
        pending[start..].reverse();
    }
    if let Some(value) = returned {
        index.exports(value);
    }
    for (owner, scope, name, call) in sites {
        budget.check().map_err(stop_error)?;
        let mut callee = name;
        let mut target = index.resolve(name, scope);
        // Only the unshadowed builtins invoke their first argument. Other
        // function-valued arguments remain references, including error handlers.
        if target.is_none() && matches!(&text[name.byte_range()], "pcall" | "xpcall")
            && let Some(arguments) = call.child_by_field_name("arguments")
            && let Some(first) = arguments.named_children(&mut arguments.walk()).find(|node| !node.is_extra())
            && (first.kind() == "identifier" || member(first).is_some())
        {
            callee = first;
            target = index.resolve(first, scope);
        }
        if let Some(target) = target {
            index.graph.callables[owner].calls.push(CallSite {
                kind: CallKind::Call,
                expression: text[callee.byte_range()].replace(['\r', '\n'], " "),
                span: span(call),
                target,
            });
        }
    }
    Ok(index.graph)
}

pub(super) fn modules(tree: &ParsedSource, budget: &WorkBudget) -> Result<Arc<[String]>, SyntaxError> {
    let mut sources = Vec::new();
    let mut pending = vec![tree.root_node()];
    while let Some(node) = pending.pop() {
        budget.check().map_err(stop_error)?;
        if let Some(source) = module(node, tree.source().text()) {
            sources.push(source.to_owned());
        }
        let start = pending.len();
        pending.extend(node.named_children(&mut node.walk()));
        pending[start..].reverse();
    }
    Ok(sources.into())
}

fn member(node: Node<'_>) -> Option<Node<'_>> {
    match node.kind() {
        "dot_index_expression" => node.child_by_field_name("field"),
        "method_index_expression" => node.child_by_field_name("method"),
        _ => None,
    }
}

fn assignment(node: Node<'_>) -> Option<Node<'_>> {
    let list = node.parent().filter(|list| list.kind() == "expression_list")?;
    let names = list.prev_named_sibling().filter(|names| names.kind() == "variable_list")?;
    let index = list.named_children(&mut list.walk()).position(|child| child == node)?;
    names.named_child(u32::try_from(index).ok()?)
}

fn function_name<'a>(node: Node<'a>, text: &str) -> Option<(String, Node<'a>)> {
    if let Some(name) = node.child_by_field_name("name").or_else(|| assignment(node)) {
        let position = member(name).unwrap_or(name);
        return (position.kind() == "identifier").then(|| (text[name.byte_range()].to_owned(), position));
    }
    let field = node.parent().filter(|parent| parent.kind() == "field")?;
    let name = field.child_by_field_name("name").filter(|name| name.kind() == "identifier")?;
    let table = field.parent()?;
    let key = &text[name.byte_range()];
    if let Some(binding) = assignment(table) {
        Some((format!("{}.{key}", &text[binding.byte_range()]), name))
    } else if table.parent()?.parent()?.kind() == "return_statement" {
        Some((key.to_owned(), name))
    } else {
        None
    }
}

fn module<'a>(node: Node<'_>, text: &'a str) -> Option<&'a str> {
    if node.kind() != "function_call" || &text[node.child_by_field_name("name")?.byte_range()] != "require" {
        return None;
    }
    let arguments = node.child_by_field_name("arguments")?;
    let value = arguments.named_child(0)?;
    if arguments.named_child_count() != 1 || value.kind() != "string" {
        return None;
    }
    let quoted = &text[value.byte_range()];
    quoted.starts_with(['\'', '"']).then(|| &quoted[1..quoted.len() - 1])
}

fn import(source: &str, name: &str) -> CallTarget {
    CallTarget::Import { source: source.to_owned(), name: name.to_owned(), member: None }
}

fn builtin(name: &str) -> bool {
    matches!(name,
        "assert" | "collectgarbage" | "dofile" | "error" | "getfenv" | "getmetatable"
        | "ipairs" | "load" | "loadfile" | "loadstring" | "module" | "next" | "pairs"
        | "pcall" | "print" | "rawequal" | "rawget" | "rawlen" | "rawset" | "require"
        | "select" | "setfenv" | "setmetatable" | "tonumber" | "tostring" | "type"
        | "unpack" | "xpcall"
    ) || name.split_once('.').is_some_and(|(table, _)| matches!(table,
        "coroutine" | "debug" | "io" | "math" | "os" | "package" | "string" | "table" | "utf8"
    ))
}
