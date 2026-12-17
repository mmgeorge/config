//! Rust module sources keep their authored prefixes (`crate::util`, `super`,
//! `self::service`). An associated call uses the type as name and the method
//! as member. Resolving a module to a file belongs to the snapshot reader.

use super::{
    CallGraph, CallKind, CallSite, CallTarget, Callable, Export, ImportSet, ParsedSource,
    SyntaxError, WorkBudget, span, stop_error,
};
use std::collections::{BTreeSet, HashMap};
use std::sync::Arc;
use tree_sitter::Node;

#[derive(Clone, Copy, Default)]
struct Context<'tree> {
    owner: Option<usize>,
    receiver: Option<&'tree str>,
    namespace: Option<usize>,
}

#[derive(Default)]
struct Index<'tree> {
    graph: CallGraph,
    names: HashMap<usize, HashMap<String, CallTarget>>,
    variables: HashMap<(usize, &'tree str), Vec<(usize, Option<&'tree str>)>>,
    namespaces: Vec<String>,
}

impl<'tree> Index<'tree> {
    fn bind(&mut self, scope: usize, name: String, target: CallTarget) {
        self.names
            .entry(scope)
            .or_default()
            .entry(name)
            .and_modify(|existing| *existing = CallTarget::Ambiguous)
            .or_insert(target);
    }

    fn imports(&mut self, tree: &'tree ParsedSource, budget: &WorkBudget) -> Result<(), SyntaxError> {
        let imports = ImportSet::extract(tree, tree.source().text(), tree.language(), budget)?;
        for item in imports.statement {
            let Some(scope) = item.node.parent() else { continue };
            for leaf in item.leaf {
                let Some((name, path)) = leaf.path.split_last() else { continue };
                let alias = leaf.alias.unwrap_or_else(|| "*".into());
                let target = CallTarget::Import {
                    source: if leaf.glob { leaf.path.join("::") } else { path.join("::") },
                    name: if leaf.glob { "*".into() } else { name.clone() },
                    member: None,
                };
                if scope.kind() == "source_file" && (item.export || item.visibility.is_some()) {
                    self.graph.exports.push(Export {
                        name: alias.clone(),
                        member: None,
                        target: target.clone(),
                    });
                }
                if !leaf.glob {
                    self.bind(scope.id(), alias, target);
                }
            }
        }
        Ok(())
    }

    fn function(&mut self, node: Node<'tree>, text: &'tree str, context: &mut Context<'tree>) {
        let Some(token) = node.child_by_field_name("name") else { return };
        let name = &text[token.byte_range()];
        let member = context.receiver.filter(|_| context.owner.is_none());
        let local = member.map_or_else(|| name.to_owned(), |kind| format!("{kind}::{name}"));
        let identity = if let Some(parent) = context.owner {
            format!("{}::{local}", self.graph.callables[parent].identity)
        } else if let Some(module) = context.namespace {
            format!("{}::{local}", self.namespaces[module])
        } else {
            local.clone()
        };
        let id = self.graph.callables.len();
        self.graph.callables.push(Callable {
            identity,
            name: name.to_owned(),
            definition: span(token),
            fingerprint: Some(super::fingerprint(text, node)),
            calls: Vec::new(),
        });
        let mut scope = node.parent();
        if member.is_some() {
            scope = scope.and_then(|body| body.parent()).and_then(|item| item.parent());
        }
        if let Some(scope) = scope {
            self.bind(scope.id(), local, CallTarget::Local(id));
            if scope.kind() == "source_file" {
                self.graph.exports.push(Export {
                    name: member.unwrap_or(name).to_owned(),
                    member: member.map(|_| name.to_owned()),
                    target: CallTarget::Local(id),
                });
            }
        }
        context.owner = Some(id);
        context.receiver = member;
    }

    fn variable(&mut self, node: Node<'tree>, text: &'tree str) {
        let Some(parent) = node.parent() else { return };
        let (scope, start, pattern) = match node.kind() {
            "let_declaration" => (parent, node.end_byte(), node.child_by_field_name("pattern")),
            "parameter" => (parent.parent().unwrap_or(parent), 0, node.child_by_field_name("pattern")),
            "identifier" if parent.kind() == "closure_parameters" => {
                (parent.parent().unwrap_or(parent), 0, Some(node))
            }
            _ => return,
        };
        if let Some(pattern) = pattern.filter(|pattern| pattern.kind() == "identifier") {
            let kind = node.child_by_field_name("type").and_then(|ty| type_name(ty, text));
            self.variables.entry((scope.id(), &text[pattern.byte_range()]))
                .or_default().push((start, kind));
        }
    }

    fn binding(&self, node: Node<'tree>, name: &'tree str) -> Option<CallTarget> {
        let mut ancestor = node.parent();
        while let Some(scope) = ancestor {
            if self.variables.get(&(scope.id(), name)).is_some_and(|variables| {
                variables.iter().any(|(start, _)| *start <= node.start_byte())
            }) {
                return Some(CallTarget::Ambiguous);
            }
            if let Some(target) = self.names.get(&scope.id()).and_then(|names| names.get(name)) {
                return Some(target.clone());
            }
            if scope.kind() == "mod_item" { break }
            ancestor = scope.parent();
        }
        None
    }

    fn receiver(&self, node: Node<'tree>, name: &'tree str) -> Option<&'tree str> {
        let mut ancestor = node.parent();
        while let Some(scope) = ancestor {
            if let Some(variables) = self.variables.get(&(scope.id(), name))
                && let Some((_, kind)) = variables.iter().rev().find(|(start, _)| *start <= node.start_byte())
            {
                return *kind;
            }
            ancestor = scope.parent();
        }
        None
    }

    fn resolve(
        &self,
        node: Node<'tree>,
        text: &'tree str,
        context: Context<'tree>,
    ) -> Option<CallTarget> {
        let expression = &text[node.byte_range()];
        let (path, name) = match node.kind() {
            "identifier" => {
                let target = self.binding(node, expression);
                if let Some(CallTarget::Import { source, .. }) = &target
                    && standard(source)
                {
                    return None;
                }
                if target.is_none() && matches!(expression, "Some" | "Ok" | "Err" | "drop") {
                    return None;
                }
                return target.or(Some(CallTarget::Unknown));
            }
            "field_expression" => {
                let value = node.child_by_field_name("value")?;
                let field = node.child_by_field_name("field")?;
                let receiver = &text[value.byte_range()];
                let kind = if receiver == "self" {
                    context.receiver
                } else {
                    self.receiver(node, receiver)
                };
                let Some(kind) = kind else { return Some(CallTarget::Ambiguous) };
                (kind, &text[field.byte_range()])
            }
            "scoped_identifier" => {
                let (path, name) = expression.rsplit_once("::")?;
                (if path == "Self" { context.receiver? } else { path }, name)
            }
            _ => return None,
        };
        let (module, ty) = path.rsplit_once("::").unwrap_or(("", path));
        if module.is_empty() {
            if let Some(CallTarget::Import { source, name: imported, .. }) = self.binding(node, ty) {
                return imported_call(&source, &imported, name);
            }
            let qualified = format!("{ty}::{name}");
            let mut ancestor = node.parent();
            while let Some(scope) = ancestor {
                if let Some(target) = self.names.get(&scope.id()).and_then(|names| names.get(&qualified)) {
                    return Some(target.clone());
                }
                ancestor = scope.parent();
            }
            if matches!(ty, "String" | "Vec" | "Box" | "Option" | "Result") {
                return None;
            }
        }
        if module.is_empty() && ty.starts_with(char::is_uppercase) {
            return Some(CallTarget::Ambiguous);
        }
        imported_call(module, ty, name)
    }
}

pub(super) fn extract(tree: &ParsedSource, budget: &WorkBudget) -> Result<CallGraph, SyntaxError> {
    let text = tree.source().text();
    let mut index = Index::default();
    index.imports(tree, budget)?;
    let mut stack = vec![(tree.root_node(), Context::default())];
    let mut sites = Vec::new();
    while let Some((node, mut context)) = stack.pop() {
        budget.check().map_err(stop_error)?;
        match node.kind() {
            "function_item" | "mod_item" | "impl_item" if test_item(node, text) => continue,
            "mod_item" => {
                if let Some(name) = node.child_by_field_name("name") {
                    let name = &text[name.byte_range()];
                    let path = context.namespace.map_or_else(
                        || name.to_owned(),
                        |id| format!("{}::{name}", index.namespaces[id]),
                    );
                    context.namespace = Some(index.namespaces.len());
                    index.namespaces.push(path);
                }
            }
            "trait_item" | "impl_item" => {
                context.receiver = node.child_by_field_name("type")
                    .or_else(|| node.child_by_field_name("name"))
                    .and_then(|ty| type_name(ty, text));
            }
            "function_item" => index.function(node, text, &mut context),
            "let_declaration" | "parameter" | "identifier" => index.variable(node, text),
            "call_expression" => {
                if let Some(owner) = context.owner
                    && let Some(function) = node.child_by_field_name("function")
                {
                    let callee = function.child_by_field_name("function").unwrap_or(function);
                    sites.push((owner, context, callee, span(node)));
                }
            }
            "macro_invocation" | "macro_definition" | "use_declaration" => continue,
            _ => {}
        }
        let start = stack.len();
        stack.extend(node.named_children(&mut node.walk()).map(|child| (child, context)));
        stack[start..].reverse();
    }
    for (owner, context, callee, span) in sites {
        budget.check().map_err(stop_error)?;
        if let Some(target) = index.resolve(callee, text, context) {
            index.graph.callables[owner].calls.push(CallSite {
                kind: CallKind::Call,
                expression: text[callee.byte_range()].replace(['\r', '\n'], " "),
                span,
                target,
            });
        }
    }
    Ok(index.graph)
}

pub(super) fn modules(tree: &ParsedSource, budget: &WorkBudget) -> Result<Arc<[String]>, SyntaxError> {
    let imports = ImportSet::extract(tree, tree.source().text(), tree.language(), budget)?;
    let mut paths = BTreeSet::new();
    for statement in imports.statement {
        for mut leaf in statement.leaf {
            if !leaf.glob {
                leaf.path.pop();
            }
            if !leaf.path.is_empty() {
                paths.insert(leaf.path.join("::"));
            }
        }
    }
    // A qualified call can bypass use declarations entirely.
    let text = tree.source().text();
    let mut stack = vec![tree.root_node()];
    while let Some(node) = stack.pop() {
        budget.check().map_err(stop_error)?;
        if node.kind() == "call_expression"
            && let Some(function) = node.child_by_field_name("function")
            && let Some((path, _)) = text[function.byte_range()].rsplit_once("::")
            && !standard(path)
        {
            let module = match path.rsplit_once("::") {
                Some((module, ty)) if ty.starts_with(char::is_uppercase) => module,
                _ => path,
            };
            if module != "Self" {
                paths.insert(module.to_owned());
            }
        }
        stack.extend(node.named_children(&mut node.walk()));
    }
    Ok(paths.into_iter().collect::<Vec<_>>().into())
}

fn standard(path: &str) -> bool {
    matches!(path.split("::").next(), Some("std" | "core" | "alloc"))
}

fn imported_call(module: &str, ty: &str, method: &str) -> Option<CallTarget> {
    if standard(module) || module.is_empty() && standard(ty) {
        return None;
    }
    let member = ty.starts_with(char::is_uppercase);
    let source = if member {
        module.to_owned()
    } else if module.is_empty() {
        ty.to_owned()
    } else {
        format!("{module}::{ty}")
    };
    Some(CallTarget::Import {
        source,
        name: if member { ty } else { method }.to_owned(),
        member: member.then(|| method.to_owned()),
    })
}

fn type_name<'a>(mut node: Node<'_>, text: &'a str) -> Option<&'a str> {
    while matches!(node.kind(), "reference_type" | "generic_type") {
        node = node.child_by_field_name("type")?;
    }
    matches!(node.kind(), "type_identifier" | "scoped_type_identifier")
        .then(|| &text[node.byte_range()])
}

fn test_item(node: Node<'_>, text: &str) -> bool {
    let mut previous = node.prev_named_sibling();
    while let Some(attribute) = previous {
        if attribute.kind() == "attribute_item" {
            let value: String = text[attribute.byte_range()].split_whitespace().collect();
            if matches!(value.as_str(), "#[test]" | "#[cfg(test)]" | "#[tokio::test]") {
                return true;
            }
        } else if !attribute.is_extra() {
            break;
        }
        previous = attribute.prev_named_sibling();
    }
    false
}
