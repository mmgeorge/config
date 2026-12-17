//! File-local Rust identities and edit detection independent of inference.

use std::collections::{BTreeSet, HashMap};

use forge_call_analysis::{Declaration, Location};
use ra_ap_syntax::{AstNode, Edition, SourceFile, SyntaxNode, SyntaxToken, ast::{self, HasGenericArgs, HasName}};
use sha2::{Digest, Sha256};

pub(super) fn collect(
    path: &str,
    text: &str,
    declarations: &mut Vec<Declaration>,
    candidates: &mut usize,
) -> BTreeSet<String> {
    let file = SourceFile::parse(text, Edition::CURRENT).tree();
    let mut imports = HashMap::new();
    let mut wrappers = BTreeSet::new();
    let mut lines = vec![0];
    lines.extend(text.match_indices('\n').map(|(index, _)| index + 1));
    for node in file.syntax().descendants() {
        if let Some(tree) = ast::UseTree::cast(node.clone())
            && tree.use_tree_list().is_none()
            && let Some(path) = tree.path()
            && let Some(name) = path.segment().and_then(|segment| segment.name_ref())
        {
            let outer = node.ancestors().filter_map(ast::UseTree::cast)
                .filter_map(|item| item.path()).last().unwrap_or(path);
            if let Some(root) = outer.first_segment().and_then(|segment| segment.name_ref()) {
                let binding = tree.rename().and_then(|rename| rename.name())
                    .map_or_else(|| name.text().to_string(), |alias| alias.text().to_string());
                imports.insert(binding, root.text().to_string());
            }
        }
        if let Some(path) = ast::PathType::cast(node.clone()).and_then(|ty| ty.path())
            && path.segment().and_then(|segment| segment.generic_arg_list()).is_some()
            && let Some(root) = path.first_segment().and_then(|segment| segment.name_ref())
        {
            wrappers.insert(root.text().to_string());
        }
        if ast::CallableExpr::can_cast(node.kind()) {
            *candidates += 1;
        }
        let Some(function) = ast::Fn::cast(node) else { continue };
        let Some(name) = function.name() else { continue };
        let Some(identity) = identity(&function) else { continue };
        let offset = usize::from(name.syntax().text_range().start());
        let line = lines.partition_point(|&start| start <= offset);
        let mut digest = Sha256::new();
        for token in tokens(function.syntax()) {
            digest.update(token.text().len().to_le_bytes());
            digest.update(token.text().as_bytes());
        }
        declarations.push(Declaration {
            identity,
            name: match method_owner(&function) {
                Some(owner) => format!("{owner}::{}", name.text()),
                None => name.text().to_owned(),
            },
            location: Location { path: path.to_owned(), offset },
            line,
            column: offset - lines[line - 1],
            fingerprint: digest.finalize().into(),
        });
    }
    wrappers.into_iter().map(|name| imports.remove(&name).unwrap_or(name)).collect()
}

// Only direct associated items get a prefix. A function nested in a
// method body is a free function, even when it shares the method's name.
fn method_owner(function: &ast::Fn) -> Option<String> {
    let items = ast::AssocItemList::cast(function.syntax().parent()?)?;
    let owner = items.syntax().parent()?;
    if let Some(interface) = ast::Trait::cast(owner.clone()) {
        return Some(interface.name()?.text().to_owned());
    }
    let receiver = ast::Impl::cast(owner)?.self_ty()?;
    if let ast::Type::PathType(path) = &receiver
        && let Some(name) = path.path()?.segment()?.name_ref()
    {
        return Some(name.text().to_string());
    }
    Some(compact(receiver.syntax()))
}

fn identity(function: &ast::Fn) -> Option<String> {
    // Drop glue is implicit. An ordinary function or inherent method named
    // drop is still callable and must keep its declaration.
    if function.name()?.text() == "drop"
        && let Some(owner) = function.syntax().parent()?.parent().and_then(ast::Impl::cast)
        && let Some(interface) = owner.trait_()
        && matches!(compact(interface.syntax()).trim_start_matches("::"),
            "Drop" | "std::ops::Drop" | "core::ops::Drop")
    {
        return None;
    }
    let mut parts = Vec::new();
    for parent in function.syntax().ancestors() {
        if parent.children().filter_map(ast::Attr::cast).any(|attr| {
            let attribute = compact(attr.syntax());
            matches!(attribute.as_str(), "#[cfg(test)]" | "#[test]" | "#[tokio::test]")
                || attribute.starts_with("#[tokio::test(")
        }) {
            return None;
        }
        if let Some(owner) = ast::Impl::cast(parent.clone()) {
            let receiver = compact(owner.self_ty()?.syntax());
            parts.push(match owner.trait_() {
                Some(interface) => format!("impl<{} as {}>", receiver, compact(interface.syntax())),
                None => format!("impl<{receiver}>"),
            });
        } else if let Some(module) = ast::Module::cast(parent.clone()) {
            parts.push(format!("mod {}", module.name()?.text()));
        } else if let Some(interface) = ast::Trait::cast(parent.clone()) {
            parts.push(format!("trait {}", interface.name()?.text()));
        } else if let Some(owner) = ast::Fn::cast(parent) {
            parts.push(format!("fn {}", owner.name()?.text()));
        }
    }
    parts.reverse();
    Some(parts.join("::"))
}

fn compact(node: &SyntaxNode) -> String {
    tokens(node).fold(String::new(), |mut result, token| {
        result.push_str(token.text());
        result
    })
}

fn tokens(node: &SyntaxNode) -> impl Iterator<Item = SyntaxToken> {
    node.descendants_with_tokens()
        .filter_map(|element| element.into_token())
        .filter(|token| !token.kind().is_trivia())
}
