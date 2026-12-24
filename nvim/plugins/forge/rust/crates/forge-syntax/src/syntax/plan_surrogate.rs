use super::ParsedSource;
use std::sync::Arc;
use tree_sitter::Node;

use super::extract::DeclarationFacts;
use super::imports::ImportStatement;
use super::language::{DeclarationProfile, LanguageSpec};
use super::{SyntaxError, SyntaxLanguage};

/// Parse source or plan declarations with byte ranges into the input text.
pub(super) fn declaration_tree(
    language: SyntaxLanguage,
    source: &str,
) -> Result<Arc<ParsedSource>, SyntaxError> {
    let tree = source_declaration_tree(language, source)?;
    if tree.root_node().has_error() && profile(language) == Some(DeclarationProfile::Typescript) {
        let repair = tree
            .repair
            .get_or_try_init(|| TypeScript::repair_method_tree(language, source, &tree))?;
        return Ok(repair.clone().unwrap_or(tree));
    }
    Ok(tree)
}

/// Parse repository source without admitting TypeScript's plan-only method signatures.
pub(super) fn source_declaration_tree(
    language: SyntaxLanguage,
    source: &str,
) -> Result<Arc<ParsedSource>, SyntaxError> {
    let tree = super::tree::acquire(language, source)?;
    if !tree.root_node().has_error() || profile(language) != Some(DeclarationProfile::Rust) {
        return Ok(tree);
    }
    let repair = tree
        .repair
        .get_or_try_init(|| repair_extern(language, source, &tree))?;
    Ok(repair.clone().unwrap_or(tree))
}

fn repair_extern(
    language: SyntaxLanguage,
    source: &str,
    original: &ParsedSource,
) -> Result<Option<Arc<ParsedSource>>, SyntaxError> {
    // tree-sitter-rust 0.24 parses `pub type T;` in an extern block as ERROR + empty_statement.
    // Parse that item as a type alias, then remove the stand-in from every source range.
    let mut insertions = Vec::new();
    let mut pending = vec![original.root_node()];
    while let Some(node) = pending.pop() {
        let mut cursor = node.walk();
        if node.is_error()
            && node.parent().is_some_and(|list| {
                list.kind() == "declaration_list"
                    && list
                        .parent()
                        .is_some_and(|owner| owner.kind() == "foreign_mod_item")
            })
            && node
                .next_named_sibling()
                .is_some_and(|end| end.kind() == "empty_statement")
            && let [visibility, keyword, name] = node.children(&mut cursor).collect::<Vec<_>>()[..]
            && visibility.kind() == "visibility_modifier"
            && !visibility.has_error()
            && keyword.kind() == "type"
            && name.kind() == "identifier"
            && !name.is_missing()
        {
            insertions.push((name.end_byte(), name.end_position()));
        } else {
            pending.extend(node.named_children(&mut cursor).filter(Node::has_error));
        }
    }
    if insertions.is_empty() {
        return Ok(None);
    }
    const ALIAS: &str = "=()";
    insertions.sort_unstable_by_key(|&(byte, _)| byte);
    let mut repaired = String::with_capacity(source.len() + ALIAS.len() * insertions.len());
    let mut previous = 0;
    for &(byte, _) in &insertions {
        repaired.push_str(&source[previous..byte]);
        repaired.push_str(ALIAS);
        previous = byte;
    }
    repaired.push_str(&source[previous..]);
    let mut tree = super::tree::acquire(language, &repaired)?.tree.clone();
    for (byte, point) in insertions {
        tree.edit(&tree_sitter::InputEdit {
            start_byte: byte,
            old_end_byte: byte + ALIAS.len(),
            new_end_byte: byte,
            start_position: point,
            old_end_position: tree_sitter::Point::new(point.row, point.column + ALIAS.len()),
            new_end_position: point,
        });
    }
    Ok(Some(original.repaired(tree)))
}

/// Provide the syntax repairs that run before a complete declaration tree exists.
pub(super) trait PlanSurrogate: Sync {
    fn signature_source(
        &self,
        _language: SyntaxLanguage,
        overview: &str,
    ) -> Result<String, SyntaxError> {
        Ok(normalize_lines(overview))
    }

    fn repair_index(&self, _source: &str, _root: Node<'_>) -> Option<String> {
        None
    }

    fn repairs_index_source(&self) -> bool {
        false
    }

    fn synthesize(
        &self,
        _node: Node<'_>,
        _source: &str,
        _records: &DeclarationFacts<'_, '_>,
        _import: Option<&ImportStatement<'_>>,
    ) -> Option<String> {
        None
    }
}

fn profile(language: SyntaxLanguage) -> Option<DeclarationProfile> {
    LanguageSpec::of(language)?.declaration_profile
}

pub(super) fn for_language(language: SyntaxLanguage) -> &'static dyn PlanSurrogate {
    match profile(language) {
        Some(DeclarationProfile::Lua) => &Lua,
        Some(DeclarationProfile::Typescript) => &TypeScript,
        Some(DeclarationProfile::Rust) => &Rust,
        None => &Plain,
    }
}

pub(super) fn declaration_surrogate(
    language: SyntaxLanguage,
    overview: &str,
) -> Result<String, SyntaxError> {
    for_language(language).signature_source(language, overview)
}

struct Plain;

impl PlanSurrogate for Plain {}

struct Rust;

impl PlanSurrogate for Rust {
    fn repair_index(&self, source: &str, root: Node<'_>) -> Option<String> {
        if !root.has_error() || !source.contains("pub macro") {
            return None;
        }
        let mut surrogate = source.as_bytes().to_vec();
        replace_public_macro_prefixes(root, source, &mut surrogate)
            .then(|| String::from_utf8(surrogate).expect("macro replacement preserves UTF-8"))
    }
}

struct TypeScript;

impl TypeScript {
    /// Parse bodyless decorated methods and methods in decorator arguments without shifting tokens.
    fn repair_method_tree(
        language: SyntaxLanguage,
        source: &str,
        tree: &ParsedSource,
    ) -> Result<Option<Arc<ParsedSource>>, SyntaxError> {
        let mut delimiters = Vec::new();
        let mut pending = vec![tree.root_node()];
        while let Some(node) = pending.pop() {
            if node.is_error()
                && let Some(delimiter) = Self::method_terminator(node)
            {
                delimiters.push((delimiter.start_byte(), delimiter.start_position()));
            }
            let mut cursor = node.walk();
            pending.extend(node.named_children(&mut cursor).filter(Node::has_error));
        }
        if delimiters.is_empty() {
            return Ok(None);
        }

        delimiters.sort_unstable();
        delimiters.dedup();
        let mut repaired = String::with_capacity(source.len() + delimiters.len());
        let mut previous = 0;
        for &(byte, _) in &delimiters {
            repaired.push_str(&source[previous..byte]);
            repaired.push_str("{}");
            previous = byte + 1;
        }
        repaired.push_str(&source[previous..]);
        let mut repaired_tree = source_declaration_tree(language, &repaired)?.tree.clone();
        if repaired_tree.root_node().has_error() {
            return Ok(None);
        }
        // Give the temporary body the terminator's original span so consumers can slice plan text.
        for (byte, point) in delimiters {
            let restored_end = tree_sitter::Point::new(point.row, point.column + 1);
            repaired_tree.edit(&tree_sitter::InputEdit {
                start_byte: byte + 1,
                old_end_byte: byte + 2,
                new_end_byte: byte + 1,
                start_position: restored_end,
                old_end_position: tree_sitter::Point::new(point.row, point.column + 2),
                new_end_position: restored_end,
            });
        }
        Ok(Some(tree.repaired(repaired_tree)))
    }

    /// Find the terminator of a recovered method signature, not an arbitrary syntax error.
    fn method_terminator(node: Node<'_>) -> Option<Node<'_>> {
        let mut cursor = node.walk();
        let parameters = node
            .children(&mut cursor)
            .find(|child| child.kind() == "formal_parameters")?;
        if parameters.has_error() {
            return None;
        }
        match node.parent()?.kind() {
            "class_body" => {
                let field = node.prev_named_sibling()?;
                if field.kind() != "public_field_definition"
                    || field.child_by_field_name("decorator").is_none()
                    || field.child_by_field_name("value").is_some()
                {
                    return None;
                }
                node.next_sibling().filter(|child| child.kind() == ";")
            }
            "object" => {
                let decorator = std::iter::successors(node.parent(), Node::parent)
                    .any(|ancestor| ancestor.kind() == "decorator");
                if !decorator {
                    return None;
                }
                node.child(node.child_count().checked_sub(1)?)
                    .filter(|child| child.kind() == ";")
            }
            _ => None,
        }
    }
}

impl PlanSurrogate for TypeScript {
    fn signature_source(
        &self,
        language: SyntaxLanguage,
        overview: &str,
    ) -> Result<String, SyntaxError> {
        let mut source = normalize_lines(overview);
        let tree = super::tree::acquire(language, &source)?;
        let mut pending = vec![tree.root_node()];
        let mut insertions = Vec::new();
        while let Some(node) = pending.pop() {
            let mut cursor = node.walk();
            if node.kind() == "arrow_function"
                && node
                    .child_by_field_name("body")
                    .is_some_and(|body| body.is_missing())
                && let Some(arrow) = node
                    .children(&mut cursor)
                    .find(|child| child.kind() == "=>")
            {
                insertions.push(arrow.end_byte());
            }
            if node.is_error() {
                let children = node.children(&mut cursor).collect::<Vec<_>>();
                let expression_context = node.parent().is_some_and(|parent| {
                    matches!(
                        parent.kind(),
                        "lexical_declaration" | "class_body" | "export_statement"
                    )
                }) || children
                    .iter()
                    .any(|child| matches!(child.kind(), "const" | "let" | "var"))
                    || (children.iter().any(|child| child.kind() == "export")
                        && children.iter().any(|child| child.kind() == "default"));
                if expression_context {
                    insertions.extend(
                        children
                            .iter()
                            .filter(|child| child.kind() == "=>")
                            .map(|child| child.end_byte()),
                    );
                }
                if children.iter().any(|child| child.kind() == "function")
                    && let Some(parameters) = children
                        .iter()
                        .find(|child| child.kind() == "formal_parameters")
                {
                    let signature = children
                        .iter()
                        .find(|child| {
                            child.kind() == "type_annotation"
                                && child.start_byte() >= parameters.end_byte()
                        })
                        .unwrap_or(parameters);
                    insertions.push(signature.end_byte());
                }
            }
            pending.extend(
                node.named_children(&mut cursor)
                    .filter(|child| child.has_error()),
            );
        }
        insertions.sort_unstable();
        insertions.dedup();
        for offset in insertions.into_iter().rev() {
            source.insert_str(offset, " {}");
        }
        Ok(source)
    }
}

struct Lua;

impl PlanSurrogate for Lua {
    fn repairs_index_source(&self) -> bool {
        true
    }

    fn signature_source(
        &self,
        language: SyntaxLanguage,
        overview: &str,
    ) -> Result<String, SyntaxError> {
        let mut lua_parameter_end = std::collections::HashSet::new();
        let tree = super::tree::acquire(language, overview)?;
        let mut pending = vec![tree.root_node()];
        while let Some(node) = pending.pop() {
            if node.kind() == ")" && !node.is_missing() {
                let end = node.end_position();
                lua_parameter_end.insert((end.row, end.column));
            }
            let mut cursor = node.walk();
            pending.extend(node.children(&mut cursor));
        }
        let mut lua_header = false;
        let source = overview
            .lines()
            .enumerate()
            .map(|(row, line)| {
                let text = line.trim();
                if lua_header
                    || text.starts_with("function ")
                    || text.starts_with("local function ")
                {
                    if lua_parameter_end.contains(&(row, line.trim_end().len())) {
                        lua_header = false;
                        format!("{line} end\n")
                    } else {
                        lua_header = true;
                        format!("{line}\n")
                    }
                } else if (text.starts_with("local ")
                    && !text.contains('=')
                    && text[6..]
                        .chars()
                        .all(|character| character.is_alphanumeric() || character == '_'))
                    || (!text.is_empty()
                        && text.chars().all(|character| {
                            character.is_alphanumeric() || matches!(character, '_' | '.')
                        }))
                {
                    format!("{line} = nil\n")
                } else {
                    format!("{line}\n")
                }
            })
            .collect::<String>();
        Ok(source)
    }

    fn synthesize(
        &self,
        node: Node<'_>,
        source: &str,
        records: &DeclarationFacts<'_, '_>,
        import: Option<&ImportStatement<'_>>,
    ) -> Option<String> {
        let record = records.node.get(&node.id())?;
        let text = &source[node.byte_range()];
        if record.flag("overview.return") {
            let value = text
                .trim()
                .strip_prefix("return ")
                .unwrap_or_default()
                .trim();
            return Some(
                if !value.is_empty()
                    && value
                        .chars()
                        .all(|character| character.is_alphanumeric() || character == '_')
                {
                    text.into()
                } else {
                    String::new()
                },
            );
        }
        if record.flag("overview.invocation") {
            return Some(if import.is_some_and(|import| import.origin.is_some()) {
                text.into()
            } else {
                String::new()
            });
        }
        if record.flag("overview.callable") {
            return Some(
                record
                    .capture("overview.parameters")
                    .map_or_else(String::new, |parameters| {
                        source[node.start_byte()..parameters.end_byte()].to_owned()
                    }),
            );
        }
        let assignment = record.capture("overview.assignment")?;
        let details = records.node.get(&assignment.id())?;
        let variables = assignment.named_child(0)?;
        let prefix = &source[node.start_byte()..variables.end_byte()];
        if variables.named_child_count() == 1 {
            if import.is_some_and(|import| import.origin.is_some()) {
                return Some(text.into());
            }
            let name = prefix.trim_start_matches("local ").trim();
            if let Some(parameters) = details.capture("overview.parameters") {
                // Bracket-indexed targets are legal assignments but not Lua function names.
                if name.contains('[') {
                    return Some(format!(
                        "{prefix} = function{} end",
                        &source[parameters.byte_range()]
                    ));
                }
                let keyword = if prefix.starts_with("local ") {
                    "local "
                } else {
                    ""
                };
                return Some(format!(
                    "{keyword}function {name}{}",
                    &source[parameters.byte_range()]
                ));
            }
            if let Some(table) = details.capture("overview.table") {
                let mut output = prefix.to_owned();
                write_table_declarations(table, name, source, records, &mut output);
                return Some(output);
            }
            if name.contains('[') {
                // An indexed binding needs an assignment even after its initializer is removed.
                return Some(format!("{prefix} = nil"));
            }
        }
        Some(prefix.into())
    }
}

fn write_table_declarations(
    table: Node<'_>,
    owner: &str,
    source: &str,
    records: &DeclarationFacts<'_, '_>,
    output: &mut String,
) {
    let mut walk = table.walk();
    for field in table.named_children(&mut walk) {
        let Some(record) = records.node.get(&field.id()) else {
            continue;
        };
        if record.flag("trivia") {
            output.push('\n');
            output.push_str(&source[field.byte_range()]);
            continue;
        }
        let Some(name) = record.capture("overview.field_name") else {
            continue;
        };
        let binding = format!("{owner}.{}", &source[name.byte_range()]);
        output.push('\n');
        if let Some(parameters) = record.capture("overview.parameters") {
            output.push_str(&format!(
                "function {binding}{}",
                &source[parameters.byte_range()]
            ));
        } else if !record.flag("overview.callable") {
            output.push_str(&binding);
            if let Some(table) = record.capture("overview.table") {
                write_table_declarations(table, &binding, source, records, output);
            }
        }
    }
}

fn normalize_lines(overview: &str) -> String {
    let mut source = String::with_capacity(overview.len());
    for line in overview.lines() {
        source.push_str(line);
        source.push('\n');
    }
    source
}

// Recover unsupported public macro signatures without shifting source coordinates.
fn replace_public_macro_prefixes(node: Node<'_>, source: &str, surrogate: &mut [u8]) -> bool {
    let mut changed = false;
    let mut pending = vec![node];
    while let Some(node) = pending.pop() {
        if node.kind() == "identifier"
            && &source[node.byte_range()] == "macro"
            && source[..node.start_byte()].trim_end().ends_with("pub")
        {
            let tail = &source[node.end_byte()..];
            let name_start = node.end_byte() + tail.len() - tail.trim_start().len();
            let name_length = source[name_start..]
                .bytes()
                .take_while(|byte| byte.is_ascii_alphanumeric() || *byte == b'_')
                .count();
            let name_end = name_start + name_length;
            let tail = &source[name_end..];
            let start = name_end + tail.len() - tail.trim_start().len();
            if name_length > 0 && source.as_bytes().get(start) == Some(&b'(') {
                let mut nesting = 0;
                for (offset, byte) in source.as_bytes()[start..].iter().enumerate() {
                    if *byte == b'(' {
                        nesting += 1;
                    }
                    if *byte == b')' {
                        nesting -= 1;
                        if nesting == 0 {
                            surrogate[node.byte_range()].copy_from_slice(b"fn   ");
                            for byte in &mut surrogate[start + 1..start + offset] {
                                if !matches!(*byte, b'\n' | b'\r') {
                                    *byte = b' ';
                                }
                            }
                            changed = true;
                            break;
                        }
                    }
                }
            }
        }
        let mut cursor = node.walk();
        pending.extend(node.named_children(&mut cursor));
    }
    changed
}
