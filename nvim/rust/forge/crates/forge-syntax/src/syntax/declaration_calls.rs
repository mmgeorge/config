use std::collections::HashMap;

use tree_sitter::Node;

use super::extract::DeclarationFacts;
use super::{DeclarationOverview, DeclarationPosition, LanguageSpec, SyntaxError, SyntaxLanguage};

/// One callable's ownership, signature position, and parameter bindings.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct DeclarationCallable {
    /// Lexical callable owner with an ordinal suffix for repeated signatures.
    pub owner: String,
    /// One-based line of the callable name.
    pub line: u32,
    /// One-based first attached documentation, attribute, or signature line.
    pub heading_line: u32,
    /// Zero-based byte column of the callable name.
    pub column: u32,
    /// One-based final signature line before the body.
    pub end_line: u32,
    /// Declared return type, with Self resolved to the enclosing type when available.
    pub return_type: Option<String>,
    /// Parameter bindings and authored type syntax. Untyped bindings retain None.
    pub binding: std::collections::BTreeMap<String, Option<String>>,
    /// Exact authored parameter token positions, excluding implicit receiver bindings.
    pub binding_position: std::collections::BTreeMap<String, super::DeclarationPosition>,
}

/// Extract callable ownership and signatures from supported source languages.
pub struct DeclarationCalls;

impl DeclarationCalls {
    /// Return sorted, zero-based line ranges for literals and comments, with exclusive ends.
    /// Region starts retain lexical ownership when callers exclude non-source sections.
    pub fn protected_regions(
        path: &str,
        source: &str,
    ) -> Result<Vec<std::ops::Range<usize>>, SyntaxError> {
        let language = DeclarationOverview::language(path)
            .ok_or_else(|| SyntaxError::Language(path.into()))?;
        let tree = super::tree::acquire(language, source)?;
        tree.protected
            .get_or_try_init(|| {
                let budget = super::tree::budget();
                let mut protected = Vec::new();
                let mut work = vec![tree.root_node()];
                while let Some(node) = work.pop() {
                    budget.check().map_err(super::service::stop_error)?;
                    if node.kind().contains("string") || node.kind().contains("comment") {
                        protected.push(node.start_position().row..node.end_position().row + 1);
                    } else {
                        let mut cursor = node.walk();
                        work.extend(node.named_children(&mut cursor));
                    }
                }
                protected.sort_unstable_by_key(|region| region.start);
                Ok(protected)
            })
            .cloned()
    }
    /// Read calls in source order, including closures but separating named functions.
    pub fn extract(
        path: &str,
        source: &str,
        declarations: bool,
    ) -> Result<Vec<DeclarationCallable>, SyntaxError> {
        if super::ConfigurationFormat::for_path(path).is_some() {
            return Ok(Vec::new());
        }
        let language = DeclarationOverview::language(path)
            .ok_or_else(|| SyntaxError::Language(path.into()))?;
        let parsed = if declarations {
            super::declaration::declaration_surrogate(language, source)?
        } else {
            source.to_owned()
        };
        let tree = super::plan_surrogate::declaration_tree(language, &parsed)?;
        if tree.root_node().has_error() {
            return Err(SyntaxError::Query(format!(
                "invalid call extraction syntax in {path}"
            )));
        }
        Self::from_tree(&parsed, language, &tree)
    }

    pub(super) fn from_tree(
        source: &str,
        language: SyntaxLanguage,
        tree: &super::ParsedSource,
    ) -> Result<Vec<DeclarationCallable>, SyntaxError> {
        let root = tree.root_node();
        let spec = LanguageSpec::of(language)
            .ok_or_else(|| SyntaxError::Language(language.name().into()))?;
        let records = DeclarationFacts::read(tree, source, language, &super::tree::budget())?;
        let budget = super::tree::budget();
        let mut callable = Vec::new();
        let mut returns = HashMap::new();
        let mut pending = vec![(root, Vec::<String>::new(), None::<String>)];
        while let Some((node, mut scope, receiver)) = pending.pop() {
            budget.check().map_err(super::service::stop_error)?;
            let mut child_receiver = receiver.clone();
            if let Some(facts) = records.node.get(&node.id()) {
                if let Some(name) = facts.capture("callable.name") {
                    let name = contents(name, source);
                    let position = facts.capture("callable.position").unwrap_or(node);
                    let owner = scope
                        .iter()
                        .map(String::as_str)
                        .chain([name])
                        .collect::<Vec<_>>()
                        .join(&spec.path_separator);
                    let (binding, binding_position) =
                        bindings(node, receiver.as_deref(), &records, source, spec);
                    if let Some(value) = facts.capture("declaration.return") {
                        let value =
                            return_type(contents(value, source), scope.last().map(String::as_str));
                        merge_return(&mut returns, owner.clone(), &value);
                        if !scope.is_empty() {
                            merge_return(&mut returns, name.to_owned(), &value);
                        }
                    }
                    callable.push(DeclarationCallable {
                        owner,
                        line: position.start_position().row as u32 + 1,
                        heading_line: heading_row(node, &records) as u32 + 1,
                        column: position.start_position().column as u32,
                        end_line: facts
                            .capture("callable.body")
                            .map_or(node.end_position().row, |body| body.start_position().row)
                            as u32
                            + 1,
                        return_type: None,
                        binding,
                        binding_position,
                    });
                    scope.push(name.to_owned());
                } else if let Some(name) = facts.capture("callable.container") {
                    let mut name = Some(contents(name, source).to_owned());
                    if facts.flag("callable.base_type") {
                        name = name.as_deref().and_then(base_type);
                    } else if facts.flag("callable.unquote") {
                        name = name.map(|name| name.trim_matches(['\'', '"']).to_owned());
                    }
                    if facts.flag("declaration.receiver") {
                        child_receiver = name.clone();
                    }
                    scope.extend(name);
                }
                if facts.flag("callable.receiver_boundary") {
                    child_receiver = None;
                }
            }
            let mut cursor = node.walk();
            pending.extend(
                node.named_children(&mut cursor)
                    .collect::<Vec<_>>()
                    .into_iter()
                    .rev()
                    .map(|child| (child, scope.clone(), child_receiver.clone())),
            );
        }
        let mut occurrence = HashMap::<String, usize>::new();
        for function in &mut callable {
            function.return_type = returns.get(&function.owner).cloned().flatten();
            let ordinal = occurrence.entry(function.owner.clone()).or_default();
            *ordinal += 1;
            if *ordinal > 1 {
                function.owner.push_str(&format!("#{ordinal}"));
            }
        }
        Ok(callable)
    }
}

fn contents<'source>(node: Node<'_>, source: &'source str) -> &'source str {
    &source[node.byte_range()]
}

fn heading_row(node: Node<'_>, records: &DeclarationFacts<'_, '_>) -> usize {
    let mut row = node.start_position().row;
    let mut preceding = node.prev_named_sibling();
    while let Some(previous) = preceding {
        if previous.end_position().row + 1 < row
            || !records.node.get(&previous.id()).is_some_and(|record| {
                record.flag("trivia") && !record.flag("callable.ignore_trivia")
            })
        {
            break;
        }
        row = previous.start_position().row;
        preceding = previous.prev_named_sibling();
    }
    row
}

type TypedBinding = std::collections::BTreeMap<String, Option<String>>;
type BindingPosition = std::collections::BTreeMap<String, DeclarationPosition>;

fn bindings(
    node: Node<'_>,
    receiver: Option<&str>,
    records: &DeclarationFacts<'_, '_>,
    source: &str,
    spec: &LanguageSpec,
) -> (TypedBinding, BindingPosition) {
    let facts = &records.node[&node.id()];
    let mut binding = TypedBinding::new();
    let mut positions = BindingPosition::new();
    if let Some(receiver) = receiver {
        binding.insert("self".into(), Some(receiver.into()));
        if facts.flag("callable.this") {
            binding.insert("this".into(), Some(receiver.into()));
        }
    }
    if let Some(parameters) = facts.capture("callable.parameters") {
        let mut cursor = parameters.walk();
        for parameter in parameters.named_children(&mut cursor) {
            let Some(facts) = records.node.get(&parameter.id()) else {
                continue;
            };
            if let Some(name) = facts.capture("parameter.name") {
                let name = contents(name, source).trim_start_matches("mut ");
                let kind = facts
                    .capture("parameter.type")
                    .map(|kind| contents(kind, source).to_owned());
                binding.insert(name.to_owned(), kind);
            }
            if let Some(position) = facts.capture("parameter.position") {
                let name = contents(position, source);
                if binding.contains_key(name) {
                    let point = position.start_position();
                    positions.insert(
                        name.to_owned(),
                        DeclarationPosition {
                            line: point.row as u32 + 1,
                            column: point.column as u32,
                        },
                    );
                }
            }
        }
    }
    if let Some(prefix) = &spec.parameter_annotation_prefix {
        for line in source[..node.start_byte()]
            .lines()
            .rev()
            .map(str::trim)
            .take_while(|line| {
                line.is_empty()
                    || spec
                        .comment_line_prefix
                        .iter()
                        .any(|prefix| line.starts_with(prefix))
            })
        {
            if let Some(annotation) = line.strip_prefix(prefix) {
                let mut fields = annotation.split_whitespace();
                if let (Some(name), Some(kind)) = (fields.next(), fields.next()) {
                    binding.insert(name.into(), Some(kind.into()));
                }
            }
        }
    }
    (binding, positions)
}

fn merge_return(returns: &mut HashMap<String, Option<String>>, owner: String, value: &str) {
    returns
        .entry(owner)
        .and_modify(|previous| {
            if previous.as_deref() != Some(value) {
                *previous = None;
            }
        })
        .or_insert_with(|| Some(value.to_owned()));
}

fn return_type(text: &str, enclosing_type: Option<&str>) -> String {
    text.trim_start_matches(':')
        .trim()
        .split_inclusive(|character: char| !character.is_alphanumeric() && character != '_')
        .map(|token| {
            let end = token
                .find(|character: char| !character.is_alphanumeric() && character != '_')
                .unwrap_or(token.len());
            if &token[..end] == "Self" {
                format!("{}{}", enclosing_type.unwrap_or("Self"), &token[end..])
            } else {
                token.into()
            }
        })
        .collect()
}

fn base_type(value: &str) -> Option<String> {
    let value = value
        .trim()
        .trim_start_matches(':')
        .trim()
        .trim_start_matches('&')
        .trim_start_matches('*')
        .trim();
    let value = if value.starts_with('\'') {
        value.split_once(' ').map(|(_, rest)| rest).unwrap_or(value)
    } else {
        value
    };
    let value = value.trim_start_matches("mut ");
    let end = value
        .find(|character: char| {
            !character.is_alphanumeric() && !matches!(character, '_' | '$' | ':' | '.')
        })
        .unwrap_or(value.len());
    let name = &value[..end];
    let mut suffix = value[end..].trim();
    if suffix.starts_with('<') {
        let mut depth = 0;
        let mut previous = '\0';
        let end = suffix.char_indices().find_map(|(offset, character)| {
            match character {
                '<' => depth += 1,
                '>' if !matches!(previous, '=' | '-') => depth -= 1,
                _ => {}
            }
            previous = character;
            (depth == 0).then_some(offset + character.len_utf8())
        })?;
        suffix = suffix[end..].trim();
    }
    if !suffix.is_empty()
        && !suffix.strip_prefix('|').is_some_and(|variants| {
            variants
                .split('|')
                .all(|variant| matches!(variant.trim(), "null" | "undefined"))
        })
    {
        return None;
    }
    let qualified = name
        .split("::")
        .flat_map(|part| part.split('.'))
        .all(|part| {
            let mut characters = part.chars();
            characters.next().is_some_and(|character| {
                character.is_alphabetic() || matches!(character, '_' | '$')
            }) && characters
                .all(|character| character.is_alphanumeric() || matches!(character, '_' | '$'))
        });
    qualified.then(|| name.to_owned())
}
