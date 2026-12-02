use std::collections::{BTreeMap, HashMap};

use tree_sitter::{Node, Parser};

use super::extract::{DeclarationFacts, attached_row};
use super::imports::ImportSet;
use super::{DeclarationOverview, LanguageSpec, SyntaxError};

/// One body-free declaration, independent of source layout and comments.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ContractDeclaration {
    pub identity: String,
    pub signature: String,
    pub text: String,
    pub exposed: bool,
    pub position: Option<(u32, u32)>,
}

/// Structural declarations used by plan conformance and implementation reports.
#[derive(Clone, Debug, Default)]
pub struct DeclarationContract {
    pub declaration: BTreeMap<String, Vec<ContractDeclaration>>,
}

/// A required contract difference with readable, body-free source on both sides.
pub struct ContractDifference {
    pub identity: String,
    pub message: String,
    pub expected: String,
    pub observed: String,
}

impl DeclarationContract {
    /// Parse an existing declaration overview without inspecting function bodies.
    pub fn parse(path: &str, overview: &str) -> Result<Self, SyntaxError> {
        let language = DeclarationOverview::language(path)
            .ok_or_else(|| SyntaxError::Language(path.into()))?;
        let source = super::declaration::declaration_surrogate(language, overview)?;
        let mut parser = Parser::new();
        parser
            .set_language(&language.grammar())
            .map_err(|error| SyntaxError::Query(error.to_string()))?;
        let tree = parser.parse(&source, None).ok_or(SyntaxError::Cancelled)?;
        if tree.root_node().has_error() {
            return Err(SyntaxError::Query(format!(
                "invalid declaration contract in {path}"
            )));
        }
        let mut contract = Self::default();
        let root = tree.root_node();
        let imports = ImportSet::extract(root, &source, language);
        let inputs = ContractInput {
            source: &source,
            facts: DeclarationFacts::read(root, &source, language),
            imports: imports
                .statement
                .into_iter()
                .map(|entry| (entry.node.id(), entry))
                .collect(),
            spec: LanguageSpec::of(language).ok_or_else(|| SyntaxError::Language(path.into()))?,
        };
        inputs.collect(root, "", true, false, &mut contract);
        Ok(contract)
    }

    /// Restrict syntactically public declarations to names exported by the module graph.
    pub fn retain_exposed(&mut self, positions: &std::collections::BTreeSet<(u32, u32)>) {
        for declaration in self.declaration.values_mut().flatten() {
            if let Some(position) = declaration.position {
                declaration.exposed &= positions.contains(&position);
            }
        }
    }

    /// Compare required declarations while allowing additional internal declarations.
    pub fn differences(&self, actual: &Self) -> Vec<String> {
        self.changes(actual)
            .into_iter()
            .map(|change| change.message)
            .collect()
    }

    /// Compare contracts once, retaining source for declaration diff presentation.
    pub fn changes(&self, actual: &Self) -> Vec<ContractDifference> {
        let mut differences = Vec::new();
        for (identity, required) in &self.declaration {
            let observed = actual
                .declaration
                .get(identity)
                .map(Vec::as_slice)
                .unwrap_or_default();
            let mut remaining = observed.iter().collect::<Vec<_>>();
            for expected in required {
                if let Some(position) = remaining
                    .iter()
                    .position(|candidate| candidate.signature == expected.signature)
                {
                    remaining.remove(position);
                } else {
                    differences.push(ContractDifference {
                        identity: identity.clone(),
                        expected: expected.text.clone(),
                        observed: observed
                            .iter()
                            .map(|item| item.text.as_str())
                            .collect::<Vec<_>>()
                            .join("\n"),
                        message: format!(
                            "{identity}: expected {}; observed {}",
                            expected.signature,
                            observed
                                .iter()
                                .map(|item| item.signature.as_str())
                                .collect::<Vec<_>>()
                                .join(" | ")
                        ),
                    });
                }
            }
        }
        for (identity, observed) in &actual.declaration {
            let mut remaining = self
                .declaration
                .get(identity)
                .into_iter()
                .flatten()
                .collect::<Vec<_>>();
            for declaration in observed {
                if let Some(position) = remaining
                    .iter()
                    .position(|expected| expected.signature == declaration.signature)
                {
                    remaining.remove(position);
                } else if declaration.exposed
                    && (!self.declaration.contains_key(identity)
                        || observed.len() > self.declaration[identity].len())
                {
                    differences.push(ContractDifference {
                        identity: identity.clone(),
                        expected: String::new(),
                        observed: declaration.text.clone(),
                        message: format!(
                            "{identity}: additional exposed declaration {}",
                            declaration.signature
                        ),
                    });
                }
            }
        }
        differences
    }
}

struct ContractInput<'source> {
    source: &'source str,
    facts: DeclarationFacts<'static, 'source>,
    imports: HashMap<usize, super::imports::ImportStatement<'source>>,
    spec: &'static LanguageSpec,
}

impl ContractInput<'_> {
    fn collect(
        &self,
        node: Node<'_>,
        scope: &str,
        reachable: bool,
        inherited_public: bool,
        contract: &mut DeclarationContract,
    ) {
        let mut cursor = node.walk();
        let mut attributes = Vec::new();
        for child in node.named_children(&mut cursor) {
            let facts = self.facts.node.get(&child.id());
            let flag = |key| facts.is_some_and(|facts| facts.flag(key));
            let property = |key| facts.and_then(|facts| facts.property(key));
            let capture = |key| facts.and_then(|facts| facts.capture(key));
            if flag("trivia") {
                if flag("contract.attribute") {
                    attributes.push(child);
                }
                continue;
            }
            let source = self.source;
            let text = &source[child.byte_range()];
            let first_row = attached_row(child, source, self.spec);
            let attached = std::mem::take(&mut attributes);
            if capture("inspection.wrapper").is_some() {
                self.collect(child, scope, reachable, true, contract);
                continue;
            }
            let public = reachable
                && !flag("inspection.restricted")
                && (property("visibility") == Some("public")
                    || inherited_public
                    || self.spec.inspection_public_by_default);
            let import = self.imports.get(&child.id());
            if import
                .is_some_and(|import| import.skip_contract || import.public_contract && !public)
            {
                continue;
            }
            let name = child.child_by_field_name("name");
            let recognized = name.is_some()
                || flag("contract.unnamed")
                || import.is_some_and(|import| import.public_contract || import.export);
            if !recognized {
                continue;
            }

            let mut signature = String::new();
            let mut display = String::new();
            for attribute in attached
                .into_iter()
                .filter(|attribute| attribute.start_position().row >= first_row)
            {
                signature.push_str(&tokens(attribute, source, None));
                display.push_str(&source[attribute.byte_range()]);
                display.push('\n');
            }
            let display_body = child.child_by_field_name("body");
            let body = display_body.filter(|_| flag("contract.container"));
            signature.push_str(&tokens(child, source, body.map(|body| body.id())));
            if let Some(body) = body {
                display.push_str(source[child.start_byte()..body.start_byte()].trim_end());
                display.push_str(" {}");
            } else if let Some(body) = display_body.filter(|_| flag("contract.signature_display")) {
                display.push_str(source[child.start_byte()..body.start_byte()].trim_end());
                display.push(';');
            } else {
                display.push_str(text);
            }
            let role = property("contract.role").unwrap_or_else(|| child.kind());
            let identity = format!(
                "{scope}{role} {}",
                name.map_or(signature.as_str(), |name| &source[name.byte_range()])
            );
            let structural = flag("inspection.require_members");
            let exposed = if structural {
                reachable && capture("inspection.trait").is_some()
            } else {
                public
            };

            contract
                .declaration
                .entry(identity.clone())
                .or_default()
                .push(ContractDeclaration {
                    identity: identity.clone(),
                    signature,
                    text: display,
                    exposed,
                    position: name.map(|name| {
                        let position = name.start_position();
                        (position.row as u32 + 1, position.column as u32)
                    }),
                });
            if let Some(body) = body {
                self.collect(
                    body,
                    &format!("{identity}::"),
                    if structural { reachable } else { public },
                    flag("contract.public_members"),
                    contract,
                );
            }
        }
    }
}

fn tokens(node: Node<'_>, source: &str, omitted: Option<usize>) -> String {
    if Some(node.id()) == omitted || node.kind().contains("comment") {
        return String::new();
    }
    if node.child_count() == 0 {
        return if matches!(node.kind(), "," | ";") {
            String::new()
        } else {
            format!("{} ", &source[node.byte_range()])
        };
    }
    let mut output = String::new();
    // Named grammar nodes retain distinctions such as tuple versus parenthesized types.
    if node.is_named() {
        output.push_str(node.kind());
        output.push('(');
    }
    let mut cursor = node.walk();
    for child in node.children(&mut cursor) {
        output.push_str(&tokens(child, source, omitted));
    }
    if node.is_named() {
        output.push(')');
    }
    output
}

#[cfg(test)]
mod tests {
    use super::*;

    fn contract(source: &str) -> DeclarationContract {
        let overview = DeclarationOverview::extract("lib.rs", source).unwrap();
        DeclarationContract::parse("lib.rs", &overview).unwrap()
    }

    #[test]
    fn all_contract_changes_and_new_exports_are_reported() {
        let expected = contract("pub struct State { pub value: i32 } pub fn run(value: i32) {}");
        let actual = contract(
            "pub struct State { pub value: bool } pub fn run(value: bool) {} pub fn added() {}",
        );
        assert_eq!(expected.differences(&actual).len(), 3);
    }
}
