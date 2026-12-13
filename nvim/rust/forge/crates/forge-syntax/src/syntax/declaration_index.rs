//! Scope and reference extraction shared by declaration validation and navigation.

use super::extract::DeclarationFacts;
use super::imports::{ImportSet, ImportStatement, ModuleStatement};
use super::language::LanguageQueries;
use super::{
    DeclarationOverview, DeclarationPosition, LanguageCapability, LanguageSpec, SyntaxError,
    SyntaxLanguage,
};
use std::collections::{HashMap, HashSet};
use std::time::{Duration, Instant};
use tree_sitter::{Node, QueryCursor, StreamingIterator};

/// Accessibility attached to a declaration or re-export.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SymbolVisibility {
    Private,
    Crate,
    Parent,
    Public,
}

/// The declaration contract used to classify structured incoming references.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub enum DeclarationRole {
    Callable,
    Type,
    Property,
    Value,
    Module,
    Variant,
    Binding,
}

/// A named declaration with its lexical scope and exact source position.
#[derive(Clone, Debug)]
pub struct DeclarationSymbol {
    pub role: DeclarationRole,
    /// A test or trait contract whose invoker need not appear in source declarations.
    pub external_entry: bool,
    /// Distinguishes named fields and properties from callable and type declarations.
    pub property: bool,
    pub name: String,
    pub scope: Vec<String>,
    pub position: DeclarationPosition,
    pub visibility: SymbolVisibility,
    pub type_namespace: bool,
    pub value_namespace: bool,
    pub macro_namespace: bool,
    pub conditional: bool,
    pub global: bool,
    pub parameter: bool,
}

/// One identifier path used by a declaration, excluding executable bodies.
#[derive(Clone, Debug)]
pub struct DeclarationReference {
    pub path: Vec<String>,
    pub position: DeclarationPosition,
    pub length: usize,
    pub scope: Vec<String>,
    pub value_namespace: bool,
    pub macro_namespace: bool,
    pub conditional: bool,
}

/// An explicit import or export, retaining aliases and namespace imports.
#[derive(Clone, Debug)]
pub struct DeclarationImport {
    pub scope: Vec<String>,
    pub path: Vec<String>,
    pub source: Option<String>,
    pub alias: Option<String>,
    pub glob: bool,
    pub namespace: bool,
    pub export: bool,
    pub visibility: SymbolVisibility,
    pub position: DeclarationPosition,
    pub conditional: bool,
}

/// A Rust module whose declaration may select a separate source file.
#[derive(Clone, Debug)]
pub struct DeclarationModule {
    pub scope: Vec<String>,
    pub name: String,
    pub path: Option<String>,
    pub inline: bool,
    pub conditional: bool,
}

/// Explicit alias or inheritance evidence for a type's named members.
#[derive(Clone, Debug)]
pub struct DeclarationMemberOwner {
    /// Scope including the declaring type name.
    pub scope: Vec<String>,
    /// Base types resolved from the declaration's surrounding lexical scope.
    pub base: Vec<DeclarationReference>,
    /// Unsupported base syntax prevents inferred member resolution.
    pub incomplete: bool,
}

/// Body-free symbol evidence extracted from one source or declaration document.
#[derive(Clone, Debug, Default)]
pub struct DeclarationIndex {
    pub symbol: Vec<DeclarationSymbol>,
    pub reference: Vec<DeclarationReference>,
    pub import: Vec<DeclarationImport>,
    pub module: Vec<DeclarationModule>,
    pub member_owner: Vec<DeclarationMemberOwner>,
    pub external_module: bool,
    pub incomplete: bool,
    pub no_implicit_prelude: bool,
    pub path_reference: Vec<String>,
}

/// Separates parser work from the declaration walk without retaining source contents.
#[derive(Default)]
pub struct DeclarationIndexTiming {
    pub parse: Duration,
    pub extract: Duration,
}

impl DeclarationIndex {
    /// Parse exact source positions without formatting or discarding private declarations.
    pub fn extract(path: &str, source: &str) -> Result<Self, SyntaxError> {
        Self::extract_timed(path, source).map(|(index, _)| index)
    }

    /// Return parser and declaration-walk durations for opt-in navigation profiling.
    pub fn extract_timed(
        path: &str,
        source: &str,
    ) -> Result<(Self, DeclarationIndexTiming), SyntaxError> {
        let language = DeclarationOverview::language(path)
            .ok_or_else(|| SyntaxError::Language(path.into()))?;
        if !language.supports(LanguageCapability::References) {
            return Err(SyntaxError::Language(path.into()));
        }
        let started = Instant::now();
        let mut tree = super::plan_surrogate::declaration_tree(language, source)?;
        if let Some(projection) =
            super::plan_surrogate::for_language(language).repair_index(source, tree.root_node())
        {
            tree = super::plan_surrogate::declaration_tree(language, &projection)?;
        }
        let parse = started.elapsed();
        let started = Instant::now();
        let mut index = Self {
            incomplete: tree.root_node().has_error(),
            ..Self::default()
        };
        let surrogate;
        let source = if super::plan_surrogate::for_language(language).repairs_index_source()
            && tree.root_node().has_error()
        {
            surrogate = super::plan_surrogate::declaration_surrogate(language, source)?;
            tree = super::plan_surrogate::declaration_tree(language, &surrogate)?;
            surrogate.as_str()
        } else {
            source
        };
        let root = tree.root_node();
        let evidence = IndexEvidence::load(&tree, source, language, &mut index)?;
        walk(root, source, &evidence, &mut index)?;
        Ok((
            index,
            DeclarationIndexTiming {
                parse,
                extract: started.elapsed(),
            },
        ))
    }
}

#[derive(Default)]
struct IndexRecord<'tree> {
    property: HashMap<&'static str, (usize, Option<&'static str>)>,
    capture: HashMap<&'static str, (usize, Node<'tree>)>,
    base: Vec<Node<'tree>>,
}

impl<'tree> IndexRecord<'tree> {
    fn flag(&self, key: &str) -> bool {
        self.property.contains_key(key)
    }

    fn property(&self, key: &str) -> Option<&'static str> {
        self.property.get(key).and_then(|(_, value)| *value)
    }

    fn capture(&self, key: &str) -> Option<Node<'tree>> {
        self.capture.get(key).map(|(_, node)| *node)
    }
}

struct IndexEvidence<'tree> {
    declaration: DeclarationFacts<'static, 'tree>,
    node: HashMap<usize, IndexRecord<'tree>>,
    import: HashMap<usize, ImportStatement<'tree>>,
    module: HashMap<usize, ModuleStatement<'tree>>,
    local: HashSet<&'tree str>,
    exported: HashSet<&'tree str>,
    spec: &'static LanguageSpec,
    global_file: bool,
    qualified_bindings: bool,
}

impl<'tree> IndexEvidence<'tree> {
    fn load(
        tree: &'tree super::ParsedSource,
        source: &'tree str,
        language: SyntaxLanguage,
        index: &mut DeclarationIndex,
    ) -> Result<Self, SyntaxError> {
        let root = tree.root_node();
        let query = LanguageQueries::of(language)
            .get(LanguageCapability::References)
            .ok_or_else(|| SyntaxError::Language(language.name().into()))?;
        let spec = LanguageSpec::of(language)
            .ok_or_else(|| SyntaxError::Language(language.name().into()))?;
        let budget = super::tree::budget();
        let mut cursor = QueryCursor::new();
        cursor.set_match_limit(u32::MAX);
        let mut matches = cursor.matches(&query.query, root, source.as_bytes());
        let mut record = HashMap::<usize, IndexRecord<'tree>>::new();
        let mut local = HashSet::new();
        let mut exported = HashSet::new();
        while let Some(matched) = matches.next() {
            budget.check().map_err(super::service::stop_error)?;
            if !query.accepts(matched, source.as_bytes()) {
                continue;
            }
            let pattern = matched.pattern_index;
            let captures = matched.captures();
            let name = |capture: &tree_sitter::QueryCapture<'_>| {
                query.query.capture_names()[capture.index as usize]
            };
            for capture in captures {
                let node = capture.node;
                let key = name(capture);
                match key {
                    "index.local_name" => {
                        local.insert(contents(node, source));
                    }
                    "index.export_name" => {
                        exported.insert(contents(node, source));
                    }
                    "reference.type" | "reference.value" | "reference.macro" | "index.path" => {
                        record
                            .entry(node.id())
                            .or_default()
                            .property
                            .insert(key, (pattern, None));
                    }
                    "index" | "symbol" | "scope" | "member" => {
                        let evidence = record.entry(node.id()).or_default();
                        evidence.property.insert(key, (pattern, None));
                        for setting in query.query.property_settings(pattern) {
                            let key = setting.key.as_ref();
                            if evidence
                                .property
                                .get(key)
                                .is_none_or(|(previous, _)| *previous <= pattern)
                            {
                                evidence
                                    .property
                                    .insert(key, (pattern, setting.value.as_deref()));
                            }
                        }
                        for item in captures {
                            let detail = name(item);
                            if detail == "reference.base" {
                                if !evidence.base.contains(&item.node) {
                                    evidence.base.push(item.node);
                                }
                            } else if detail.contains('.')
                                && evidence
                                    .capture
                                    .get(detail)
                                    .is_none_or(|(previous, _)| *previous <= pattern)
                            {
                                evidence.capture.insert(detail, (pattern, item.node));
                            }
                        }
                    }
                    _ => {}
                }
            }
        }
        let root_record = record.get(&root.id());
        let qualified_bindings = root_record.is_some_and(|entry| entry.flag("qualified_bindings"));
        let global_file = root_record.is_some_and(|entry| entry.flag("global_file"));
        let imports = ImportSet::extract(tree, source, language, &super::tree::budget())?;
        index.external_module = root.named_children(&mut root.walk()).any(|child| {
            record
                .get(&child.id())
                .is_some_and(|facts| facts.flag("external_module"))
        });
        let mut header = record
            .iter()
            .filter_map(|(id, facts)| facts.capture("index.header").map(|node| (*id, node, facts)))
            .collect::<Vec<_>>();
        header.sort_unstable_by_key(|(_, node, _)| node.start_byte());
        for (_, node, facts) in header {
            if facts.flag("no_implicit_prelude") {
                index.no_implicit_prelude = true;
            }
            if facts.flag("path_reference")
                && let Some(value) = quoted_attribute(contents(node, source), "path")
            {
                index.path_reference.push(value);
            }
        }
        let mut import = HashMap::new();
        for entry in imports.statement {
            if qualified_bindings
                && entry.node.parent() == Some(root)
                && entry.origin.is_some()
                && entry.indexed_literal
            {
                append_imports(index, &entry, &[], false);
            }
            import.insert(entry.node.id(), entry);
        }
        Ok(Self {
            declaration: DeclarationFacts::read(tree, source, language, &super::tree::budget())?,
            node: record,
            import,
            module: imports
                .module
                .into_iter()
                .map(|entry| (entry.node.id(), entry))
                .collect(),
            local,
            exported,
            spec,
            qualified_bindings,
            global_file,
        })
    }
}

fn role(value: Option<&str>, callable: bool) -> DeclarationRole {
    if callable {
        return DeclarationRole::Callable;
    }
    match value {
        Some("function" | "method") => DeclarationRole::Callable,
        Some("type" | "interface") => DeclarationRole::Type,
        Some("module") => DeclarationRole::Module,
        Some("variant") => DeclarationRole::Variant,
        Some("field") => DeclarationRole::Property,
        Some("binding") => DeclarationRole::Binding,
        _ => DeclarationRole::Value,
    }
}

fn visibility(value: Option<&str>) -> SymbolVisibility {
    match value {
        Some("public" | "pub") => SymbolVisibility::Public,
        Some("parent" | "pub(super)") => SymbolVisibility::Parent,
        Some("private" | "pub(self)") | None => SymbolVisibility::Private,
        _ => SymbolVisibility::Crate,
    }
}

fn append_imports(
    index: &mut DeclarationIndex,
    import: &ImportStatement<'_>,
    scope: &[String],
    conditional: bool,
) {
    if import.display_only {
        return;
    }
    let visibility = if import.export {
        SymbolVisibility::Public
    } else {
        visibility(import.visibility.as_deref())
    };
    for leaf in &import.leaf {
        index.import.push(DeclarationImport {
            scope: scope.to_vec(),
            path: leaf.path.clone(),
            source: import.origin.clone(),
            alias: leaf.alias.clone(),
            glob: leaf.glob,
            namespace: leaf.namespace,
            export: import.export || import.qualified && visibility != SymbolVisibility::Private,
            visibility,
            position: leaf.position,
            conditional,
        });
    }
}

#[derive(Default)]
struct DeclarationFrame<'tree> {
    node: Option<Node<'tree>>,
    scope: Vec<String>,
    attributes: String,
    ordinal: usize,
    exported: bool,
    conditional: bool,
    global: bool,
    external_attribute: bool,
    external_owner: bool,
    only_references: bool,
}

fn walk(
    root: Node<'_>,
    source: &str,
    evidence: &IndexEvidence<'_>,
    index: &mut DeclarationIndex,
) -> Result<(), SyntaxError> {
    let budget = super::tree::budget();
    let mut pending = vec![DeclarationFrame {
        node: Some(root),
        ..Default::default()
    }];
    while let Some(frame) = pending.pop() {
        budget.check().map_err(super::service::stop_error)?;
        let node = frame.node.expect("a pending frame has a node");
        let scope = &frame.scope;
        let conditional = frame.conditional;
        let metadata = evidence.node.get(&node.id());
        let declaration = evidence.declaration.node.get(&node.id());
        let flag = |key| metadata.is_some_and(|record| record.flag(key));
        let property = |key| metadata.and_then(|record| record.property(key));
        let capture = |key| metadata.and_then(|record| record.capture(key));
        index.incomplete |= flag("incomplete");
        if flag("opaque") {
            continue;
        }
        if flag("attribute") {
            rust_attribute(node, source, scope, conditional, index);
            continue;
        }
        if flag("global_wrapper") {
            pending.extend(
                children(node)
                    .into_iter()
                    .rev()
                    .map(|child| DeclarationFrame {
                        node: Some(child),
                        conditional,
                        global: true,
                        ..Default::default()
                    }),
            );
            continue;
        }

        if let Some(import) = evidence.import.get(&node.id())
            && !evidence.qualified_bindings
        {
            append_imports(index, import, scope, conditional);
            let exported = flag("export");
            if let Some(declaration) = capture("index.exported") {
                pending.push(DeclarationFrame {
                    node: Some(declaration),
                    scope: scope.clone(),
                    exported,
                    conditional,
                    global: frame.global,
                    external_owner: frame.external_owner,
                    ..Default::default()
                });
            } else if flag("external_module") {
                pending.extend(
                    children(node)
                        .into_iter()
                        .rev()
                        .filter(|child| {
                            !evidence
                                .node
                                .get(&child.id())
                                .is_some_and(|facts| facts.flag("inline_import_syntax"))
                        })
                        .map(|child| DeclarationFrame {
                            node: Some(child),
                            scope: scope.clone(),
                            exported,
                            conditional,
                            global: frame.global,
                            external_owner: frame.external_owner,
                            ..Default::default()
                        }),
                );
            }
            continue;
        }

        if let Some(reference) = capture("index.reference_value").or_else(|| {
            (flag("reference.type") || flag("reference.value") || flag("reference.macro"))
                .then_some(node)
        }) {
            let text = contents(reference, source);
            index.reference.push(reference_for(
                reference,
                text,
                scope,
                evidence.spec,
                flag("reference.value") || flag("explicit_reference"),
                flag("reference.macro"),
                conditional,
            ));
            continue;
        }
        if flag("explicit_reference") {
            index.incomplete = true;
            continue;
        }
        if frame.only_references && metadata.is_none() {
            pending.extend(
                children(node)
                    .into_iter()
                    .rev()
                    .map(|child| DeclarationFrame {
                        node: Some(child),
                        scope: scope.clone(),
                        conditional,
                        only_references: true,
                        ..Default::default()
                    }),
            );
            continue;
        }

        let mut nested = scope.clone();
        let name_node = capture("symbol.name").or_else(|| {
            if evidence.qualified_bindings || flag("ignore_declaration") || frame.only_references {
                return None;
            }
            let record = declaration?;
            record.declaration()?;
            record.name()
        });
        if flag("qualified_name")
            && let Some(name) = name_node
        {
            qualified_symbol(
                evidence,
                metadata.expect("qualified name evidence"),
                name,
                source,
                scope,
                index,
            );
        } else if let Some(name) = name_node {
            let text = contents(name, source).trim_matches(['\'', '"']);
            if evidence.global_file && text == "global" {
                nested.clear();
            } else if flag("enum_member") {
                index.symbol.push(DeclarationSymbol {
                    role: DeclarationRole::Variant,
                    external_entry: false,
                    property: true,
                    name: text.into(),
                    scope: scope.clone(),
                    position: position(name),
                    visibility: SymbolVisibility::Public,
                    type_namespace: false,
                    value_namespace: true,
                    macro_namespace: false,
                    conditional,
                    global: false,
                    parameter: false,
                });
                continue;
            } else {
                let declaration_role = property("role")
                    .or_else(|| declaration.and_then(|facts| facts.property("role")));
                let role = role(
                    declaration_role,
                    declaration_role == Some("binding")
                        && declaration.is_some_and(|record| record.flag("callable")),
                );
                let public_macro = flag("public_macro");
                let parameter = flag("parameter");
                let member_visibility = flag("index.member_visibility");
                let hidden_member = flag("index.private_member")
                    || declaration.is_some_and(|record| record.flag("inspection.restricted"));
                let visibility = match property("index.visibility") {
                    Some(value) => visibility(Some(value)),
                    None if member_visibility && hidden_member => SymbolVisibility::Private,
                    None if member_visibility || frame.exported => SymbolVisibility::Public,
                    None => SymbolVisibility::Private,
                };
                if flag("member") {
                    index.member_owner.push(member_owner(
                        metadata.expect("member owner evidence"),
                        evidence,
                        source,
                        scope,
                        text,
                        conditional,
                    ));
                }
                index.symbol.push(DeclarationSymbol {
                    role,
                    external_entry: frame.external_attribute || frame.external_owner,
                    property: role == DeclarationRole::Property,
                    name: text.into(),
                    scope: scope.clone(),
                    position: position(name),
                    visibility,
                    type_namespace: flag("type_namespace") && !public_macro,
                    value_namespace: flag("value_namespace") && !public_macro,
                    macro_namespace: flag("macro_namespace") || public_macro,
                    conditional,
                    global: !flag("opaque_after_symbol")
                        && (frame.global
                            || evidence.global_file && !index.external_module && scope.is_empty()),
                    parameter,
                });
                if flag("named_scope") {
                    nested.push(text.into());
                }
            }
        }

        if flag("opaque_after_symbol") {
            continue;
        }
        if let Some(module) = evidence.module.get(&node.id()) {
            index.module.push(DeclarationModule {
                scope: scope.clone(),
                name: contents(module.name, source).to_owned(),
                path: quoted_attribute(&frame.attributes, "path"),
                inline: module.body.is_some(),
                conditional,
            });
        }
        let self_owner = capture("index.owner");
        if let Some(owner) = self_owner {
            nested.push(
                contents(owner, source)
                    .split('<')
                    .next()
                    .unwrap_or("")
                    .trim()
                    .to_owned(),
            );
        }
        if let Some(synthetic) =
            property("synthetic").or_else(|| flag("synthetic_kind").then(|| node.kind()))
        {
            nested.push(synthetic_scope(frame.ordinal, synthetic));
        }
        if flag("self_binding") {
            index.symbol.push(DeclarationSymbol {
                role: DeclarationRole::Binding,
                external_entry: false,
                property: false,
                name: "Self".into(),
                scope: nested.clone(),
                position: position(self_owner.unwrap_or(node)),
                visibility: SymbolVisibility::Private,
                type_namespace: true,
                macro_namespace: false,
                value_namespace: false,
                conditional,
                global: false,
                parameter: true,
            });
        }

        let mut preceding = String::new();
        let mut preceding_conditional = false;
        let mut preceding_entry = false;
        let mut sibling_count = HashMap::new();
        let mut work = Vec::new();
        let child_exported = if flag("namespace_scope") {
            node.parent().is_some_and(|parent| {
                evidence
                    .node
                    .get(&parent.id())
                    .is_some_and(|record| record.flag("ambient_scope"))
            })
        } else {
            frame.exported
        };
        let child_global = frame.global
            || evidence.global_file
                && name_node.is_some_and(|name| contents(name, source) == "global");
        let external_owner = match property("external_owner") {
            Some(owner) => owner == "always",
            None => frame.external_owner && !flag("boundary"),
        };
        for child in children(node) {
            let count = sibling_count.entry(child.kind()).or_insert(0);
            let ordinal = *count;
            *count += 1;
            let child_facts = evidence.node.get(&child.id());
            if child_facts.is_some_and(|record| record.flag("attribute")) {
                work.push(DeclarationFrame {
                    node: Some(child),
                    scope: nested.clone(),
                    ordinal,
                    conditional,
                    exported: frame.exported,
                    global: frame.global,
                    external_owner,
                    ..Default::default()
                });
                preceding.push_str(contents(child, source));
                preceding_conditional |=
                    child_facts.is_some_and(|record| record.flag("conditional"));
                preceding_entry |= child_facts.is_some_and(|record| record.flag("external_entry"));
                continue;
            }
            if evidence
                .declaration
                .node
                .get(&child.id())
                .is_some_and(|record| record.flag("trivia"))
                && !child_facts.is_some_and(|record| record.flag("no_implicit_prelude"))
            {
                continue;
            }
            let attributes = std::mem::take(&mut preceding);
            let attribute_conditional = std::mem::take(&mut preceding_conditional);
            let external_attribute = std::mem::take(&mut preceding_entry);
            if name_node == Some(child) || capture("index.omit") == Some(child) {
                continue;
            }
            let child_scope = if capture("index.outer_scope") == Some(child) {
                scope
            } else {
                &nested
            };
            work.push(DeclarationFrame {
                node: Some(child),
                scope: child_scope.clone(),
                attributes,
                ordinal,
                exported: child_exported,
                conditional: conditional || attribute_conditional,
                global: child_global,
                external_attribute,
                external_owner,
                only_references: frame.only_references || flag("only_references"),
            });
        }
        pending.extend(work.into_iter().rev());
    }
    Ok(())
}

fn qualified_symbol(
    evidence: &IndexEvidence<'_>,
    metadata: &IndexRecord<'_>,
    name: Node<'_>,
    source: &str,
    scope: &[String],
    index: &mut DeclarationIndex,
) {
    let text = contents(name, source);
    if metadata.flag("assignment_binding")
        && index
            .import
            .iter()
            .any(|import| import.alias.as_deref() == Some(text))
    {
        return;
    }
    let normalized = evidence
        .spec
        .name_separator
        .iter()
        .fold(text.to_owned(), |text, separator| {
            text.replace(separator, &evidence.spec.path_separator)
        });
    let mut owner = normalized
        .split(&evidence.spec.path_separator)
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let member = owner
        .pop()
        .expect("a qualified name has at least one segment");
    let root = owner.first().unwrap_or(&member);
    let private = metadata.property("index.visibility") == Some("private")
        || evidence.local.contains(root.as_str()) && !evidence.exported.contains(root.as_str());
    let property = metadata.flag("assignment_binding") && !owner.is_empty();
    let role = if property {
        DeclarationRole::Property
    } else {
        role(metadata.property("role"), false)
    };
    if metadata.flag("owner_reference") && !owner.is_empty() {
        index.reference.push(reference_for(
            name,
            &owner.join(&evidence.spec.path_separator),
            scope,
            evidence.spec,
            true,
            false,
            false,
        ));
    }
    let mut position = position(name);
    position.column += (text.len() - member.len()) as u32;
    index.symbol.push(DeclarationSymbol {
        role,
        external_entry: false,
        property,
        name: member,
        scope: scope.iter().cloned().chain(owner).collect(),
        position,
        visibility: if private {
            SymbolVisibility::Private
        } else {
            SymbolVisibility::Public
        },
        type_namespace: false,
        value_namespace: metadata.flag("value_namespace"),
        macro_namespace: false,
        conditional: false,
        global: !private,
        parameter: false,
    });
}

fn member_owner(
    record: &IndexRecord<'_>,
    evidence: &IndexEvidence<'_>,
    source: &str,
    scope: &[String],
    name: &str,
    conditional: bool,
) -> DeclarationMemberOwner {
    let mut incomplete = record.flag("incomplete");
    let mut targets = record.base.clone();
    targets.sort_unstable_by_key(|node| node.start_byte());
    let mut base = Vec::new();
    for target in targets {
        if target.is_extra() {
            continue;
        }
        let marker = evidence.node.get(&target.id());
        if marker.is_some_and(|marker| marker.flag("inline_base")) {
            continue;
        }
        let name = marker
            .and_then(|marker| marker.capture("index.base_name"))
            .unwrap_or(target);
        if evidence
            .node
            .get(&name.id())
            .is_none_or(|marker| !marker.flag("index.path"))
        {
            incomplete = true;
            continue;
        }
        base.push(reference_for(
            name,
            contents(name, source),
            scope,
            evidence.spec,
            false,
            false,
            conditional,
        ));
    }
    DeclarationMemberOwner {
        scope: scope.iter().cloned().chain([name.to_owned()]).collect(),
        base,
        incomplete,
    }
}

fn reference_for(
    node: Node<'_>,
    text: &str,
    scope: &[String],
    spec: &LanguageSpec,
    value_namespace: bool,
    macro_namespace: bool,
    conditional: bool,
) -> DeclarationReference {
    DeclarationReference {
        path: text
            .split(&spec.path_separator)
            .map(str::trim)
            .map(str::to_owned)
            .collect(),
        position: position(node),
        length: text.len(),
        scope: scope.to_vec(),
        value_namespace,
        macro_namespace,
        conditional,
    }
}

fn children(node: Node<'_>) -> Vec<Node<'_>> {
    let mut cursor = node.walk();
    node.named_children(&mut cursor).collect()
}

fn contents<'source>(node: Node<'_>, source: &'source str) -> &'source str {
    &source[node.byte_range()]
}

fn position(node: Node<'_>) -> DeclarationPosition {
    DeclarationPosition {
        line: node.start_position().row as u32 + 1,
        column: node.start_position().column as u32,
    }
}

fn quoted_attribute(text: &str, name: &str) -> Option<String> {
    let rest = text
        .split_once(name)?
        .1
        .trim_start()
        .strip_prefix('=')?
        .trim_start();
    let quote = rest.chars().next()?;
    if !matches!(quote, '\'' | '"') {
        return None;
    }
    Some(rest[1..].split(quote).next()?.into())
}

// Derive names use Rust's macro namespace, independently of same-named traits.
fn rust_attribute(
    node: Node<'_>,
    source: &str,
    scope: &[String],
    conditional: bool,
    index: &mut DeclarationIndex,
) {
    let Some(attribute) = children(node)
        .into_iter()
        .find(|child| child.kind() == "attribute")
    else {
        return;
    };
    let parts = children(attribute);
    let Some(name) = parts.first() else {
        return;
    };
    let Some(arguments) = parts.iter().find(|child| child.kind() == "token_tree") else {
        return;
    };
    match contents(*name, source) {
        "derive" => {
            let mut path = Vec::new();
            let mut first = None;
            let mut cursor = arguments.walk();
            for token in arguments.children(&mut cursor) {
                if token.kind() == "identifier" {
                    first.get_or_insert(token);
                    path.push(contents(token, source).to_owned());
                } else if matches!(token.kind(), "," | ")")
                    && let Some(start) = first.take()
                {
                    index.reference.push(DeclarationReference {
                        path: std::mem::take(&mut path),
                        position: position(start),
                        length: token.start_byte() - start.start_byte(),
                        scope: scope.to_vec(),
                        value_namespace: false,
                        macro_namespace: true,
                        conditional,
                    });
                }
            }
        }
        "proc_macro_derive" => {
            if let Some(name) = children(*arguments)
                .into_iter()
                .find(|child| child.kind() == "identifier")
            {
                index.symbol.push(DeclarationSymbol {
                    role: DeclarationRole::Value,
                    external_entry: true,
                    property: false,
                    name: contents(name, source).into(),
                    scope: scope.to_vec(),
                    position: position(name),
                    visibility: SymbolVisibility::Public,
                    type_namespace: false,
                    value_namespace: false,
                    macro_namespace: true,
                    conditional,
                    global: false,
                    parameter: false,
                });
            }
        }
        _ => {}
    }
}

// Only cfg gates the item. cfg_attr may add derives without removing its declaration.
fn synthetic_scope(ordinal: usize, role: &str) -> String {
    format!("@{role}:{ordinal}")
}
