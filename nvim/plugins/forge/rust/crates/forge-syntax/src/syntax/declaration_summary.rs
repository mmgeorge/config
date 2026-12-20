use super::extract::DeclarationFacts;
use super::imports::ImportSet;
use super::{DeclarationCalls, DeclarationOverview, SourceDeclaration};
use std::collections::{BTreeMap, HashMap, HashSet};
use tree_sitter::Node;

/// Declaration tokens and authored behavior grouped by lexical owner.
#[derive(Default)]
pub struct ReviewDeclarationInventory {
    declarations: BTreeMap<String, Vec<String>>,
}

#[derive(Default)]
struct DeclarationTokens {
    content: String,
    implementation_signature: String,
}

impl ReviewDeclarationInventory {
    /// Parse one side of a plan using the same signature surrogates and callable owners as validation.
    pub fn parse(
        path: &str,
        overview: &str,
        mut behaviors: HashMap<&str, (&str, &str)>,
    ) -> Option<Self> {
        let language = DeclarationOverview::language(path)?;
        let source = super::declaration::declaration_surrogate(language, overview).ok()?;
        let tree = super::plan_surrogate::declaration_tree(language, &source).ok()?;
        let root = tree.root_node();
        if root.has_error() {
            return None;
        }
        let lines = &tree.line;
        let entries = tree.signatures().ok()?;
        let mut contents: Vec<_> = entries
            .iter()
            .map(|_| DeclarationTokens::default())
            .collect();
        let mut result = Self::default();
        let facts =
            DeclarationFacts::read(&tree, &source, language, &super::tree::budget()).ok()?;
        let ignored = ImportSet::extract(&tree, &source, language, &super::tree::budget())
            .ok()?
            .statement
            .into_iter()
            .filter(|entry| entry.skip_summary)
            .map(|entry| entry.node.id())
            .collect();
        let signature_start = facts
            .node
            .values()
            .filter_map(|record| {
                let node = record.declaration()?;
                let start = record.capture("summary.signature_start")?;
                Some((node.end_byte(), start.start_byte()))
            })
            .collect();
        let mut collector = TokenCollector {
            facts,
            ignored,
            entries: &entries,
            next: 0,
            active: Vec::new(),
            contents: &mut contents,
            source: &source,
            signature_start,
        };
        collector.visit(root);
        let by_name: HashMap<_, _> = collector
            .facts
            .node
            .values()
            .filter_map(|record| {
                let node = record.declaration()?;
                let name = record.name()?;
                Some(((node.start_position().row + 1, name.start_byte()), record))
            })
            .collect();

        if !behaviors.is_empty() {
            let by_position: HashMap<_, _> = entries
                .iter()
                .enumerate()
                .map(|(index, entry)| {
                    let line = &source[lines[entry.line - 1]..];
                    let column = line
                        .char_indices()
                        .nth(entry.column - 1)
                        .map(|(offset, _)| offset)?;
                    Some(((entry.line as u32, column as u32), index))
                })
                .collect::<Option<_>>()?;
            for callable in DeclarationCalls::from_tree(&source, language, &tree).ok()? {
                if let Some((kind, text)) = behaviors.remove(callable.owner.as_str()) {
                    let index = *by_position.get(&(callable.line, callable.column))?;
                    contents[index].content.push_str(kind);
                    contents[index].content.push('\0');
                    contents[index].content.push_str(text);
                }
            }
            if !behaviors.is_empty() {
                return None;
            }
        }
        let mut identities = Vec::<String>::with_capacity(entries.len());
        for (entry, content) in entries.iter().zip(contents) {
            let scope = entry.parent.map_or("", |index| identities[index].as_str());
            // Several distinct trait implementations may belong to the same Rust type.
            let name = if entry.signature_identity {
                &content.implementation_signature
            } else {
                &entry.name
            };
            let kind = if entry.callable {
                "callable"
            } else {
                let start = lines[entry.line - 1];
                source[start..]
                    .char_indices()
                    .nth(entry.column - 1)
                    .and_then(|(offset, _)| by_name.get(&(entry.range_start_line, start + offset)))
                    .and_then(|facts| facts.property("summary.identity"))
                    .unwrap_or(&entry.kind)
            };
            let identity = format!("{scope}/{kind}:{name}");
            identities.push(identity.clone());
            result
                .declarations
                .entry(identity)
                .or_default()
                .push(content.content);
        }
        Some(result)
    }

    /// Count additions, modifications and removals once across the entire file.
    pub fn counts(&self, proposed: &Self) -> Option<[usize; 3]> {
        let mut counts = [0; 3];
        for (identity, old) in &self.declarations {
            let Some(new) = proposed.declarations.get(identity) else {
                counts[2] += old.len();
                continue;
            };
            if old == new {
                continue;
            }
            // Cancel identical overloads before pairing a single unambiguous revision.
            let mut remaining: BTreeMap<&str, usize> = BTreeMap::new();
            for value in new {
                *remaining.entry(value).or_default() += 1;
            }
            let mut removed = 0;
            for value in old {
                if let Some(count) = remaining
                    .get_mut(value.as_str())
                    .filter(|count| **count > 0)
                {
                    *count -= 1;
                } else {
                    removed += 1;
                }
            }
            let added = remaining.values().sum::<usize>();
            if added > 0 && removed > 0 {
                if added != 1 || removed != 1 {
                    return None;
                }
                counts[1] += 1;
            } else {
                counts[0] += added;
                counts[2] += removed;
            }
        }
        for (identity, new) in &proposed.declarations {
            if !self.declarations.contains_key(identity) {
                counts[0] += new.len();
            }
        }
        Some(counts)
    }
}

/// Assign semantic tokens to their innermost declaration.
struct TokenCollector<'source, 'output> {
    facts: DeclarationFacts<'static, 'source>,
    ignored: HashSet<usize>,
    signature_start: HashMap<usize, usize>,
    entries: &'output [SourceDeclaration],
    next: usize,
    active: Vec<usize>,
    contents: &'output mut [DeclarationTokens],
    source: &'source str,
}

impl TokenCollector<'_, '_> {
    fn visit(&mut self, node: Node<'_>) {
        if node.start_byte() == node.end_byte()
            || node.kind().contains("comment")
            || self.ignored.contains(&node.id())
            || self
                .facts
                .node
                .get(&node.id())
                .is_some_and(|facts| facts.flag("summary.ignore"))
        {
            return;
        }
        if node.child_count() != 0 && !node.kind().contains("string") {
            let mut cursor = node.walk();
            for child in node.children(&mut cursor) {
                self.visit(child);
            }
            return;
        }
        while self.next < self.entries.len()
            && self.entries[self.next].source_bytes.start <= node.start_byte()
        {
            self.active.push(self.next);
            self.next += 1;
        }
        while self
            .active
            .last()
            .is_some_and(|index| self.entries[*index].source_bytes.end <= node.start_byte())
        {
            self.active.pop();
        }
        if matches!(node.kind(), "," | ";")
            && node.parent().is_some_and(|parent| {
                self.facts
                    .node
                    .get(&parent.id())
                    .is_some_and(|facts| facts.flag("summary.separators"))
            })
        {
            return;
        }
        if let Some(&index) = self.active.last() {
            let tokens = &mut self.contents[index];
            let text = self.source[node.byte_range()].trim_end();
            tokens.content.push_str(text);
            tokens.content.push('\0');
            if self.entries[index].signature_identity
                && node.end_byte() <= self.entries[index].signature_bytes.end
                && self
                    .signature_start
                    .get(&self.entries[index].source_bytes.end)
                    .is_some_and(|start| node.start_byte() >= *start)
            {
                tokens.implementation_signature.push_str(text);
                tokens.implementation_signature.push('\0');
            }
        }
    }
}
