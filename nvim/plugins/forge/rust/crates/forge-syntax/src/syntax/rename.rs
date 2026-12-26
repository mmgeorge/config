//! Lexical evidence for renamed references in two complete versions of a file.
mod grammar;

pub(super) use grammar::BindingProfile;
use grammar::{Action, Boundary, Rules, Target};

use super::{LanguageSpec, ParsedSource};
use crate::source::SourceSide;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::ops::Range;
use tree_sitter::Node;

use super::normalized::{Namespace as Space, Reference};
use super::service::stop_error;
use crate::profile::Outcome;
use crate::workers::WorkBudget;

/// One use of a paired declaration. Both versions share the old declaration's byte offset.
#[derive(Clone, Debug)]
pub struct RenameReference {
    /// UTF-8 byte range on this source line.
    pub columns: Range<usize>,
    /// Comparison-local identity, independent of spelling.
    pub declaration: usize,
    /// A key and a value share the token. Hiding the value would hide a key edit.
    pub shorthand: bool,
}

/// Resolved uses by zero-based source row. Declaration names never appear here.
#[derive(Default, Debug)]
pub struct RenameReferences {
    declarations: BTreeMap<usize, (Range<usize>, Range<usize>)>,
    old: BTreeMap<usize, Vec<RenameReference>>,
    new: BTreeMap<usize, Vec<RenameReference>>,
}

impl RenameReferences {
    /// Match lexical owners before pairing bindings. Leave unsupported syntax visible.
    /// Owners are byte ranges on the original side. Empty means all owners.
    pub fn between(
        before: &ParsedSource,
        after: &ParsedSource,
        owners: &[Range<usize>],
        budget: &WorkBudget,
    ) -> Result<Self, super::SyntaxError> {
        budget.check().map_err(stop_error)?;
        let timer = budget.profile.measure("syntax.rename");
        let profile = LanguageSpec::of(before.language()).and_then(|spec| spec.rename_profile);
        let Some(profile) = profile.filter(|_| {
            before.language() == after.language() && !before.has_errors() && !after.has_errors()
        }) else {
            timer.finish(Outcome::Fallback, 0, 0);
            return Ok(Self::default());
        };
        let profile = profile.rules();
        let left = Index::scopes(before, profile, budget)?;
        let right = Index::scopes(after, profile, budget)?;
        let ordered = owners.windows(2).all(|w| w[0].end <= w[1].start);
        let affected = |bytes: &Range<usize>| {
            if owners.is_empty() {
                return true;
            }
            if ordered {
                let first = owners.partition_point(|span| span.end <= bytes.start);
                return owners.get(first).is_some_and(|span| span.start < bytes.end);
            }
            owners
                .iter()
                .any(|span| span.start < bytes.end && bytes.start < span.end)
        };
        let mut old = HashMap::new();
        let mut new = HashMap::new();
        let mut declarations = BTreeMap::new();
        let mut pending = vec![(0, 0)];
        while let Some((a, b)) = pending.pop() {
            budget.check().map_err(stop_error)?;
            if !affected(&left[a].bytes) {
                continue;
            }
            let l = left[a].borrow(before);
            let r = right[b].borrow(after);
            for (key, child) in &l.anonymous {
                if let (Some(i), Some(Some(j))) = (child, r.anonymous.get(key)) {
                    pending.push((*i, *j));
                }
            }
            let removed = l.unmatched(&r, before, profile, budget)?;
            let mut added = if removed.is_empty() {
                HashMap::new()
            } else {
                r.unmatched(&l, after, profile, budget)?
            };
            for (key, entry) in &l.declarations {
                let Some(first) = entry else { continue };
                let Some(Some(second)) = r.declarations.get(key) else {
                    continue;
                };
                if first.kind == second.kind
                    && let (Some(i), Some(j)) = (first.inner, second.inner)
                {
                    pending.push((i, j))
                }
            }
            // Moving a function and editing its predicate breaks exact shape
            // equality. Require unique candidates and a matching resolved use.
            if removed.len() == 1
                && added.len() == 1
                && let Some((shape, Some(first))) = removed.iter().next()
                && !added.contains_key(shape)
                && let Some(Some(second)) = added.values().next()
                && changed_operator(*first, *second, before, after)
            {
                added.insert(shape.clone(), Some(*second));
            }
            for (shape, first) in removed {
                let (Some(first), Some(Some(second))) = (first, added.get(&shape)) else {
                    continue;
                };
                if !affected(&first.node.byte_range()) {
                    continue;
                }
                old.insert(
                    (first.space, first.name.start_byte()),
                    first.name.start_byte(),
                );
                new.insert(
                    (second.space, second.name.start_byte()),
                    first.name.start_byte(),
                );
                declarations.insert(
                    first.name.start_byte(),
                    (first.name.byte_range(), second.name.byte_range()),
                );
                if let (Some(i), Some(j)) = (first.inner, second.inner) {
                    pending.push((i, j))
                }
            }
        }
        if old.is_empty() {
            timer.finish(Outcome::Completed, 0, 0);
            return Ok(Self::default());
        }
        let result = Self {
            declarations,
            old: Index::references(before, &old, budget)?,
            new: Index::references(after, &new, budget)?,
        };
        timer.finish(Outcome::Completed, old.len(), 0);
        Ok(result)
    }

    /// Iterate paired binding names in original source order, separate from their uses.
    pub fn declarations(&self) -> impl Iterator<Item = &(Range<usize>, Range<usize>)> {
        self.declarations.values()
    }

    /// Get the uses on a zero-based line in source order.
    pub fn line(&self, side: SourceSide, line: usize) -> &[RenameReference] {
        let rows = match side {
            SourceSide::Old => &self.old,
            SourceSide::New => &self.new,
        };
        rows.get(&line).map_or(&[], Vec::as_slice)
    }

    /// A displaced call can leave references on only one side of a raw edit.
    pub fn intersects(&self, old: Range<usize>, new: Range<usize>) -> bool {
        self.old.range(old).next().is_some() || self.new.range(new).next().is_some()
    }
}

#[derive(Clone, Copy)]
struct Declaration<'a> {
    name: Node<'a>,
    node: Node<'a>,
    inner: Option<usize>,
    space: Space,
}

#[derive(Clone, Eq, PartialEq, Hash)]
struct Shape<'a> {
    kind: u16,
    space: Space,
    prefix: &'a str,
    suffix: Vec<&'a str>,
    callback: Option<(&'a str, &'a str)>,
}

fn changed_operator(
    a: Declaration<'_>,
    b: Declaration<'_>,
    before: &ParsedSource,
    after: &ParsedSource,
) -> bool {
    if a.node.kind_id() != b.node.kind_id()
        || a.space != b.space
        || a.inner.is_none()
        || b.inner.is_none()
    {
        return false;
    }
    let left = before.source().text();
    let right = after.source().text();
    if left[a.node.start_byte()..a.name.start_byte()]
        != right[b.node.start_byte()..b.name.start_byte()]
    {
        return false;
    }
    let x = &left[a.name.end_byte()..a.node.end_byte()];
    let y = &right[b.name.end_byte()..b.node.end_byte()];
    let prefix = crate::source::common_prefix_bytes(x, y);
    if prefix == 0 {
        return false;
    }
    let operator = |decl: Declaration<'_>| {
        let at = decl.name.end_byte() + prefix;
        let op = decl.node.descendant_for_byte_range(at - 1, at)?;
        (!op.is_named() && matches!(op.kind(), "<" | ">" | "<=" | ">=" | "==" | "!="))
            .then_some(op.end_byte())
    };
    let (Some(end_a), Some(end_b)) = (operator(a), operator(b)) else {
        return false;
    };
    if left[end_a..a.node.end_byte()] != right[end_b..b.node.end_byte()] {
        return false;
    }
    let caller = |source: &ParsedSource, decl: Declaration<'_>| {
        let mut calls = source.references.get()?.iter().filter(|usage| {
            usage.declaration == Some(decl.name.start_byte())
                && !decl.node.byte_range().contains(&usage.bytes.start)
        });
        let call = &calls.next()?.bytes;
        if calls.next().is_some() {
            return None;
        }
        let text = source.source().text();
        let prefix = text[..call.start].rsplit('\n').next()?;
        let suffix = text[call.end..].split('\n').next()?;
        suffix
            .trim_start()
            .starts_with('(')
            .then(|| (prefix.to_owned(), suffix.to_owned()))
    };
    caller(before, a).is_some_and(|old| caller(after, b) == Some(old))
}

impl<'a> Declaration<'a> {
    fn shape(&self, text: &'a str, profile: &Rules) -> Shape<'a> {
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
                        && node.kind() == profile.type_name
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
    bytes: Range<usize>,
    parent: Option<usize>,
    receiver: Option<usize>,
    implemented_type: Option<&'a str>,
    declarations: HashMap<(Space, &'a str), Option<Declaration<'a>>>,
    anonymous: HashMap<(u16, &'a str), Option<usize>>,
}

struct BorrowedScope<'a> {
    declarations: HashMap<(Space, &'a str), Option<&'a Binding>>,
    anonymous: HashMap<(u16, &'a str), Option<usize>>,
}

impl BorrowedScope<'_> {
    // Only unmatched names need native declaration shapes. Duplicate keys block pairing.
    fn unmatched<'a>(
        &self,
        other: &Self,
        source: &'a ParsedSource,
        profile: &Rules,
        budget: &WorkBudget,
    ) -> Result<HashMap<Shape<'a>, Option<Declaration<'a>>>, super::SyntaxError> {
        let mut shapes = HashMap::new();
        for (key, entry) in &self.declarations {
            budget.check().map_err(stop_error)?;
            if !other.declarations.contains_key(key)
                && let Some(binding) = entry
            {
                let decl = binding.resolve(source, key.0)?;
                unique(
                    &mut shapes,
                    decl.shape(source.source().text(), profile),
                    decl,
                );
            }
        }
        Ok(shapes)
    }
}

/// Persist only offsets and scope edges. Each comparison borrows the spellings
/// and resolves native nodes for the affected owners from the immutable root.
pub(super) struct ScopeRecord {
    bytes: Range<usize>,
    declarations: Vec<(Space, Range<usize>, Option<Binding>)>,
    anonymous: Vec<(u16, Range<usize>, Option<usize>)>,
}

struct Binding {
    name: Range<usize>,
    bytes: Range<usize>,
    kind: u16,
    inner: Option<usize>,
}

impl Binding {
    fn resolve<'a>(
        &self,
        source: &'a ParsedSource,
        space: Space,
    ) -> Result<Declaration<'a>, super::SyntaxError> {
        let mut node = source
            .root_node()
            .descendant_for_byte_range(self.bytes.start, self.bytes.end)
            .ok_or(super::SyntaxError::WorkerFailed)?;
        while node.kind_id() != self.kind || node.byte_range() != self.bytes {
            node = node.parent().ok_or(super::SyntaxError::WorkerFailed)?;
        }
        let name = node
            .descendant_for_byte_range(self.name.start, self.name.end)
            .ok_or(super::SyntaxError::WorkerFailed)?;
        Ok(Declaration {
            node,
            name,
            space,
            inner: self.inner,
        })
    }
}

impl ScopeRecord {
    fn freeze(scope: Scope<'_>, text: &str) -> Self {
        // Every nonempty key is a subslice of this exact source allocation.
        let range = |name: &str| {
            if name.is_empty() {
                return 0..0;
            }
            let offset = name.as_ptr().addr() - text.as_ptr().addr();
            offset..offset + name.len()
        };
        Self {
            bytes: scope.bytes,
            declarations: scope
                .declarations
                .into_iter()
                .map(|((space, name), decl)| {
                    let binding = decl.map(|d| Binding {
                        name: d.name.byte_range(),
                        bytes: d.node.byte_range(),
                        kind: d.node.kind_id(),
                        inner: d.inner,
                    });
                    (space, range(name), binding)
                })
                .collect(),
            anonymous: scope
                .anonymous
                .into_iter()
                .map(|((kind, key), child)| (kind, range(key), child))
                .collect(),
        }
    }

    fn borrow<'a>(&'a self, source: &'a ParsedSource) -> BorrowedScope<'a> {
        let text = source.source().text();
        BorrowedScope {
            declarations: self
                .declarations
                .iter()
                .map(|(space, name, binding)| ((*space, &text[name.clone()]), binding.as_ref()))
                .collect(),
            anonymous: self
                .anonymous
                .iter()
                .map(|(kind, key, child)| ((*kind, &text[key.clone()]), *child))
                .collect(),
        }
    }
}

struct Index<'a> {
    text: &'a str,
    profile: &'static Rules,
    scopes: Vec<Scope<'a>>,
    names: HashSet<usize>,
    uses: Vec<(Node<'a>, usize)>,
    implementations: HashMap<(usize, &'a str), Option<usize>>,
    method_groups: HashMap<(usize, &'a str), usize>,
}

impl<'a> Index<'a> {
    fn scopes(
        source: &'a ParsedSource,
        profile: &'static Rules,
        budget: &WorkBudget,
    ) -> Result<&'a [ScopeRecord], super::SyntaxError> {
        let timer = budget.profile.measure("syntax.cache.symbols");
        let mut outcome = Outcome::Hit;
        let scopes = source.scopes.get_or_try_init(|| {
            outcome = Outcome::Completed;
            let index = Self::scan(source, profile, budget)?;
            index.index_references(source, budget)?;
            let mut records = Vec::with_capacity(index.scopes.len());
            for scope in index.scopes {
                budget.check().map_err(stop_error)?;
                records.push(ScopeRecord::freeze(scope, index.text));
            }
            Ok::<_, super::SyntaxError>(records.into_boxed_slice())
        })?;
        timer.finish(outcome, scopes.len(), 0);
        Ok(scopes)
    }

    fn scan(
        source: &'a ParsedSource,
        profile: &'static Rules,
        budget: &WorkBudget,
    ) -> Result<Self, super::SyntaxError> {
        let timer = budget.profile.measure("syntax.symbols");
        let need_uses = source.references.get().is_none();
        let text = source.source().text();
        let mut index = Self {
            text,
            profile,
            scopes: vec![Scope::default()],
            names: HashSet::new(),
            uses: Vec::new(),
            implementations: HashMap::new(),
            method_groups: HashMap::new(),
        };
        index.scopes[0].bytes = 0..text.len();
        let mut work = vec![(source.root_node(), 0)];
        while let Some((node, scope)) = work.pop() {
            budget.check().map_err(stop_error)?;
            let inner = match (profile.classify)(node) {
                Action::Skip => continue,
                Action::Import => {
                    // An import can shadow both a type and a value in an outer scope.
                    index.block_pattern(node, scope, [Space::Value, Space::Type]);
                    continue;
                }
                Action::Identifier => {
                    if need_uses && !index.names.contains(&node.id()) {
                        index.uses.push((node, scope));
                    }
                    scope
                }
                Action::Visit(Boundary::Same) => scope,
                Action::Visit(boundary) => index.enter(node, scope, boundary, None),
                Action::Declare(name, space, boundary) => {
                    index.enter(node, scope, boundary, name.map(|key| (key, space)))
                }
                Action::Method { name, qualifier } => {
                    let key = &text[qualifier.byte_range()];
                    let group = *index.method_groups.entry((scope, key)).or_insert_with(|| {
                        let group = index.scopes.len();
                        let bytes = index.scopes[scope].bytes.clone();
                        index.scopes.push(Scope {
                            bytes,
                            parent: Some(scope),
                            ..Scope::default()
                        });
                        unique(
                            &mut index.scopes[scope].anonymous,
                            (node.kind_id(), key),
                            group,
                        );
                        group
                    });
                    index.enter(node, group, Boundary::Nested, Some((name, Space::Member)))
                }
                Action::Pattern(pattern, boundary) => {
                    let inner = index.enter(node, scope, boundary, None);
                    if let Some(pattern) = pattern {
                        index.block_pattern(pattern, inner, [Space::Value]);
                    }
                    inner
                }
            };
            let mut cursor = node.walk();
            work.extend(node.named_children(&mut cursor).map(|child| (child, inner)));
        }
        timer.finish(Outcome::Completed, index.scopes.len(), text.len());
        Ok(index)
    }

    /// Connect an optional declaration to the scope opened by its owner.
    fn enter(
        &mut self,
        node: Node<'a>,
        scope: usize,
        boundary: Boundary<'a>,
        name: Option<(Node<'a>, Space)>,
    ) -> usize {
        let inner = self.scopes.len();
        let receiver = match boundary {
            Boundary::Same => {
                if let Some((key, space)) = name {
                    self.declare(node, scope, key, space, None);
                }
                return scope;
            }
            Boundary::Detached => None,
            Boundary::Nested => self.scopes[scope].receiver,
            Boundary::Receiver | Boundary::Implementation { .. } => Some(inner),
        };
        self.scopes.push(Scope {
            bytes: node.byte_range(),
            parent: Some(scope),
            receiver,
            ..Default::default()
        });
        if let Some((key, space)) = name {
            self.declare(node, scope, key, space, Some(inner));
        } else {
            let key = if let Boundary::Implementation {
                ty,
                body_start,
                inherent,
            } = boundary
            {
                let ty = ty.map_or("", |n| &self.text[n.byte_range()]);
                self.scopes[inner].implemented_type = Some(ty);
                if inherent {
                    unique(&mut self.implementations, (scope, ty), inner);
                }
                &self.text[node.start_byte()..body_start]
            } else {
                ""
            };
            unique(
                &mut self.scopes[scope].anonymous,
                (node.kind_id(), key),
                inner,
            );
        }
        inner
    }

    /// Record a unique identifier or block all bindings in a compound pattern.
    fn declare(
        &mut self,
        node: Node<'a>,
        scope: usize,
        key: Node<'a>,
        space: Space,
        inner: Option<usize>,
    ) {
        if !self.profile.identifiers.contains(&key.kind()) {
            self.block_pattern(key, scope, [Space::Value]);
            return;
        }
        self.names.insert(key.id());
        let decl = Declaration {
            node,
            name: key,
            space,
            inner,
        };
        let name = &self.text[key.byte_range()];
        unique(&mut self.scopes[scope].declarations, (space, name), decl);
    }

    /// Prevent unresolved patterns from falling through to an unrelated outer declaration.
    fn block_pattern<const N: usize>(
        &mut self,
        pattern: Node<'a>,
        scope: usize,
        spaces: [Space; N],
    ) {
        let mut stack = vec![pattern];
        while let Some(node) = stack.pop() {
            if (self.profile.pattern_reference)(node) {
                continue;
            }
            if self.profile.pattern_names.contains(&node.kind()) {
                self.names.insert(node.id());
                for space in spaces {
                    self.scopes[scope]
                        .declarations
                        .insert((space, &self.text[node.byte_range()]), None);
                }
            }
            let mut cursor = node.walk();
            stack.extend(node.named_children(&mut cursor))
        }
    }

    fn index_references(
        &self,
        source: &ParsedSource,
        budget: &WorkBudget,
    ) -> Result<(), super::SyntaxError> {
        let timer = budget.profile.measure("syntax.references");
        let mut status = Outcome::Hit;
        let uses = source.references.get_or_try_init(|| {
            status = Outcome::Completed;
            let mut references = Vec::new();
            for &(node, scope) in self.uses.iter().rev() {
                budget.check().map_err(stop_error)?;
                if let Some(decl) = self.resolve(node, scope) {
                    references.push(Reference {
                        bytes: node.byte_range(),
                        owner: scope,
                        declaration: Some(decl.name.start_byte()),
                        namespace: decl.space,
                        shorthand: self.profile.shorthand.contains(&node.kind()),
                    });
                }
            }
            budget.check().map_err(stop_error)?;
            Ok::<_, super::SyntaxError>(references.into())
        })?;
        timer.finish(status, uses.len(), 0);
        Ok(())
    }

    fn references(
        source: &ParsedSource,
        paired: &HashMap<(Space, usize), usize>,
        budget: &WorkBudget,
    ) -> Result<BTreeMap<usize, Vec<RenameReference>>, super::SyntaxError> {
        let uses = source
            .references
            .get()
            .expect("scope index includes references");
        let scopes = source.scopes.get().expect("scope index is ready");
        let mut rows = BTreeMap::<usize, Vec<RenameReference>>::new();
        for usage in uses.iter() {
            budget.check().map_err(stop_error)?;
            debug_assert!(scopes[usage.owner].bytes.contains(&usage.bytes.start));
            if let Some(offset) = usage.declaration
                && let Some(&declaration) = paired.get(&(usage.namespace, offset))
            {
                let row = source
                    .line
                    .partition_point(|&start| start <= usage.bytes.start)
                    - 1;
                let start = source.line[row];
                rows.entry(row).or_default().push(RenameReference {
                    columns: usage.bytes.start - start..usage.bytes.end - start,
                    declaration,
                    shorthand: usage.shorthand,
                });
            }
        }
        Ok(rows)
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
                && self.profile.constructor(decl.node)
            {
                return Some((scope, *decl));
            }
            scope = current.parent?;
        }
    }

    fn resolve(&self, node: Node<'a>, scope: usize) -> Option<Declaration<'a>> {
        let name = &self.text[node.byte_range()];
        let (owner, space) = match (self.profile.target)(node, self.text)? {
            Target::Method { receiver, argument } => {
                let (container, object) = self.lookup(scope, receiver, Space::Value)?;
                let ty = self.profile.receiver_type(object.node)?;
                let (owner, class) =
                    self.lookup(container, &self.text[ty.byte_range()], Space::Type)?;
                let (scope, key) = if let Some(argument) = argument {
                    let (_, value) = self.lookup(scope, argument, Space::Value)?;
                    let parameter = self.profile.receiver_type(value.node)?;
                    (class.inner?, &self.text[parameter.byte_range()])
                } else {
                    (owner, &self.text[ty.byte_range()])
                };
                let group = *self.method_groups.get(&(scope, key))?;
                return *self.scopes[group]
                    .declarations
                    .get(&(Space::Member, name))?;
            }
            Target::Lexical(space) => {
                let (_, decl) = self.lookup(scope, name, space)?;
                return (!self.profile.initializing(decl.node, node)).then_some(decl);
            }
            Target::Receiver => {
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
            Target::Member(owner, space) => (owner, space),
        };
        let (mut container, mut decl) = self.lookup(scope, owner, space)?;
        if decl.space == Space::Value {
            let ty = self.profile.receiver_type(decl.node)?;
            (container, decl) = self.lookup(container, &self.text[ty.byte_range()], Space::Type)?;
        }
        let members = &self.scopes[decl.inner?].declarations;
        if let Some(entry) = members.get(&(Space::Member, name)) {
            return *entry;
        }
        let implementation = (*self
            .implementations
            .get(&(container, &self.text[decl.name.byte_range()]))?)?;
        *self.scopes[implementation]
            .declarations
            .get(&(Space::Member, name))?
    }
}

fn unique<K: std::hash::Hash + Eq, V>(map: &mut HashMap<K, Option<V>>, key: K, value: V) {
    map.entry(key)
        .and_modify(|entry| *entry = None)
        .or_insert(Some(value));
}
