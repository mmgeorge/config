use std::{
    ops::{Index, IndexMut, Range},
    sync::Arc,
};

use serde::{Deserialize, Deserializer, Serialize, Serializer};

use super::ExchangeNode;

/// Keep exchange nodes in source order while their storage slots stay stable across moves.
#[derive(Clone, Debug, Default)]
pub struct SourceSequence {
    root: Link,
    slots: Vec<Option<Slot>>,
    free: Vec<usize>,
}

type Link = Option<usize>;

/// Address one retained node independently of its transcript order.
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub(super) struct SourceHandle(usize);

/// Sort one source placement without comparing or copying unrelated nodes.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct SourceOrder {
    first: u64,
    suffix: Option<Arc<[u64]>>,
}

/// Associate a captured placement with the stable node it orders.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct SourcePosition {
    pub(super) order: SourceOrder,
    pub(super) handle: SourceHandle,
}

#[derive(Clone, Debug)]
struct Slot {
    node: ExchangeNode,
    parent: Link,
    left: Link,
    right: Link,
    height: usize,
    count: usize,
    source_count: usize,
    order: SourceOrder,
}

/// Visit a contiguous range of the current exchange order.
pub struct SourceIter<'source> {
    source: &'source SourceSequence,
    front: Link,
    back: Link,
    remaining: usize,
}

impl SourceSequence {
    /// Resolve the stable identity at an ordinal.
    pub(super) fn handle_at(&self, position: usize) -> Option<SourceHandle> {
        self.select(position).map(SourceHandle)
    }

    /// Get the current placement of a retained node.
    pub(super) fn position(&self, handle: SourceHandle) -> SourcePosition {
        SourcePosition {
            order: self.slot(handle.0).order.clone(),
            handle,
        }
    }

    /// Get the current ordinal of a retained node.
    pub(super) fn rank(&self, handle: SourceHandle) -> usize {
        let mut child = handle.0;
        let mut rank = self.count(self.slot(child).left);
        while let Some(parent) = self.slot(child).parent {
            if self.slot(parent).right == Some(child) {
                rank += self.count(self.slot(parent).left) + 1;
            }
            child = parent;
        }
        rank
    }

    /// Count the durable source nodes.
    pub(super) fn source_count(&self) -> usize {
        self.count_source(self.root)
    }

    /// Get a stable identity by durable source ordinal.
    pub(super) fn source_handle_at(&self, mut position: usize) -> Option<SourceHandle> {
        let mut current = self.root;
        while let Some(handle) = current {
            let slot = self.slot(handle);
            let before = self.count_source(slot.left);
            if position < before {
                current = slot.left;
            } else {
                position -= before;
                if !slot.node.is_derived() {
                    if position == 0 {
                        return Some(SourceHandle(handle));
                    }
                    position -= 1;
                }
                current = slot.right;
            }
        }
        None
    }

    /// Count durable rows in the prefix before a presentation ordinal.
    pub(super) fn source_before(&self, mut position: usize) -> usize {
        let mut current = self.root;
        let mut count = 0;
        while let Some(handle) = current {
            let slot = self.slot(handle);
            let before = self.count(slot.left);
            if position <= before {
                current = slot.left;
            } else {
                position -= before + 1;
                count += self.count_source(slot.left) + usize::from(!slot.node.is_derived());
                current = slot.right;
            }
        }
        count
    }

    /// Relocate a retained slot before another slot.
    pub(super) fn move_before(&mut self, moved: SourceHandle, before: SourceHandle) {
        let position = self.rank(moved);
        let target = self.rank(before);
        if position != target {
            let handle = self.detach(position);
            self.insert_handle(target - usize::from(position < target), handle);
        }
    }

    /// Undo a move while retaining the original order key and storage slot.
    pub(super) fn restore_placement(&mut self, rank: usize, previous: SourcePosition) {
        let current = self.rank(previous.handle);
        if current == rank {
            debug_assert_eq!(self.position(previous.handle), previous);
            return;
        }
        let handle = self.detach(current);
        self.insert_placement(rank, handle, previous.order);
    }

    /// Count the retained nodes.
    pub fn len(&self) -> usize {
        self.count(self.root)
    }

    /// Check whether the sequence holds any nodes.
    pub fn is_empty(&self) -> bool {
        self.root.is_none()
    }

    /// Get the node at the current ordinal.
    pub fn get(&self, position: usize) -> Option<&ExchangeNode> {
        Some(&self.slot(self.select(position)?).node)
    }

    /// Get the tail node.
    pub fn last(&self) -> Option<&ExchangeNode> {
        self.get(self.len().checked_sub(1)?)
    }

    /// Edit the tail node.
    pub fn last_mut(&mut self) -> Option<&mut ExchangeNode> {
        let handle = self.select(self.len().checked_sub(1)?)?;
        Some(&mut self.slot_mut(handle).node)
    }

    /// Visit all nodes in order.
    pub fn iter(&self) -> SourceIter<'_> {
        self.range(0..self.len())
    }

    /// Visit each node with its stable identity and current placement.
    pub(super) fn placements(&self) -> impl Iterator<Item = (SourcePosition, &ExchangeNode)> {
        let mut rows = self.iter();
        std::iter::from_fn(move || {
            let handle = SourceHandle(rows.front?);
            Some((self.position(handle), rows.next()?))
        })
    }

    /// Visit the nodes within an ordinal range in order.
    pub fn range(&self, range: Range<usize>) -> SourceIter<'_> {
        assert!(range.start <= range.end && range.end <= self.len());
        let remaining = range.len();
        SourceIter {
            source: self,
            front: (remaining > 0).then(|| self.select(range.start)).flatten(),
            back: (remaining > 0)
                .then(|| self.select(range.end - 1))
                .flatten(),
            remaining,
        }
    }

    /// Edit each retained node in order.
    pub fn visit_mut(&mut self, mut edit: impl FnMut(&mut ExchangeNode)) {
        let mut current = self.select(0);
        while let Some(handle) = current {
            current = self.adjacent(handle, false);
            edit(&mut self.slot_mut(handle).node);
        }
    }

    /// Admit a node at the tail.
    pub fn push(&mut self, node: ExchangeNode) {
        self.insert(self.len(), node);
    }

    /// Admit a node before the current ordinal, or at the end.
    pub fn insert(&mut self, position: usize, node: ExchangeNode) {
        assert!(position <= self.len());
        let handle = if let Some(handle) = self.free.pop() {
            self.slots[handle] = Some(Slot::new(node));
            handle
        } else {
            let handle = self.slots.len();
            self.slots.push(Some(Slot::new(node)));
            handle
        };
        self.insert_handle(position, handle);
    }

    /// Remove a node from its current ordinal.
    pub fn remove(&mut self, position: usize) -> ExchangeNode {
        let handle = self.detach(position);
        let node = self.slots[handle]
            .take()
            .expect("detached source node")
            .node;
        self.free.push(handle);
        node
    }

    /// Remove the tail node.
    pub fn pop(&mut self) -> Option<ExchangeNode> {
        Some(self.remove(self.len().checked_sub(1)?))
    }

    /// Move a source node to the tail without allocating or replacing its slot.
    pub fn move_to_tail(&mut self, position: usize) {
        if position + 1 < self.len() {
            let handle = self.detach(position);
            self.insert_handle(self.len(), handle);
        } else {
            assert_eq!(position + 1, self.len());
        }
    }

    /// Remove the nodes rejected by the predicate.
    pub fn retain(&mut self, mut keep: impl FnMut(&ExchangeNode) -> bool) {
        let removed: Vec<_> = self
            .iter()
            .enumerate()
            .filter_map(|(position, node)| (!keep(node)).then_some(position))
            .collect();
        for position in removed.into_iter().rev() {
            self.remove(position);
        }
    }

    fn slot(&self, handle: usize) -> &Slot {
        self.slots[handle].as_ref().expect("occupied source slot")
    }

    fn slot_mut(&mut self, handle: usize) -> &mut Slot {
        self.slots[handle].as_mut().expect("occupied source slot")
    }

    fn count(&self, link: Link) -> usize {
        link.map_or(0, |handle| self.slot(handle).count)
    }

    fn count_source(&self, link: Link) -> usize {
        link.map_or(0, |handle| self.slot(handle).source_count)
    }

    fn height(&self, link: Link) -> usize {
        link.map_or(0, |handle| self.slot(handle).height)
    }

    fn select(&self, mut position: usize) -> Link {
        let mut link = self.root;
        while let Some(handle) = link {
            let slot = self.slot(handle);
            let before = self.count(slot.left);
            if position < before {
                link = slot.left;
            } else if position == before {
                return Some(handle);
            } else {
                link = slot.right;
                position -= before + 1;
            }
        }
        None
    }

    fn adjacent(&self, mut handle: usize, reverse: bool) -> Link {
        let inward = |slot: &Slot| if reverse { slot.right } else { slot.left };
        let outward = |slot: &Slot| if reverse { slot.left } else { slot.right };
        if let Some(mut child) = outward(self.slot(handle)) {
            while let Some(next) = inward(self.slot(child)) {
                child = next;
            }
            return Some(child);
        }
        while let Some(parent) = self.slot(handle).parent {
            if inward(self.slot(parent)) == Some(handle) {
                return Some(parent);
            }
            handle = parent;
        }
        None
    }

    fn insert_handle(&mut self, position: usize, handle: usize) {
        let lower = position
            .checked_sub(1)
            .and_then(|position| self.select(position));
        let upper = self.select(position);
        let order = SourceOrder::between(
            lower.map(|handle| &self.slot(handle).order),
            upper.map(|handle| &self.slot(handle).order),
        );
        self.insert_placement(position, handle, order);
    }

    fn insert_placement(&mut self, position: usize, handle: usize, order: SourceOrder) {
        self.slot_mut(handle).order = order;
        let root = self.insert_at(self.root, position, handle);
        self.root = Some(root);
        self.slot_mut(root).parent = None;
    }

    fn insert_at(&mut self, root: Link, position: usize, handle: usize) -> usize {
        let Some(root) = root else {
            return handle;
        };
        let (left, right) = (self.slot(root).left, self.slot(root).right);
        let before = self.count(left);
        if position <= before {
            let child = self.insert_at(left, position, handle);
            self.set_children(root, Some(child), right);
        } else {
            let child = self.insert_at(right, position - before - 1, handle);
            self.set_children(root, left, Some(child));
        }
        self.balance(root)
    }

    fn detach(&mut self, position: usize) -> usize {
        assert!(position < self.len());
        let (root, removed) = self.remove_at(self.root.expect("source root"), position);
        self.root = root;
        if let Some(root) = root {
            self.slot_mut(root).parent = None;
        }
        self.set_children(removed, None, None);
        self.slot_mut(removed).parent = None;
        removed
    }

    fn remove_at(&mut self, root: usize, position: usize) -> (Link, usize) {
        let (left, right) = (self.slot(root).left, self.slot(root).right);
        let before = self.count(left);
        if position < before {
            let (child, removed) = self.remove_at(left.expect("left subtree"), position);
            self.set_children(root, child, right);
            (Some(self.balance(root)), removed)
        } else if position > before {
            let (child, removed) =
                self.remove_at(right.expect("right subtree"), position - before - 1);
            self.set_children(root, left, child);
            (Some(self.balance(root)), removed)
        } else {
            let (Some(left), Some(right)) = (left, right) else {
                return (left.or(right), root);
            };
            let (remaining, successor) = self.remove_at(right, 0);
            self.set_children(successor, Some(left), remaining);
            (Some(self.balance(successor)), root)
        }
    }

    fn set_children(&mut self, handle: usize, left: Link, right: Link) {
        let height = self.height(left).max(self.height(right)) + 1;
        let count = self.count(left) + self.count(right) + 1;
        let source_count = self.count_source(left)
            + self.count_source(right)
            + usize::from(!self.slot(handle).node.is_derived());
        let slot = self.slot_mut(handle);
        slot.left = left;
        slot.right = right;
        slot.height = height;
        slot.count = count;
        slot.source_count = source_count;
        for child in left.into_iter().chain(right) {
            self.slot_mut(child).parent = Some(handle);
        }
    }

    fn balance(&mut self, root: usize) -> usize {
        let (left, right) = (self.slot(root).left, self.slot(root).right);
        if self.height(left) > self.height(right) + 1 {
            let child = left.expect("left subtree");
            let slot = self.slot(child);
            if self.height(slot.right) > self.height(slot.left) {
                let rotated = self.rotate_left(child);
                self.set_children(root, Some(rotated), right);
            }
            self.rotate_right(root)
        } else if self.height(right) > self.height(left) + 1 {
            let child = right.expect("right subtree");
            let slot = self.slot(child);
            if self.height(slot.left) > self.height(slot.right) {
                let rotated = self.rotate_right(child);
                self.set_children(root, left, Some(rotated));
            }
            self.rotate_left(root)
        } else {
            root
        }
    }

    fn rotate_left(&mut self, root: usize) -> usize {
        let (left, right) = (
            self.slot(root).left,
            self.slot(root).right.expect("right child"),
        );
        let (middle, far) = (self.slot(right).left, self.slot(right).right);
        self.set_children(root, left, middle);
        self.set_children(right, Some(root), far);
        right
    }

    fn rotate_right(&mut self, root: usize) -> usize {
        let (left, right) = (
            self.slot(root).left.expect("left child"),
            self.slot(root).right,
        );
        let (far, middle) = (self.slot(left).left, self.slot(left).right);
        self.set_children(root, middle, right);
        self.set_children(left, far, Some(root));
        left
    }

    fn build(&mut self, range: Range<usize>) -> Link {
        if range.is_empty() {
            return None;
        }
        let middle = range.start + range.len() / 2;
        let left = self.build(range.start..middle);
        let right = self.build(middle + 1..range.end);
        self.set_children(middle, left, right);
        Some(middle)
    }
}

impl Slot {
    fn new(node: ExchangeNode) -> Self {
        let source_count = usize::from(!node.is_derived());
        Self {
            node,
            parent: None,
            left: None,
            right: None,
            height: 1,
            count: 1,
            source_count,
            order: SourceOrder {
                first: 1,
                suffix: None,
            },
        }
    }
}

impl SourceOrder {
    pub(super) fn initial(position: usize) -> Self {
        Self {
            first: u64::try_from(position).expect("source ordinal") + 1,
            suffix: None,
        }
    }

    fn digit(&self, place: usize) -> Option<u64> {
        if place == 0 {
            Some(self.first)
        } else {
            self.suffix.as_ref()?.get(place - 1).copied()
        }
    }

    fn between(lower: Option<&Self>, mut upper: Option<&Self>) -> Self {
        // An exhausted gap grows only the new key. Once its prefix is strictly below
        // the upper bound, the rest of that bound cannot constrain the new key.
        let mut prefix = Vec::new();
        loop {
            let place = prefix.len();
            let left = lower.and_then(|key| key.digit(place)).unwrap_or(0);
            let right = upper.and_then(|key| key.digit(place)).unwrap_or(u64::MAX);
            let gap = right - left;
            if gap > 1 {
                let digit = if upper.is_none() {
                    left + 1
                } else {
                    left + gap / 2
                };
                if place == 0 {
                    return Self {
                        first: digit,
                        suffix: None,
                    };
                }
                prefix.push(digit);
                return Self {
                    first: prefix[0],
                    suffix: Some(Arc::from(&prefix[1..])),
                };
            }
            prefix.push(left);
            if gap == 1 {
                upper = None;
            }
        }
    }
}

impl Index<usize> for SourceSequence {
    type Output = ExchangeNode;

    fn index(&self, position: usize) -> &Self::Output {
        self.get(position).expect("source ordinal")
    }
}

impl IndexMut<usize> for SourceSequence {
    fn index_mut(&mut self, position: usize) -> &mut Self::Output {
        let handle = self.select(position).expect("source ordinal");
        &mut self.slot_mut(handle).node
    }
}

impl Index<SourceHandle> for SourceSequence {
    type Output = ExchangeNode;

    fn index(&self, handle: SourceHandle) -> &Self::Output {
        &self.slot(handle.0).node
    }
}

impl IndexMut<SourceHandle> for SourceSequence {
    fn index_mut(&mut self, handle: SourceHandle) -> &mut Self::Output {
        &mut self.slot_mut(handle.0).node
    }
}

impl From<Vec<ExchangeNode>> for SourceSequence {
    fn from(nodes: Vec<ExchangeNode>) -> Self {
        let mut sequence = Self {
            root: None,
            slots: nodes
                .into_iter()
                .enumerate()
                .map(|(position, node)| {
                    let mut slot = Slot::new(node);
                    slot.order = SourceOrder::initial(position);
                    Some(slot)
                })
                .collect(),
            free: Vec::new(),
        };
        sequence.root = sequence.build(0..sequence.slots.len());
        sequence
    }
}

impl FromIterator<ExchangeNode> for SourceSequence {
    fn from_iter<I: IntoIterator<Item = ExchangeNode>>(iter: I) -> Self {
        Self::from(iter.into_iter().collect::<Vec<_>>())
    }
}

impl IntoIterator for SourceSequence {
    type Item = ExchangeNode;
    type IntoIter = std::vec::IntoIter<Self::Item>;

    fn into_iter(mut self) -> Self::IntoIter {
        let mut order = Vec::with_capacity(self.len());
        let mut current = self.select(0);
        while let Some(handle) = current {
            current = self.adjacent(handle, false);
            order.push(handle);
        }
        order
            .into_iter()
            .map(|handle| self.slots[handle].take().expect("ordered source slot").node)
            .collect::<Vec<_>>()
            .into_iter()
    }
}

impl<'source> IntoIterator for &'source SourceSequence {
    type Item = &'source ExchangeNode;
    type IntoIter = SourceIter<'source>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl<'source> Iterator for SourceIter<'source> {
    type Item = &'source ExchangeNode;

    fn next(&mut self) -> Option<Self::Item> {
        self.remaining = self.remaining.checked_sub(1)?;
        let handle = self.front.expect("source iterator start");
        self.front = self.source.adjacent(handle, false);
        Some(&self.source.slot(handle).node)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.remaining, Some(self.remaining))
    }
}

impl DoubleEndedIterator for SourceIter<'_> {
    fn next_back(&mut self) -> Option<Self::Item> {
        self.remaining = self.remaining.checked_sub(1)?;
        let handle = self.back.expect("source iterator end");
        self.back = self.source.adjacent(handle, true);
        Some(&self.source.slot(handle).node)
    }
}

impl ExactSizeIterator for SourceIter<'_> {}

impl Serialize for SourceSequence {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.collect_seq(self.iter())
    }
}

impl<'de> Deserialize<'de> for SourceSequence {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Vec::<ExchangeNode>::deserialize(deserializer).map(Self::from)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn node(id: usize) -> ExchangeNode {
        ExchangeNode::TurnContent {
            id: id.to_string(),
            turn_id: "turn".into(),
            item: crate::turn::TurnItem::Message { id: id.to_string() },
        }
    }

    #[test]
    fn move_keeps_source_slot_and_wire_order() -> anyhow::Result<()> {
        let mut sequence: SourceSequence = (0..8).map(node).collect();
        let moved = std::ptr::from_ref(&sequence[3]);
        sequence.move_to_tail(3);
        assert_eq!(std::ptr::from_ref(sequence.last().unwrap()), moved);
        let value = serde_json::to_value(&sequence)?;
        let restored: SourceSequence = serde_json::from_value(value.clone())?;
        assert_eq!(serde_json::to_value(&restored)?, value);
        assert_eq!(
            restored
                .range(2..6)
                .rev()
                .map(ExchangeNode::id)
                .collect::<Vec<_>>(),
            ["6", "5", "4", "2"],
        );
        Ok(())
    }

    #[test]
    fn repeated_gap_insertions_preserve_unrelated_placements() {
        let mut sequence: SourceSequence = (0..3).map(node).collect();
        let [first, second, third] =
            [0, 1, 2].map(|rank| sequence.position(sequence.handle_at(rank).unwrap()));
        for id in 3..259 {
            sequence.insert(1, node(id));
        }
        assert_eq!(sequence.position(first.handle), first);
        assert_eq!(sequence.position(second.handle), second);
        assert_eq!(sequence.position(third.handle), third);
        assert_eq!(sequence.rank(second.handle), 257);
        assert_eq!(sequence.rank(third.handle), 258);
        let positions: Vec<_> = sequence
            .placements()
            .map(|(position, _)| position)
            .collect();
        assert!(positions.windows(2).all(|pair| pair[0] < pair[1]));
        let expected = std::iter::once(0).chain((3..259).rev()).chain([1, 2]);
        assert!(
            sequence
                .iter()
                .map(ExchangeNode::id)
                .eq(expected.map(|id| id.to_string()))
        );
    }

    #[test]
    fn mixed_source_edits_preserve_rank_and_tree_balance() {
        let mut sequence = SourceSequence::default();
        let mut order = Vec::new();
        for id in 0..128 {
            let position = (id * 17) % (order.len() + 1);
            sequence.insert(position, node(id));
            order.insert(position, id.to_string());
            if id % 3 == 0 {
                let position = (id * 23) % order.len();
                assert_eq!(sequence.remove(position).id(), order.remove(position));
            }
            if !order.is_empty() && id % 7 == 0 {
                let position = (id * 29) % order.len();
                sequence.move_to_tail(position);
                let moved = order.remove(position);
                order.push(moved);
            }
            assert!(
                sequence
                    .iter()
                    .map(ExchangeNode::id)
                    .eq(order.iter().map(String::as_str))
            );
            assert!(
                sequence
                    .iter()
                    .rev()
                    .map(ExchangeNode::id)
                    .eq(order.iter().rev().map(String::as_str))
            );
            assert!(
                order
                    .iter()
                    .enumerate()
                    .all(|(position, id)| sequence[position].id() == id)
            );
            for slot in sequence.slots.iter().flatten() {
                assert!(
                    sequence
                        .height(slot.left)
                        .abs_diff(sequence.height(slot.right))
                        <= 1
                );
            }
        }
        assert!(
            sequence
                .into_iter()
                .map(|node| node.id().to_owned())
                .eq(order)
        );
    }
}
