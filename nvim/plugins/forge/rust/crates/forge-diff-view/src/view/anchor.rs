//! An owner resolves only anchors from its current immutable comparison.

use super::model::{DiffViewInstance, FilePlacement, NodeRef};
use forge_buffer::identity::BlockId;
use std::collections::HashMap;
use std::hash::Hash;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Resolution {
    Pending(Option<NodeRef>),
    Attached {
        placement: FilePlacement,
        after: BlockId,
    },
    Detached(DetachReason),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DetachReason {
    ScopeChanged,
    Missing,
    Ambiguous,
}

pub trait DiffAnchorResolver {
    type Anchor;
    fn resolve(&self, instance: &DiffViewInstance, anchor: &Self::Anchor) -> Resolution;
}

/// The domain chooses an evidence key after verifying the captured side and comparison.
pub struct AnchorIndex<A> {
    instance: DiffViewInstance,
    placement: HashMap<A, Resolution>,
}

impl<A: Hash + Eq> AnchorIndex<A> {
    pub fn new(instance: DiffViewInstance) -> Self {
        Self {
            instance,
            placement: HashMap::new(),
        }
    }

    pub fn pending(&mut self, anchor: A, ancestor: Option<NodeRef>) {
        self.placement
            .entry(anchor)
            .or_insert(Resolution::Pending(ancestor));
    }

    pub fn attach(&mut self, anchor: A, placement: FilePlacement, after: BlockId) {
        let current = self
            .placement
            .entry(anchor)
            .or_insert(Resolution::Pending(None));
        match current {
            Resolution::Pending(_) => *current = Resolution::Attached { placement, after },
            Resolution::Attached {
                placement: prior,
                after: block,
            } if *prior == placement && *block == after => {}
            _ => *current = Resolution::Detached(DetachReason::Ambiguous),
        }
    }
}

impl<A: Hash + Eq> DiffAnchorResolver for AnchorIndex<A> {
    type Anchor = A;
    fn resolve(&self, instance: &DiffViewInstance, anchor: &A) -> Resolution {
        if *instance != self.instance {
            return Resolution::Detached(DetachReason::ScopeChanged);
        }
        self.placement
            .get(anchor)
            .cloned()
            .unwrap_or(Resolution::Detached(DetachReason::Missing))
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum UniqueMatch<T> {
    Pending,
    Attached(T),
    Missing,
    Ambiguous,
}

impl<T> UniqueMatch<T> {
    pub fn unique(mut candidates: impl Iterator<Item = T>) -> Self {
        match (candidates.next(), candidates.next()) {
            (None, _) => Self::Missing,
            (Some(value), None) => Self::Attached(value),
            _ => Self::Ambiguous,
        }
    }
}

pub trait EvidenceLookup {
    type Anchor: ?Sized;
    type Target: ?Sized;
    fn resolve(&self, anchor: &Self::Anchor) -> UniqueMatch<&Self::Target>;
}
