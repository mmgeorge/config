//! Synchronous intent ordering for an attached document. The owner schedules I/O.
use super::model::NodeRef;
use forge_buffer::identity::InputSequence;
use forge_buffer::{identity::FoldId, node::NodeState};
use std::collections::HashMap;

#[derive(Clone, Copy, PartialEq, Eq)]
pub struct OpenIntent {
    pub generation: u64,
    pub sequence: InputSequence,
    pub open: bool,
}

#[derive(Default)]
pub struct ExpansionState {
    pending: HashMap<FoldId, OpenIntent>,
}

impl ExpansionState {
    /// Admit a newer input. A new generation never joins an old acquisition.
    pub fn admit(&mut self, node: &NodeState, intent: OpenIntent) -> bool {
        if intent.generation != node.generation {
            return false;
        }
        let pending = self
            .pending
            .get(&node.id)
            .filter(|prior| prior.generation == node.generation);
        if pending.is_some_and(|prior| prior.sequence >= intent.sequence) {
            return false;
        }
        self.pending.insert(node.id.clone(), intent);
        true
    }

    pub fn current(&self, id: &FoldId, intent: OpenIntent) -> bool {
        self.pending.get(id) == Some(&intent)
    }

    pub fn settle(&mut self, node: &NodeRef, sequence: InputSequence) {
        if self.pending.get(&node.id).is_some_and(|intent| {
            intent.sequence == sequence && intent.generation == node.generation
        }) {
            self.pending.remove(&node.id);
        }
    }

    pub fn retire(&mut self, node: &NodeRef) {
        if self
            .pending
            .get(&node.id)
            .is_some_and(|prior| prior.generation == node.generation)
        {
            self.pending.remove(&node.id);
        }
    }
}
