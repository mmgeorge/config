//! Synchronous intent ordering for an attached document. The owner schedules I/O.
use super::{
    DiffViewState,
    model::{DiffViewInstance, Epoch, NodeRef},
};
use forge_buffer::{
    identity::FoldId,
    node::{NodeDisplay, NodeState},
};
use forge_buffer::{identity::InputSequence, region::DocumentRegion};
use std::collections::HashMap;

#[derive(Clone, Copy, PartialEq, Eq)]
pub struct OpenIntent {
    pub generation: u64,
    pub sequence: InputSequence,
    pub open: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ExpansionChange {
    Unchanged,
    Load,
    Publish { open: bool },
}

#[derive(Default)]
pub struct ExpansionState {
    pending: HashMap<FoldId, OpenIntent>,
}

pub struct DiffView {
    pub instance: DiffViewInstance,
    pub epoch: Epoch,
    pub options: Option<DiffViewState>,
    pub region: DocumentRegion,
    pub expansion: ExpansionState,
}

impl DiffView {
    /// Bind asynchronous acquisition and publication to the same comparison and layout.
    pub fn stamp(&self) -> super::model::ViewStamp {
        super::model::ViewStamp {
            instance: self.instance.clone(),
            epoch: self.epoch.clone(),
            options: self.options.as_ref().map(DiffViewState::requested),
        }
    }

    pub fn accepts(
        &self,
        request: &super::projection::PageRequest,
        node: &NodeState,
        placement: &super::model::FilePlacement,
        file: &super::model::DiffFile,
    ) -> bool {
        request.view == self.stamp()
            && request.node.id == node.id
            && request.node.generation == node.generation
            && request.loaded_rows == node.loaded_rows
            && request.placement == *placement
            && request.placement.file == file.version.file
            && request.version == file.version
            && request.membership == file.membership
            && request.layout.width == self.region.layout.width
            && request.layout.indent_cells == self.region.layout.indent_cells
            && request.layout.parent == self.region.layout.parent
    }
}

impl std::ops::Deref for DiffView {
    type Target = ExpansionState;
    fn deref(&self) -> &Self::Target {
        &self.expansion
    }
}

impl std::ops::DerefMut for DiffView {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.expansion
    }
}

impl ExpansionState {
    /// Admit a newer input. A new generation never joins an old acquisition.
    pub fn request(&mut self, node: &NodeState, intent: OpenIntent) -> ExpansionChange {
        if intent.generation != node.generation {
            return ExpansionChange::Unchanged;
        }
        let pending = self
            .pending
            .get(&node.id)
            .filter(|prior| prior.generation == node.generation);
        if pending.is_some_and(|prior| prior.sequence >= intent.sequence) {
            return ExpansionChange::Unchanged;
        }
        let join = pending.is_some();
        self.pending.insert(node.id.clone(), intent);
        if intent.open && node.loaded_rows == 0 && node.more {
            return if join {
                ExpansionChange::Unchanged
            } else {
                ExpansionChange::Load
            };
        }
        self.ready(node)
    }

    /// Re-read the choice immediately before installing a prepared page.
    pub fn ready(&self, node: &NodeState) -> ExpansionChange {
        match self.pending.get(&node.id) {
            Some(intent)
                if intent.generation == node.generation
                    && intent.open != (node.display == NodeDisplay::Full) =>
            {
                ExpansionChange::Publish { open: intent.open }
            }
            _ => ExpansionChange::Unchanged,
        }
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
