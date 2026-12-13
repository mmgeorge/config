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

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::node::NodeKind;

    #[test]
    fn split_membership_preserves_order_and_scopes_commands_and_anchors() {
        use crate::view::{
            action::*,
            anchor::*,
            grouping::{DiffGrouping, Listing},
            model::*,
            projection::PageRequest,
        };
        use forge_buffer::{change::ChangeLine, identity::*, region::*};

        let mut view = DiffView {
            instance: DiffViewInstance {
                document: DocumentId("review".into()),
                id: DiffViewInstanceId("changes".into()),
                scope: ScopeId("revision".into()),
            },
            epoch: Epoch(1),
            options: None,
            region: DocumentRegion {
                span: BlockSpan {
                    start: Boundary::DocumentStart,
                    end: Boundary::DocumentEnd,
                },
                layout: RegionLayout {
                    width: Default::default(),
                    indent_cells: 2,
                    parent: None,
                },
            },
            expansion: Default::default(),
        };
        let version = FileVersion {
            file: FileId("file".into()),
            comparison: ComparisonId("pair".into()),
        };
        for membership in [
            Membership::Lines(vec![ChangeLine::After(1)]),
            Membership::Subjects(vec![SubjectId("definition".into())]),
        ] {
            let file = DiffFile {
                version: version.clone(),
                path: "a.lua".into(),
                previous_path: None,
                label: FileLabel::Text("Changed".into()),
                counts: None,
                membership,
                fold: InitialFold::Fixed,
            };
            let sections = ["unviewed", "viewed"].map(|name| {
                (
                    DiffSection {
                        id: SectionId(name.into()),
                        heading: None,
                        file_count: None,
                        changes: None,
                        fold: InitialFold::Fixed,
                    },
                    vec![file.clone()],
                )
            });
            let listing = Listing::new(view.stamp(), sections.into()).unwrap();
            let page = listing
                .sections(SectionRequest {
                    view: view.stamp(),
                    cursor: None,
                })
                .unwrap();
            assert_eq!(
                page.sections
                    .iter()
                    .map(|s| (s.id.0.as_str(), s.file_count))
                    .collect::<Vec<_>>(),
                [("unviewed", Some(1)), ("viewed", Some(1))]
            );
            let mut anchors = AnchorIndex::new(view.instance.clone());
            for section in page.sections {
                let files = listing
                    .files(FileRequest {
                        view: view.stamp(),
                        section: section.id.clone(),
                        cursor: None,
                    })
                    .unwrap();
                let placement = FilePlacement {
                    file: version.file.clone(),
                    section: section.id,
                };
                let node = NodeState::new(
                    FoldId(placement.section.0.clone()),
                    NodeKind::File,
                    NodeDisplay::Heading,
                );
                let request = PageRequest {
                    view: view.stamp(),
                    placement: placement.clone(),
                    version: version.clone(),
                    membership: file.membership.clone(),
                    loaded_rows: 0,
                    node: NodeRef {
                        id: node.id.clone(),
                        generation: node.generation,
                    },
                    layout: view.region.layout.clone(),
                    limits: crate::view::page_limits(),
                };
                assert!(view.accepts(&request, &node, &placement, &files.files[0]));
                view.region.layout.indent_cells += 1;
                assert!(!view.accepts(&request, &node, &placement, &files.files[0]));
                view.region.layout.indent_cells -= 1;
                let block = BlockId(placement.section.0.clone());
                anchors.attach("line", placement.clone(), block.clone());
                let selection = Selection {
                    request: SelectionRequest {
                        instance: view.instance.clone(),
                        revision: DocumentRevision(1),
                        first: block.clone(),
                        last: block,
                        mode: SelectionMode::Node,
                    },
                    items: vec![SelectedFile {
                        placement,
                        version: version.clone(),
                        changes: vec![],
                        subjects: vec![],
                        source: None,
                    }],
                };
                let commands = Commands {
                    instance: &view.instance,
                    revision: DocumentRevision(1),
                    authorized: &|item| item.version == version,
                    commands: &|_| vec!["pin"],
                    dispatch: &|_, _| Ok(ActionResult::Unchanged),
                };
                assert!(commands.execute(selection.clone(), "stage").is_err());
                assert!(matches!(
                    commands.execute(selection, "pin"),
                    Ok(ActionResult::Unchanged)
                ));
            }
            assert_eq!(
                anchors.resolve(&view.instance, &"line"),
                Resolution::Detached(DetachReason::Ambiguous)
            );
        }
    }

    #[test]
    fn continuation_obeys_latest_intent_and_retirement() {
        let mut node = NodeState::new(FoldId("file".into()), NodeKind::File, NodeDisplay::Heading);
        node.more = true;
        node.generation = 4;
        let open = OpenIntent {
            generation: 4,
            sequence: InputSequence(71),
            open: true,
        };
        let close = OpenIntent {
            sequence: InputSequence(72),
            open: false,
            ..open
        };
        let mut view = ExpansionState::default();
        assert_eq!(view.request(&node, open), ExpansionChange::Load);
        assert_eq!(view.request(&node, close), ExpansionChange::Unchanged);
        node.loaded_rows = 128;
        view.settle(
            &NodeRef {
                id: node.id.clone(),
                generation: open.generation,
            },
            open.sequence,
        );
        assert!(view.current(&node.id, close));
        assert_eq!(view.ready(&node), ExpansionChange::Unchanged);
        node.generation += 1;
        let next = OpenIntent {
            generation: 5,
            sequence: InputSequence(73),
            ..open
        };
        assert_eq!(
            view.request(&node, next),
            ExpansionChange::Publish { open: true }
        );
        view.retire(&NodeRef {
            id: node.id.clone(),
            generation: 4,
        });
        assert!(view.current(&node.id, next));
        view.settle(
            &NodeRef {
                id: node.id.clone(),
                generation: next.generation,
            },
            next.sequence,
        );
        assert!(!view.current(&node.id, next));
    }
}
