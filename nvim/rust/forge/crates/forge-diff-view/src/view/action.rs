//! Resolve published review selections before mutating the owner's progress.
use crate::presentation::file_review::ReviewProgress;
use forge_buffer::{ContractError, document::BufferDocument, identity::BlockId};

use super::{model::*, source::DiffFailure};
use forge_buffer::{change::ChangeScope, identity::DocumentRevision};
use forge_syntax::source::SourceCoordinate;

#[derive(Clone)]
pub struct SelectionRequest {
    pub instance: DiffViewInstance,
    pub revision: DocumentRevision,
    pub first: BlockId,
    pub last: BlockId,
    pub mode: SelectionMode,
}

#[derive(Clone)]
pub enum SelectionMode {
    Node,
    Lines,
}

#[derive(Clone)]
pub struct Selection {
    pub request: SelectionRequest,
    pub items: Vec<SelectedFile>,
}

#[derive(Clone)]
pub struct SelectedFile {
    pub placement: FilePlacement,
    pub version: FileVersion,
    pub changes: Vec<ChangeScope>,
    pub subjects: Vec<SubjectId>,
    pub source: Option<SourceRange>,
}

#[derive(Clone)]
pub struct SourceRange {
    pub start: SourceCoordinate,
    pub end: SourceCoordinate,
}

#[derive(Clone)]
pub enum ActionResult {
    Unchanged,
    Regroup(Vec<FileVersion>),
    Refresh,
}

pub trait DiffActions {
    type Action;
    fn available(&self, selection: &Selection) -> Vec<Self::Action>;
    fn execute(
        &self,
        selection: Selection,
        action: Self::Action,
    ) -> Result<ActionResult, DiffFailure>;
}

/// Dispatch only after checking the current placement versions and the owner's command set.
pub struct Commands<'a, A> {
    pub instance: &'a DiffViewInstance,
    pub revision: DocumentRevision,
    pub authorized: &'a dyn Fn(&SelectedFile) -> bool,
    pub commands: &'a dyn Fn(&Selection) -> Vec<A>,
    pub dispatch: &'a dyn Fn(Selection, A) -> Result<ActionResult, DiffFailure>,
}

impl<A: PartialEq> DiffActions for Commands<'_, A> {
    type Action = A;

    fn available(&self, selection: &Selection) -> Vec<A> {
        if selection.request.revision != self.revision
            || selection.request.instance != *self.instance
            || selection.items.is_empty()
            || selection
                .items
                .iter()
                .any(|item| item.version.file != item.placement.file || !(self.authorized)(item))
        {
            return Vec::new();
        }
        (self.commands)(selection)
    }

    fn execute(&self, selection: Selection, action: A) -> Result<ActionResult, DiffFailure> {
        if selection.request.revision != self.revision
            || selection.request.instance != *self.instance
        {
            return Err(DiffFailure::Superseded);
        }
        if !self.available(&selection).contains(&action) {
            return Err(DiffFailure::Denied(
                "action unavailable for this selection".into(),
            ));
        }
        (self.dispatch)(selection, action)
    }
}

pub struct BlockSelection<'a> {
    pub document: &'a BufferDocument,
    pub blocks: &'a [BlockId],
    pub visual: bool,
    pub boundary: &'a str,
}

/// The owner checks the document revision and authority before dispatch.
pub trait ReviewCommands {
    type Action: PartialEq;
    type Outcome;
    fn available(&self, selection: &BlockSelection<'_>) -> Vec<Self::Action>;
    fn execute(
        &mut self,
        selection: BlockSelection<'_>,
        action: Self::Action,
    ) -> Result<Self::Outcome, ContractError>;
}

impl ReviewCommands for ReviewProgress {
    type Action = bool;
    type Outcome = ();

    fn available(&self, selection: &BlockSelection<'_>) -> Vec<bool> {
        if selection.blocks.is_empty()
            || selection
                .blocks
                .iter()
                .any(|id| selection.document.block(id).is_none())
        {
            return Vec::new();
        }
        vec![false, true]
    }

    fn execute(
        &mut self,
        selection: BlockSelection<'_>,
        viewed: bool,
    ) -> Result<(), ContractError> {
        if !self.available(&selection).contains(&viewed) {
            return Err(ContractError("review selection expired"));
        }
        self.apply_blocks(
            selection.document,
            selection.blocks,
            selection.visual,
            viewed,
            selection.boundary,
        )
    }
}
