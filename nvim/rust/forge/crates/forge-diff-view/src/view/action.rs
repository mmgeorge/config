//! Resolve published review selections before mutating the owner's progress.
use crate::presentation::file_review::ReviewProgress;
use forge_buffer::{ContractError, document::BufferDocument, identity::BlockId};

use super::{model::*, source::DiffFailure};
use forge_buffer::{change::ChangeScope, identity::DocumentRevision};
use forge_syntax::source::SourceCoordinate;

/// Resolve a revisioned source_gap:<direction>:<remaining>:<id> command against
/// its published row before handing it to the owning comparison.
pub fn gap_request(
    input: &forge_buffer::input::DocumentInput,
    block: &forge_buffer::block::BufferBlock,
) -> Result<forge_buffer::block::GapExpansion, ContractError> {
    use forge_buffer::block::{GapDirection, GapExpansion};
    let invalid = ContractError("stale or invalid diff gap");
    let mut fields = input.action.splitn(4, ':');
    if fields.next() != Some("source_gap") || input.block != block.id || input.target.is_some() {
        return Err(invalid);
    }
    let direction = match fields.next() {
        Some("up") => GapDirection::Up,
        Some("down") => GapDirection::Down,
        _ => return Err(invalid),
    };
    let remaining = fields.next().and_then(|count| count.parse::<usize>().ok());
    let id = fields.next();
    let gap = block
        .metadata
        .gaps
        .iter()
        .find(|gap| {
            gap.row == input.position.row
                && Some(gap.id.as_str()) == id
                && Some(gap.remaining) == remaining
                && match direction {
                    GapDirection::Up => gap.up,
                    GapDirection::Down => gap.down,
                }
        })
        .ok_or(invalid)?;
    Ok(GapExpansion {
        id: gap.id.clone(),
        remaining: gap.remaining,
        direction,
    })
}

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
