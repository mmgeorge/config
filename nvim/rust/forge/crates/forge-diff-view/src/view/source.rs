//! Acquire evidence from the immutable owner selected by the document.
use forge_diff::source::DocumentPair;
use super::model::*;
use crate::saved_projection::SavedPatchPresentation;
use forge_diff::LineAnchor;
use forge_diff::saved_source::SavedDiffSource;
use forge_syntax::source::{SourceCoordinate, SourceVersion};
use forge_syntax::syntax::SyntaxLanguage;
use std::{ops::Range, sync::Arc};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DiffFailure {
    Superseded,
    Denied(String),
    Acquisition(String),
    InvalidEvidence(String),
    Projection(String),
    Publication(String),
    Mutation(String),
}

#[derive(Clone)]
pub enum DiffContent {
    Comparison(Comparison),
    Patch(PatchEvidence),
    Structured(Arc<StructuredChanges>),
    Excerpt(SourceExcerpt),
    Notice(String),
}

#[derive(Clone)]
pub struct Comparison {
    pub source: DocumentPair<forge_syntax::source::SourceVersion>,
    pub line_offset: usize,
    pub language: Option<SyntaxLanguage>,
    pub matching: Matching,
}

#[derive(Clone)]
pub enum Matching {
    Lines,
    Declarations,
    Anchored(Vec<LineAnchor>),
}

#[derive(Clone)]
pub struct PatchEvidence {
    pub source: Arc<SavedDiffSource>,
    pub file_index: usize,
    pub fallback: SavedPatchPresentation,
}

#[derive(Clone)]
pub struct StructuredChanges {
    pub items: Vec<GroupItem>,
}

#[derive(Clone)]
pub struct SourceExcerpt {
    pub source: SourceVersion,
    pub start: SourceCoordinate,
    pub lines: Range<usize>,
    pub language: Option<SyntaxLanguage>,
    pub subject: SubjectId,
}

pub trait DiffSource {
    fn content(&self, request: ContentRequest) -> Result<Arc<DiffContent>, DiffFailure>;
}

/// Immutable evidence admitted by a document owner. Reuse it across placements and display options.
pub struct CapturedSource {
    pub instance: DiffViewInstance,
    pub epoch: Epoch,
    pub version: FileVersion,
    pub evidence: Arc<DiffContent>,
}

impl DiffSource for CapturedSource {
    fn content(&self, request: ContentRequest) -> Result<Arc<DiffContent>, DiffFailure> {
        if request.view.instance != self.instance
            || request.view.epoch != self.epoch
            || request.version != self.version
        {
            return Err(DiffFailure::Superseded);
        }
        Ok(self.evidence.clone())
    }
}

/// A local lookup before the owner binds evidence to a version.
pub trait ComparisonSource {
    type Key: ?Sized;
    type Error;
    fn content(&self, key: &Self::Key) -> Result<Option<Comparison>, Self::Error>;
}
