//! Open captured plans without a session, provider, or persistent artifact store.

use crate::error::Result;
use crate::review_annotation::{AnnotationSession, ReviewAnnotation};
use crate::review_cache::PlanReviewRevision;
use crate::review_source::{PlanReviewSource, ReviewAccess, ReviewStorage};
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_plan::{PlanAnnotationInput, PlanDocument};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

#[derive(Default)]
struct Storage(Mutex<ReviewProgress>);

struct EmptyThread;

impl ReviewStorage for Storage {
    fn definition_paths(&self, _: &Path, _: &Path) -> Result<(PathBuf, PathBuf)> {
        crate::error::bail!("definition file is unavailable")
    }
    fn workspace_source(&self, _: &Path, _: &str) -> Result<Option<String>> {
        Ok(None)
    }
    fn annotations(&self, _: PathBuf, _: String) -> Result<Box<dyn AnnotationSession>> {
        Ok(Box::new(EmptyThread))
    }

    fn progress(&self, _: &Path) -> Result<ReviewProgress> {
        Ok(self.0.lock().unwrap().clone())
    }

    fn save_progress(&self, _: &Path, progress: &ReviewProgress) -> Result<()> {
        *self.0.lock().unwrap() = progress.clone();
        Ok(())
    }
}

impl AnnotationSession for EmptyThread {
    fn annotation(&self) -> &[ReviewAnnotation] {
        &[]
    }

    fn replace(&mut self, _: Vec<ReviewAnnotation>) -> Result<()> {
        panic!("unexpected annotation write")
    }

    fn feedback_input(&self, _: &ReviewAnnotation) -> Result<PlanAnnotationInput> {
        panic!("no feedback in this fixture")
    }
}

/// Bind rendered navigation and viewed markers to the same canonical document.
pub(crate) fn source(document: PlanDocument) -> Result<PlanReviewSource> {
    source_with(ReviewAccess::Working, document)
}

/// Open the same document with another access mode.
pub(crate) fn source_with(
    access: ReviewAccess,
    document: PlanDocument,
) -> Result<PlanReviewSource> {
    let rendered = crate::design_review::render(&document)?;
    let id = document.plan_id.clone();
    Ok(PlanReviewSource::new(
        access,
        Arc::new(Storage::default()),
        Default::default(),
        "plan/working.md".into(),
        PathBuf::new(),
        PlanReviewRevision::new(&id, document, rendered)?,
    ))
}
