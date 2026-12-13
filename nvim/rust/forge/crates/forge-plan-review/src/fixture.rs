//! Open captured plans without a session, provider, or persistent artifact store.

use crate::review_annotation::{AnnotationSession, ReviewAnnotation};
use crate::review_cache::PlanReviewRevision;
use crate::review_source::{
    EditableReviewSource, PlanReviewSource, ReviewSourceData, ReviewStorage,
};
use anyhow::Result;
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_plan::{PlanAnnotationInput, PlanDocument};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

#[derive(Default)]
struct Storage(Mutex<ReviewProgress>);

struct EmptyThread;

impl ReviewStorage for Storage {
    fn definition_paths(&self, _: &Path, _: &Path) -> Result<(PathBuf, PathBuf)> {
        anyhow::bail!("definition file is unavailable")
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

    fn reanchor(&mut self, _: &crate::PlanNavigationIndex) -> Result<()> {
        Ok(())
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
    let rendered = crate::render_plan(&document)?;
    let id = document.plan_id.clone();
    Ok(PlanReviewSource::Working(EditableReviewSource(
        ReviewSourceData {
            storage: Arc::new(Storage::default()),
            analysis: Default::default(),
            files: None,
            trace: None,
            execution_review: None,
            resolver: Default::default(),
            filter: Default::default(),
            viewed_files: Default::default(),
            collapse: Default::default(),
            revealed: Default::default(),
            path: "plan/working.md".into(),
            workspace: PathBuf::new(),
            revision: PlanReviewRevision::new(&id, document, rendered)?,
            syntax: Default::default(),
        },
    )))
}
