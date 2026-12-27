use super::RenderedPlan;
use crate::error::{Context, Result};
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_plan_review::review_annotation::AnnotationSession;
pub(crate) use forge_plan_review::review_source::*;
use std::path::Path;

pub(super) struct SavedReview;

impl ReviewStorage for SavedReview {
    fn definition_paths(
        &self,
        target: &Path,
        workspace: &Path,
    ) -> forge_plan_review::error::Result<(std::path::PathBuf, std::path::PathBuf)> {
        let absolute = dunce::canonicalize(target).context("definition file is unavailable")?;
        if !absolute.is_file() {
            return Err(forge_plan_review::PlanReviewError::Rejected(
                "definition target is not a file".into(),
            ));
        }
        Ok((absolute, dunce::canonicalize(workspace)?))
    }
    fn workspace_source(
        &self,
        workspace: &Path,
        path: &str,
    ) -> forge_plan_review::error::Result<Option<String>> {
        super::workspace_source(workspace, path).map_err(Into::into)
    }
    fn annotations(
        &self,
        source: std::path::PathBuf,
        digest: String,
    ) -> forge_plan_review::error::Result<Box<dyn AnnotationSession>> {
        Ok(Box::new(
            super::review_annotation::ReviewAnnotationStore::open(source, digest)?,
        ))
    }
    fn progress(&self, path: &Path) -> forge_plan_review::error::Result<ReviewProgress> {
        let Some(bytes) = super::read_optional_review_file(path)? else {
            return Ok(Default::default());
        };
        serde_json::from_slice(&bytes)
            .with_context(|| format!("decode viewed plan files {}", path.display()))
            .map_err(Into::into)
    }
    fn save_progress(
        &self,
        path: &Path,
        progress: &ReviewProgress,
    ) -> forge_plan_review::error::Result<()> {
        super::write_json_atomically(path, progress).map_err(Into::into)
    }
}

pub(super) fn read_rendered(markdown: &Path, index: &Path) -> Result<RenderedPlan> {
    Ok(RenderedPlan {
        markdown: String::from_utf8(read_source(markdown)?)?,
        navigation: super::codec::from_slice(&read_source(index)?)?,
    })
}

pub(crate) fn read_source(path: &Path) -> Result<Vec<u8>> {
    let metadata = std::fs::symlink_metadata(path)
        .with_context(|| format!("inspect physical plan source {}", path.display()))?;
    crate::error::ensure!(
        metadata.is_file() && !metadata.file_type().is_symlink(),
        "plan source is not a regular file"
    );
    std::fs::read(path).with_context(|| format!("read physical plan source {}", path.display()))
}
