use super::{PlanDocument, PlanFileStore, PlanReviewRevision, RenderedPlan, digest};
use crate::error::{Context, Result};
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_plan_review::review_annotation::AnnotationSession;
pub(crate) use forge_plan_review::review_source::*;
use std::path::Path;

struct SavedReview;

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

impl PlanFileStore {
    /// Recreate a review only from the session's committed report, never the live checkout.
    pub(crate) fn capture_report(
        &self,
        report: &super::implementation_report::ImplementationReport,
        session: &str,
        id: &str,
    ) -> Result<PlanReviewSource> {
        let document = report.review_document(id)?;
        let bytes = super::codec::to_vec(&document)?;
        let checksum = digest(&bytes);
        let directory = self
            .state_root
            .join("execution-reviews")
            .join(session)
            .join(&checksum);
        let path = directory.join("working.md");
        let rendered = if path.with_extension("index.json").try_exists()? {
            read_rendered(&path, &path.with_extension("index.json"))?
        } else {
            let rendered = self
                .analysis
                .clone()
                .run(|| super::design_review::render(&document))?;
            std::fs::create_dir_all(&directory)?;
            // Annotation saves verify the source digest against this read-only report.
            super::write_bytes_atomically(&path.with_extension("json"), &bytes)?;
            super::write_text_atomically(&path, &rendered.markdown)?;
            // Saved comments name rows of this rendering. Later opens reuse it once the index exists.
            super::write_json_atomically(&path.with_extension("index.json"), &rendered.navigation)?;
            rendered
        };
        Ok(PlanReviewSource::new(
            ReviewAccess::Report,
            std::sync::Arc::new(SavedReview),
            self.analysis.declarations.clone(),
            path,
            self.workspace.clone(),
            PlanReviewRevision::from_saved(document, rendered, checksum)?,
        ))
    }

    /// Capture a submitted revision independently of the mutable working document.
    pub(crate) fn capture_revision_source(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
    ) -> Result<PlanReviewSource> {
        crate::error::ensure!(revision > 0, "plan revision must be positive");
        let path = self
            .plan_dir(session_id, plan_id)
            .join("revisions")
            .join(format!("submitted-{revision:04}.json"));
        let submitted = read_source(&path)?;
        let document: PlanDocument = super::codec::from_slice(&submitted)?;
        crate::error::ensure!(
            document.plan_id == plan_id,
            "submitted plan identity changed"
        );
        let saved = read_rendered(
            &path.with_extension("md"),
            &path.with_extension("index.json"),
        )?;
        Ok(PlanReviewSource::new(
            ReviewAccess::Historical,
            std::sync::Arc::new(SavedReview),
            self.analysis.declarations.clone(),
            path.with_extension("md"),
            self.workspace.clone(),
            PlanReviewRevision::from_saved(document, saved, digest(&submitted))?,
        ))
    }

    /// Capture the checked working review, using a submitted baseline or the current draft when absent.
    pub(crate) fn capture_review_source(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: Option<u32>,
        expected_digest: &str,
    ) -> Result<PlanReviewSource> {
        let directory = self.plan_dir(session_id, plan_id);
        let working = read_source(&directory.join("working.json"))?;
        let document: PlanDocument = super::codec::from_slice(&working)?;
        crate::error::ensure!(
            document.plan_id == plan_id,
            "reviewed plan identity changed"
        );
        crate::error::ensure!(
            forge_plan::digest_serialized(&document)? == expected_digest,
            "the saved plan files do not match the plan record; submit the plan again to replace them"
        );
        let physical = directory.join("working.md");
        let navigation_path = if let Some(revision) = revision {
            let submitted_path = directory
                .join("revisions")
                .join(format!("submitted-{revision:04}.json"));
            let submitted = read_source(&submitted_path)?;
            if submitted != working {
                let submitted: PlanDocument = super::codec::from_slice(&submitted)?;
                crate::error::ensure!(
                    forge_plan::digest_serialized(&submitted)? == expected_digest,
                    "submitted plan bytes changed after review"
                );
            }
            crate::error::ensure!(
                read_source(&physical)? == read_source(&submitted_path.with_extension("md"))?,
                "physical plan review changed after the submitted revision"
            );
            submitted_path.with_extension("index.json")
        } else {
            directory.join("working.index.json")
        };
        let rendered = read_rendered(&physical, &navigation_path)?;
        Ok(PlanReviewSource::new(
            ReviewAccess::Working,
            std::sync::Arc::new(SavedReview),
            self.analysis.declarations.clone(),
            physical,
            self.workspace.clone(),
            PlanReviewRevision::from_saved(document, rendered, digest(&working))?,
        ))
    }
}

fn read_rendered(markdown: &Path, index: &Path) -> Result<RenderedPlan> {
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
