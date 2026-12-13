use super::{PlanDocument, PlanFileStore, PlanReviewRevision, RenderedPlan, digest};
use anyhow::{Context, Result};
use forge_diff_view::presentation::file_review::ReviewProgress;
use forge_plan_review::review_annotation::AnnotationSession;
pub use forge_plan_review::review_source::*;
use std::path::Path;

struct SavedReview;

impl ReviewStorage for SavedReview {
    fn definition_paths(
        &self,
        target: &Path,
        workspace: &Path,
    ) -> Result<(std::path::PathBuf, std::path::PathBuf)> {
        let absolute = dunce::canonicalize(target).context("definition file is unavailable")?;
        anyhow::ensure!(absolute.is_file(), "definition target is not a file");
        Ok((absolute, dunce::canonicalize(workspace)?))
    }
    fn workspace_source(&self, workspace: &Path, path: &str) -> Result<Option<String>> {
        super::workspace_source(workspace, path)
    }
    fn annotations(
        &self,
        source: std::path::PathBuf,
        digest: String,
    ) -> Result<Box<dyn AnnotationSession>> {
        Ok(Box::new(
            super::review_annotation::ReviewAnnotationStore::open(source, digest)?,
        ))
    }
    fn progress(&self, path: &Path) -> Result<ReviewProgress> {
        let Some(bytes) = super::read_optional_review_file(path)? else {
            return Ok(Default::default());
        };
        serde_json::from_slice(&bytes)
            .with_context(|| format!("decode viewed plan files {}", path.display()))
    }
    fn save_progress(&self, path: &Path, progress: &ReviewProgress) -> Result<()> {
        super::write_json_atomically(path, progress)
    }
}

impl PlanFileStore {
    /// Recreate a review only from the session's committed report, never the live checkout.
    pub(crate) fn capture_report(
        &self,
        store: &crate::storage::SqliteStore,
        session: &str,
        id: &str,
    ) -> Result<PlanReviewSource> {
        let exchange =
            super::implementation_report::report_exchange(id).context("missing report exchange")?;
        let report = store.execution_report(session, exchange)?;
        let document = report.review_document(id)?;
        let rendered = self
            .analysis
            .clone()
            .run(|| super::design_review::render(&document))?;
        let bytes = super::codec::to_vec(&document)?;
        let checksum = digest(&bytes);
        let directory = self
            .state_root
            .join("execution-reviews")
            .join(session)
            .join(&checksum);
        std::fs::create_dir_all(&directory)?;
        let path = directory.join("working.md");
        // Annotation saves verify the source digest against this read-only projection.
        super::write_bytes_atomically(&path.with_extension("json"), &bytes)?;
        super::write_text_atomically(&path, &rendered.markdown)?;
        Ok(PlanReviewSource::Report(ReviewSourceData {
            storage: std::sync::Arc::new(SavedReview),
            analysis: self.analysis.declarations.clone(),
            files: None,
            trace: None,
            execution_review: None,
            resolver: Default::default(),
            filter: forge_syntax::syntax::DeclarationFilter::ALL,
            viewed_files: Default::default(),
            collapse: Default::default(),
            revealed: Default::default(),
            path,
            workspace: self.workspace.clone(),
            revision: PlanReviewRevision::from_saved(document, rendered, checksum)?,
            syntax: Default::default(),
        }))
    }

    /// Capture a submitted revision independently of the mutable working document.
    pub(crate) fn capture_revision_source(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
    ) -> Result<PlanReviewSource> {
        anyhow::ensure!(revision > 0, "plan revision must be positive");
        let path = self
            .plan_dir(session_id, plan_id)
            .join("revisions")
            .join(format!("submitted-{revision:04}.json"));
        let submitted = read_source(&path)?;
        let document: PlanDocument = super::codec::from_slice(&submitted)?;
        anyhow::ensure!(
            document.plan_id == plan_id,
            "submitted plan identity changed"
        );
        let saved = RenderedPlan {
            markdown: String::from_utf8(read_source(&path.with_extension("md"))?)?,
            navigation: super::codec::from_slice(&read_source(
                &path.with_extension("index.json"),
            )?)?,
        };
        Ok(PlanReviewSource::Historical(ReviewSourceData {
            storage: std::sync::Arc::new(SavedReview),
            analysis: self.analysis.declarations.clone(),
            files: None,
            trace: None,
            execution_review: None,
            resolver: Default::default(),
            filter: Default::default(),
            viewed_files: Default::default(),
            collapse: Default::default(),
            revealed: Default::default(),
            path: path.with_extension("md"),
            workspace: self.workspace.clone(),
            revision: PlanReviewRevision::from_saved(document, saved, digest(&submitted))?,
            syntax: Default::default(),
        }))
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
        anyhow::ensure!(
            document.plan_id == plan_id,
            "reviewed plan identity changed"
        );
        let canonical = super::codec::to_vec(&document)?;
        anyhow::ensure!(
            digest(&canonical) == expected_digest,
            "working plan changed after review"
        );
        let physical = read_source(&directory.join("working.md"))?;
        let navigation_path = if let Some(revision) = revision {
            let submitted_path = directory
                .join("revisions")
                .join(format!("submitted-{revision:04}.json"));
            let submitted = read_source(&submitted_path)?;
            if submitted != working {
                let submitted: PlanDocument = super::codec::from_slice(&submitted)?;
                anyhow::ensure!(
                    super::codec::to_vec(&submitted)? == canonical,
                    "submitted plan bytes changed after review"
                );
            }
            anyhow::ensure!(
                physical == read_source(&submitted_path.with_extension("md"))?,
                "physical plan review changed after the submitted revision"
            );
            submitted_path.with_extension("index.json")
        } else {
            directory.join("working.index.json")
        };
        let rendered = RenderedPlan {
            markdown: String::from_utf8(physical)?,
            navigation: super::codec::from_slice(&read_source(&navigation_path)?)?,
        };
        Ok(PlanReviewSource::Working(EditableReviewSource(
            ReviewSourceData {
                storage: std::sync::Arc::new(SavedReview),
                analysis: self.analysis.declarations.clone(),
                files: None,
                trace: None,
                execution_review: None,
                resolver: Default::default(),
                filter: Default::default(),
                viewed_files: Default::default(),
                collapse: Default::default(),
                revealed: Default::default(),
                path: directory.join("working.md"),
                workspace: self.workspace.clone(),
                revision: PlanReviewRevision::from_saved(document, rendered, digest(&working))?,
                syntax: Default::default(),
            },
        )))
    }
}

pub(crate) fn read_source(path: &Path) -> Result<Vec<u8>> {
    let metadata = std::fs::symlink_metadata(path)
        .with_context(|| format!("inspect physical plan source {}", path.display()))?;
    anyhow::ensure!(
        metadata.is_file() && !metadata.file_type().is_symlink(),
        "plan source is not a regular file"
    );
    std::fs::read(path).with_context(|| format!("read physical plan source {}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_new_revision_has_its_own_viewed_files() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        let files = PlanFileStore::new(temporary.path().join("data"), temporary.path())?;
        let mut document = crate::plan::document::test_fixture("plan", "Review a file.");
        files.write_working_document("session", "plan", &document)?;
        let (_, _, digest) = files.submit_document_revision("session", "plan", 1, 1)?;
        let first = files.capture_review_source("session", "plan", Some(1), &digest)?;
        let viewed = forge_diff_view::presentation::file_review::ReviewProgress::from_files(
            [String::from("plan:design:file:first")].into(),
        );
        super::super::write_json_atomically(&first.viewed_path()?, &viewed)?;

        document.version += 1;
        files.write_working_document("session", "plan", &document)?;
        let (_, _, digest) =
            files.submit_document_revision("session", "plan", 2, document.version)?;
        let second = files.capture_review_source("session", "plan", Some(2), &digest)?;
        assert_eq!(second.read_viewed_files()?, Default::default());
        assert_eq!(
            files
                .capture_revision_source("session", "plan", 1)?
                .read_viewed_files()?,
            viewed
        );
        Ok(())
    }

    #[test]
    fn review_reads_the_submitted_rendering_and_rejects_a_divergent_working_copy() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        let files = PlanFileStore::new(temporary.path().join("data"), temporary.path())?;
        let document = crate::plan::document::test_fixture("plan", "Read the saved revision.");
        files.write_working_document("session", "plan", &document)?;
        let (_, rendered, checksum) = files.submit_document_revision("session", "plan", 1, 1)?;
        let directory = files.plan_dir("session", "plan");
        // A previous renderer can leave different trailing whitespace at the same anchors.
        let saved = format!("{}\n", rendered.markdown);
        let working = directory.join("working.md");
        std::fs::write(directory.join("revisions/submitted-0001.md"), &saved)?;
        std::fs::write(&working, &saved)?;
        assert_eq!(
            files
                .capture_revision_source("session", "plan", 1)?
                .rendered
                .markdown,
            saved
        );
        assert_eq!(
            files
                .capture_review_source("session", "plan", Some(1), &checksum)?
                .rendered
                .markdown,
            saved
        );
        std::fs::write(&working, "changed")?;
        assert!(
            files
                .capture_review_source("session", "plan", Some(1), &checksum)
                .is_err()
        );
        Ok(())
    }
}
