//! Submit plans that tests author directly, without a planning directory.

use super::*;

impl PlanFileStore {
    /// Freeze the working document as a submitted revision, supplying the check configuration
    /// and declaration evidence that `plan_submit` seals into a real submission.
    pub fn submit_document_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
    ) -> Result<(PlanDocument, RenderedPlan, String)> {
        let revision = self.document_revision(session_id, plan_id, revision, expected_version)?;
        revision.files.write()?;
        Ok((revision.document, revision.rendered, revision.digest))
    }

    /// Prepare the submission that [`Self::submit_document_revision`] writes.
    pub(crate) fn document_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        expected_version: u64,
    ) -> Result<PlanRevisionWrite> {
        let original = self.read_working_document(session_id, plan_id)?;
        crate::error::ensure!(
            original.version == expected_version,
            "fixture plan version changed"
        );
        let mut document = original.clone();
        let design = &mut document.design;
        design.check_configuration = Some(crate::settings::checks::load_effective(
            &self.workspace,
            &self.root,
        )?);
        let report =
            forge_plan::declaration::DeclarationResolver::planned(&self.workspace, design, false)?
                .validate(design)?;
        report.ensure_valid()?;
        design.parsed_mut()?.validation = Some(report);
        let rendered = self.render_review(&document)?;
        let review = PlanReviewRevision::new(plan_id, document, rendered)?;
        self.prepare_revision(session_id, &original, review, Some(revision))
    }
}
