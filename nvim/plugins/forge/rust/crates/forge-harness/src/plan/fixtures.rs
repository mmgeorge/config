//! Set up and inspect disposable planning revisions.

use {
  super::{PlanDocument, PlanFileStore},
  crate::error::Result,
  std::path::{Path, PathBuf},
};

/// Create and submit a fresh fixture plan, returning its working path and digest.
pub fn seed_submitted(
  root: &Path,
  workspace: &Path,
  session: &str,
  plan: &PlanDocument,
  revision: u32,
) -> Result<(PathBuf, String)> {
  let files = PlanFileStore::new(root, workspace)?;
  let path = files.create_working_document(session, &plan.plan_id, plan)?;
  let (_, _, digest) =
    files.submit_document_revision(session, &plan.plan_id, revision, plan.version)?;
  Ok((path, digest))
}

/// Load the plan draft that a fixture will edit.
pub fn read_working(root: &Path, workspace: &Path, session: &str, plan: &str) -> Result<PlanDocument> {
  PlanFileStore::new(root, workspace)?.read_working_document(session, plan)
}

/// Replace the fixture's working document and submit the new revision for review.
pub fn replace_and_submit(
  root: &Path,
  workspace: &Path,
  session: &str,
  plan: &PlanDocument,
  revision: u32,
) -> Result<(PlanDocument, String)> {
  let files = PlanFileStore::new(root, workspace)?;
  files.write_working_document(session, &plan.plan_id, plan)?;
  let (document, _, digest) =
    files.submit_document_revision(session, &plan.plan_id, revision, plan.version)?;
  Ok((document, digest))
}

/// Inspect an immutable submitted revision in a fixture.
pub fn read_submitted(
  root: &Path,
  workspace: &Path,
  session: &str,
  plan: &str,
  revision: u32,
) -> Result<PlanDocument> {
  PlanFileStore::new(root, workspace)?.read_submitted_document(session, plan, revision)
}
