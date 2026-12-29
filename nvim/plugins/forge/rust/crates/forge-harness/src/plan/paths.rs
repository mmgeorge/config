use {
  super::PlanDocument,
  crate::{
    codec,
    error::{Context, Result, ensure},
  },
  std::{
    fs,
    path::{Component, Path, PathBuf},
  },
};

/// Locate an owned plan's artifacts inside the leased state directory.
pub(super) fn directory(state_root: &Path, session_id: &str, plan_id: &str) -> PathBuf {
  state_root.join("plans").join(session_id).join(plan_id)
}

/// Locate the rendered working document.
pub(crate) fn working(state_root: &Path, session_id: &str, plan_id: &str) -> PathBuf {
  directory(state_root, session_id, plan_id).join("working.md")
}

/// Locate one frozen revision's canonical document.
pub(crate) fn submitted(
  state_root: &Path,
  session_id: &str,
  plan_id: &str,
  revision: u32,
) -> PathBuf {
  directory(state_root, session_id, plan_id)
    .join("revisions")
    .join(format!("submitted-{revision:04}.json"))
}

/// Load and validate one frozen revision's canonical document.
pub(crate) fn read_submitted(
  state_root: &Path,
  session_id: &str,
  plan_id: &str,
  revision: u32,
) -> Result<PlanDocument> {
  validate_owner(session_id, plan_id)?;
  let path = submitted(state_root, session_id, plan_id, revision);
  let content = fs::read_to_string(&path)
    .with_context(|| format!("read submitted plan document {}", path.display()))?;
  let document: PlanDocument = codec::from_str(&content)
    .with_context(|| format!("decode submitted plan document {}", path.display()))?;
  document.validate()?;
  Ok(document)
}

/// Require plan owners to name directory components within the state root.
pub(super) fn validate_owner(session_id: &str, plan_id: &str) -> Result<()> {
  for identity in [session_id, plan_id] {
    ensure!(
      !identity.contains(['/', '\\', ':'])
        && !identity.ends_with(['.', ' '])
        && matches!(Path::new(identity).components().next(), Some(Component::Normal(_))),
      "invalid submitted revision owner"
    );
  }
  Ok(())
}
