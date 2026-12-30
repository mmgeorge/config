use {
  crate::{
    error::Result,
    session::test::{fixture_state, repository},
  },
  std::sync::Arc,
};

#[tokio::test]
async fn opening_shares_submission_evidence_and_isolates_live_state() -> Result<()> {
  let terrace_root = repository();
  let orchard_root = repository();
  let data = tempfile::tempdir()?;
  let terrace = fixture_state(terrace_root.path(), data.path());
  let orchard = fixture_state(orchard_root.path(), data.path());
  let terrace = terrace.state.clone();
  let orchard = orchard.state.clone();

  assert_ne!(terrace.committed.session_id(), orchard.committed.session_id());
  assert!(Arc::ptr_eq(&terrace.submissions, &orchard.submissions));
  assert!(!Arc::ptr_eq(&terrace.inputs.pending, &orchard.inputs.pending));
  assert!(!Arc::ptr_eq(&terrace.commands, &orchard.commands));
  assert!(!Arc::ptr_eq(&terrace.lsp, &orchard.lsp));
  Ok(())
}
