use {
  super::ServiceRegistry,
  crate::{
    error::{HarnessError, Result},
    history::{pending_messages::PendingInputs, session_cache::SessionCache},
    session::{
      command_records::CommandRecords,
      provider::submission::SubmissionStore,
      test::{fixture_state, repository},
      tools::lsp::LspSelection,
    },
  },
  std::sync::Arc,
};

#[derive(Debug)]
struct SeedStock;

// The live session API has no registration entry point. This test guards the
// construction ordering that prevents a duplicate from acquiring resources.
#[test]
fn duplicate_registration_preserves_the_existing_service() -> Result<()> {
  let mut registry = ServiceRegistry::default();
  let stock = registry.register(|| Ok(Arc::new(SeedStock)))?;
  let error = registry.register::<SeedStock>(|| panic!("duplicate constructor ran"));
  assert!(matches!(error, Err(HarnessError::Rejected(message)) if message.contains("SeedStock")));
  assert!(Arc::ptr_eq(registry.get::<SeedStock>(), &stock));
  Ok(())
}

// Opening always constructs a new registry. Only the private registration
// boundary can retry a failed constructor on the same map.
#[test]
fn failed_construction_leaves_the_type_available() -> Result<()> {
  let mut registry = ServiceRegistry::default();
  let failed = registry.register::<SeedStock>(|| Err(HarnessError::Rejected("stock unavailable".into())));
  assert!(matches!(failed, Err(HarnessError::Rejected(message)) if message == "stock unavailable"));
  let stock = registry.register(|| Ok(Arc::new(SeedStock)))?;
  assert!(Arc::ptr_eq(registry.get::<SeedStock>(), &stock));
  Ok(())
}

// Public session methods cannot observe installation identity. A second
// opening at the same storage root needs the same submission evidence and its
// own input reservation, command and tool state.
#[tokio::test]
async fn opening_shares_submission_evidence_and_isolates_live_state() -> Result<()> {
  let terrace_root = repository();
  let orchard_root = repository();
  let data = tempfile::tempdir()?;
  let terrace = fixture_state(terrace_root.path(), data.path());
  let orchard = fixture_state(orchard_root.path(), data.path());
  let terrace = terrace.view();
  let orchard = orchard.view();

  assert_ne!(terrace.get::<SessionCache>().session_id(), orchard.get::<SessionCache>().session_id());
  assert!(Arc::ptr_eq(terrace.get::<SubmissionStore>(), orchard.get::<SubmissionStore>()));
  assert!(!Arc::ptr_eq(terrace.get::<PendingInputs>(), orchard.get::<PendingInputs>()));
  assert!(!Arc::ptr_eq(terrace.get::<CommandRecords>(), orchard.get::<CommandRecords>()));
  assert!(!Arc::ptr_eq(terrace.get::<LspSelection>(), orchard.get::<LspSelection>()));
  Ok(())
}
