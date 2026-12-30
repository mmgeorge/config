mod collect;
pub(crate) use collect::ProviderTestSession;
pub use forge_provider_fixtures::{
  EventFixtureProvider, activity, address, message, native_result, wait_gate,
};
use {
  super::ProviderEvent,
  std::{path::Path, sync::Arc},
};

/// Attach a fixture adapter to the bridge backed by the host's own history.
pub(crate) fn host_fixture_provider(
  root: &Path,
  native: Arc<EventFixtureProvider>,
) -> Arc<super::Provider> {
  Arc::new(super::Provider::new(native.registration(), root.to_owned()))
}

/// Render one turn input as a single-channel provider sees it: its own
/// `<forge>` block, then the user's words. Fixtures match on this text.
pub(crate) fn input_text(input: &forge_provider_api::forge::TurnInput) -> String {
  let user = match input.user_input() {
    Some(forge_provider_api::PromptInput::Text(text)) => text.clone(),
    Some(forge_provider_api::PromptInput::Skill { name, arguments }) => {
      format!("/{name} {arguments}")
    },
    None => String::new(),
  };
  [forge_provider_api::forge::input_block(input), user]
    .into_iter()
    .filter(|part| !part.is_empty())
    .collect::<Vec<_>>()
    .join("\n")
}

/// Use registry-advertised capabilities for normalized lifecycle fixtures.
pub(crate) fn fixture_capability() -> super::ProviderCapability {
  let id = forge_provider_fixtures::catalog()
    .nonselectable_id()
    .expect("registry has a test provider");
  forge_provider_fixtures::catalog()
    .resolve(&id)
    .expect("test provider is registered")
    .capability
}

/// Classify a fixture's host filesystem failure without leaking its raw payload
/// into events.
pub(crate) fn io_failure(error: std::io::Error) -> super::ProviderError {
  super::lifecycle_error::classify_source(forge_provider_api::ProviderOperation::TurnStart, &error)
}

pub(crate) use forge_provider_runtime::test_fixtures::completed_turn;

/// Supply explicit deterministic provenance for reducer fixtures without
/// claiming live native delivery.
pub(crate) fn native_event(
  scope: impl Into<super::EventScope>,
  event: ProviderEvent,
) -> super::HarnessEvent {
  static FIXTURE_SEQUENCE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
  let sequence = FIXTURE_SEQUENCE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
  super::HarnessEvent::Native {
    source: super::NativeEventSource {
      binding_id: forge_provider_api::BindingId::new("fixture-binding")
        .expect("static fixture identity is nonempty"),
      sequence: forge_provider_api::EventSequence::new(sequence),
    },
    scope: scope.into(),
    event: Box::new(event),
  }
}

/// Open approvals backed by the permission document at `document_path`.
pub(crate) fn load_approvals(
  document_path: impl Into<std::path::PathBuf>,
  workspace: &Path,
) -> crate::error::Result<Arc<super::approval::Approvals>> {
  let store = crate::session::approvals::store::PermissionStore::load(document_path, workspace)?;
  Ok(Arc::new(super::approval::Approvals::new(Arc::new(std::sync::RwLock::new(
    store,
  )))))
}

/// Wait for an unanswered approval and observe when its feedback is consumed.
pub(crate) struct ApprovalTimeoutFixture<'a> {
  approvals: &'a super::approval::Approvals,
  thread: super::ThreadIdentity,
}

impl<'a> ApprovalTimeoutFixture<'a> {
  /// Emit a managed request in the named session and wait for its deadline.
  pub(crate) async fn expire(
    approvals: &'a super::approval::Approvals,
    session: &str,
    workspace: &Path,
  ) -> crate::error::Result<Self> {
    use forge_provider_api::permissions::{PermissionRequest, PermissionSubject, PermissionTarget};
    let thread = super::ThreadIdentity::root(session);
    let (sink, _events) =
      super::events::channel(super::InvocationScope::new(thread.clone(), "weather"));
    let request = PermissionRequest {
      id: "wind".into(),
      provider: forge_provider_api::ProviderId::new("mock")?,
      subject: PermissionSubject::Unattached,
      reason: None,
      target_list: vec![PermissionTarget::Mcp {
        target: "weather/forecast".into(),
      }],
    };
    let decision = approvals.authorize(
      crate::session::ApprovalMode::Ask,
      request,
      Arc::new(crate::session::approvals::directory::DirectoryPolicy {
        access: Default::default(),
        amendment: None,
        root_write_scope: None,
        workspace: workspace.to_owned(),
        session_id: session.to_owned(),
        settings_root: None,
      }),
      super::approval::ApprovalRequester::managed(Some(&sink)),
    );
    tokio::pin!(decision);
    assert!(futures_util::poll!(&mut decision).is_pending());
    decision.await?;
    Ok(Self { approvals, thread })
  }

  /// Read whether the session has yet to send expiry feedback.
  pub(crate) fn feedback_pending(&self) -> crate::error::Result<bool> {
    self.approvals.has_timeout_feedback(&self.thread)
  }
}

/// Commit rules the way an approval does, without rejecting the request that
/// supplied them.
pub(crate) fn save_rules(
  store: &mut crate::session::approvals::store::PermissionStore,
  rules: &[(String, String, crate::session::approvals::document::PermissionDecision)],
) -> crate::error::Result<()> {
  store.validate_and_save_approval(|_| Ok(()), rules, || Ok(()))
}
