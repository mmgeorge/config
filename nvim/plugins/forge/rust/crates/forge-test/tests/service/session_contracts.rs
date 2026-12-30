use {
  super::*,
  forge_harness::{
    error::{Context, HarnessError, Result},
    protocol::{
      configuration::{ConfigurationState, PermissionChange, SetPermission},
      session::{DeleteSession, NewSessionRequest},
      settings::PermissionDocument,
    },
    session::{
      AccessPolicy, ApprovalMode,
      approvals::document::{
        PermissionDecision, default_permission_document, parse_permission_document,
        serialize_permission_document, set_permission_rule,
      },
    },
    settings::{PortableSettings, SettingScope, SettingsStore},
  },
  forge_protocol::RpcRequest,
  forge_test::{
    SessionFixture,
    protocol::{
      session::{RenameSession, SessionPreviewRequest, all_sessions},
      settings::{ConfigureSession, OpenPermissions},
    },
    provider::{catalog, recording_provider},
  },
  std::{fs, path::Path, time::Duration},
};

#[derive(serde::Serialize)]
struct InvalidEffort {
  approval_mode: ApprovalMode,
  effort: &'static str,
}

impl RpcRequest for InvalidEffort {
  type Response = <ConfigureSession as RpcRequest>::Response;

  const METHOD: &'static str = ConfigureSession::METHOD;
}

#[derive(serde::Serialize)]
struct SavePermissions<'a> {
  source: &'a str,
}

impl RpcRequest for SavePermissions<'_> {
  type Response = PermissionDocument;

  const METHOD: &'static str = "permissions.document.save";
}

#[tokio::test]
async fn access_configuration_is_atomic_persistent_and_independent_of_approvals() -> Result<()> {
  let workspace = tempfile::tempdir()?;
  let writable = tempfile::tempdir()?;
  let options = initialize(&workspace)?;
  let mut settings = SettingsStore::open(Path::new(&options.data_root))?;
  settings.update(0, SettingScope::Workspace, &options.workspace, "", &PortableSettings {
    access: Some(AccessPolicy {
      writable_directory: vec![writable.path().to_string_lossy().into_owned()],
      ..Default::default()
    }),
    ..Default::default()
  })?;
  let host = service();
  let mut client = Client::new(&host);
  let (session, history) = client.open_with(options).await?;
  let mut policy = client.state(&session).await?.session.details.settings.access;
  policy.sandbox = false;
  client
    .rpc(Some(&session), ConfigureSession::default().access(policy).session_policy())
    .await?;
  let saved = history
    .load_session(&session)?
    .context("missing saved session")?.details;
  assert!(!saved.settings.access.sandbox);
  assert_eq!(saved.settings.access.writable_directory.len(), 1);
  assert_eq!(saved.settings.approval_mode, ApprovalMode::Ask);
  assert_eq!(
    history
      .load_preference(&saved.workspace, &saved.provider)?
      .context("missing saved preference")?
      .access,
    AccessPolicy::default()
  );

  client
    .rpc(
      Some(&session),
      ConfigureSession::default()
        .approval_mode(ApprovalMode::Allow)
        .session_policy(),
    )
    .await?;
  let invalid_effort = client
    .rpc_response(Some(&session), InvalidEffort {
      approval_mode: ApprovalMode::Deny,
      effort: "",
    })
    .await
    .expect_err("an empty effort should fail request decoding");
  assert!(matches!(invalid_effort.kind(), HarnessError::Json(_)));
  let mut changed_access = saved.settings.access.clone();
  changed_access.writable_directory.clear();
  let invalid_access = ConfigureSession::default()
    .access(changed_access)
    .approval_mode(ApprovalMode::Deny)
    .session_policy();
  let rejected = client.rpc_response(Some(&session), invalid_access).await?;
  assert!(
    rejected
      .error()
      .is_some_and(|error| error.message.contains("change extra directories"))
  );
  let current = client.state(&session).await?.session.details;
  assert_eq!(current.settings.approval_mode, ApprovalMode::Allow);
  assert_eq!(current.settings.access, saved.settings.access);
  host.shutdown(Duration::from_secs(5)).await
}

async fn create_target(fixture: &mut SessionFixture) -> Result<String> {
  Ok(
    fixture
      .client
      .rpc(Some(&fixture.session), NewSessionRequest {
        name: Some("orchard".into()),
        ..Default::default()
      })
      .await?
      .session
      .details.id,
  )
}

#[tokio::test]
async fn plan_edits_require_the_owning_session() -> Result<()> {
  use forge_harness::protocol::plan::UpdatePlanChecks;

  let mut fixture = SessionFixture::builder().open().await?;
  let other = create_target(&mut fixture).await?;
  let plan = super::plan_review::submit_plan(&mut fixture).await?;
  let edit = UpdatePlanChecks {
    plan_id: plan.id.clone(),
    digest: plan.review_digest.clone(),
    expected_version: plan.document_version,
    invocations: Vec::new(),
  };
  let error = fixture
    .client
    .rpc_response(Some(&other), edit)
    .await
    .expect_err("editing another session's plan should fail");
  assert!(
    matches!(error.kind(), HarnessError::Rejected(reason) if reason.contains("plan belongs to another session")),
    "{error:#}"
  );
  let saved = fixture.store.load_plan(&plan.id)?.context("missing plan")?;
  assert_eq!(saved.document_version, plan.document_version);
  fixture.shutdown().await
}

#[tokio::test]
async fn rename_requires_the_owning_session() -> Result<()> {
  let mut fixture = SessionFixture::builder().open().await?;
  let target = create_target(&mut fixture).await?;
  let source = fixture.session.as_str();
  let client = &mut fixture.client;
  let wrong_owner = client
    .rpc_response(Some(source), RenameSession::new(&target, "wrong name"))
    .await
    .expect_err("renaming another session should fail");
  assert!(matches!(
      wrong_owner.kind(),
      HarnessError::Rejected(reason) if reason.contains("target the owning session")
  ));
  let retained = fixture
    .store
    .load_session(&target)?
    .context("target missing")?.details;
  assert_eq!(retained.name, "orchard");
  let renamed = client
    .rpc(Some(source), RenameSession::new(source, "owned rename"))
    .await?;
  assert_eq!(renamed.details.name, "owned rename");
  fixture.shutdown().await
}

#[tokio::test]
async fn embedded_dispatch_reserves_order_before_polling() -> Result<()> {
  use forge_harness::{protocol::configuration::ConfigurationReceipt, session::SessionRecord};

  let mut fixture = SessionFixture::builder().open().await?;
  let other = create_target(&mut fixture).await?;
  let source = fixture.session.as_str();
  let client = &mut fixture.client;
  let rename = |session, id, name| {
    client.reserve_request(
      Some(session),
      RenameSession::new(session, name).into_request(id)?,
      &client.sink,
    )
  };
  let first = rename(source, 1, "Amber plum")?;
  let cancelled = rename(source, 2, "Discarded name")?;
  let configure = ConfigureSession::default()
    .approval_mode(ApprovalMode::Allow)
    .session_policy()
    .into_request(3)?;
  let mut last = client.reserve_request(Some(source), configure, &client.sink)?;
  let independent = rename(&other, 4, "Juneberry")?;
  drop(cancelled);

  tokio::select! {
    biased;
    result = last.as_mut() => panic!("later request ran before admission was released: {result:?}"),
    () = std::future::ready(()) => {},
  }
  independent.await?;
  assert_eq!(client.state(&other).await?.session.details.name, "Juneberry");
  assert_ne!(client.state(source).await?.session.details.settings.approval_mode, ApprovalMode::Allow);
  first.await?;
  last.await?;

  let renamed = client.response(1).await?.decode_result::<SessionRecord>()?
    .context("rename reply did not include session info")?;
  let configured = client.response(3).await?.decode_result::<ConfigurationReceipt>()?
    .context("configuration reply did not include a receipt")?;
  assert_eq!(renamed.details.name, "Amber plum");
  assert_eq!(configured.state, ConfigurationState::Completed);
  let session = client.state(source).await?.session.details;
  assert_eq!(session.name, "Amber plum");
  assert_eq!(session.settings.approval_mode, ApprovalMode::Allow);
  fixture.shutdown().await
}

#[tokio::test]
async fn null_command_on_saved_preview_is_rejected() -> Result<()> {
  let fixture = SessionFixture::builder().open().await?;
  let mut request = SessionPreviewRequest::new(&fixture.session, 20).into_request(9)?;
  request.params["_command"] = serde_json::Value::Null;
  let client = &fixture.client;
  let error = client.reserve_request(None, request, &client.sink)?
    .await
    .expect_err("explicit null command identity must fail validation");
  assert!(matches!(error.kind(), HarnessError::Json(_)), "{error:#}");
  fixture.shutdown().await
}

#[tokio::test]
async fn embedded_dispatch_reports_failed_reply_delivery() -> Result<()> {
  let fixture = SessionFixture::builder().open().await?;
  let (sink, receiver) = forge_protocol::outbound::channel();
  drop(receiver);
  let task = fixture.client.reserve_request(None, all_sessions().into_request(7)?, &sink)?;
  let error = task.await.expect_err("closed connection cannot deliver a reply");
  assert!(
    matches!(error.kind(), HarnessError::Delivery(forge_protocol::DeliveryError::Send(_))),
    "{error:#}",
  );
  fixture.shutdown().await
}

#[tokio::test]
async fn delete_waits_for_the_target_turn_to_finish() -> Result<()> {
  let mut fixture = SessionFixture::builder().open().await?;
  let target = create_target(&mut fixture).await?;
  let source = fixture.session.as_str();
  let client = &mut fixture.client;
  let hold = client.hold_turn(&target).await?;
  let busy = client
    .rpc_response(Some(source), DeleteSession {
      session_id: target.clone(),
    })
    .await
    .expect_err("deleting a running session should fail");
  assert!(matches!(
      busy.kind(),
      HarnessError::Rejected(reason)
          if reason.contains("active execution") || reason.contains("active control work")
  ));
  client.release(&target, &hold).await?;
  tokio::time::timeout(Duration::from_secs(5), async {
    settled(&fixture.store, &target, 1).await?;
    loop {
      let state = client.state(&target).await?;
      if state.status == forge_harness::protocol::input::SessionStatus::Idle
        && state.input.messages.is_empty()
      {
        return Ok::<_, HarnessError>(());
      }
      tokio::time::sleep(Duration::from_millis(10)).await;
    }
  })
  .await
  .context("target did not finish processing input")??;
  client
    .rpc(Some(source), DeleteSession {
      session_id: target.clone(),
    })
    .await?;
  assert!(fixture.store.load_session(&target)?.is_none());
  fixture.shutdown().await
}

#[tokio::test]
async fn yolo_restores_sandbox_only_where_supported() -> Result<()> {
  let catalog = catalog();
  for registration in catalog.descriptors() {
    let workspace = tempfile::tempdir()?;
    let mut options = initialize(&workspace)?;
    options.provider.kind = registration.id.clone();
    options.provider.command = registration
      .command
      .iter()
      .map(|part| (*part).into())
      .collect();
    let (native, _turns) = recording_provider(catalog.descriptor(&registration.id)?);
    let providers = MockProvider::default();
    providers.named(registration.id.clone(), with_models(native));
    let host = service_with(&providers);
    let mut client = Client::new(&host);
    let (session, history) = client.open_with(options).await?;
    let expected = [
      (false, ApprovalMode::Allow),
      (registration.capability.supports_sandbox(), ApprovalMode::Ask),
    ];
    for (attempt, (sandbox, approval)) in expected.into_iter().enumerate() {
      let receipt = client
        .rpc(
          Some(&session),
          SetPermission::new(format!("policy-{attempt}"), PermissionChange::ToggleYolo),
        )
        .await?;
      assert_eq!(receipt.state, ConfigurationState::Completed, "{}: {receipt:?}", registration.id);
      let stored = history
        .load_session(&session)?
        .context("missing saved session")?.details;
      assert_eq!(stored.settings.access.sandbox, sandbox, "{}", registration.id);
      assert_eq!(stored.settings.approval_mode, approval);
    }
    host.shutdown(Duration::from_secs(5)).await?;
  }
  Ok(())
}

#[tokio::test]
async fn session_preview_preserves_structured_history() -> Result<()> {
  let mut fixture = SessionFixture::builder().open().await?;
  fixture.provider().respond("Earlier reply").await?;
  fixture.chat("Earlier message").await?;
  let reply = format!("**Orchard inventory**\n{}", "é".repeat(1001));
  fixture.provider().respond(reply).await?;
  fixture.chat("Count the pear trees").await?;
  let snapshot = fixture
    .client
    .rpc(None, SessionPreviewRequest::new(&fixture.session, 24))
    .await?
    .transcript;
  snapshot.validate()?;
  let blocks = &snapshot.block;
  let rows = blocks
    .iter()
    .flat_map(|block| block.text.rows())
    .collect::<Vec<_>>();
  assert!(rows.iter().any(|row| row.contains("Earlier reply")));
  assert!(
    rows
      .iter()
      .any(|row| row.contains("é".repeat(1001).as_str()))
  );
  assert!(
    blocks
      .iter()
      .any(|block| block.metadata.transcript_exchange.is_some())
  );
  assert!(blocks.iter().any(|block| {
    block
      .metadata
      .decoration
      .iter()
      .chain(&block.metadata.visible_decoration)
      .any(|span| {
        let start = span.range.start;
        let end = span.range.end;
        span.capture == "@markup.strong.markdown_inline"
          && start.row == end.row
          && block
            .text
            .rows()
            .nth(start.row)
            .and_then(|row| row.get(start.column..end.column))
            == Some("Orchard inventory")
      })
  }));
  fixture.shutdown().await
}

#[tokio::test]
async fn permissions_editor_rejects_invalid_replacements_without_losing_saved_rules() -> Result<()>
{
  let workspace = tempfile::tempdir()?;
  let path = workspace.path().join("permissions.toml");
  let mut options = initialize(&workspace)?;
  options.permission_file = Some(path.to_string_lossy().into_owned());
  let host = service();
  let mut client = Client::new(&host);
  client.open_with(options).await?;
  let opened = client.rpc(None, OpenPermissions {}).await?;
  assert_eq!(parse_permission_document(&opened.source)?, default_permission_document());
  let mut document = default_permission_document();
  set_permission_rule(&mut document, "read", "orchard.txt", PermissionDecision::Allow)?;
  let source = serialize_permission_document(&document)?;
  client
    .rpc(None, SavePermissions { source: &source })
    .await?;
  let rejected = client
    .rpc_response(None, SavePermissions {
      source: "[permission.read]\n\"\" = \"deny\"\n",
    })
    .await
    .expect_err("an empty permission pattern should be rejected");
  assert!(matches!(rejected.kind(), HarnessError::PermissionDocument(_)));
  let reopened = client.rpc(None, OpenPermissions {}).await?;
  assert_eq!(parse_permission_document(&reopened.source)?, document);
  assert_eq!(parse_permission_document(&fs::read_to_string(path)?)?, document);
  host.shutdown(Duration::from_secs(5)).await
}
