use std::{fs, path::Path};

use forge_harness::clock::Clock;
use forge_harness::error::{Context, Result};
use forge_harness::history::{SqliteStore, state};
use forge_harness::protocol::{
    configuration::ConfigureSession,
    input::SubmitPrompt,
    session::{DeleteSession, RenameSession, SessionPreviewRequest},
};
use forge_harness::session::provider::ProviderLaunch;
use forge_harness::session::state::{HarnessBroker, InitializeRequest};
use forge_harness::session::tasks::{PermissionChange, PermissionSelection};
use forge_harness::session::{AccessPolicy, ApprovalMode};
use forge_harness::settings::{PortableSettings, SettingScope, SettingsStore};
use forge_protocol::RpcRequest;
use forge_protocol::message::Request;
use forge_provider_api::access::{DirectoryScope, WriteScope};
use serde::Serialize;

#[derive(Serialize)]
struct InvalidEffort {
    approval_mode: ApprovalMode,
    effort: &'static str,
}
#[derive(Serialize)]
struct PermissionUpdate {
    change: PermissionChange,
    #[serde(skip_serializing_if = "Option::is_none")]
    permission_selection: Option<PermissionSelection>,
}
#[derive(Serialize)]
struct ReviewEdit {
    plan_id: &'static str,
    digest: &'static str,
    expected_version: u64,
    entity_name: &'static str,
    name: &'static str,
    tests: Vec<forge_plan::PlanTestSelection>,
    enabled: std::collections::BTreeMap<String, bool>,
}

/// Keep the session ordering deterministic across opens.
struct FixedClock(i64);

impl Clock for FixedClock {
    fn now_ms(&self) -> i64 {
        self.0
    }
}

/// Check persisted configuration independently of the active broker's snapshot.
#[tokio::test]
async fn access_configuration_is_atomic_persistent_and_independent_of_approvals() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let writable = tempfile::tempdir()?;
    let request = request(workspace.path(), data.path());
    grant_directory(&request, writable.path())?;
    let mut broker = open(request, 100)?;
    let mut policy = broker.snapshot()?.session.access;
    policy.sandbox = false;
    let applied = broker
        .dispatch(ConfigureSession::default().access(policy).into_request(1)?)
        .await;
    assert!(applied.response.error().is_none());
    let history = history(data.path())?;
    let stored = history
        .load_session(&broker.snapshot()?.session.id)?
        .context("saved session")?;
    assert!(!stored.access.sandbox);
    assert_eq!(stored.access.writable_directory.len(), 1);
    assert_eq!(stored.approval_mode, ApprovalMode::Ask);
    let preference = history
        .load_preference(&stored.workspace, &stored.provider)?
        .context("saved preference")?;
    assert_eq!(preference.access, AccessPolicy::default());
    let applied = broker
        .dispatch(
            ConfigureSession::default()
                .approval_mode(ApprovalMode::Allow)
                .into_request(2)?,
        )
        .await;
    assert!(applied.response.error().is_none());
    assert_eq!(broker.snapshot()?.session.access, stored.access);

    for invalid in [
        Request::new(
            3,
            ConfigureSession::METHOD,
            InvalidEffort {
                approval_mode: ApprovalMode::Deny,
                effort: "",
            },
        )?,
        ConfigureSession::default()
            .access(AccessPolicy {
                sandbox: true,
                write_access: WriteScope::Workspace,
                writable_directory: Vec::new(),
                ..Default::default()
            })
            .into_request(4)?,
    ] {
        let rejected = broker.dispatch(invalid).await;
        assert!(rejected.response.error().is_some());
        let session = broker.snapshot()?.session;
        assert_eq!(session.approval_mode, ApprovalMode::Allow);
        assert_eq!(session.access, stored.access);
    }
    Ok(())
}

/// Keep another owner's session and plan intact until its lease ends.
#[tokio::test]
async fn session_mutations_enforce_target_ownership() -> Result<()> {
    let source_workspace = tempfile::tempdir()?;
    let target_workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut source = open(request(source_workspace.path(), data.path()), 100)?;
    let target = open(request(target_workspace.path(), data.path()), 100)?;
    let target_session = target.snapshot()?.session;
    let target_id = target_session.id;
    let history = history(data.path())?;
    let plan_directory = state::directory(data.path()).join("plans").join(&target_id);
    fs::create_dir_all(&plan_directory)?;
    let plan = plan_directory.join("preserved.md");
    fs::write(&plan, "preserve active plan")?;
    for request in [
        RenameSession::new(&target_id, "invalid").into_request(1)?,
        DeleteSession {
            session_id: target_id.clone(),
        }
        .into_request(2)?,
    ] {
        let method = request.method.clone();
        let response = source.dispatch(request).await;
        assert!(
            response.response.error().is_some(),
            "{method} accepted a foreign owner"
        );
        assert_eq!(
            history.load_session(&target_id)?.unwrap().name,
            target_session.name
        );
        assert_eq!(fs::read_to_string(&plan)?, "preserve active plan");
    }
    let source_id = source.snapshot()?.session.id;
    let rename = source
        .dispatch(RenameSession::new(&source_id, "owned rename").into_request(3)?)
        .await;
    assert!(rename.response.error().is_none());
    assert_eq!(source.snapshot()?.session.name, "owned rename");
    drop(target);
    let deletion = source
        .dispatch(
            DeleteSession {
                session_id: target_id.clone(),
            }
            .into_request(4)?,
        )
        .await;
    assert!(deletion.response.error().is_none());
    assert!(history.load_session(&target_id)?.is_none());
    assert_eq!(fs::read_to_string(&plan)?, "preserve active plan");
    Ok(())
}

/// A directory grant in one project must not follow the chat into another project.
#[test]
fn workspace_resume_drops_source_directory_grants() -> Result<()> {
    let source = tempfile::tempdir()?;
    let destination = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let grant = tempfile::tempdir()?;
    let initial = request(source.path(), data.path());
    grant_directory(&initial, grant.path())?;
    let broker = open(initial, 100)?;
    assert_eq!(
        broker.snapshot()?.session.access.writable_directory.len(),
        1
    );
    let mut resume = request(destination.path(), data.path());
    resume.session_id = Some(broker.snapshot()?.session.id);
    resume.new_session_name = None;
    drop(broker);
    let moved = open(resume, 110)?.snapshot()?.session;
    assert!(moved.access.writable_directory.is_empty());
    Ok(())
}

/// Move an inactive conversation and resume the selected session over a newer one.
#[test]
fn explicit_session_initialization_validates_before_leasing_and_resumes_exact_id() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let other_workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut request = request(workspace.path(), data.path());
    request.new_session_name = Some("source".into());
    let source = open(request.clone(), 100)?.snapshot()?.session;
    request.client_id = "destination-client".into();
    request.new_session_name = Some(String::new());
    let newest = open(request.clone(), 110)?;
    assert_ne!(source.id, newest.snapshot()?.session.id);
    request.new_session_name = None;
    request.session_id = Some(source.id.clone());

    let history = history(data.path())?;
    let mut destination = request.clone();
    destination.workspace = other_workspace.path().to_string_lossy().into_owned();
    let moved = open(destination, 120)?.snapshot()?.session;
    assert_eq!(moved.id, source.id);
    assert_eq!(
        Path::new(&moved.workspace),
        dunce::canonicalize(other_workspace.path())?
    );
    assert_eq!(
        history.load_session(&source.id)?.unwrap().workspace,
        moved.workspace
    );
    assert!(
        history
            .load_session(&source.id)?
            .unwrap()
            .lease_owner
            .is_none()
    );

    let mut alternate = request.clone();
    let catalog = forge_test::provider::catalog();
    let kind = catalog
        .alternate_id(&request.provider.kind)
        .context("alternate registered provider")?;
    let registration = catalog.resolve(&kind)?;
    alternate.provider = ProviderLaunch {
        kind,
        command: registration
            .command
            .iter()
            .map(|part| (*part).to_owned())
            .collect(),
    };
    let selected = open(alternate, 130)?.snapshot()?.session;
    assert_eq!(selected.provider, source.provider);
    assert_eq!(selected.id, source.id);
    assert!(
        history
            .load_session(&source.id)?
            .unwrap()
            .lease_owner
            .is_none()
    );
    request.workspace = format!("{}//./", request.workspace);
    let resumed = open(request, 140)?.snapshot()?.session;
    assert_eq!(resumed.id, source.id);
    assert_eq!(resumed.name, "source");
    assert_eq!(resumed.approval_mode, ApprovalMode::Ask);
    assert_eq!(history.list_session(None)?.len(), 2);
    Ok(())
}

/// Verify direct and preselected permission changes against every registered capability set.
#[tokio::test]
async fn yolo_restores_sandbox_only_where_supported() -> Result<()> {
    for registration in forge_test::provider::catalog().descriptors() {
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let mut initialize = request(workspace.path(), data.path());
        initialize.provider = ProviderLaunch {
            kind: registration.id.clone(),
            command: registration
                .command
                .iter()
                .map(|part| (*part).to_owned())
                .collect(),
        };
        let mut broker = open(initialize, 100)?;
        let session_id = broker.snapshot()?.session.id;
        let history = history(data.path())?;
        let supported = registration.capability.supports_sandbox();
        for (id, sandbox, approval) in [
            (1, false, ApprovalMode::Allow),
            (2, supported, ApprovalMode::Ask),
            (3, false, ApprovalMode::Allow),
            (4, supported, ApprovalMode::Ask),
        ] {
            let params = PermissionUpdate {
                change: PermissionChange::ToggleYolo,
                permission_selection: (id > 2).then_some(PermissionSelection {
                    sandbox,
                    read_access: DirectoryScope::Full,
                    write_access: WriteScope::Full,
                    approval_mode: approval,
                }),
            };
            let result = broker
                .dispatch(Request::new(id, "session.active.permission.set", params)?)
                .await;
            assert!(
                result.response.error().is_none(),
                "{}: {:?}",
                registration.id,
                result.response.error()
            );
            let stored = history
                .load_session(&session_id)?
                .context("missing session")?;
            assert_eq!(stored.access.sandbox, sandbox, "{}", registration.id);
            assert_eq!(stored.access.abbreviation(), "rxwx");
            assert_eq!(stored.approval_mode, approval);
            assert!(stored.active_task.is_none());
        }
    }
    Ok(())
}

/// Preserve the full saved transcript and its inline formatting in session previews.
#[tokio::test]
async fn session_preview_preserves_structured_history() -> Result<()> {
    let snapshot = saved_preview().await?;
    snapshot.validate()?;
    let blocks = &snapshot.block;
    let lines = blocks
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>();
    assert!(lines.iter().any(|line| line.ends_with("earlier row 1")));
    assert!(
        lines
            .iter()
            .any(|line| line.contains("Mock response: latest row 1"))
    );
    assert_eq!(
        lines.last().copied(),
        Some(format!("latest row 150 {}", "λ".repeat(1001)).as_str())
    );
    assert!(blocks.iter().any(|block| {
        block.metadata.transcript_exchange.is_some()
            && block
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .is_some()
    }));
    assert!(blocks.iter().any(highlights_reply));
    Ok(())
}

fn highlights_reply(block: &forge_buffer::block::BufferBlock) -> bool {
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
                    .and_then(|line| line.get(start.column..end.column))
                    == Some("highlighted reply")
        })
}

async fn saved_preview() -> Result<forge_buffer::patch::BufferSnapshot> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = open(request(workspace.path(), data.path()), 100)?;
    for (id, label) in [(1, "earlier"), (2, "latest")] {
        let text = (1..=150)
            .map(|row| {
                if label == "latest" && row == 149 {
                    "latest row 149 **highlighted reply**".to_owned()
                } else if label == "latest" && row == 150 {
                    format!("latest row 150 {}", "λ".repeat(1001))
                } else {
                    format!("{label} row {row}")
                }
            })
            .collect::<Vec<_>>()
            .join("\n");
        let prompt = broker
            .dispatch(SubmitPrompt::new(text).into_request(id)?)
            .await;
        assert!(prompt.response.error().is_none());
    }
    // Release the writer before another broker reads the saved preview.
    let session_id = broker.snapshot()?.session.id;
    drop(broker);
    let mut reader = open(request(workspace.path(), data.path()), 200)?;
    let preview = reader
        .dispatch(SessionPreviewRequest::new(&session_id, 24).into_request(3)?)
        .await;
    assert!(preview.response.error().is_none());
    preview.response.decode_result()?.context("missing preview")
}

/// Refuse review edits outside the task command owner that records them.
#[tokio::test]
async fn broker_refuses_review_edits_outside_the_task_command_owner() -> Result<()> {
    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = open(request(workspace.path(), data.path()), 100)?;
    for (id, method) in [
        (1, "session.active.plan.entity.rename"),
        (2, "session.active.plan.test.delete"),
        (3, "session.active.plan.check.update"),
    ] {
        let result = broker
            .dispatch(Request::new(
                id,
                method,
                ReviewEdit {
                    plan_id: "plan",
                    digest: "digest",
                    expected_version: 1,
                    entity_name: "Old",
                    name: "New",
                    tests: Vec::new(),
                    enabled: Default::default(),
                },
            )?)
            .await;
        let error = result
            .response
            .error()
            .expect("the broker accepted a review edit");
        assert!(
            error.message.contains("task command owner"),
            "{method}: {}",
            error.message
        );
    }
    Ok(())
}

fn grant_directory(request: &InitializeRequest, directory: &Path) -> Result<()> {
    let mut settings = SettingsStore::open(Path::new(&request.data_root))?;
    let layer = PortableSettings {
        access: Some(AccessPolicy {
            writable_directory: vec![directory.to_string_lossy().into_owned()],
            ..Default::default()
        }),
        ..Default::default()
    };
    settings.update(0, SettingScope::Workspace, &request.workspace, "", &layer)?;
    Ok(())
}

/// Build an interactive broker request backed by the scripted provider.
fn request(workspace: &Path, data: &Path) -> InitializeRequest {
    InitializeRequest {
        background: false,
        provider_launch_by_provider: Default::default(),
        config_dir: None,
        source_locations: Default::default(),
        data_root: data.to_string_lossy().into_owned(),
        permission_file: None,
        workspace: workspace.to_string_lossy().into_owned(),
        client_id: "source-client".into(),
        provider: ProviderLaunch {
            kind: forge_test::provider::catalog()
                .nonselectable_id()
                .expect("mock provider"),
            command: vec!["mock".into()],
        },
        model: "mock-model".into(),
        effort: "low".into(),
        session_id: None,
        new_session_name: None,
        goal_max_turns: 20,
    }
}

/// Open the broker at the supplied session timestamp.
fn open(request: InitializeRequest, now: i64) -> Result<HarnessBroker> {
    HarnessBroker::initialize_with_clock(
        forge_test::provider::catalog(),
        request,
        Box::new(FixedClock(now)),
    )
}

/// Inspect committed session records independently of the live owner's memory.
#[expect(
    clippy::disallowed_methods,
    reason = "verify durable state from an independent fixture reader"
)]
fn history(root: &Path) -> Result<SqliteStore> {
    SqliteStore::read_only(root)
}
