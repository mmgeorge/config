use std::path::Path;

use forge_harness::clock::Clock;
use forge_harness::error::{Context, Result};
use forge_harness::history::SqliteStore;
use forge_harness::session::provider::ProviderLaunch;
use forge_harness::session::state::{InitializeRequest, SessionState};
use forge_harness::session::{AccessPolicy, ApprovalMode};
use forge_harness::settings::{PortableSettings, SettingScope, SettingsStore};

/// Keep the session ordering deterministic across opens.
struct FixedClock(i64);

impl Clock for FixedClock {
    fn now_ms(&self) -> i64 {
        self.0
    }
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
    let session_state = open(initial, 100)?;
    assert_eq!(
        session_state
            .snapshot()?
            .session
            .access
            .writable_directory
            .len(),
        1
    );
    let mut resume = request(destination.path(), data.path());
    resume.session_id = Some(session_state.snapshot()?.session.id);
    resume.new_session_name = None;
    drop(session_state);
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
    let catalog = forge_provider_fixtures::catalog();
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

/// Build an interactive session request backed by the scripted provider.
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
            kind: forge_provider_fixtures::catalog()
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

/// Open the session at the supplied timestamp.
fn open(request: InitializeRequest, now: i64) -> Result<SessionState> {
    SessionState::initialize_with_clock(
        forge_provider_fixtures::catalog(),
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
