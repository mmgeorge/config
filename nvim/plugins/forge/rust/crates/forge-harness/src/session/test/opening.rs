//! Open saved sessions through the same path as an explicit resume.

use super::test_support::initialize_with_clock;
use super::{FixedClock, initialize_request};
use crate::error::{Context, Result};
use crate::history::HistoryStore;
use crate::session::provider::ProviderLaunch;
use crate::session::{AccessPolicy, ApprovalMode, InitializeRequest, Session};
use crate::settings::{PortableSettings, SettingScope, SettingsStore};
use std::path::Path;

/// A directory grant in one project must not follow the chat into another project.
#[test]
fn workspace_resume_drops_source_directory_grants() -> Result<()> {
    let source = tempfile::tempdir()?;
    let destination = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let grant = tempfile::tempdir()?;
    let initial = request(source.path(), data.path());
    grant_directory(&initial, grant.path())?;
    let live = open(initial, 100)?;
    assert_eq!(live.snapshot()?.session.access.writable_directory.len(), 1);
    let mut resume = request(destination.path(), data.path());
    resume.session_id = Some(live.snapshot()?.session.id);
    resume.new_session_name = None;
    drop(live);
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

    let history = HistoryStore::read_only(data.path())?;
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
    let mut request = initialize_request(workspace, data, "source-client");
    request.model = "mock-model".into();
    request.effort = "low".into();
    request.provider.command = vec!["mock".into()];
    request.goal_max_turns = 20;
    request
}

/// Open the session at the supplied timestamp.
fn open(request: InitializeRequest, now: i64) -> Result<Session> {
    initialize_with_clock(request, Box::new(FixedClock(now)))
}
