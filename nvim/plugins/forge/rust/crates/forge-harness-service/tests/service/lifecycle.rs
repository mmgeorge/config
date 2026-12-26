use super::{Client, initialize, service};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::session::{
    ArchiveSession, ListSessions, NewSessionRequest, PinSession, ResumeSession, SessionListEntry,
    SessionScope, SessionSnapshot,
};
use forge_test::SessionFixture;
use forge_test::protocol::session::{SessionPreviewRequest, all_sessions};
use std::time::Duration;

/// Database validation failures reach the initialization response with their concrete cause.
#[tokio::test]
async fn initialization_reports_incomplete_current_schema() -> Result<()> {
    let root = tempfile::tempdir()?;
    let settings = initialize(&root)?;
    forge_test::storage::seed::incomplete_history(&root)?;

    let service = service();
    let response = forge_test::open_session(&service, settings).await?;
    let error = response
        .error()
        .context("initialization must reject incomplete schema")?;
    assert_eq!(error.code, "initialize_failed");
    assert!(
        error
            .message
            .contains("Required table command_receipt is missing"),
        "{}",
        error.message
    );
    Ok(())
}

/// Validate exact creation settings without changing the source or workspace defaults.
#[tokio::test]
async fn invalid_model_selection_creates_no_session() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let count = test.store.list_session(None)?.len();
    for (model, effort, message) in [
        (Some("missing"), None, "does not offer model"),
        (
            Some("mock-alternate"),
            Some("HIGH"),
            "does not offer reasoning effort",
        ),
        (None, Some("high"), "reasoning_effort requires a model"),
    ] {
        let params = NewSessionRequest {
            model: model.map(str::to_owned),
            reasoning_effort: effort.map(str::to_owned),
            ..NewSessionRequest::default()
        };
        let error = test
            .client
            .rpc(Some(&test.session), params)
            .await
            .expect_err("invalid selection should reject creation");
        assert!(format!("{error:#}").contains(message), "{error:#}");
    }
    assert_eq!(test.store.list_session(None)?.len(), count);
    test.shutdown().await
}

#[tokio::test]
async fn selecting_a_model_only_changes_the_new_session() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let source = &test.session;
    let configured = forge_test::protocol::settings::ConfigureSession::default()
        .model("mock-model")
        .effort("low");
    test.client.rpc(Some(source), configured).await?;
    let store = &test.store;
    let before = store.load_session(source)?.context("source missing")?;
    let preferences = store.load_preference(&before.workspace, "mock")?;
    for (params, model, effort) in [
        (
            NewSessionRequest {
                model: Some("mock-alternate".into()),
                reasoning_effort: Some("high".into()),
                ..NewSessionRequest::default()
            },
            "mock-alternate",
            "high",
        ),
        (
            NewSessionRequest {
                model: Some("mock-alternate".into()),
                ..NewSessionRequest::default()
            },
            "mock-alternate",
            "medium",
        ),
        (
            NewSessionRequest {
                model: Some("default".into()),
                reasoning_effort: Some("default".into()),
                ..NewSessionRequest::default()
            },
            "mock-model",
            "medium",
        ),
        (
            NewSessionRequest {
                source_session_id: Some(source.clone()),
                ..NewSessionRequest::default()
            },
            before.model.as_str(),
            before.effort.as_str(),
        ),
    ] {
        let session = test.client.rpc(Some(source), params).await?.session;
        assert_eq!(session.model, model);
        assert_eq!(session.effort, effort);
        let saved = store
            .load_session(&session.id)?
            .context("new session missing")?;
        assert_eq!(saved.model, model);
        assert_eq!(saved.effort, effort);
    }
    assert_eq!(
        store.load_preference(&before.workspace, "mock")?,
        preferences
    );
    let after = store.load_session(source)?.context("source missing")?;
    assert_eq!(after.model, before.model);
    assert_eq!(after.effort, before.effort);
    test.shutdown().await
}

#[tokio::test]
async fn new_sessions_are_active_in_workspace_and_global_lists() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let created = test
        .client
        .rpc(Some(&test.session), NewSessionRequest::default())
        .await?;
    let child = created.session.id.as_str();
    for scope in [SessionScope::Worktree, SessionScope::All] {
        let entries = test
            .client
            .rpc(
                None,
                ListSessions {
                    scope,
                    workspace: Some(test.state.path().to_owned()),
                },
            )
            .await?;
        for id in [test.session.as_str(), child] {
            assert!(
                entries
                    .iter()
                    .any(|entry| entry.listed.session.id == id && entry.active),
                "missing active session {id} in {scope:?}"
            );
        }
    }
    test.shutdown().await
}

/// Distinguish loaded sessions from saved history without treating a preview as activation.
#[tokio::test]
async fn session_list_reports_which_sessions_are_active() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let options = initialize(&fixture)?;
    let opened = forge_test::open_session(&host, options).await?;
    let source = opened
        .decode_result::<SessionSnapshot>()?
        .context("session did not open")?
        .session
        .id;
    let mut client = Client::new(&host);
    let saved = crate::startup::saved_session(&mut client, &source).await?;
    for preview in [false, true] {
        if preview {
            client
                .rpc(None, SessionPreviewRequest::new(&saved.id, 24))
                .await?;
        }
        let entries = client.rpc(None, all_sessions()).await?;
        assert!(entry(&entries, &source)?.active);
        let target = entry(&entries, &saved.id)?;
        assert!(!target.active);
        assert!(!target.listed.has_content);
        assert!(!target.listed.pinned && !target.listed.archived);
    }
    let pinned = client
        .rpc(
            None,
            PinSession {
                session_id: saved.id.clone(),
                pinned: true,
            },
        )
        .await?;
    let archived = client
        .rpc(
            None,
            ArchiveSession {
                session_id: saved.id.clone(),
                archived: true,
            },
        )
        .await?;
    assert!(pinned.pinned && archived.archived);
    client
        .rpc(
            Some(&source),
            ResumeSession {
                session_id: saved.id.clone(),
            },
        )
        .await?;
    let entries = client.rpc(None, all_sessions()).await?;
    assert!(entry(&entries, &source)?.active);
    let target = entry(&entries, &saved.id)?;
    assert!(target.active && target.listed.pinned && target.listed.archived);
    assert!(!target.listed.has_content);
    host.sessions.shutdown(Duration::from_secs(5)).await?;

    let restarted = service();
    let mut options = initialize(&fixture)?;
    options.session_id = Some(source.clone());
    forge_test::open_session(&restarted, options).await?;
    let entries = Client::new(&restarted)
        .rpc(Some(&source), all_sessions())
        .await?;
    let saved_entry = entry(&entries, &saved.id)?;
    assert!(!saved_entry.active, "live ownership must not be persisted");
    assert!(saved_entry.listed.pinned, "pins survive a host restart");
    assert!(
        saved_entry.listed.archived,
        "archives survive a host restart"
    );
    restarted.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

fn entry<'a>(entries: &'a [SessionListEntry], id: &str) -> Result<&'a SessionListEntry> {
    entries
        .iter()
        .find(|entry| entry.listed.session.id == id)
        .context("session missing from picker")
}
