use super::{Client, initialize, response_for, service};
use anyhow::{Context, Result};
use forge_harness::{broker::prepare_new_session, session::SessionStore, storage::SqliteStore};
use forge_protocol::message::Request;
use serde_json::json;
use std::time::Duration;

/// Database validation failures reach the initialization response with their concrete cause.
#[tokio::test]
async fn initialization_reports_incomplete_current_schema() -> Result<()> {
    let root = tempfile::tempdir()?;
    let settings = initialize(&root)?;
    let data_root = std::path::Path::new(&settings.data_root);
    std::fs::create_dir_all(data_root)?;
    #[expect(
        clippy::disallowed_methods,
        reason = "build a disposable incomplete schema before the service admits its history writer"
    )]
    let database = forge_harness_storage::database::HistoryConnection::open(data_root)?;
    database.execute_batch("DROP TABLE pending_messages")?;
    drop(database);

    let service = service();
    let response = service.open_session(60, settings).await?;
    let error = response
        .error()
        .context("initialization must reject incomplete schema")?;
    assert_eq!(error.code, "initialize_failed");
    assert!(
        error
            .message
            .contains("Required table pending_messages is missing"),
        "{}",
        error.message
    );
    Ok(())
}

/// Validate exact creation settings without changing the source or workspace defaults.
#[tokio::test]
async fn session_new_validates_session_local_model() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let options = initialize(&fixture)?;
    let data_root = std::path::Path::new(&options.data_root);
    let opened = host.open_session(1, options.clone()).await?;
    let source = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("session identity missing")?
        .to_owned();
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the service's durable writes from an independent read-only history connection"
    )]
    let store = SqliteStore::read_only(data_root)?;
    let before = store.load_session(&source)?.context("source missing")?;
    let preferences = serde_json::to_value(store.load_preference(&before.workspace, "mock")?)?;
    let count = store.list_session(None)?.len();
    let mut client = Client::new(&host);
    for (params, message) in [
        (json!({"model": "missing"}), "does not offer model"),
        (
            json!({"model": "mock-alternate", "reasoning_effort": "HIGH"}),
            "does not offer reasoning effort",
        ),
        (
            json!({"reasoning_effort": "high"}),
            "reasoning_effort requires a model",
        ),
    ] {
        let error = client
            .request(Some(&source), "session.new", params)
            .await
            .expect_err("invalid selection should reject creation");
        assert!(format!("{error:#}").contains(message), "{error:#}");
    }
    assert_eq!(store.list_session(None)?.len(), count);

    let mut created = Vec::new();
    for (params, model, effort) in [
        (
            json!({"model": "mock-alternate", "reasoning_effort": "high", "wait_for_provider": true}),
            "mock-alternate",
            "high",
        ),
        (
            json!({"model": "mock-alternate"}),
            "mock-alternate",
            "default",
        ),
        (
            json!({"source_session_id": source}),
            before.model.as_str(),
            before.effort.as_str(),
        ),
    ] {
        let response = client.call(Some(&source), "session.new", params).await?;
        let session = &response["session"];
        assert_eq!(session["model"], model, "{response}");
        assert_eq!(session["effort"], effort, "{response}");
        let id = session["id"].as_str().context("new session ID missing")?;
        let saved = store.load_session(id)?.context("new session missing")?;
        assert_eq!(saved.model, model);
        assert_eq!(saved.effort, effort);
        created.push(id.to_owned());
    }
    for scope in ["repo", "all"] {
        let listed = client
            .call(
                None,
                "session.list",
                json!({"scope":scope,"workspace":fixture.path()}),
            )
            .await?;
        let entries = listed.as_array().context("session list missing")?;
        for id in &created {
            assert!(
                entries
                    .iter()
                    .any(|entry| entry["id"] == *id && entry["active"] == true),
                "missing active session {id} in {scope}"
            );
        }
    }
    assert_eq!(
        serde_json::to_value(store.load_preference(&before.workspace, "mock")?)?,
        preferences
    );
    let after = store.load_session(&source)?.context("source missing")?;
    assert_eq!(after.model, before.model);
    assert_eq!(after.effort, before.effort);
    drop(store);
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Distinguish loaded sessions from saved history without treating a preview as activation.
#[tokio::test]
async fn session_list_reports_live_ownership() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let options = initialize(&fixture)?;
    let data_root = std::path::Path::new(&options.data_root);
    let opened = host.open_session(1, options.clone()).await?;
    let source = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("session identity missing")?
        .to_owned();
    let saved = prepare_new_session(
        forge_provider_fixtures::catalog(),
        data_root,
        &options.client_id,
        "mock",
        false,
        &source,
        &json!({"name":"saved history"}),
        0,
    )?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    for (request_id, method, params, saved_active) in [
        (2, "session.list", json!({"scope":"all"}), false),
        (3, "session.preview", json!({"session_id":saved.id}), false),
        (4, "session.list", json!({"scope":"all"}), false),
        (
            5,
            "session.pin.set",
            json!({"session_id": saved.id, "pinned": true}),
            false,
        ),
        (
            6,
            "session.archive.set",
            json!({"session_id": saved.id, "archived": true}),
            false,
        ),
        (7, "session.resume", json!({"session_id":saved.id}), true),
        (8, "session.list", json!({"scope":"all"}), true),
    ] {
        Box::pin(host.dispatch(
            (method == "session.resume").then(|| source.clone()),
            Request {
                id: request_id,
                method: method.into(),
                params,
            },
            &sink,
        ))
        .await?;
        let response = response_for(&mut output, request_id).await?;
        assert!(response.get("error").is_none(), "{response}");
        if method == "session.list" {
            let entries = response["result"]
                .as_array()
                .context("session list missing")?;
            let source_entry = entries
                .iter()
                .find(|entry| entry["id"] == source)
                .context("source missing")?;
            let saved_entry = entries
                .iter()
                .find(|entry| entry["id"] == saved.id)
                .context("saved session missing")?;
            assert_eq!(source_entry["active"], true);
            assert_eq!(saved_entry["active"], saved_active);
            assert_eq!(saved_entry["pinned"], request_id == 8);
            assert_eq!(saved_entry["archived"], request_id == 8);
            assert_eq!(saved_entry["has_conversation"], false);
        } else if method == "session.pin.set" {
            assert_eq!(response["result"]["pinned"], true);
        } else if method == "session.archive.set" {
            assert_eq!(response["result"]["archived"], true);
        }
    }
    host.sessions.shutdown(Duration::from_secs(5)).await?;

    let restarted = service();
    let mut options = initialize(&fixture)?;
    options.session_id = Some(source.clone());
    restarted.open_session(9, options).await?;
    Box::pin(restarted.dispatch(
        Some(source),
        Request {
            id: 10,
            method: "session.list".into(),
            params: json!({"scope":"all"}),
        },
        &sink,
    ))
    .await?;
    let response = response_for(&mut output, 10).await?;
    let entries = response["result"]
        .as_array()
        .context("session list missing after restart")?;
    let saved_entry = entries
        .iter()
        .find(|entry| entry["id"] == saved.id)
        .context("saved history missing after restart")?;
    assert_eq!(
        saved_entry["active"], false,
        "live ownership must not be persisted"
    );
    assert_eq!(saved_entry["pinned"], true, "pins survive a host restart");
    assert_eq!(
        saved_entry["archived"], true,
        "archives survive a host restart"
    );
    restarted.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// The storage-reset notice reaches exactly one Harness session start: services-only
/// initialization leaves it pending, the first session start reports it, and a restarted host
/// finds none.
#[tokio::test]
async fn reset_notice_is_reported_by_one_session_start() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let data_root = fixture.path().join("data");
    forge_harness_storage::layout::prepare(&data_root)?;
    let pending = data_root.join("reset-notice.txt");
    std::fs::write(&pending, "Forge reset the old Harness storage layout.")?;

    let first = service();
    let services = first.initialize_services(1, initialize(&fixture)?).await?;
    let services = services
        .result()
        .context("services initialization failed")?;
    assert!(services.get("storage_notice").is_none(), "{services}");
    assert!(
        pending.exists(),
        "services-only startup consumed the notice"
    );
    let opened = first.open_session(2, initialize(&fixture)?).await?;
    let opened = opened.result().context("first session start failed")?;
    assert_eq!(
        opened["storage_notice"],
        "Forge reset the old Harness storage layout."
    );
    let session_id = opened["session"]["id"]
        .as_str()
        .context("session id missing")?
        .to_owned();
    first.sessions.shutdown(Duration::from_secs(5)).await?;

    let restarted = service();
    let mut options = initialize(&fixture)?;
    options.session_id = Some(session_id);
    let reopened = restarted.open_session(3, options).await?;
    let reopened = reopened.result().context("second session start failed")?;
    assert!(
        reopened.get("storage_notice").is_none(),
        "the reset notice was reported again: {}",
        reopened["storage_notice"]
    );
    assert!(!pending.exists());
    restarted.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
