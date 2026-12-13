use super::{Client, initialize, response_for, service};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::time::Duration;

/// A session that `session.new` created is listed, as loaded, by the next listing.
#[tokio::test]
async fn session_list_includes_a_session_new_created() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let opened = host.open_session(1, initialize(&fixture)?).await?;
    let source = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("session identity missing")?
        .to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    host.dispatch(
        Some(source.clone()),
        Request {
            id: 2,
            method: "session.new".into(),
            params: json!({"source_session_id": source}),
        },
        &sink,
    )
    .await?;
    let created = response_for(&mut output, 2).await?;
    let created_id = created["result"]["session"]["id"]
        .as_str()
        .with_context(|| format!("created session missing: {created}"))?
        .to_owned();
    for (request_id, scope) in [(3, "repo"), (4, "all")] {
        host.dispatch(
            None,
            Request {
                id: request_id,
                method: "session.list".into(),
                params: json!({"scope": scope, "workspace": fixture.path()}),
            },
            &sink,
        )
        .await?;
        let response = response_for(&mut output, request_id).await?;
        let entries = response["result"]
            .as_array()
            .with_context(|| format!("session list missing: {response}"))?;
        let created_entry = entries
            .iter()
            .find(|entry| entry["id"] == created_id)
            .with_context(|| format!("new session missing from the {scope} list: {response}"))?;
        assert_eq!(created_entry["active"], true);
    }
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Read saved projections and reports after reopening only workspace services.
#[tokio::test]
async fn saved_history_does_not_require_an_open_conversation() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let opened = host.open_session(1, initialize(&fixture)?).await?;
    let id = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("missing session ID")?
        .to_owned();
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    let reader = service();
    let initialized = reader.initialize_services(2, initialize(&fixture)?).await?;
    assert!(initialized.error().is_none(), "{:?}", initialized.error());
    let (sink, mut output) = forge_protocol::outbound::channel();
    reader
        .dispatch(
            None,
            Request {
                id: 3,
                method: "session.preview".into(),
                params: json!({"session_id":id}),
            },
            &sink,
        )
        .await?;
    let preview = response_for(&mut output, 3).await?;
    serde_json::from_value::<forge_buffer::patch::BufferSnapshot>(preview["result"].clone())?;
    reader
        .dispatch(
            Some(id.clone()),
            Request {
                id: 4,
                method: "session.transcript.get".into(),
                params: json!({}),
            },
            &sink,
        )
        .await?;
    let transcript = response_for(&mut output, 4).await?;
    assert_eq!(transcript["result"]["session"]["id"], id, "{transcript}");
    reader
        .dispatch(
            Some(id.clone()),
            Request {
                id: 5,
                method: "session.usage.breakdown.get".into(),
                params: json!({"view":"overview"}),
            },
            &sink,
        )
        .await?;
    let usage = response_for(&mut output, 5).await?;
    assert_eq!(usage["result"]["total"]["name"], "Total", "{usage}");
    assert_eq!(usage["result"]["notices"], json!([]));
    reader
        .dispatch(
            Some(id),
            Request {
                id: 6,
                method: "session.performance.get".into(),
                params: json!({}),
            },
            &sink,
        )
        .await?;
    let performance = response_for(&mut output, 6).await?;
    assert!(performance["result"].is_array(), "{performance}");
    reader.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// Resolve the catalog before initializing or selecting a conversation.
#[tokio::test]
async fn registry_does_not_initialize_owners() -> Result<()> {
    let host = service();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let request = Request {
        id: 1,
        method: "provider.registry.list".into(),
        params: json!({}),
    };
    host.dispatch(None, request, &sink).await?;
    let response = response_for(&mut output, 1).await?;
    assert_eq!(
        response["result"],
        json!({
            "default_provider": host.sessions.providers.default_id(),
            "providers": host.sessions.providers.descriptors(),
        })
    );
    assert!(!host.sessions.initialized().await);
    Ok(())
}

/// Explicit-root preferences and initialized services share one selection and response format.
#[tokio::test]
async fn provider_selection_survives_initialization_and_a_rejected_update() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let provider = host.sessions.providers.default_id();
    let (sink, mut output) = forge_protocol::outbound::channel();
    host.dispatch(
        None,
        Request {
            id: 1,
            method: "settings.provider.set".into(),
            params: json!({"data_root":fixture.path().join("data"),"provider":provider}),
        },
        &sink,
    )
    .await?;
    let selected = json!({"provider":provider});
    assert_eq!(response_for(&mut output, 1).await?["result"], selected);
    assert!(!host.sessions.initialized().await);
    let initialized = host.initialize_services(2, initialize(&fixture)?).await?;
    assert!(initialized.error().is_none(), "{:?}", initialized.error());
    let rejected = host
        .dispatch(
            None,
            Request {
                id: 3,
                method: "settings.provider.set".into(),
                params: json!({"provider":"missing-provider"}),
            },
            &sink,
        )
        .await;
    assert!(rejected.is_err());
    host.dispatch(
        None,
        Request {
            id: 4,
            method: "settings.provider.get".into(),
            params: json!({}),
        },
        &sink,
    )
    .await?;
    assert_eq!(response_for(&mut output, 4).await?["result"], selected);
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// Retain typed answers through normalization and transport admission.
#[tokio::test]
async fn batch_is_prepared_before_owner_lookup() -> Result<()> {
    let host = service();
    let params = json!({"operation_id":"dismiss-questions", "answers":[
        {"question_id":"question-1","revision":1,"action":{"kind":"dismiss"}}
    ]});
    let mut request = Request {
        id: 2,
        method: "session.active.question.answer_batch".into(),
        params: params.clone(),
    };
    assert!(host.normalize_request(None, &mut request).await?.is_some());
    assert_eq!(request.method, "session.active.question.answer");
    assert_eq!(request.params["batch"], params);
    assert!(host.prepare_owner(None, &request).await.is_err());
    Ok(())
}

/// Preserve the transport receipt identity on repeated normalization of an alias.
#[tokio::test]
async fn task_alias_reuses_the_command_identity() -> Result<()> {
    let host = service();
    let mut request = Request {
        id: 7,
        method: "session.active.goal.pause".into(),
        params: json!({"_command":{"id":"pause-task"}}),
    };
    assert!(host.normalize_request(None, &mut request).await?.is_none());
    assert_eq!(request.method, "session.active.command.apply");
    assert_eq!(request.params["operation_id"], "pause-task");
    assert_eq!(request.params["action"], "pause");
    let normalized = request.params.clone();
    host.normalize_request(None, &mut request).await?;
    assert_eq!(request.params, normalized);
    assert_eq!(request.params["_command"]["id"], "pause-task");
    Ok(())
}

/// Queries and edits to other sessions must still complete while the provider holds a turn.
#[tokio::test]
async fn session_queries_complete_during_a_running_turn() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, _store) = client.open_session(&fixture).await?;
    let options = initialize(&fixture)?;
    let inactive = forge_harness::broker::prepare_new_session(
        forge_provider_fixtures::catalog(),
        std::path::Path::new(&options.data_root),
        &options.client_id,
        "mock",
        false,
        &id,
        &json!({"name":"inactive deletion target"}),
        0,
    )?;
    let hold = client.hold_turn(&id).await?;
    let session = Some(id.as_str());
    client
        .call(
            session,
            "session.active.prompt.history.record",
            json!({"text":"recorded during execution"}),
        )
        .await?;
    let recall = client
        .call(session, "session.prompt.history.recall", json!({}))
        .await?;
    assert_eq!(
        recall["entry"]["draft"],
        json!({"text":"recorded during execution","attachments":[]})
    );
    client
        .call(
            session,
            "session.active.rename",
            json!({"session_id":id,"name":"active rename"}),
        )
        .await?;
    let state = client
        .call(session, "session.active.state.get", json!({}))
        .await?;
    assert_eq!(state["session"]["name"], "active rename");
    assert_eq!(state["prompt_recall"], true);
    assert!(state.get("prompt_history").is_none());
    for (method, params) in [
        ("session.delete", json!({"session_id":inactive.id})),
        ("session.plan.list", json!({})),
        ("session.active.task.get", json!({})),
        ("session.exchange.list", json!({})),
        ("session.list", json!({"scope":"all"})),
        ("session.preview", json!({"session_id":id})),
        ("permissions.document.open", json!({})),
    ] {
        client.call(session, method, params).await?;
    }
    let other = client.call(session, "session.new", json!({})).await?;
    assert_ne!(
        other["session"]["id"]
            .as_str()
            .context("new session missing")?,
        id
    );
    client
        .mock(&id, json!({"operation":"release","id":hold["id"]}))
        .await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}
