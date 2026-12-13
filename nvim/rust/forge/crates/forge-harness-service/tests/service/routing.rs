use super::{Client, initialize, response_for, service};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::time::Duration;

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

/// Listing providers and selecting one must leave session initialization to the caller.
#[tokio::test]
async fn provider_selection_survives_initialization_and_a_rejected_update() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let catalog = client
        .call(None, "provider.registry.list", json!({}))
        .await?;
    let provider = host.sessions.providers.default_id();
    assert_eq!(catalog["default_provider"], json!(provider));
    assert_eq!(
        catalog["providers"],
        json!(host.sessions.providers.descriptors())
    );
    assert!(!host.sessions.initialized().await);
    let select = "settings.provider.set";
    let selected = client
        .call(
            None,
            select,
            json!({
                "data_root":fixture.path().join("data"), "provider":provider
            }),
        )
        .await?;
    assert_eq!(selected, json!({"provider":provider}));
    assert!(!host.sessions.initialized().await);
    let initialized = host.initialize_services(2, initialize(&fixture)?).await?;
    assert!(initialized.error().is_none(), "{:?}", initialized.error());
    assert!(
        client
            .request(None, select, json!({"provider":"missing-provider"}))
            .await
            .is_err()
    );
    assert_eq!(
        client
            .call(None, "settings.provider.get", json!({}))
            .await?,
        selected
    );
    host.sessions.shutdown(Duration::from_secs(2)).await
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
async fn prompt_recall_and_renaming_stay_available_during_execution() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let id = &test.session;
    let hold = client.hold_turn(id).await?;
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
    let state = client.state(id).await?;
    assert_eq!(state["session"]["name"], "active rename");
    assert_eq!(state["prompt_recall"], true);
    assert!(state.get("prompt_history").is_none());
    client.release(id, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn session_queries_complete_during_a_running_turn() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let id = &test.session;
    let options = initialize(&test.state)?;
    let inactive = forge_harness::broker::prepare_new_session(
        forge_test::provider::catalog(),
        std::path::Path::new(&options.data_root),
        &options.client_id,
        "mock",
        false,
        id,
        &json!({"name":"inactive deletion target"}),
        0,
    )?;
    let hold = client.hold_turn(id).await?;
    let session = Some(id.as_str());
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
    client.release(id, &hold).await?;
    test.shutdown().await
}

/// Authorize and answer the real provider callback only for its owning session and request.
#[tokio::test]
async fn lsp_callbacks_enforce_session_and_request_ownership() -> Result<()> {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    use forge_test::provider::{MockProvider, call_tool, held_provider};

    let providers = MockProvider::default();
    let (native, mut turns) = held_provider(super::descriptor());
    providers.session(super::with_models(native)?);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let source = "pub fn callback_source() {}\n";
    let path = test.state.path().join("source.rs");
    std::fs::write(&path, source)?;
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"lsp_tools":true}),
        )
        .await?;
    let prompt = test.submit("Inspect source.rs").await?;
    let turn = turns.recv().await.context("missing LSP turn")?;
    let query = call_tool(
        &turn.request,
        "lsp_context",
        json!({"path":"source.rs","line":1,"column":1}),
    );
    let callback = async {
        let event = test
            .client
            .wait_for_frame(|frame| frame["event"] == "lsp.request")
            .await?;
        let id = event["payload"]["id"]
            .as_str()
            .context("LSP editor identity missing")?;
        let session = Some(test.session.as_str());
        let authorize = "session.active.lsp.authorize";
        let paths = json!({"id":id,"paths":[path]});
        assert!(
            test.client
                .call(Some("unrelated-session"), authorize, paths.clone())
                .await
                .is_err()
        );
        let authorized = test.client.call(session, authorize, paths).await?;
        assert_eq!(authorized[path.to_string_lossy().as_ref()], true);
        let analyzed = test
            .client
            .call(
                session,
                "session.active.lsp.analyze",
                json!({"id":id, "path":path, "source":source}),
            )
            .await?;
        assert!(
            analyzed["declarations"]
                .as_array()
                .context("missing declarations")?
                .iter()
                .any(|declaration| declaration["name"] == "callback_source")
        );
        let reply = json!({"id":id,"result":{"rows":[{"path":path,
            "line":1,"column":8,"text":"pub fn callback_source()","modified":false}],"source":"buffer"}});
        let respond = "session.active.lsp.respond";
        assert_eq!(
            test.client.call(session, respond, reply.clone()).await?["accepted"],
            true
        );
        assert!(test.client.call(session, respond, reply).await.is_err());
        Ok::<_, anyhow::Error>(())
    };
    let (result, ()) = tokio::try_join!(async { Ok::<_, anyhow::Error>(query.await?) }, callback)?;
    assert!(result.to_string().contains("callback_source"), "{result}");
    turn.finish(TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    })?;
    test.settled(&prompt).await?;
    test.shutdown().await
}
