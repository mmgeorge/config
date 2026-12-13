use super::*;
use forge_harness::session::{ProviderForkState, SessionPurpose, WriteScope};
use forge_test::provider::step;

async fn history(client: &mut Client, session: &str) -> Result<Vec<Value>> {
    client.provider(session).history().await?["checkpoints"]
        .as_array()
        .cloned()
        .context("history checkpoints missing")
}

async fn fork(
    client: &mut Client,
    store: &SqliteStore,
    source: &str,
    mut params: Value,
) -> Result<String> {
    params["session_id"] = json!(source);
    let response = client.call(Some(source), "session.fork", params).await?;
    let child = response["session"]["id"]
        .as_str()
        .context("missing child")?;
    loop {
        match store
            .load_session(child)?
            .context("missing saved child")?
            .provider_fork_state
        {
            ProviderForkState::Ready => return Ok(child.to_owned()),
            ProviderForkState::Preparing { .. } => tokio::task::yield_now().await,
            state => anyhow::bail!("failed to copy checkpoint: {state:?}"),
        }
    }
}

#[tokio::test]
async fn nested_fork_uses_inherited_checkpoint_until_its_own_turn_finishes() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .submit(&test.session, "first", "Remember the word harbor")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let completed = history(&mut test.client, &test.session).await?;
    assert_eq!(completed.len(), 1);
    let hold = test.client.hold_turn(&test.session).await?;
    let branch = fork(&mut test.client, &test.store, &test.session, json!({})).await?;
    test.client.release(&test.session, &hold).await?;
    settled(&test.store, &test.session, 2).await?;
    assert_eq!(history(&mut test.client, &branch).await?, completed);
    let held = test.client.hold_turn(&branch).await?;
    let nested = fork(&mut test.client, &test.store, &branch, json!({})).await?;
    assert_eq!(history(&mut test.client, &nested).await?, completed);
    test.client.release(&branch, &held).await?;
    settled(&test.store, &branch, 1).await?;
    let latest = fork(&mut test.client, &test.store, &branch, json!({})).await?;
    let options = test
        .client
        .call(Some(&latest), "session.fork.turn.list", json!({}))
        .await?;
    assert_eq!(options.as_array().unwrap().len(), 2);
    assert_eq!(options[0]["prompt"], "Remember the word harbor");
    assert_eq!(options[1]["prompt"], "Hold the turn");
    assert_eq!(
        history(&mut test.client, &latest).await?,
        history(&mut test.client, &branch).await?
    );
    test.client
        .call(
            Some(&latest),
            "session.delete",
            json!({"session_id":test.session}),
        )
        .await?;
    let retained = fork(
        &mut test.client,
        &test.store,
        &latest,
        json!({
            "exchange_id":options[0]["id"], "turn_id":options[0]["turn_id"]
        }),
    )
    .await?;
    assert_eq!(history(&mut test.client, &retained).await?, completed);
    test.shutdown().await
}

#[tokio::test]
async fn selected_fork_prefix_survives_undo_and_limits_future_choices() -> Result<()> {
    let mut test = Test::new().await?;
    for (index, prompt) in ["First", "Second", "Excluded"].into_iter().enumerate() {
        test.client.submit(&test.session, prompt, prompt).await?;
        settled(&test.store, &test.session, index + 1).await?;
    }
    let expected = history(&mut test.client, &test.session).await?;
    let branch = fork(&mut test.client, &test.store, &test.session, json!({})).await?;
    let options = test
        .client
        .call(Some(&branch), "session.fork.turn.list", json!({}))
        .await?;
    assert_eq!(options.as_array().unwrap().len(), 3);
    test.client.call(Some(&test.session), "session.active.command.apply", json!({
        "operation_id":"undo-source","action":"undo","rollback":{
            "scope":"conversation","exchange_id":options[1]["id"],"latest_exchange_id":options[2]["id"]
        }
    })).await?;
    assert_eq!(
        history(&mut test.client, &test.session).await?,
        expected[..1]
    );
    let nested = fork(
        &mut test.client,
        &test.store,
        &branch,
        json!({
            "exchange_id":options[1]["id"],"turn_id":options[1]["turn_id"]
        }),
    )
    .await?;
    assert_eq!(history(&mut test.client, &nested).await?, expected[..2]);
    let listed = test
        .client
        .call(Some(&nested), "session.fork.turn.list", json!({}))
        .await?;
    assert_eq!(
        listed.as_array().unwrap(),
        &options.as_array().unwrap()[..2]
    );
    for (exchange, turn, error) in [(2, 2, "outside session"), (0, 1, "visible history")] {
        let refusal = test.client.call(Some(&nested), "session.fork", json!({
            "session_id":nested, "exchange_id":options[exchange]["id"], "turn_id":options[turn]["turn_id"]
        })).await.unwrap_err();
        assert!(format!("{refusal:#}").contains(error), "{refusal:#}");
    }
    test.shutdown().await
}

fn discussion(root: &tempfile::TempDir) -> Value {
    json!({
        "fork_session_id": "ad47f254-77da-4fce-b629-c9f89ad8b859",
        "source_label": "Standalone discussion",
        "reservation": {
            "scope": {"kind": "status", "workspace": root.path(), "base": "base"},
            "anchor": {"kind": "status", "path": "source.txt", "fingerprint": "raw:new:0", "line_range": [12, 14]},
            "opening_input_id": "standalone-opening"
        }
    })
}

#[tokio::test]
async fn standalone_discussion_reuses_the_read_only_reservation() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let host = service();
    host.initialize_services(1, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    let opening = discussion(&root);
    let id = opening["fork_session_id"].as_str().unwrap();
    for _ in 0..2 {
        let response = client.call(None, "thread.open", opening.clone()).await?;
        assert_eq!(response["fork_session_id"], id);
    }
    #[expect(
        clippy::disallowed_methods,
        reason = "inspect the saved access policy before resuming"
    )]
    let store = SqliteStore::read_only(&root.path().join("data"))?;
    let saved = store.load_session(id)?.context("discussion not saved")?;
    assert_eq!(saved.access.write_access, WriteScope::Off);
    assert_eq!(saved.purpose, SessionPurpose::InlineDiscussion);
    let mut conflicting = opening.clone();
    conflicting["reservation"]["opening_input_id"] = json!("different-opening");
    let refusal = client
        .call(None, "thread.open", conflicting)
        .await
        .unwrap_err();
    assert!(
        format!("{refusal:#}").contains("conflicts with the existing"),
        "{refusal:#}"
    );
    client
        .submit(id, "standalone-opening", "Explain the changed line.")
        .await?;
    settled(&store, id, 1).await?;
    let listed = client
        .call(None, "thread.list", opening["reservation"]["scope"].clone())
        .await?;
    assert_eq!(listed[0]["fork_session_id"], id);
    forge_test_support::protocol::assert_matches_recording("standalone-thread-link.json", &listed);
    client
        .call(
            Some(id),
            "session.active.permission.set",
            json!({"operation_id":"enable-discussion-writes",
        "change":{"kind":"enable_workspace_writes"}}),
        )
        .await?;
    let writable = store
        .load_session(id)?
        .context("discussion missing after permission change")?;
    assert_eq!(writable.access.write_access, WriteScope::Workspace);
    assert_eq!(writable.approval_mode, saved.approval_mode);
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    let reopened = service();
    reopened.initialize_services(1, initialize(&root)?).await?;
    let resumed = Client::new(&reopened)
        .call(Some(id), "session.resume", json!({"session_id":id}))
        .await?;
    assert_eq!(resumed["session"]["access"]["write_access"], "workspace");
    reopened.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn inline_discussion_reuses_committed_history_and_links_queued_changes() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .submit(&test.session, "first", "Remember the word harbor")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let opening = discussion(&test.state);
    let id = opening["fork_session_id"].as_str().unwrap();
    for _ in 0..2 {
        let response = test
            .client
            .call(Some(&test.session), "thread.open", opening.clone())
            .await?;
        assert_eq!(response["fork_session_id"], id);
    }
    assert_eq!(
        history(&mut test.client, id).await?,
        history(&mut test.client, &test.session).await?
    );
    test.client.call(Some(id), "session.active.input.apply", json!({
        "id":"discussion-submit", "control_revision":0, "action":{"kind":"submit","message":{
            "id":"standalone-opening","text":"Explain this change.\n\nSource context\n+example",
            "authored":{"text":"Explain this change.","attachments":[]}, "intent":"auto","attachments":[]
        }}
    })).await?;
    settled(&test.store, id, 1).await?;
    let followup = test.client.hold_turn(id).await?;
    let rows = test
        .client
        .call(Some(id), "thread.exchange.list", json!({}))
        .await?;
    assert_eq!(rows[0]["prompt"], "Explain this change.");
    assert!(rows[0]["opening_context"].is_null());
    assert_eq!(rows[1]["active_state"], "running");
    let status = test
        .client
        .call(
            Some(id),
            "thread.status.get",
            json!({"width":forge_buffer::width::WidthProfile::default()}),
        )
        .await?;
    assert_eq!(status["exchange_id"], rows[1]["exchange_id"]);
    let context = test
        .client
        .call(
            Some(id),
            "thread.exchange.list",
            json!({"include_handoff":true}),
        )
        .await?;
    assert_eq!(context[0]["opening_context"], "+example");
    test.client.release(id, &followup).await?;
    settled(&test.store, id, 2).await?;
    let scope = opening["reservation"]["scope"].clone();
    test.client.call(Some(&test.session), "session.active.input.apply", json!({
        "id":"change-submit", "control_revision":0, "target":{"owner":"status_diff","action":"request_changes","context":{
            "location":"source.txt","excerpt":["+example"],
            "thread":[{"request":"Explain this change.","replies":["Explanation"]}],
            "source":{"workspace":test.state.path(),"base":"base","path":"source.txt","fingerprint":"raw:new:0","discussion_session_id":id}
        }},
        "action":{"kind":"submit","message":{
            "id":"status-change","text":"Make the change.","intent":"queue","attachments":[],
            "authored":{"text":"Make the change.","attachments":[]}
        }}
    })).await?;
    let queued = test
        .client
        .call(None, "status.change.list", scope.clone())
        .await?;
    assert_eq!(queued[0]["input_id"], "status-change");
    assert!(queued[0]["exchange_id"].is_null());
    test.client.release(&test.session, &hold).await?;
    settled(&test.store, &test.session, 3).await?;
    let link = test.client.call(None, "status.change.list", scope).await?;
    assert_eq!(link.as_array().unwrap().len(), 1);
    assert_eq!(link[0]["source"]["discussion_session_id"], id);
    let timeline = test
        .client
        .call(
            Some(&test.session),
            "session.transcript.get",
            json!({"focus":{
                "exchange_id":link[0]["exchange_id"], "stream_id":link[0]["stream_id"]
            }}),
        )
        .await?;
    assert!(timeline["focus_block"].is_string(), "{timeline}");
    test.shutdown().await
}

#[tokio::test]
async fn failed_discussion_fork_reports_an_unavailable_native_checkpoint() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .submit(&test.session, "first", "Remember this")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let hold = test.client.hold_turn(&test.session).await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "seed a saved checkpoint unavailable to the mock provider"
    )]
    let database =
        forge_harness_storage::database::HistoryConnection::open(&test.state.path().join("data"))?;
    assert_eq!(
        database.execute(
            "UPDATE turn SET provider_boundary_id = 'missing-native-checkpoint'
         WHERE provider_boundary_id IS NOT NULL AND exchange_id IN
             (SELECT id FROM exchange WHERE session_id = ?1)",
            [&test.session],
        )?,
        1
    );
    let open = discussion(&test.state);
    let id = open["fork_session_id"].as_str().unwrap();
    let failure = test
        .client
        .call(Some(&test.session), "thread.open", open.clone())
        .await
        .unwrap_err();
    let saved = test
        .store
        .load_session(id)?
        .context("failed fork was not saved")?;
    let ProviderForkState::Failed { message, .. } = saved.provider_fork_state else {
        anyhow::bail!("native failure was not stored: {failure:#}");
    };
    assert!(format!("{failure:#}").contains(&message), "{failure:#}");
    assert!(saved.provider_session_id.is_none());
    test.client.release(&test.session, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn aside_keeps_origin_and_can_steer_its_active_turn() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .submit(&test.session, "first", "Remember this")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let aside = fork(
        &mut test.client,
        &test.store,
        &test.session,
        json!({"aside":true}),
    )
    .await?;
    let nested = fork(&mut test.client, &test.store, &aside, json!({})).await?;
    let saved = test
        .store
        .load_session(&nested)?
        .context("missing nested aside")?;
    assert_eq!(saved.aside.context("lost origin")?.session_id, test.session);
    let hold = test.client.hold_turn(&test.session).await?;
    let running = test.store.list_exchange(&test.session)?[1].id.clone();
    test.client
        .provider(&aside)
        .turn([
            step::tool(
                "harness_session_exchange",
                json!({"session_id":test.session,"exchange_id":running}),
            ),
            step::tool(
                "origin_message",
                json!({"message":"Check the cache.","delivery":"steer"}),
            ),
            step::tool(
                "origin_message",
                json!({"message":"Use the settled cache key."}),
            ),
        ])
        .await?;
    test.client
        .submit(&aside, "report-back", "Tell the origin what you found")
        .await?;
    let exchanges = settled(&test.store, &aside, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let queue = test.client.state(&test.session).await?["input"]["messages"].clone();
    assert!(
        queue.as_array().unwrap().iter().any(|m| m["text"]
            .as_str()
            .is_some_and(|text| text.ends_with("Use the settled cache key."))),
        "{queue}"
    );
    test.client
        .submit(&test.session, "next-steer", "Check the index.")
        .await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "verify the two steering receipts committed to the held exchange"
    )]
    let db = forge_harness_storage::database::HistoryConnection::read_only(
        &test.state.path().join("data"),
    )?;
    loop {
        let accepted: usize = db.query_row(
            "SELECT count(*) FROM steer WHERE session_id = ?1 AND exchange_id = ?2",
            (&test.session, &running),
            |row| row.get(0),
        )?;
        if accepted == 2 {
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.release(&test.session, &hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 3).await?[1].turn.len(),
        1
    );
    test.shutdown().await
}
