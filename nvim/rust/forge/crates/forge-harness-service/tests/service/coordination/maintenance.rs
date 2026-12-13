use super::*;

#[tokio::test]
async fn antigravity_effort_is_selectable_before_the_first_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let host = service();
    let mut client = Client::new(&host);
    let mut request = super::super::initialize(&root)?;
    request.provider.kind = forge_provider_fixtures::catalog().select("antigravity")?;
    request.model = "mock-model".into();
    let opened = host.open_session(1, request).await?;
    let id = opened.result().context("Antigravity failed to open")?["session"]["id"]
        .as_str()
        .context("missing session")?;
    let configure = "session.active.configure";
    client
        .call(Some(id), configure, json!({"effort":"high"}))
        .await?;
    assert!(
        client
            .call(Some(id), configure, json!({"effort":"xhigh"}))
            .await
            .is_err()
    );
    let state = client
        .call(Some(id), "session.active.state.get", json!({}))
        .await?;
    assert_eq!(state["session"]["effort"], "high");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn automatic_compaction_waits_for_fresh_context_usage() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = client.open_session(&root).await?;
    client
        .call(
            Some(&id),
            "session.active.configure",
            json!({
                "auto_compaction":{"enabled":true,"threshold_tokens":40000}
            }),
        )
        .await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "inspect automatic compaction history between completed prompts"
    )]
    let db =
        forge_harness_storage::database::HistoryConnection::read_only(&root.path().join("data"))?;
    let count = || {
        db.query_row(
            "SELECT count(*) FROM compaction WHERE session_id = ?1 AND manual = 0 AND state = 1",
            [&id],
            |row| row.get::<_, u32>(0),
        )
    };
    let report = forge_provider_api::context::ContextUsage::reported(50_000, 100_000)
        .context("missing usage")?;
    for (index, prompt) in ["first", "no-report", "fresh", "last"]
        .into_iter()
        .enumerate()
    {
        if index % 2 == 0 {
            client
                .mock(
                    &id,
                    json!({"operation":"script","script":{"steps":[
                {"kind":"context_usage","report":report}
            ],"terminal":"completed"}}),
                )
                .await?;
        }
        client.submit(&id, prompt, prompt).await?;
        settled(&store, &id, index + 1).await?;
        if index % 2 == 1 {
            assert_eq!(count()? as usize, index.div_ceil(2));
        }
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}

fn workspace() -> Result<tempfile::TempDir> {
    let root = forge_test_support::git_repository();
    std::fs::create_dir_all(root.path().join(".git/info"))?;
    std::fs::write(
        root.path().join(".git/info/exclude"),
        "/data/\n/.forge.json\n",
    )?;
    Ok(root)
}

#[tokio::test]
async fn failed_goal_keeps_edits_and_includes_paused_context_on_the_next_prompt() -> Result<()> {
    let root = workspace()?;
    let host = service();
    let mut client = Client::new(&host);
    let (sender, mut receiver) = tokio::sync::mpsc::unbounded_channel();
    let _registration =
        forge_provider_fixtures::register(root.path(), move |launch, path, generation| {
            let instance = (forge_provider_mock::REGISTRATION.create)(launch, path, generation)?;
            if let Some(control) = &instance.test_control {
                let _ = sender.send(control.clone());
            }
            Ok(instance)
        });
    let (id, store) = client.open_session(&root).await?;
    let control = receiver.recv().await.context("missing mock controls")?;
    client
        .call(
            Some(&id),
            "session.active.configure",
            json!({"approval_mode":"allow"}),
        )
        .await?;
    let path = root.path().join("failed/deep/write.txt");
    client
        .mock(
            &id,
            json!({"operation":"script","script":{"steps":[
        {"kind":"file_write","path":path,"text":"partially completed"}
    ],"terminal":{"failed":"timeout"}}}),
        )
        .await?;
    client
        .call(
            Some(&id),
            "session.active.goal.set",
            json!({
                "operation_id":"goal","objective":"Ship the paused feature"
            }),
        )
        .await?;
    let failed = settled(&store, &id, 1).await?.remove(0);
    assert_eq!(failed.state(), ExchangeState::Failed);
    assert_eq!(std::fs::read_to_string(path)?, "partially completed");
    let checkpoint = store
        .load_checkpoint(
            failed
                .checkpoint_after
                .as_deref()
                .context("no closing checkpoint")?,
        )?
        .context("missing checkpoint")?;
    assert!(
        checkpoint
            .file
            .iter()
            .any(|file| file.path == "failed/deep/write.txt")
    );
    loop {
        let state = client
            .call(Some(&id), "session.active.state.get", json!({}))
            .await?;
        let status = &state["session"]["active_task"]["status"];
        if status != "running" {
            assert_eq!(status, "paused");
            break;
        }
        tokio::task::yield_now().await;
    }
    client.submit(&id, "next", "What happened?").await?;
    settled(&store, &id, 2).await?;
    let inputs = control.submitted_inputs(&root_thread(&id));
    let context = &inputs
        .last()
        .context("no subsequent message")?
        .message_block;
    assert!(
        context.contains(r#"<task kind="goal" state="paused">"#),
        "{context}"
    );
    assert!(context.contains("Ship the paused feature"));
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn workspace_edits_are_frozen_separately_from_provider_changes() -> Result<()> {
    let root = workspace()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = client.open_session(&root).await?;
    client
        .call(
            Some(&id),
            "session.active.configure",
            json!({"approval_mode":"allow"}),
        )
        .await?;
    let source = root.path().join("seed.txt");
    client
        .mock(
            &id,
            json!({"operation":"script","script":{"steps":[
        {"kind":"file_write","path":source,"text":"provider change\n"},
        {"kind":"barrier","id":"format"}
    ],"terminal":"completed"}}),
        )
        .await?;
    client.submit(&id, "edit", "Edit the seed").await?;
    client
        .mock(&id, json!({"operation":"wait","id":"format"}))
        .await?;
    std::fs::write(&source, "formatted change\n")?;
    std::fs::write(root.path().join("external.txt"), "external change\n")?;
    client
        .mock(&id, json!({"operation":"release","id":"format"}))
        .await?;
    let exchange = settled(&store, &id, 1).await?.remove(0);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let after = exchange
        .checkpoint_after
        .as_ref()
        .context("no final checkpoint")?;
    let checkpoint = store
        .load_checkpoint(after)?
        .context("missing checkpoint")?;
    let files: Vec<_> = checkpoint
        .file
        .iter()
        .map(|entry| entry.path.as_str())
        .collect();
    assert!(
        files.contains(&"seed.txt") && files.contains(&"external.txt"),
        "{files:?}"
    );
    assert_eq!(exchange.tools().count(), 1);
    assert!(!exchange.attributed_matches_checkpoint);
    std::fs::write(&source, "later unrelated workspace\n")?;
    let reopened = store
        .load_checkpoint(after)?
        .context("missing saved checkpoint")?;
    assert_eq!(reopened.file, checkpoint.file);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn unsupported_native_rewind_preserves_the_saved_conversation() -> Result<()> {
    let root = tempfile::tempdir()?;
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let host = service();
    let mut client = Client::new(&host);
    let mut request = super::super::initialize(&root)?;
    request.provider.kind = forge_provider_fixtures::catalog().select("antigravity")?;
    // Publish capabilities for the same provider as the saved conversation.
    let native = forge_provider_fixtures::EventFixtureProvider::new(
        forge_provider_fixtures::catalog().descriptor(&request.provider.kind)?,
        |request, _, start, _| async move {
            start.observed(1).await?;
            Ok(forge_provider_fixtures::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    let _registration = crate::install(&root, native)?;
    let opened = host.open_session(1, request).await?;
    let session = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("missing session")?;
    host.sessions
        .start_provider_session(session, &client.sink)
        .await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "verify refused undo preserves native and saved history"
    )]
    let store = SqliteStore::read_only(&root.path().join("data"))?;
    client.submit(session, "first", "Retain me").await?;
    settled(&store, session, 1).await?;
    client.submit(session, "second", "Try to undo me").await?;
    let exchanges = settled(&store, session, 2).await?;
    assert!(
        exchanges
            .iter()
            .all(|row| row.state() == ExchangeState::Complete)
    );
    let before = store.load_session(session)?.context("missing session")?;
    let latest = &exchanges[1].id;
    let refused = super::super::history::undo(&mut client, session, latest, latest).await;
    assert!(refused.is_err());
    let saved = store.list_exchange(session)?;
    assert_eq!(saved.len(), 2);
    assert_eq!(saved[1].id, *latest);
    assert_eq!(
        saved[1].disposition(),
        forge_harness::exchange::HistoryDisposition::Current
    );
    assert_eq!(
        store
            .load_session(session)?
            .context("session lost")?
            .provider_session_id,
        before.provider_session_id
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

/// Charge a cumulative token report to the exchange that first received it, across restarts.
///
/// Codex opens a turn on a resumed thread by repeating the thread's last usage notification:
/// the previous call's breakdown under an unchanged cumulative total. A host that restarted
/// between the two exchanges holds no memory of that total, so the later exchange, cancelled
/// before any model call, showed the earlier exchange's tokens in its heading. The baseline
/// must also pass through an exchange that reported nothing to the one after it.
#[tokio::test]
async fn replayed_cumulative_usage_charges_only_its_first_exchange() -> Result<()> {
    use forge_provider_api::usage::TokenUsage;
    use forge_provider_api::{TurnUsageReport, UsageReportId};
    let root = tempfile::tempdir()?;
    let first_call = TokenUsage {
        input: Some(1_200),
        cached_input: Some(200),
        reasoning: Some(40),
        output: Some(90),
    };
    let second_call = TokenUsage {
        input: Some(300),
        cached_input: Some(100),
        reasoning: Some(10),
        output: Some(25),
    };
    let mut thread_total = first_call.clone();
    thread_total.accumulate(&second_call);
    let report = |observed_at_ms: i64, call: &TokenUsage, cumulative: &TokenUsage, total: u64| {
        TurnUsageReport::tokens(
            UsageReportId::new(format!("total-{total}"))?,
            None,
            observed_at_ms,
            Some(call.clone()),
            Some(cumulative.clone()),
            Some(total),
        )
        .map_err(anyhow::Error::from)
    };

    let mut session = None;
    for (index, (reports, expected)) in [
        (
            vec![report(100, &first_call, &first_call, 1_290)?],
            first_call.clone(),
        ),
        (
            vec![report(200, &first_call, &first_call, 1_290)?],
            TokenUsage::default(),
        ),
        (
            vec![
                report(300, &first_call, &first_call, 1_290)?,
                report(301, &second_call, &thread_total, 1_615)?,
            ],
            second_call,
        ),
    ]
    .into_iter()
    .enumerate()
    {
        let host = service();
        let mut client = Client::new(&host);
        let (id, store) = client.open_session(&root).await?;
        assert_eq!(&id, session.get_or_insert_with(|| id.clone()));
        let steps = reports
            .into_iter()
            .map(|report| json!({"kind":"usage","report":report}))
            .collect::<Vec<_>>();
        client
            .mock(
                &id,
                json!({"operation":"script","script":{"steps":steps,"terminal":"completed"}}),
            )
            .await?;
        client
            .submit(&id, &format!("prompt-{index}"), "Report usage")
            .await?;
        let exchanges = settled(&store, &id, index + 1).await?;
        assert_eq!(exchanges[index].usage(), expected);
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}
