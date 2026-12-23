use super::*;
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_provider_api::{
    ProviderFailureKind,
    testing::{TestPromptStep, TestPromptTerminal},
};
use forge_test::provider::step::{barrier, write_file};

#[tokio::test]
async fn antigravity_effort_is_selectable_before_the_first_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let host = service();
    let mut client = Client::new(&host);
    let mut request = super::super::initialize(&root)?;
    request.provider.kind = forge_test::provider::catalog().select("antigravity")?;
    request.model = "mock-model".into();
    let opened = host.open_session(1, request).await?;
    let snapshot: forge_harness::protocol::session::SessionSnapshot = opened
        .decode_result()?
        .context("Antigravity failed to open")?;
    let id = snapshot.session.id.as_str();
    client
        .rpc(Some(id), ConfigureSession::default().effort("high")?)
        .await?;
    assert!(
        client
            .rpc(Some(id), ConfigureSession::default().effort("xhigh")?)
            .await
            .is_err()
    );
    let state = client.state(id).await?;
    assert_eq!(state.session.effort, "high");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn automatic_compaction_waits_for_fresh_context_usage() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    // Let startup commit the provider binding before configuring the session.
    test.chat("Open without reporting context usage").await?;
    test.wait_idle().await?;
    assert!(test.store.list_compaction(&test.session)?.is_empty());
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().auto_compaction(forge_harness::session::AutoCompaction {
                enabled: true,
                threshold_tokens: 40_000,
            }),
        )
        .await?;
    let report = forge_provider_api::context::ContextUsage::reported(50_000, 100_000)
        .context("missing usage")?;
    for expected in 1..=2 {
        test.provider()
            .turn([TestPromptStep::ContextUsage {
                report: report.clone(),
            }])
            .await?;
        test.chat("Report usage above the threshold").await?;
        test.chat("Continue without fresh usage").await?;
        let completed = test
            .store
            .list_compaction(&test.session)?
            .into_iter()
            .filter(|row| {
                !row.manual && row.state == forge_provider_api::CompactionState::Completed
            })
            .count();
        assert_eq!(completed, expected);
    }
    test.shutdown().await
}

fn workspace() -> Result<tempfile::TempDir> {
    let root = forge_test_support::git_repository();
    std::fs::create_dir_all(root.path().join(".git/info"))?;
    std::fs::write(
        root.path().join(".git/info/exclude"),
        "/data/\n/.forge/checks.toml\n",
    )?;
    Ok(root)
}

#[tokio::test]
async fn failed_goal_keeps_edits_and_includes_paused_context_on_the_next_prompt() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut receiver = providers.session_controls();
    let mut test = SessionFixture::builder()
        .provider(providers)
        .state(TestState::from(workspace()?))
        .open()
        .await?;
    let control = receiver.recv().await.context("missing mock controls")?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
        )
        .await?;
    let path = test.state.path().join("failed/deep/write.txt");
    test.provider()
        .outcome(
            [write_file(&path, "partially completed")],
            TestPromptTerminal::Failed(ProviderFailureKind::Timeout),
        )
        .await?;
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::goal("goal", "Ship the paused feature"),
        )
        .await?;
    let failed = settled(&test.store, &test.session, 1).await?.remove(0);
    assert_eq!(failed.state(), ExchangeState::Failed);
    assert_eq!(std::fs::read_to_string(path)?, "partially completed");
    let checkpoint = test
        .store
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
        let state = test.client.state(&test.session).await?;
        let status = state.task_status();
        if status != Some(forge_harness::session::tasks::TaskStatus::Running) {
            assert_eq!(
                status,
                Some(forge_harness::session::tasks::TaskStatus::Paused)
            );
            break;
        }
        tokio::task::yield_now().await;
    }
    test.chat("What happened?").await?;
    let inputs = control.submitted_inputs(&root_thread(&test.session));
    let context = &inputs
        .last()
        .context("no subsequent message")?
        .message_block;
    assert!(
        context.contains(r#"<task kind="goal" state="paused">"#),
        "{context}"
    );
    assert!(context.contains("Ship the paused feature"));
    test.shutdown().await
}

#[tokio::test]
async fn workspace_edits_are_frozen_separately_from_provider_changes() -> Result<()> {
    let mut test = SessionFixture::builder()
        .state(TestState::from(workspace()?))
        .open()
        .await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
        )
        .await?;
    let source = test.state.path().join("seed.txt");
    test.provider()
        .turn([write_file(&source, "provider change\n"), barrier("format")])
        .await?;
    test.client
        .submit(&test.session, "edit", "Edit the seed")
        .await?;
    test.client.wait(&test.session, "format").await?;
    std::fs::write(&source, "formatted change\n")?;
    std::fs::write(test.state.path().join("external.txt"), "external change\n")?;
    test.client.release(&test.session, "format").await?;
    let exchange = settled(&test.store, &test.session, 1).await?.remove(0);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let after = exchange
        .checkpoint_after
        .as_ref()
        .context("no final checkpoint")?;
    let checkpoint = test
        .store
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
    let reopened = test
        .store
        .load_checkpoint(after)?
        .context("missing saved checkpoint")?;
    assert_eq!(reopened.file, checkpoint.file);
    test.shutdown().await
}

#[tokio::test]
async fn unsupported_native_rewind_preserves_the_saved_conversation() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut request = super::super::initialize(&root)?;
    request.provider.kind = forge_test::provider::catalog().select("antigravity")?;
    // Publish capabilities for the same provider as the saved conversation.
    let native = forge_test::provider::EventFixtureProvider::new(
        forge_test::provider::catalog().descriptor(&request.provider.kind)?,
        |request, _, start, _| async move {
            start.observed(1).await?;
            Ok(forge_test::provider::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    providers.session(crate::with_models(native));
    let (session, store) = client.open_with(request).await?;
    let session = session.as_str();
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
        forge_harness::session::HistoryDisposition::Current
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
    let state = TestState::new()?;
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
        .map_err(forge_harness::HarnessError::from)
    };

    let mut session = None;
    for (reports, expected) in [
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
    ] {
        let mut test = SessionFixture::builder()
            .state(state.clone())
            .open()
            .await?;
        assert_eq!(
            &test.session,
            session.get_or_insert_with(|| test.session.clone())
        );
        let steps = reports
            .into_iter()
            .map(|report| TestPromptStep::Usage { report });
        test.provider().turn(steps).await?;
        assert_eq!(test.chat("Report usage").await?.usage(), expected);
        test.shutdown().await?;
    }
    Ok(())
}
