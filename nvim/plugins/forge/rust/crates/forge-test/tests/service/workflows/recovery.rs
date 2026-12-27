//! Undo through the editor router while native work is still in flight.
use super::*;
use crate::initialize;
use forge_harness::protocol::input::SessionStatus;
use forge_harness::{
    protocol::session::{ForkSession, NewSessionRequest},
    session::HistoryDisposition,
};
use forge_test::protocol::session::SessionPreviewRequest;
use forge_test::protocol::task::TaskCommand;
use forge_test::provider::step;
use forge_test::storage::WriteFailure;

use forge_test::protocol::rollback::{
    ContinueRestore, PrepareRollback, RecoveryStatus, ReverseRestore,
};

/// Exercise recovery of untracked files and active turns without a committed baseline.
fn empty_worktree() -> Result<tempfile::TempDir> {
    let directory = tempfile::tempdir()?;
    forge_git::test_support::init_repository(directory.path());
    Ok(directory)
}

async fn open(
    client: &mut Client,
    workspace: &tempfile::TempDir,
    data: &tempfile::TempDir,
) -> Result<(String, HistoryStore)> {
    forge_test::checks::empty_config(workspace)?;
    let mut options = initialize(data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    client.open_with(options).await
}

/// A second client can observe the restore while the native adapter holds rewind.
async fn fail_rewind(
    client: &mut Client,
    session: &str,
    request: impl forge_protocol::RpcRequest,
) -> Result<()> {
    let mut status_client = Client::new(&client.service);
    let hold = status_client.provider(session).hold_rewind().await?;
    let id = hold.as_str();
    let (response, ()) = tokio::try_join!(client.rpc_response(Some(session), request), async {
        status_client.wait(session, id).await?;
        let status = status_client
            .rpc(Some(session), RecoveryStatus {})
            .await?
            .context("missing restore journal")?;
        assert!(!status.pending && status.applying, "{status:?}");
        status_client.provider(session).cancel_hold(id).await?;
        Ok::<_, forge_harness::HarnessError>(())
    })?;
    let message = &response
        .error()
        .context("rewind unexpectedly succeeded")?
        .message;
    for expected in [
        "the files were restored, but the conversation was not rolled back",
        "Continue interrupted restore",
        "Restore pre-restore files",
    ] {
        assert!(message.contains(expected), "{response:?}");
    }
    let status = status_client
        .rpc(Some(session), RecoveryStatus {})
        .await?
        .context("missing restore journal")?;
    assert!(status.pending, "{status:?}");
    Ok(())
}

async fn allow_writes(client: &mut Client, session: &str) -> Result<()> {
    use forge_test::protocol::settings::ConfigureSession;

    client
        .rpc(
            Some(session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Allow),
        )
        .await?;
    Ok(())
}

#[tokio::test]
async fn undo_warns_about_gaps_between_matching_exchanges_and_preserves_later_edit_warnings()
-> Result<()> {
    let workspace = empty_worktree()?;
    let path = workspace.path().join("notes.txt");
    std::fs::write(&path, "original\n")?;
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&mut client, &workspace, &data).await?;
    allow_writes(&mut client, &session).await?;
    client
        .provider(&session)
        .turn([step::write_file(&path, "first edit\n")])
        .await?;
    client
        .submit(&session, "first", "First removed exchange")
        .await?;
    let first = &client.idle_exchanges(&store, &session, 1).await?[0];
    let matching = client
        .rpc(Some(&session), PrepareRollback::new(&first.id))
        .await?;
    assert_eq!(matching.files, 1);
    assert!(matching.warnings.is_empty(), "{:?}", matching.warnings);

    std::fs::write(&path, "between exchanges\n")?;
    client
        .provider(&session)
        .turn([step::write_file(&path, "second edit\n")])
        .await?;
    client
        .submit(&session, "second", "Second removed exchange")
        .await?;
    client.idle_exchanges(&store, &session, 2).await?;
    std::fs::write(&path, "later edit\n")?;
    let preview = client
        .rpc(Some(&session), PrepareRollback::new(&first.id))
        .await?;
    assert_eq!(preview.files, 1);
    assert_eq!(
        preview.warnings,
        [
            "Later changes will be overwritten: notes.txt",
            "Changes outside reported edits will be overwritten in notes.txt.",
        ]
    );
    assert_eq!(std::fs::read_to_string(&path)?, "later edit\n");
    client.rpc(Some(&session), preview.apply()).await?;
    assert_eq!(std::fs::read_to_string(path)?, "original\n");
    host.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_treats_an_unreplayable_patch_as_unverified() -> Result<()> {
    let workspace = empty_worktree()?;
    let path = workspace.path().join("notes.txt");
    std::fs::write(&path, "original\n")?;
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&mut client, &workspace, &data).await?;
    allow_writes(&mut client, &session).await?;
    client
        .provider(&session)
        .turn([
            step::barrier("before-edit"),
            step::write_file(&path, "changed\n"),
        ])
        .await?;
    client.submit(&session, "edit", "Change notes").await?;
    client.wait(&session, "before-edit").await?;
    std::fs::write(&path, "external edit\n")?;
    client.release(&session, "before-edit").await?;
    let exchange = &client.idle_exchanges(&store, &session, 1).await?[0];
    let preview = client
        .rpc(Some(&session), PrepareRollback::new(&exchange.id))
        .await?;
    assert_eq!(preview.files, 1);
    assert_eq!(
        preview.warnings,
        ["Could not verify all reported edits for this range."]
    );
    assert_eq!(std::fs::read_to_string(path)?, "changed\n");
    host.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_preserves_checkpoint_discrepancies_after_unreported_changes_cancel_out() -> Result<()>
{
    let workspace = empty_worktree()?;
    let path = workspace.path().join("notes.txt");
    std::fs::write(&path, "original\n")?;
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&mut client, &workspace, &data).await?;
    for (index, contents) in ["external\n", "original\n"].into_iter().enumerate() {
        let hold = client.hold(&session).await?;
        client.submit(&session, &hold, "Observe workspace").await?;
        client.wait(&session, &hold).await?;
        std::fs::write(&path, contents)?;
        client.release(&session, &hold).await?;
        let first = &client.idle_exchanges(&store, &session, index + 1).await?[0];
        let preview = client
            .rpc(Some(&session), PrepareRollback::new(&first.id))
            .await?;
        if index == 0 {
            assert_eq!(preview.files, 1);
            assert_eq!(
                preview.warnings,
                ["Changes outside reported edits will be overwritten in notes.txt."]
            );
        } else {
            assert_eq!(preview.files, 0);
            assert_eq!(
                preview.warnings,
                ["A checkpoint in this range differed from reported edits."]
            );
        }
    }
    host.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn interrupted_restore_offers_recovery_only_after_native_rewind_fails() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&mut client, &workspace, &data).await?;
    client
        .submit(&session, "first", "Keep the first exchange")
        .await?;
    client.idle_exchanges(&store, &session, 1).await?;
    client
        .submit(&session, "second", "Roll back the second exchange")
        .await?;
    let second = &client.idle_exchanges(&store, &session, 2).await?[1];
    let preview = client
        .rpc(Some(&session), PrepareRollback::new(&second.id))
        .await?;
    fail_rewind(&mut client, &session, preview.apply()).await?;
    fail_rewind(&mut client, &session, ContinueRestore {}).await?;
    host.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_and_reverse_restore_remain_available_while_a_turn_runs() -> Result<()> {
    let workspace = empty_worktree()?;
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = open(&mut client, &workspace, &data).await?;
    client
        .submit(&session, "first", "Keep this exchange")
        .await?;
    client.idle_exchanges(&store, &session, 1).await?;
    for reverse in [false, true] {
        let hold = client.hold(&session).await?;
        client
            .submit(&session, &hold, "Running during undo")
            .await?;
        client.wait(&session, &hold).await?;
        let status = client.rpc(Some(&session), RecoveryStatus {}).await?;
        let list = client
            .rpc(
                Some(&session),
                forge_test::protocol::history::ListExchanges {},
            )
            .await?;
        let preview = if reverse {
            assert!(!status.context("expected a completed restore")?.pending);
            client.rpc(Some(&session), ReverseRestore {}).await?
        } else {
            assert!(status.is_none(), "{status:?}");
            assert_eq!(list.len(), 2);
            let preview = client
                .rpc(Some(&session), PrepareRollback::new(&list[0].id))
                .await?;
            assert_eq!(
                store.list_exchange(&session)?[1].state(),
                ExchangeState::Cancelled
            );
            preview
        };
        client.rpc(Some(&session), preview.apply()).await?;
        if !reverse {
            assert_eq!(
                store.list_exchange(&session)?[0].disposition(),
                HistoryDisposition::RolledBack
            );
        }
    }
    host.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn undo_uses_the_cancelled_turns_late_native_checkpoint() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Keep this exchange").await?;
    test.client.hold_turn(&test.session).await?;
    while !matches!(
        test.client.state(&test.session).await?.status,
        SessionStatus::Working { .. }
    ) {
        tokio::task::yield_now().await;
    }
    test.client
        .rpc(
            Some(&test.session),
            forge_harness::protocol::input::CancelTurn {
                operation_id: Some("cancel-second".into()),
                restore_prompt_if_no_output: Some(false),
            },
        )
        .await?;
    settled(&test.store, &test.session, 2).await?;
    test.client
        .submit(&test.session, "last", "Roll back the third exchange")
        .await?;
    let exchanges = settled(&test.store, &test.session, 3).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
    let checkpoints = test.provider().history().await?;
    assert_eq!(checkpoints.len(), 3);
    assert_eq!(
        exchanges[1].native_checkpoint(),
        Some(checkpoints[1].as_str())
    );
    for i in [2, 1] {
        crate::history::undo(
            &mut test.client,
            &test.session,
            &exchanges[i].id,
            &exchanges[2].id,
        )
        .await?;
        let after = test.provider().history().await?;
        assert_eq!(after, checkpoints[..i]);
    }
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn shutdown_waits_for_an_acknowledged_stop_before_closing_the_thread() -> Result<()> {
    use std::sync::Arc;
    use tokio::sync::{Notify, Semaphore, mpsc};

    let (native, mut turns) = forge_test::provider::held_provider(crate::descriptor());
    let interrupted = Arc::new(Notify::new());
    let release = Arc::new(Semaphore::new(0));
    native.with_interrupt_settlement({
        let interrupted = interrupted.clone();
        let release = release.clone();
        move |_| {
            let release = release.clone();
            interrupted.notify_one();
            async move { forge_test::provider::wait_gate(&release).await }
        }
    });
    let (closed, mut closes) = mpsc::unbounded_channel();
    native.with_session_close(move |binding| {
        let _ = closed.send(binding);
        async { Ok(()) }
    });
    let providers = crate::MockProvider::default();
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let prompt = "Sort the seed packets";
    test.submit(prompt).await?;
    let turn = turns.recv().await.context("missing seed packet turn")?;
    let exchange_id = turn.request.scope.exchange_id.as_str();
    test.client.stop(&test.session, "stop-sorting").await?;
    interrupted.notified().await;

    {
        let shutdown = test.client.service.shutdown(Duration::from_secs(5));
        tokio::pin!(shutdown);
        // The interrupt stays blocked until the test releases it. Let the paused clock
        // reach this deadline only after shutdown has run all work it can.
        let pending = tokio::time::timeout(Duration::from_millis(1), &mut shutdown).await;
        assert!(
            pending.is_err(),
            "shutdown returned during Stop: {pending:?}"
        );
        assert!(
            closes.try_recv().is_err(),
            "shutdown closed the thread during Stop"
        );

        release.add_permits(1);
        shutdown.await?;
    }
    closes
        .try_recv()
        .context("shutdown did not close the stopped thread")?;
    assert!(
        closes.try_recv().is_err(),
        "shutdown closed the thread twice"
    );
    let state = test.state.clone();
    let session = test.session.clone();
    drop(test);

    let reopened = SessionFixture::builder()
        .state(state)
        .resume(session.clone())
        .open()
        .await?;
    let history = reopened.store.list_exchange(&session)?;
    let [exchange] = history.as_slice() else {
        forge_harness::bail!("expected one cancelled exchange, got {}", history.len())
    };
    assert_eq!(exchange.id, exchange_id);
    assert_eq!(exchange.state(), ExchangeState::Cancelled);
    assert_eq!(exchange.turn.len(), 1);
    assert_eq!(exchange.prompt, prompt);
    reopened.shutdown().await
}

#[tokio::test]
async fn undo_across_a_paused_goal_removes_only_the_rewound_task_history() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Before the goal").await?;
    for (index, command) in [
        TaskCommand::goal("goal", "Finish the edits"),
        TaskCommand::resume("resume"),
    ]
    .into_iter()
    .enumerate()
    {
        let barrier = format!("output-{index}");
        test.provider()
            .turn([step::response("I updated a file"), step::barrier(&barrier)])
            .await?;
        test.client.rpc(Some(&test.session), command).await?;
        test.client.wait(&test.session, &barrier).await?;
        while !test
            .client
            .transcript(&test.session)
            .await?
            .contains("I updated a file")
        {
            tokio::task::yield_now().await;
        }
        test.client
            .rpc(
                Some(&test.session),
                TaskCommand::pause(format!("pause-{index}")),
            )
            .await?;
        settled(&test.store, &test.session, index + 2).await?;
    }
    let exchanges = test.store.list_exchange(&test.session)?;
    let current = &exchanges[2].id;
    crate::history::undo(&mut test.client, &test.session, current, current).await?;
    let restored = test.store.list_exchange(&test.session)?;
    assert_eq!(restored[2].state(), ExchangeState::Cancelled);
    assert_eq!(restored[2].disposition(), HistoryDisposition::RolledBack);
    let state = test.client.state(&test.session).await?;
    assert_eq!(
        state.task_status(),
        Some(forge_harness::task::TaskStatus::Paused),
        "{state:?}"
    );
    crate::history::undo(&mut test.client, &test.session, &exchanges[1].id, current).await?;
    let state = test.client.state(&test.session).await?;
    assert!(state.session.active_task.is_none(), "{state:?}");
    test.shutdown().await
}

/// Drop the first runtime without shutdown, leaving a running exchange on disk.
#[test]
fn host_loss_does_not_treat_offline_edits_as_a_closing_checkpoint() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let mut options = initialize(&data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    let runtime = || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
    };
    let (session, id) = runtime()?.block_on(async {
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = open(&mut client, &workspace, &data).await?;
        client.hold_turn(&session).await?;
        let exchange = store
            .list_exchange(&session)?
            .pop()
            .context("turn missing")?;
        assert!(exchange.checkpoint_before.is_some());
        Ok::<_, forge_harness::HarnessError>((session, exchange.id))
    })?;
    let file = workspace.path().join("seed.txt");
    std::fs::write(&file, "Offline change")?;
    runtime()?.block_on(async {
        let host = service();
        let mut client = Client::new(&host);
        forge_test::initialize_services(&host, options.clone()).await?;
        let preview = client
            .rpc(None, SessionPreviewRequest::new(&session, 24))
            .await?;
        assert!(
            preview
                .transcript
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .any(|row| row.contains("Interrupted")),
            "{preview:?}"
        );
        options.session_id = Some(session.clone());
        let reopened = forge_test::open_session(&host, options.clone()).await?;
        forge_harness::ensure!(reopened.is_success(), "reopen failed");
        #[expect(
            clippy::disallowed_methods,
            reason = "verify reopening left the interrupted exchange untouched on disk"
        )]
        let store = HistoryStore::read_only(std::path::Path::new(&options.data_root))?;
        let saved = store
            .load_exchange(&id)?
            .context("interrupted exchange missing")?;
        assert!(!saved.is_finished(), "reopen settled the original exchange");
        assert!(
            saved.checkpoint_after.is_none(),
            "reopen captured offline edits"
        );
        let response = client
            .rpc_response(Some(&session), PrepareRollback::new(id))
            .await?;
        assert_eq!(
            response
                .error()
                .context("rollback unexpectedly succeeded")?
                .code,
            "rollback_missing_closing_checkpoint",
            "{response:?}"
        );
        assert_eq!(std::fs::read_to_string(&file)?, "Offline change");
        host.shutdown(Duration::from_secs(5)).await
    })
}

#[tokio::test]
async fn losing_the_fork_reply_still_finishes_the_native_copy() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Remember the word harbor").await?;
    let (sink, receiver) = forge_protocol::outbound::channel();
    drop(receiver);
    use forge_protocol::RpcRequest;
    let request = ForkSession {
        session_id: Some(test.session.clone()),
        ..ForkSession::default()
    }
    .into_request(2)?;
    assert!(
        test.client
            .service
            .handle_request(
                Some(test.session.clone()),
                forge_harness::protocol::RuntimeMethod::decode(&request.method)?,
                request,
                &sink
            )
            .await
            .is_err()
    );
    let child = test
        .store
        .list_session(None)?
        .into_iter()
        .find(|s| s.id != test.session)
        .context("child not persisted")?;
    assert!(child.provider_session_id.is_some());
    test.shutdown().await
}

#[tokio::test]
async fn rejected_forks_leave_the_working_source_as_the_only_session() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    for (provider, reason) in [
        ("claude", "while the chat is working"),
        ("mock", "only when the provider differs"),
    ] {
        let error = test.fork_to(provider).await.unwrap_err();
        assert!(format!("{error:#}").contains(reason), "{error:#}");
    }
    assert_eq!(test.store.list_session(None)?.len(), 1);
    test.client.release(&test.session, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn opening_another_provider_leaves_the_source_turn_live() -> Result<()> {
    let providers = crate::MockProvider::default();
    providers.record_turns("claude", "alternate-model")?;
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let request = NewSessionRequest {
        source_session_id: Some(test.session.clone()),
        provider: Some("claude".into()),
        model: Some("alternate-model".into()),
        reasoning_effort: Some("high".into()),
        ..NewSessionRequest::default()
    };
    let other = test.client.rpc(Some(&test.session), request).await?;
    assert_eq!(other.session.model, "alternate-model");
    assert_eq!(other.session.effort, "high");
    assert!(matches!(
        test.client.state(&test.session).await?.status,
        SessionStatus::Working { .. }
    ));
    test.client.release(&test.session, &hold).await?;
    settled(&test.store, &test.session, 1).await?;
    assert_eq!(
        test.chat("Still here?").await?.state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn an_idle_source_can_fork_with_an_abandoned_check_row() -> Result<()> {
    let providers = crate::MockProvider::default();
    providers.record_turns("claude", "alternate-model")?;
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let exchange = test.chat("Review the change").await?;
    test.wait_idle().await?;
    test.seed_running_check(&exchange, "review")?;
    test.fork_to("claude").await?;
    test.shutdown().await
}

#[tokio::test]
async fn provider_fork_sends_the_source_history_only_on_the_first_turn() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut turns = providers.record_turns("claude", "alternate-model")?;
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.chat("Remember the word harbor").await?;
    test.wait_idle().await?;
    let child = test.fork_to("claude").await?;

    test.client.submit(&child, "ask", "Which word?").await?;
    settled(&test.store, &child, 1).await?;
    let handoff = turns
        .try_recv()?
        .context
        .handoff
        .context("missing handoff")?;
    assert_eq!(handoff.source_session_id, test.session);
    assert_eq!(handoff.from_provider, "mock");
    assert_eq!(handoff_prompts(&handoff), ["Remember the word harbor"]);

    test.client.submit(&child, "thanks", "Thanks").await?;
    settled(&test.store, &child, 2).await?;
    assert!(turns.try_recv()?.context.handoff.is_none());
    test.chat("Still here?").await?;
    test.shutdown().await
}

fn handoff_prompts(handoff: &forge_provider_api::forge::Handoff) -> Vec<&str> {
    handoff
        .exchanges
        .iter()
        .flat_map(|exchange| &exchange.entries)
        .filter_map(|entry| match entry {
            forge_provider_api::forge::HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
            _ => None,
        })
        .collect()
}

/// The provider has already rewound its conversation, so losing the late result would leave
/// Forge showing exchanges that the provider no longer remembers.
#[tokio::test]
async fn an_undo_that_finishes_after_its_timeout_is_saved() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let exchange = test.chat("Pack the pear crate").await?;
    let hold = overdue_undo(&mut test, &exchange.id).await?;
    let disposition = || {
        Ok::<_, forge_harness::HarnessError>(
            test.store.list_exchange(&test.session)?[0].disposition(),
        )
    };
    assert_eq!(disposition()?, HistoryDisposition::Current);

    test.client.release(&test.session, &hold).await?;
    let saved = async {
        while disposition()? == HistoryDisposition::Current {
            tokio::task::yield_now().await;
        }
        Ok::<_, forge_harness::HarnessError>(())
    };
    tokio::time::timeout(Duration::from_secs(1), saved)
        .await
        .context("the late undo was never saved")??;
    test.shutdown().await
}

#[tokio::test]
async fn a_late_undo_that_cannot_be_saved_blocks_the_session_until_it_closes() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let exchange = test.chat("Pack the pear crate").await?;
    let failure = test.reject_write(WriteFailure::Rollback)?;
    let hold = overdue_undo(&mut test, &exchange.id).await?;
    test.client.release(&test.session, &hold).await?;
    expect_blocked_until_closed(test, failure).await
}

#[tokio::test]
async fn an_undo_that_cannot_be_saved_blocks_the_session_until_it_closes() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let exchange = test.chat("Pack the pear crate").await?;
    let failure = test.reject_write(WriteFailure::Rollback)?;
    let undo = undo_request(&exchange.id);
    let response = test.client.rpc_response(Some(&test.session), undo).await?;
    let error = response.error().context("the refused undo succeeded")?;
    assert_eq!(error.code, "restore_recovery_required", "{response:?}");
    expect_blocked_until_closed(test, failure).await
}

/// The provider forgot an exchange that history still shows, so the session must not run new work.
async fn expect_blocked_until_closed(
    mut test: SessionFixture,
    failure: forge_test::storage::RejectedWrite,
) -> Result<()> {
    use forge_harness::session::{ActivityPhase, ActivitySnapshot};
    use forge_test::protocol::session::StopSession;
    #[derive(serde::Deserialize)]
    struct ActivityChanged {
        activity: ActivitySnapshot,
    }

    test.client
        .wait_for_event::<ActivityChanged>(|name, update| {
            name == "activity_changed" && update.activity.phase == ActivityPhase::Unavailable
        })
        .await?;
    failure.restore()?;
    let refused = test
        .client
        .submit(&test.session, "next", "Pack the plum crate");
    refused
        .await
        .expect_err("a blocked session accepted another prompt");
    let exchanges = test.store.list_exchange(&test.session)?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(exchanges[0].disposition(), HistoryDisposition::Current);

    let stopped = test.client.rpc(Some(&test.session), StopSession {}).await?;
    assert_eq!(stopped.stopped, test.session);
    test.shutdown().await
}

fn undo_request(exchange: &str) -> forge_test::protocol::rollback::Undo {
    forge_test::protocol::rollback::Undo {
        operation_id: "undo-pear-crate".into(),
        exchange_id: exchange.into(),
        latest_exchange_id: exchange.into(),
    }
}

/// Undo one exchange until the command times out, and get the hold that still keeps its rewind.
async fn overdue_undo(test: &mut SessionFixture, exchange: &str) -> Result<String> {
    let session = test.session.clone();
    let hold = test.provider().hold_rewind().await?;
    let mut observer = Client::new(&test.client.service);
    let undo = undo_request(exchange);
    let (response, ()) = tokio::try_join!(test.client.rpc_response(Some(&session), undo), async {
        observer.wait(&session, &hold).await?;
        // Only the held rewind is left, so the paused clock cannot expire a limit during SQLite work.
        tokio::time::pause();
        Ok(())
    })?;
    tokio::time::resume();
    let error = response.error().context("the held undo succeeded")?;
    assert!(
        error.message.contains("stopping the turn took too long"),
        "{response:?}"
    );
    Ok(hold)
}
