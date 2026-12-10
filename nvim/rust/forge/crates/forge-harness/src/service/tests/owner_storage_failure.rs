use super::super::native_permission;
use super::super::{HarnessBroker, SessionController, prompt};
use super::bootstrap::initialize;
use crate::storage::writer::{HistoryWriter, WriteScope};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use std::sync::atomic::Ordering;
use std::time::Duration;

/// Database validation failures reach the initialization response with their concrete cause.
#[tokio::test]
async fn initialization_reports_incomplete_current_schema() -> Result<()> {
    let root = tempfile::tempdir()?;
    let settings = initialize(&root, "mock");
    let store = crate::storage::SqliteStore::open(&root.path().join("data"))?;
    let database = crate::storage::test::raw_connection(&root.path().join("data"))?;
    let missing = {
        database.execute_batch("DROP TABLE pending_messages")?;
        "Required table pending_messages is missing"
    };
    let service = super::bootstrap::service();
    let response = service.open_session(60, settings).await?;
    let error = response
        .error()
        .expect("initialization must reject incomplete schema");
    assert_eq!(error.code, "initialize_failed");
    assert!(error.message.contains(missing), "{}", error.message);
    drop(store);
    Ok(())
}

/// Recovery failures remain visible and reject prompts without adding undeliverable input.
#[tokio::test]
async fn owner_startup_failure_reports_cause_and_rejects_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(initialize(&root, "mock"))?;
    let session = broker.snapshot()?.session.id;
    let database = crate::storage::test::raw_connection(&broker.data_root)?;
    // The schema passes opening validation; corrupt recovery content exercises the later boundary.
    {
        database.execute(
            "INSERT INTO command_receipt(session_id, command_id, request_json, state)
             VALUES(?1, 'broken', 'invalid-json', 'pending')",
            [&session],
        )?;
    }
    let controller = SessionController::new(broker).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    controller.attach_input(&sink).await?;
    let activity = tokio::time::timeout(Duration::from_secs(5), async {
        loop {
            let activity = controller.observer.snapshot()?.activity;
            if activity.phase == crate::exchange::ActivityPhase::Unavailable {
                return Ok::<_, anyhow::Error>(activity);
            }
            tokio::task::yield_now().await;
        }
    })
    .await??;
    let reason = activity.unavailable_reason.as_deref().unwrap();
    assert!(reason.contains("Recover owner state"), "{reason}");
    assert!(reason.contains("malformed JSON"), "{reason}");
    prompt::apply(
        &controller,
        Request {
            id: 61,
            method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"unavailable-input","text":"keep my draft"}),
        },
        &sink,
    )
    .await?;
    let response: serde_json::Value = tokio::time::timeout(Duration::from_secs(5), async {
        loop {
            let frame = output.recv().await?.expect("prompt response");
            let value: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if value["id"] == 61 {
                return Ok::<_, anyhow::Error>(value);
            }
        }
    })
    .await??;
    assert_eq!(
        response["error"]["code"], "session_unavailable",
        "{response}"
    );
    assert!(
        response["error"]["message"]
            .as_str()
            .unwrap()
            .contains(reason),
        "{response}"
    );
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    controller.exchange_owner.close().await;
    Ok(())
}

/// Permanent owner storage failure releases observers without dropping native cleanup ownership.
#[tokio::test]
async fn owner_permanent_storage_failure_releases_waiters_and_retains_cleanup() -> Result<()> {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization, TransactionOperation};

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let invoked = Arc::new(tokio::sync::Notify::new());
    let started = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Semaphore::new(0));
    let collected = Arc::new(AtomicBool::new(false));
    let descriptor = forge_providers::registry::descriptor(
        &forge_providers::registry::nonselectable_id().unwrap(),
    )
    .unwrap();
    let native = crate::provider::test_support::EventFixtureProvider::new(descriptor, {
        let invoked = invoked.clone();
        move |request, _sink, start, mut cancelled| {
            let invoked = invoked.clone();
            async move {
                start.observed(1).await?;
                invoked.notify_one();
                while !*cancelled.borrow_and_update() {
                    cancelled
                        .changed()
                        .await
                        .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                }
                Ok(crate::provider::test_support::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Interrupted,
                ))
            }
        }
    });
    native.with_cleanup({
        let started = started.clone();
        let release = release.clone();
        let collected = collected.clone();
        move |_| {
            let started = started.clone();
            let release = release.clone();
            let collected = collected.clone();
            async move {
                if !collected.load(Ordering::Acquire) {
                    started.notify_one();
                    release.acquire().await.unwrap().forget();
                    collected.store(true, Ordering::Release);
                }
                Ok(())
            }
        }
    });
    native.with_models(vec![serde_json::from_value(json!({
        "id":"mock-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    let mut broker = HarnessBroker::initialize(initialize(&root, "mock"))?;
    broker.set_provider_for_test(crate::provider::test_support::host_fixture_provider(
        &broker.data_root,
        broker.permission_coordinator(),
        broker.trace.clone(),
        native,
    ));
    let controller = SessionController::new(broker).await?;
    controller
        .trace
        .configure_default(crate::trace::LogLevel::Trace)?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    while !controller.provider_ready().await {
        tokio::task::yield_now().await;
    }
    controller.attach_input(&sink).await?;
    prompt::apply(
        &controller,
        Request {
            id: 50,
            method: "session.active.prompt.submit".into(),
            params: json!({"operation_id":"cleanup-live-input","text":"Wait for cleanup"}),
        },
        &sink,
    )
    .await?;
    invoked.notified().await;
    let before = controller.observer.snapshot()?.session.access;
    let command = native_permission::decode_command(&Request {
        id: 51,
        method: "session.active.command.apply".into(),
        params: json!({"operation_id":"owner-cleanup-timeout","action":"permission","change":{"kind":"toggle_write_enabled"}}),
    })?;
    let mut operation = Box::pin(
        controller
            .exchange_owner
            .execute_identified(command.clone(), sink.clone()),
    );
    tokio::select! {
        result = &mut operation => anyhow::bail!("cleanup unexpectedly completed before barrier: {result:?}"),
        () = started.notified() => {}
    }
    let mut duplicate = Box::pin(
        controller
            .exchange_owner
            .execute_identified(command.clone(), sink.clone()),
    );
    assert!(futures_util::poll!(duplicate.as_mut()).is_pending());
    let mut queued_command = command.clone();
    queued_command.id = crate::exchange::command::CommandId::new("storage-failed-queued")?;
    let mut queued = Box::pin(
        controller
            .exchange_owner
            .execute_identified(queued_command.clone(), sink.clone()),
    );
    assert!(futures_util::poll!(queued.as_mut()).is_pending());
    let queued_state = controller
        .exchange_owner
        .command_status(queued_command.id.clone())
        .await?
        .context("the owner did not admit the queued command")?;
    assert!(matches!(
        queued_state.state,
        crate::exchange::journal::CommandState::Queued { .. }
    ));
    let history = HistoryWriter::for_root(&controller.data_root)?;
    let journal = crate::exchange::journal::CommandJournal::open(
        &controller.data_root,
        controller.observer.session_id(),
    )?;
    let session = controller.observer.session_id().to_owned();
    let scope = WriteScope::Session(session.clone());
    {
        {
            let connection = history.connection()?;
            connection.execute_batch(
                "CREATE TEMP TRIGGER reject_owner_write BEFORE INSERT ON notice
                 WHEN NEW.item_id='refused-owner-notice'
                 BEGIN SELECT RAISE(ABORT,'fixture history failure'); END;",
            )?;
            connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Savepoint {
                    operation: TransactionOperation::Rollback,
                    ..
                }
                | AuthAction::Transaction {
                    operation: TransactionOperation::Rollback,
                } => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        }
        let notice = crate::timeline::SessionEventRecord {
            id: "refused-owner-notice".into(),
            session_id: session.clone(),
            owner: crate::timeline::TimelineOwner::session(&session),
            created_at_ms: 0,
            detail: crate::timeline::SessionEventKind::TaskAdvancement {
                message: "fixture history append".into(),
            },
        };
        let error = history
            .commit_scoped(scope.clone(), move |transaction| {
                crate::storage::test::write_task_notice(transaction, &notice)
            })
            .expect_err("the failed write must report its cause");
        {
            let connection = history.connection()?;
            // Restore the fixture connection after the writer has observed an unresolved rollback.
            connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
            connection.execute_batch("ROLLBACK; DROP TRIGGER reject_owner_write;")?;
        }
        assert!(
            format!("{error:#}").contains("fixture history failure"),
            "{error:#}"
        );
        assert!(history.failure(&scope).is_some());
    }
    let results = tokio::join!(operation, duplicate, queued);
    for result in [results.0, results.1, results.2] {
        assert!(
            matches!(
                result,
                Err(crate::exchange::command::ExecuteCommandError::OutcomeUncommitted)
            ),
            "{result:?}"
        );
    }
    let rejected = controller
        .exchange_owner
        .execute_identified(queued_command, sink.clone())
        .await;
    assert!(
        matches!(
            rejected,
            Err(crate::exchange::command::ExecuteCommandError::OutcomeUncommitted)
        ),
        "{rejected:?}"
    );
    assert_eq!(controller.observer.snapshot()?.session.access, before);
    // The fenced owner declares itself failed, so reopening the session replaces it.
    async {
        loop {
            let activity = controller
                .observer
                .activity
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            if activity.phase == crate::exchange::ActivityPhase::Unavailable {
                return activity.unavailable_reason;
            }
            tokio::task::yield_now().await;
        }
    }
    .await
    .context("a fenced command queue left the owner available")?;
    assert!(!collected.load(Ordering::Acquire));
    assert_eq!(release.available_permits(), 0);
    release.add_permits(1);
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    async {
        while !collected.load(Ordering::Acquire) {
            tokio::task::yield_now().await;
        }
    }
    .await;
    assert!(collected.load(Ordering::Acquire));
    assert!(
        matches!(
            journal.lookup(&command.id)?.map(|record| record.state),
            Some(crate::exchange::journal::CommandState::Active { .. })
        ),
        "failed persistence must not manufacture a terminal result"
    );
    assert!(
        history.failure(&scope).is_some(),
        "the failed scope must stay fenced"
    );
    controller.exchange_owner.close().await;
    reader.abort();
    Ok(())
}
