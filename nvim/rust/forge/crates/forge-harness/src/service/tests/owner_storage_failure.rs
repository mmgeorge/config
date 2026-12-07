use super::super::native_permission;
use super::super::{HarnessBroker, SessionController, prompt};
use super::bootstrap::initialize;
use crate::storage::{
    database::EVENT_HISTORY_ACTIVE,
    writer::{HistoryWriter, WriteScope},
};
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
    let missing = if store.uses_event_history() {
        database.execute_batch("DROP TABLE content_chunk")?;
        "Required table content_chunk is missing"
    } else {
        database.execute_batch("DROP TABLE terminal_request")?;
        "missing required tables: terminal_request"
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
    if crate::storage::database::EVENT_HISTORY_ACTIVE {
        database.execute(
            "INSERT INTO session_event(session_id,item_id,kind,occurred_at_ms,details)
             VALUES(?1,'broken','task_terminal_requested',1,'invalid-json')",
            [&session],
        )?;
    } else {
        database.execute(
            "INSERT INTO terminal_request(session_id,id,intent,disposition) VALUES(?1,'broken','{}','invalid-json')",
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
            method: "session.prompt.submit".into(),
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
            method: "session.prompt.submit".into(),
            params: json!({"operation_id":"cleanup-live-input","text":"Wait for cleanup"}),
        },
        &sink,
    )
    .await?;
    invoked.notified().await;
    let before = controller.observer.snapshot()?.session.access;
    let command = native_permission::decode_command(&Request {
        id: 51,
        method: "session.command.apply".into(),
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
    if EVENT_HISTORY_ACTIVE {
        history.connection()?.execute_batch(
            "CREATE TEMP TRIGGER reject_owner_write_permanently BEFORE INSERT ON session_event
             WHEN NEW.kind='task_timeline' AND NEW.item_id='refused-owner-notice'
             BEGIN SELECT RAISE(ABORT,'permanent fixture history failure'); END;",
        )?;
        let session = controller.observer.session_id().to_owned();
        let notice = crate::timeline::SessionEventRecord {
            id: "refused-owner-notice".into(),
            session_id: session.clone(),
            owner: crate::timeline::TimelineOwner::session(&session),
            created_at_ms: 0,
            detail: crate::timeline::SessionEventKind::TaskAdvancement {
                message: "fixture history append".into(),
            },
        };
        let details = crate::codec::to_string(&notice)?;
        let ticket = history.enqueue(WriteScope::Session(session.clone()), move |transaction| {
            transaction.execute(
                "INSERT INTO session_event(session_id, item_id, kind, occurred_at_ms, details)
                 VALUES (?1, ?2, 'task_timeline', ?3, ?4)",
                rusqlite::params![session, notice.id, notice.created_at_ms, details],
            )?;
            Ok(())
        })?;
        let error = history
            .wait_committed(&ticket)
            .expect_err("indexed write should fail");
        assert!(
            error
                .to_string()
                .contains("permanent fixture history failure"),
            "{error:#}"
        );
    } else {
        history.connection()?.execute_batch(
            "CREATE TEMP TRIGGER reject_owner_write_permanently BEFORE INSERT ON owner_core_log
             WHEN json_extract(NEW.record,'$.record')='command_finished'
             BEGIN SELECT RAISE(ABORT,'permanent fixture completion failure'); END;",
        )?;
        tokio::time::pause();
        tokio::time::advance(Duration::from_secs(31)).await;
    }
    let results = tokio::join!(operation, duplicate, queued);
    if !EVENT_HISTORY_ACTIVE {
        tokio::time::resume();
    }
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
    let trigger_count: u32 = history.connection()?.query_row(
        "SELECT count(*) FROM sqlite_temp_master WHERE type='trigger' AND name='reject_owner_write_permanently'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(
        trigger_count, 1,
        "storage remains failed throughout the regression"
    );
    // Keep the trigger installed: the runtime may retain recovery ownership until
    // the test executor tears down, but no live waiter or native cleanup is lost.
    controller.exchange_owner.close().await;
    reader.abort();
    Ok(())
}
