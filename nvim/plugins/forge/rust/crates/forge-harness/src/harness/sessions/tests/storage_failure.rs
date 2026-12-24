use super::super::native_permission;
use super::super::{SessionHandle, Session, prompt};
use super::bootstrap::initialize;
use crate::error::{Context, Result};
use crate::history::writer::{HistoryWriter, WriteScope};
use crate::protocol::configuration::{PermissionChange, PermissionCommand};
use forge_protocol::RpcRequest;
use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use std::sync::atomic::Ordering;

/// Release command waiters on permanent storage failure while still collecting provider work.
#[tokio::test]
async fn permanent_storage_failure_releases_waiters_and_keeps_provider_cleanup() -> Result<()> {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization, TransactionOperation};

    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let invoked = Arc::new(tokio::sync::Notify::new());
    let started = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Semaphore::new(0));
    let collected = Arc::new(AtomicBool::new(false));
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
        )
        .unwrap();
    let native = crate::session::provider::test_support::EventFixtureProvider::new(descriptor, {
        let invoked = invoked.clone();
        move |request, _sink, start, mut cancelled| {
            let invoked = invoked.clone();
            async move {
                start.publish_started(1).await?;
                invoked.notify_one();
                while !*cancelled.borrow_and_update() {
                    cancelled
                        .changed()
                        .await
                        .map_err(|_| crate::session::provider::ProviderError::Cancelled)?;
                }
                Ok(crate::session::provider::test_support::native_result(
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
    native.with_models(vec![forge_provider_api::ProviderModel {
        id: "mock-model".into(),
        reasoning: vec!["low".into(), "medium".into(), "high".into()],
        context_window: Vec::new(),
        vision: false,
        is_default: true,
        label: None,
        service_tiers: Vec::new(),
        default_reasoning: None,
        selected_reasoning: None,
        default_context_window: None,
        selected_context_window: None,
        description: None,
    }]);
    let mut live = Session::initialize(
        forge_provider_fixtures::catalog(),
        initialize(&root, "mock"),
    )?;
    live.set_provider_for_test(
        crate::session::provider::test_support::host_fixture_provider(
            &live.observer().data_root,
            live.observer().approvals.clone(),
            native,
        ),
    );
    let handle = SessionHandle::start(live)?;
    let (sink, output) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(output);
    handle.start_provider(&sink).await;
    while !handle.provider_ready().await {
        tokio::task::yield_now().await;
    }
    handle.attach_input(&sink).await?;
    prompt::apply(
        &handle,
        forge_protocol::RpcRequest::into_request(
            crate::protocol::input::SubmitPrompt::identified(
                "cleanup-live-input",
                "Wait for cleanup",
            )?,
            50,
        )?,
        &sink,
    )
    .await?;
    invoked.notified().await;
    let before = handle.services.observer.snapshot()?.session.access;
    let command = native_permission::decode_command(
        &PermissionCommand::identified(
            "provider-cleanup-timeout",
            PermissionChange::ToggleWriteEnabled,
        )
        .into_request(51)?,
    )?;
    let mut operation = Box::pin(
        handle
            .sender
            .execute_identified(command.clone(), sink.clone()),
    );
    tokio::select! {
        result = &mut operation => crate::error::bail!("cleanup unexpectedly completed before barrier: {result:?}"),
        () = started.notified() => {}
    }
    let mut duplicate = Box::pin(
        handle
            .sender
            .execute_identified(command.clone(), sink.clone()),
    );
    assert!(futures_util::poll!(duplicate.as_mut()).is_pending());
    let mut queued_command = command.clone();
    queued_command.id = crate::session::command::CommandId::new("storage-failed-queued")?;
    let mut queued = Box::pin(
        handle
            .sender
            .execute_identified(queued_command.clone(), sink.clone()),
    );
    assert!(futures_util::poll!(queued.as_mut()).is_pending());
    let queued_state = handle
        .sender
        .command_status(queued_command.id.clone())
        .await?
        .context("the session did not admit the queued command")?;
    assert!(matches!(
        queued_state.state,
        crate::session::command_records::CommandState::Queued { .. }
    ));
    let history = HistoryWriter::for_root(&handle.services.observer.data_root)?;
    let session = handle.services.observer.session_id().to_owned();
    let scope = WriteScope::Session(session.clone());
    {
        {
            let connection = history.connection()?;
            connection.execute_batch(
                "CREATE TEMP TRIGGER reject_session_write BEFORE INSERT ON notice
                 WHEN NEW.item_id='refused-session-notice'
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
        let notice = crate::session::timeline::SessionEventRecord {
            id: "refused-session-notice".into(),
            session_id: session.clone(),
            placement: crate::session::timeline::TimelinePlacement::session(&session),
            created_at_ms: 0,
            detail: crate::session::timeline::SessionEventKind::TaskAdvancement {
                message: "fixture history append".into(),
            },
        };
        let error = history
            .commit_scoped(scope.clone(), move |transaction| {
                crate::history::test::write_task_notice(transaction, &notice)
                    .map_err(forge_history::StorageError::from)
            })
            .expect_err("the failed write must report its cause");
        {
            let connection = history.connection()?;
            // Restore the fixture connection after the writer reports an unresolved rollback.
            connection.authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
            connection.execute_batch("ROLLBACK; DROP TRIGGER reject_session_write;")?;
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
                Err(crate::session::command::ExecuteCommandError::OutcomeUncommitted)
            ),
            "{result:?}"
        );
    }
    let rejected = handle
        .sender
        .execute_identified(queued_command, sink.clone())
        .await;
    assert!(
        matches!(
            rejected,
            Err(crate::session::command::ExecuteCommandError::OutcomeUncommitted)
        ),
        "{rejected:?}"
    );
    assert_eq!(handle.services.observer.snapshot()?.session.access, before);
    // Reopening the session replaces the failed handle.
    async {
        loop {
            let activity = handle
                .services.observer
                .activity
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            if activity.phase == crate::session::ActivityPhase::Unavailable {
                return activity.unavailable_reason;
            }
            tokio::task::yield_now().await;
        }
    }
    .await
    .context("a failed command queue left the session available")?;
    assert!(!collected.load(Ordering::Acquire));
    assert_eq!(release.available_permits(), 0);
    release.add_permits(1);
    handle.input_stopping.store(true, Ordering::Release);
    handle.services.observer.input.changed.notify_one();
    async {
        while !collected.load(Ordering::Acquire) {
            tokio::task::yield_now().await;
        }
    }
    .await;
    assert!(collected.load(Ordering::Acquire));
    assert!(
        matches!(
            handle.sender.retained_command(&command.id)?.map(|record| record.state),
            Some(crate::session::command_records::CommandState::Active { .. })
        ),
        "failed persistence must not manufacture a terminal result"
    );
    assert!(
        history.failure(&scope).is_some(),
        "the failed scope must stay fenced"
    );
    handle.sender.close().await;
    reader.abort();
    Ok(())
}
