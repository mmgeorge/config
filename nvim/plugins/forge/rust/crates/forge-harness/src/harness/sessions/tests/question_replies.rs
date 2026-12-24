use super::bootstrap::{initialize, submit_input};
use crate::error::{Context, Result};
use crate::protocol::input::{ApplyInput, CancelTurn, InputIntent};
use forge_protocol::RpcRequest;
use std::sync::Arc;
use std::sync::atomic::Ordering;

#[tokio::test]
async fn committed_question_reply_steers_past_a_paused_followup_without_a_queue_copy() -> Result<()>
{
    question_reply_reaches_provider_once(false).await
}

#[tokio::test]
async fn stop_preserves_committed_question_reply_for_the_next_native_turn() -> Result<()> {
    question_reply_reaches_provider_once(true).await
}

async fn question_reply_reaches_provider_once(stop_before_reply: bool) -> Result<()> {
    use crate::session::provider::test_support::{EventFixtureProvider, host_fixture_provider};
    use crate::session::questions::{
        QuestionAction, QuestionAnswer, QuestionCommand, QuestionDraft, QuestionOrigin,
        QuestionRequirement,
    };
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};

    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let handle = registry.resolve(&session).await?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (steered, mut steers) = tokio::sync::mpsc::unbounded_channel();
    let release = Arc::new(tokio::sync::Notify::new());
    let finished = release.clone();
    let coverage = Arc::new(std::sync::Mutex::new(Vec::new()));
    let accepted_replies = coverage.clone();
    let mut descriptor = forge_provider_fixtures::catalog().descriptor(
        &forge_provider_fixtures::catalog()
            .nonselectable_id()
            .unwrap(),
    )?;
    descriptor.capability.native_thread_rewind = false;
    let provider =
        EventFixtureProvider::new(descriptor, move |request, _, start, mut cancelled| {
            let started = started.clone();
            let finished = finished.clone();
            let accepted_replies = accepted_replies.clone();
            async move {
                start.publish_started(1).await?;
                let _ = started.send((
                    request.scope.exchange_id.clone(),
                    request.recovered_inputs.clone(),
                ));
                let outcome = tokio::select! {
                    _ = finished.notified() => TurnOutcome::Completed {
                        stop_reason: TurnEndReason::Normal,
                    },
                    _ = cancelled.wait_for(|cancelled| *cancelled) => TurnOutcome::Interrupted,
                };
                let mut input = request.input_coverage();
                input.extend(std::mem::take(&mut *accepted_replies.lock().unwrap()));
                Ok(
                    forge_provider_api::TurnResult::new(outcome, 2, None, input, Vec::new(), None)
                        .expect("fixture coverage"),
                )
            }
        });
    provider.with_steering(move |request| {
        let steered = steered.clone();
        let coverage = coverage.clone();
        async move {
            let receipt = request
                .source
                .receipt()
                .expect("question reply receipt");
            coverage
                .lock()
                .unwrap()
                .push(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ));
            let _ = steered.send((request.scope.exchange_id, request.input));
            Ok(())
        }
    });
    let provider = host_fixture_provider(
        &handle.services.observer.data_root,
        handle.services.observer.approvals.clone(),
        provider,
    );
    handle.services.provider.replace(provider.clone());
    handle
        .session
        .lock()
        .await
        .set_provider_for_test(provider);
    let (sink, frames) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(frames);
    submit_input(
        &service,
        &handle,
        &session,
        1,
        "opening",
        "Opening prompt",
        &sink,
    )
    .await?;
    let (exchange, opening_inputs) = starts.recv().await.context("provider did not start")?;
    assert!(opening_inputs.is_empty());
    while !handle.parent_input.is_active() {
        tokio::task::yield_now().await;
    }
    let paused = handle.services.observer.input.suspend(true, None)?;
    handle
        .input_request(
            forge_protocol::RpcRequest::into_request(
                {
                    let mut input =
                        ApplyInput::submit("held-followup", "Later", InputIntent::Queue)?;
                    input.operation.control_revision = paused.control_revision;
                    input
                },
                2,
            )?,
            crate::protocol::RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    let questions = handle.services.observer.questions.ask(
        "outbox-question",
        exchange.as_str(),
        QuestionOrigin::Tool(None),
        vec![QuestionDraft {
            header: "Scope".into(),
            question: "Which scope?".into(),
            requirement: QuestionRequirement::Optional,
            options: Vec::new(),
        }],
    )?;
    let control = if stop_before_reply {
        Some(handle.services.control.acquire().await?)
    } else {
        None
    };
    handle.services.observer.questions.apply(QuestionCommand {
        operation_id: "outbox-answer".into(),
        attachments: Vec::new(),
        question_id: questions[0].clone(),
        revision: 1,
        action: QuestionAction::Answer {
            answer: QuestionAnswer::Other {
                text: "Workspace".into(),
            },
        },
    })?;
    let (receiving_exchange, target, reply) = if let Some(control) = control {
        let request = CancelTurn {
            operation_id: Some("stop-with-question".into()),
            restore_prompt_if_no_output: Some(true),
        }
        .into_request(3)?;
        let mut stop = std::pin::pin!(super::super::cancellation::apply(
            &handle,
            &request,
            &sink
        ));
        assert!(futures_util::poll!(stop.as_mut()).is_pending());
        drop(control);
        stop.await?;
        assert_eq!(handle.services.observer.questions.pending_replies()?[0].id, "outbox-answer");
        assert!(steers.try_recv().is_err());
        submit_input(
            &service,
            &handle,
            &session,
            4,
            "next-prompt",
            "Next prompt",
            &sink,
        )
        .await?;
        let (next, carried) = starts
            .recv()
            .await
            .context("provider did not start the next prompt")?;
        assert_ne!(next, exchange);
        let [carried] = carried.as_slice() else {
            crate::error::bail!("expected exactly one committed reply in the next native request");
        };
        (next.clone(), next, carried.input.clone())
    } else {
        let (target, reply) = steers
            .recv()
            .await
            .context("provider did not receive the outbox reply")?;
        (exchange, target, reply)
    };
    assert_eq!(target, receiving_exchange);
    assert!(matches!(
        reply.kind(),
        forge_provider_api::forge::TurnKind::QuestionResponse { response }
            if response.question_id == questions[0].as_str() && response.revision == 1
    ));
    assert_eq!(reply.label(), "Workspace");
    while !handle.services.observer.questions.pending_replies()?.is_empty() {
        tokio::task::yield_now().await;
    }
    assert!(
        steers.try_recv().is_err(),
        "the accepted reply was sent again"
    );
    let queued = handle.services.observer.input.snapshot()?;
    assert!(!crate::session::input::has_admitted_input(
        &handle.services.observer.input,
        "outbox-answer"
    )?);
    if !stop_before_reply {
        assert!(queued.suspended);
        assert_eq!(
            queued
                .messages
                .iter()
                .filter(|message| message.status() == crate::session::input::InputStatus::Queued)
                .map(|message| message.id.as_str())
                .collect::<Vec<_>>(),
            ["held-followup"]
        );
    }
    release.notify_one();
    let history = crate::history::ReadStore::current(&handle.services.observer.data_root)?;
    while !history
        .load_exchange(receiving_exchange.as_str())?
        .is_some_and(|exchange| exchange.is_finished())
    {
        tokio::task::yield_now().await;
    }
    handle.input_stopping.store(true, Ordering::Release);
    handle.services.observer.input.changed.notify_one();
    handle.finish_session_task().await?;
    reader.abort();
    Ok(())
}
