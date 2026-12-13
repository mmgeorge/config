use super::super::{
    ExchangeAdmission, ExchangeState, PromptMode, Request, SessionUpdate, SqliteStore,
    TurnRetracted, publication,
};
use super::test_support::{
    PreparationProbe, checkpoint_fixture, git_repository, planning_question_broker, repository,
};
use anyhow::{Context, Result};
use serde_json::json;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tokio::sync::Notify;

/// Forward committed names across opening and reject a stale generated title.
#[tokio::test]
async fn thread_rename_tracks_the_committed_root_name() -> Result<()> {
    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        broker.provider.descriptor().clone(),
        |_, _, _, _| async { panic!("renaming started a turn") },
    );
    broker.set_provider_for_test(crate::provider::test_support::host_fixture_provider(
        data.path(),
        broker.permission_coordinator(),
        broker.trace.clone(),
        fixture.clone(),
    ));
    let owner = crate::provider::ThreadOwner::root(&broker.session.id);
    let mut events = broker.provider.session_events(owner.clone()).await?;
    broker.change_automatic_session_name("First prompt", 1)?;
    broker
        .provider
        .thread_open(broker.interactive_open_request()?.unwrap())
        .await?;
    broker.observe_session_event(events.try_recv()?.event)?;
    let binding = crate::provider::test_support::ready_binding(&broker.provider, &owner).unwrap();
    assert_eq!(
        fixture.take_names(),
        vec![(binding.clone(), "First prompt".into())]
    );
    broker.change_automatic_session_name("", 2)?;
    broker.observer.rename_session(json!({
        "session_id": broker.session.id, "name": "Manual",
    }))?;
    assert!(
        broker
            .observer
            .rename_session(json!({
                "session_id": broker.session.id, "name": "Generated", "expected_name": "",
            }))
            .is_err()
    );
    assert_eq!(
        fixture.take_names(),
        vec![(binding.clone(), String::new()), (binding, "Manual".into())]
    );
    Ok(())
}

/// A published opening needs the normal state payload but no duplicate timeline.
#[tokio::test]
async fn opening_state_publication_matches_the_full_snapshot_payload() -> Result<()> {
    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let (opening, _, _) = broker
        .test_stage_interaction_for_turn("Fresh opening", true, 1)
        .await?;
    broker.present_admitted_interaction(opening.clone())?;
    broker.observer.rename_session(json!({
        "session_id": broker.session.id,
        "name": "Explicit name",
    }))?;
    assert_ne!(broker.session.name, "Explicit name");
    let live = broker.observer.publish_opening_state(&broker, &opening)?;
    let full = broker.snapshot()?;
    assert_eq!(live.session.name, "Explicit name");
    assert_eq!(broker.observer.client_snapshot()?.status, live.status);
    assert!(live.timeline.is_empty());
    assert!(full.timeline.iter().any(|entry| matches!(
        entry,
        crate::timeline::TimelineEntry::Exchange { exchange, .. } if exchange.id == opening.id
    )));
    let mut expected = serde_json::to_value(&full)?;
    expected["snapshot_revision"] = json!(live.snapshot_revision);
    expected["agent"]["revision"] = json!(live.agent.revision);
    assert_eq!(serde_json::to_value(live)?, expected);
    Ok(())
}

/// Let an optional question stay visible when its provider turn settles.
#[tokio::test]
async fn optional_question_survives_completed_exchange() -> Result<()> {
    use crate::question::{QuestionDraft, QuestionOrigin, QuestionRequirement};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let (mut exchange, _, _) = broker
        .test_stage_interaction_for_turn("Describe both formats", true, 1)
        .await?;
    broker.begin_exchange_runtime(&mut exchange, 1)?;
    broker.present_admitted_interaction(exchange.clone())?;
    let question = broker
        .questions
        .ask(
            "optional-format",
            &exchange.id,
            QuestionOrigin::Tool(None),
            vec![QuestionDraft {
                header: "Format".into(),
                question: "Which format should a future example use?".into(),
                requirement: QuestionRequirement::Optional,
                options: Vec::new(),
            }],
        )?
        .remove(0);
    broker
        .run_interaction("Describe both formats".into(), PromptMode::Chat, None)
        .await?;
    let retained = broker
        .store
        .latest_exchange(&broker.session.id)?
        .context("original exchange")?;
    assert_eq!(retained.id, exchange.id);
    assert_eq!(retained.state(), ExchangeState::Complete);
    assert_eq!(retained.turn.len(), 1);
    assert!(
        broker
            .questions
            .snapshot()?
            .questions
            .iter()
            .any(|record| { record.id == question && record.pending() })
    );
    Ok(())
}

/// Preserve a required tool question's exchange when clarification has released its native waiter.
#[tokio::test]
async fn detached_required_answer_continues_original_exchange_before_or_after_completion()
-> Result<()> {
    use crate::provider::test_support::{EventFixtureProvider, host_fixture_provider, io_failure};
    use crate::question::{
        QuestionAction, QuestionAnswer, QuestionCommand, QuestionDraft, QuestionMessageKind,
        QuestionOrigin, QuestionRequirement,
    };
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    for answer_before_completion in [false, true] {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        let (mut original, _, _) = broker
            .test_stage_interaction_for_turn("Choose a format then produce a sample", true, 1)
            .await?;

        broker.begin_exchange_runtime(&mut original, 1)?;
        broker.present_admitted_interaction(original.clone())?;

        let question_id = broker
            .questions
            .ask(
                "required-tool",
                &original.id,
                QuestionOrigin::Tool(None),
                vec![QuestionDraft {
                    header: "Format".into(),
                    question: "Which format?".into(),
                    requirement: QuestionRequirement::Required,
                    options: Vec::new(),
                }],
            )?
            .remove(0);
        let answer = QuestionCommand {
            operation_id: "answer".into(),
            attachments: Vec::new(),
            question_id: question_id.clone(),
            revision: 1,
            action: QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "JSON".into(),
                },
            },
        };
        if answer_before_completion {
            let answer = Arc::new(std::sync::Mutex::new(Some(answer.clone())));
            let questions = broker.questions.clone();
            let descriptor = broker.provider.descriptor().clone();
            let provider = EventFixtureProvider::new(descriptor, move |request, _, start, _| {
                let answer = answer.clone();
                let questions = questions.clone();
                async move {
                    start.observed(10).await?;
                    if let Some(answer) = answer.lock().unwrap().take() {
                        questions.apply(answer).map_err(|error| {
                            io_failure(std::io::Error::other(error.into_boxed_dyn_error()))
                        })?;
                    }
                    Ok(forge_provider_api::TurnResult::new(
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                        11,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture coverage"))
                }
            });
            broker.provider = host_fixture_provider(
                &broker.data_root,
                broker.permission_coordinator.clone(),
                broker.trace.clone(),
                provider,
            );
        }
        let (discussion, _) = broker
            .run_interaction(
                "Explain the two formats without selecting one".into(),
                PromptMode::Chat,
                None,
            )
            .await?;
        let waiting = broker.owner_current_exchange()?.with_context(|| {
            format!(
                "exchange {} lost its required question wait (answer_before_completion={answer_before_completion}, discussion={})",
                original.id, discussion["exchange"],
            )
        })?;
        assert_eq!(waiting.id, original.id);
        if !answer_before_completion {
            assert!(waiting.awaiting_input());
        }
        assert!(
            waiting.execution_started_at_ms().is_none(),
            "question wait kept the execution clock active"
        );
        assert_eq!(waiting.state(), ExchangeState::Running);
        if !answer_before_completion {
            broker.questions.apply(answer)?;
        }
        let packet = broker
            .questions
            .outbox()?
            .into_iter()
            .find(|message| message.kind == QuestionMessageKind::Answer)
            .unwrap();
        broker.input_purpose = crate::input::InputPurpose::Question {
            additional_replies: Vec::new(),
            content_revision: None,
            question_id,
            task_id: None,
            message_kind: QuestionMessageKind::Answer,
            reply: packet.reply.clone(),
        };
        let result = broker
            .dispatch(Request {
                id: 2,
                method: "session.active.prompt.submit".into(),
                params: json!({"text":packet.text}),
            })
            .await;
        assert!(
            result.response.error().is_none(),
            "answer_before_completion={answer_before_completion}: {:?}",
            result.response.error()
        );
        let exchanges = broker.store.list_exchange(&broker.session.id)?;
        assert_eq!(exchanges.len(), 1, "answer created another exchange");
        assert_eq!(exchanges[0].id, original.id);
        assert_eq!(exchanges[0].state(), ExchangeState::Complete);
        assert_eq!(exchanges[0].turn.len(), 2);
        {
            let connection = crate::storage::test::raw_connection(data.path())?;
            let (closed_at, close_intent): (Option<i64>, Option<String>) = connection.query_row(
                "SELECT closed_at_ms, close_intent_json FROM exchange WHERE session_id = ?1 AND id = ?2",
                rusqlite::params![broker.session.id, original.id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            assert!(closed_at.is_some());
            assert!(close_intent.is_none());
            let mut statement = connection.prepare(
                "SELECT turn.id, turn.started_at_ms, turn.finished_at_ms
                 FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 WHERE exchange.session_id = ?1 AND exchange.id = ?2 ORDER BY turn.id",
            )?;
            let turns: Vec<(i64, i64, i64)> = statement
                .query_map(rusqlite::params![broker.session.id, original.id], |row| {
                    Ok((row.get(0)?, row.get(1)?, row.get(2)?))
                })?
                .collect::<rusqlite::Result<_>>()?;
            assert_eq!(turns.len(), 2);
            assert!(turns[0].0 < turns[1].0);
            assert!(
                turns
                    .iter()
                    .all(|(_, started, finished)| started <= finished)
            );
        }
        assert!(
            !broker.question_discussion,
            "required continuation used the temporary Ask model"
        );
    }
    Ok(())
}

#[tokio::test]
async fn admission_precedes_preparation_and_settles_success_failure_and_cancellation() -> Result<()>
{
    for outcome in ["complete", "fail", "cancel"] {
        let repository = git_repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        let preparation = Arc::new(PreparationProbe {
            started: Notify::new(),
            release: Notify::new(),
            fail: outcome == "fail",
        });
        let tool_ran = Arc::new(AtomicBool::new(false));
        broker.provider = checkpoint_fixture(
            &broker,
            repository.path().to_owned(),
            Some(preparation.clone()),
            Arc::new(Notify::new()),
            tool_ran.clone(),
            Default::default(),
            None,
            false,
        );
        let (sink, mut stream) = publication::channel();
        broker.event_sink = Some(sink);
        let session_id = broker.session.id.clone();
        let cancellation = broker.turn_cancellation();
        cancellation.arm();
        let (settled, mut completion) = tokio::sync::watch::channel(false);
        let observe = async {
            let mut published = false;
            let preparing = preparation.started.notified();
            tokio::pin!(preparing);
            // Admission may flush its publication before native preparation begins.
            loop {
                tokio::select! {
                    () = &mut preparing => break,
                    changed = completion.changed() => {
                        changed?;
                        anyhow::ensure!(!*completion.borrow(), "turn settled before preparation was admitted");
                    }
                    update = stream.recv() => {
                        let update = update?.context("publication closed before preparation")?;
                        published |= matches!(update, SessionUpdate::ExecutionState { .. });
                    }
                }
            }
            while let Ok(event) = stream.try_recv() {
                published |= matches!(event, SessionUpdate::ExecutionState { .. });
            }
            assert!(published, "working publication waited for preparation");
            let store = SqliteStore::read_only(data.path())?;
            let exchange = store.list_exchange(&session_id)?;
            assert_eq!(exchange.len(), 1);
            assert_eq!(exchange[0].state(), ExchangeState::Running);
            assert_eq!(exchange[0].prompt, "Visible before provider preparation");
            assert!(!tool_ran.load(Ordering::SeqCst));
            drop(store);
            if outcome == "cancel" {
                cancellation.request();
            } else {
                preparation.release.notify_one();
            }
            // Publication flushes require a consumer through the end of settlement.
            while !*completion.borrow() {
                tokio::select! {
                    changed = completion.changed() => { changed?; },
                    update = stream.recv() => {
                        if update?.is_none() {
                            break;
                        }
                    }
                }
            }
            Ok::<_, anyhow::Error>(())
        };
        let (result, observed) = async {
            tokio::join!(
                async {
                    let result = broker
                        .run_interaction(
                            "Visible before provider preparation".into(),
                            PromptMode::Chat,
                            Some(ExchangeAdmission::chat(
                                "Visible before provider preparation".into(),
                            )),
                        )
                        .await;
                    settled.send_replace(true);
                    result
                },
                observe
            )
        }
        .await;
        observed.with_context(|| match &result {
            Ok(_) => format!("{outcome} fixture completed before the preparation probe settled"),
            Err(error) => {
                format!("{outcome} fixture failed before the preparation probe settled: {error:#}")
            }
        })?;
        match outcome {
            "complete" => {
                result?;
            }
            "fail" => {
                let error = result.unwrap_err();
                assert!(error.chain().any(|cause| matches!(
                    cause.downcast_ref::<forge_provider_api::ProviderFailure>(),
                    Some(failure) if failure.kind() == forge_provider_api::ProviderFailureKind::Runtime
                )), "preparation lost its typed failure: {error:#}");
            }
            "cancel" => {
                // Cancellation before dispatch leaves the submission never consumed, so the
                // host retracts the output-free exchange instead of retaining it as cancelled.
                let error = result.unwrap_err();
                assert!(error.is::<TurnRetracted>(), "{error:#}");
                assert!(!tool_ran.load(Ordering::SeqCst));
                assert!(
                    broker.store.list_exchange(&session_id)?.is_empty(),
                    "retracted exchange remained in the transcript"
                );
                assert!(broker.exchange_runtime.is_none());
                continue;
            }
            _ => unreachable!(),
        }
        assert_eq!(tool_ran.load(Ordering::SeqCst), outcome == "complete");
        let exchange = broker.store.list_exchange(&session_id)?;
        assert_eq!(
            exchange.len(),
            1,
            "preparation created a duplicate exchange"
        );
        assert_eq!(
            exchange[0].state(),
            if outcome == "complete" {
                ExchangeState::Complete
            } else {
                ExchangeState::Failed
            }
        );
        assert!(broker.exchange_runtime.is_none());
    }
    Ok(())
}

/// Admit one root exchange, deliver its usage reports to a single turn, and settle it.
async fn usage_exchange(
    broker: &mut super::super::HarnessBroker,
    prompt: &str,
    report_list: &[forge_provider_api::TurnUsageReport],
    now_ms: i64,
) -> Result<forge_provider_api::usage::TokenUsage> {
    use crate::provider::{ProviderEvent, TurnEvent};
    use forge_provider_api::{TurnResult, turn::TurnOutcome};
    let (mut exchange, _, _) = broker
        .test_stage_interaction_for_turn(prompt, true, now_ms)
        .await?;
    let address = crate::storage::test::allocate_fixture_turn(&broker.store, &exchange, now_ms)?;
    let scope = address.scope.clone();
    let started = forge_provider_api::turn::TurnStarted::new(now_ms);
    exchange
        .edit(&scope)?
        .apply_start(&address, &started, None, |record, start| {
            Ok((
                broker.store.save_native_turn_start(record, start, &[])?,
                false,
            ))
        })?;
    let event_scope = address.scope.clone().into();
    for report in report_list {
        exchange.observe_provider_evidence(
            &event_scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Usage(report.clone()),
            },
            now_ms,
            Vec::new(),
        )?;
    }
    {
        let receipt = crate::provider::test_support::completed_turn(
            scope,
            TurnResult::new(
                TurnOutcome::Interrupted,
                now_ms,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?,
        )?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &receipt, now_ms)?
            .context("usage fixture has no terminal turn")?;
        broker.store.save_terminal_turn(&exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
    }
    exchange.finish(crate::exchange::ExchangeOutcome::Interrupted, now_ms)?;
    {
        broker.store.save_event_exchange_close(&exchange)?;
    }
    Ok(broker
        .store
        .load_exchange(&exchange.id)?
        .context("settled exchange disappeared")?
        .usage())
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
    let repository = repository();
    let data = tempfile::tempdir()?;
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

    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let session_id = broker.session.id.clone();
    assert_eq!(
        usage_exchange(
            &mut broker,
            "First prompt",
            &[report(100, &first_call, &first_call, 1_290)?],
            100,
        )
        .await?,
        first_call
    );
    drop(broker);

    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    assert_eq!(broker.session.id, session_id);
    assert_eq!(
        usage_exchange(
            &mut broker,
            "Cancelled before any model call",
            &[report(200, &first_call, &first_call, 1_290)?],
            200,
        )
        .await?,
        TokenUsage::default(),
        "a replayed cumulative total was charged to a second exchange"
    );
    drop(broker);

    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    assert_eq!(
        usage_exchange(
            &mut broker,
            "Third prompt",
            &[
                report(300, &first_call, &first_call, 1_290)?,
                report(301, &second_call, &thread_total, 1_615)?,
            ],
            300,
        )
        .await?,
        second_call,
        "the baseline did not pass through an exchange that reported nothing"
    );
    Ok(())
}

/// A user cancellation the provider cannot retract settles as cancelled without an error.
///
/// Claude Code declares no native rollback, so a prompt cancelled after the CLI accepted it stays
/// in history as cancelled, as does any turn that produced output; the cancellation succeeded
/// and is not an error to report.
#[tokio::test]
async fn unretractable_user_cancellation_publishes_no_error_diagnostic() -> Result<()> {
    let repository = git_repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let (provider, signals) = super::cleanup_retry_provider(&broker, true, false);
    broker.provider = provider.clone();
    broker.capability.native_turn_rollback = false;
    let (sink, mut stream) = publication::channel();
    broker.event_sink = Some(sink);
    let cancellation = broker.turn_cancellation();
    cancellation.arm();
    let (settled, mut completion) = tokio::sync::watch::channel(false);
    let observe = async {
        let mut diagnostic = Vec::new();
        let mut cancelled = false;
        loop {
            tokio::select! {
                () = signals.started.notified(), if !cancelled => {
                    cancelled = true;
                    cancellation.block_submissions();
                    let scope = signals
                        .scope
                        .lock()
                        .unwrap()
                        .clone()
                        .context("fixture invocation scope missing")?;
                    provider.cancel_invocation(scope).await?;
                    cancellation.request();
                }
                changed = completion.changed() => {
                    changed?;
                    if *completion.borrow() {
                        break;
                    }
                }
                update = stream.recv() => {
                    if let SessionUpdate::Diagnostic { diagnostic: view } =
                        update?.context("publication closed before settlement")?
                    {
                        diagnostic.push(view.message.to_string());
                    }
                }
            }
        }
        while let Ok(update) = stream.try_recv() {
            if let SessionUpdate::Diagnostic { diagnostic: view } = update {
                diagnostic.push(view.message.to_string());
            }
        }
        Ok::<_, anyhow::Error>(diagnostic)
    };
    let execution = async {
        let result = broker
            .run_interaction(
                "Cancel an accepted prompt".into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat("Cancel an accepted prompt".into())),
            )
            .await;
        settled.send_replace(true);
        result
    };
    let (result, diagnostic) = tokio::join!(execution, observe);
    let error = result.unwrap_err();
    assert!(error.is::<super::super::TurnCancelled>(), "{error:#}");
    let exchange = broker.store.list_exchange(&broker.session.id)?;
    assert_eq!(exchange.len(), 1);
    assert_eq!(exchange[0].state(), ExchangeState::Cancelled);
    assert_eq!(diagnostic?, Vec::<String>::new());
    Ok(())
}
