use super::*;
use crate::descriptor;
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::provider::step::{barrier, tool};
use forge_test::provider::{EventFixtureProvider, native_result};

/// Lose an owner with one child running and another waiting for capacity.
#[test]
fn interrupted_assignments_report_once_on_the_first_new_exchange() -> Result<()> {
    let state = TestState::new()?;
    let runtime = || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
    };
    let id = runtime()?.block_on(async {
        let mut test = open(Test::new().state(state.clone()), 1).await?;
        let mut arrivals = test.providers.hold_children();
        test.provider()
            .turn([
                tool(
                    "agent_spawn",
                    json!({"profile":"worker","text":"Inspect client"}),
                ),
                tool(
                    "agent_spawn",
                    json!({"profile":"worker","text":"Inspect server"}),
                ),
                barrier("abandon"),
            ])
            .await?;
        test.client
            .submit(&test.session, "delegate", "Delegate both")
            .await?;
        let _child = arrivals.recv().await.context("no running child")?;
        test.client.wait(&test.session, "abandon").await?;
        assert_eq!(test.store.list_agent_task(&test.session)?.len(), 2);
        Ok::<_, anyhow::Error>(test.session)
    })?;
    runtime()?.block_on(async {
        let providers = crate::MockProvider::default();
        let (sender, mut delivered) = tokio::sync::mpsc::unbounded_channel();
        let native = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
            let sender = sender.clone();
            async move {
                start.observed(1).await?;
                let reports = request
                    .recovered_inputs
                    .iter()
                    .flat_map(|prior| prior.input.child_results())
                    .chain(request.input.child_results())
                    .cloned()
                    .collect::<Vec<_>>();
                sender.send(reports).unwrap();
                Ok(native_result(
                    &request,
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    },
                ))
            }
        });
        providers.session(crate::with_models(native)?);
        let mut test = Test::new()
            .provider(providers)
            .state(state)
            .resume(id.clone())
            .await?;
        let tasks = test.store.list_agent_task(&id)?;
        assert_eq!(tasks.len(), 2);
        assert!(
            tasks
                .iter()
                .all(|task| task.state == ExchangeState::Interrupted && !task.parent_reported)
        );
        assert_eq!(
            test.store.list_exchange(&id)?[0].state(),
            ExchangeState::Interrupted
        );
        test.client
            .submit(&id, "resume", "Resume the investigation")
            .await?;
        settled(&test.store, &id, 2).await?;
        let reports = delivered.try_recv()?;
        assert_eq!(reports.len(), 2);
        for task in &tasks {
            assert!(reports.iter().any(|report| report.task_id == task.id
                && report.status == "interrupted"
                && report.error.is_some()));
        }
        assert!(
            test.store
                .list_agent_task(&id)?
                .iter()
                .all(|task| task.parent_reported)
        );
        test.client.submit(&id, "next", "What else?").await?;
        settled(&test.store, &id, 3).await?;
        assert!(delivered.try_recv()?.is_empty());
        test.shutdown().await
    })
}

#[tokio::test]
async fn rejected_child_messages_keep_their_assignment_across_resume() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let id = test.session.clone();
    let session = Some(id.as_str());
    let (sender, mut started) = tokio::sync::mpsc::unbounded_channel();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, sink, start, mut cancelled| {
            let sender = sender.clone();
            async move {
                start.observed(1).await?;
                // The resumed assignment has no tools. Its summary must still include this earlier call.
                use forge_provider_api::{
                    AdapterActivity, ItemCompletion, ItemEvent, ItemId, ItemStart, ToolCompletion,
                    ToolDescriptor, ToolOutcome,
                };
                for event in [
                    ItemEvent::Started(ItemStart::ToolCall(ToolDescriptor {
                        name: "lookup".into(),
                        title: "Read the task".into(),
                        semantics: Default::default(),
                        arguments: forge_provider_api::InspectableArguments::new(json!({})),
                    })),
                    ItemEvent::Completed(ItemCompletion::ToolCall(ToolCompletion {
                        outcome: ToolOutcome::Succeeded,
                        descriptor: None,
                        output: None,
                        changes: Default::default(),
                    })),
                ] {
                    sink.send_wait(AdapterActivity::Item {
                        thread_id: request.thread_id.clone(),
                        turn_id: request.turn_id.clone(),
                        item_id: ItemId::new("lookup")?,
                        event,
                    })
                    .await?;
                }
                sender.send(()).unwrap();
                let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                Ok(native_result(&request, TurnOutcome::Interrupted))
            }
        })
        .with_steering(|_| async { Err(forge_provider_api::ProviderError::NotConsumed) });
    test.providers.child(native);
    let first = test
        .client
        .call(session, START, assignment("inspect"))
        .await?;
    let target = &first["agent"]["id"];
    started.recv().await.context("child did not start")?;
    let note = json!({"operation_id":"pause","target":target,"message":"Pause for checks"});
    let pending = test.client.call(session, SEND, note.clone()).await?;
    assert_eq!(pending["outcome"], "pending", "{pending}");
    assert_eq!(pending["task_id"], first["task"]["id"]);
    test.client
        .call(
            session,
            INTERRUPT,
            json!({"operation_id":"stop","target":target}),
        )
        .await?;
    wait_for_children(&test.store, &id, 1).await?;
    let idle = test
        .client
        .call(
            session,
            SEND,
            json!({"operation_id":"notes","target":target,"message":"Read the notes"}),
        )
        .await?;
    assert!(idle["task_id"].is_null());
    let state = test.state.clone();
    test.shutdown().await?;
    let mut test = Test::new().state(state).resume(id.clone()).await?;
    let replay = test.client.call(session, SEND, note).await?;
    assert_eq!(replay["outcome"], pending["outcome"]);
    assert_eq!(replay["task_id"], pending["task_id"]);
    let mut arrivals = test.providers.hold_children();
    test.client
        .call(
            session,
            FOLLOWUP,
            json!({"operation_id":"resume","target":target,"message":"Resume editing"}),
        )
        .await?;
    let child = arrivals.recv().await.context("child did not resume")?;
    child.release().await?;
    wait_for_children(&test.store, &id, 2).await?;
    let inputs = child.control.submitted_inputs(&child.thread);
    let block =
        forge_provider_api::forge::input_block(&inputs.last().context("no follow-up")?.turn);
    let pause = block
        .find("Pause for checks")
        .context("missing rejected message")?;
    let notes = block.find("Read the notes").context("missing idle notes")?;
    let assignment = block
        .find("Resume editing")
        .context("missing new assignment")?;
    assert!(pause < notes && notes < assignment, "{block}");
    assert_eq!(block.matches("Pause for checks").count(), 1);
    let state = test
        .client
        .call(session, "session.active.state.get", json!({}))
        .await?;
    let summary = &state["agent"]["summary"][target.as_str().context("missing child")?];
    assert_eq!(summary["exchange_count"], 2, "{summary}");
    assert!(summary["tool_label"].is_null(), "{summary}");
    assert!(
        summary["run_tool_label"]
            .as_str()
            .is_some_and(|label| label.contains("1/1")),
        "{summary}"
    );
    assert!(summary["running_since_ms"].is_null());
    test.shutdown().await
}

/// A native steer can arrive before its durable inbox acknowledgement fails.
/// Reusing the operation ID must report uncertainty without steering a second time.
#[tokio::test]
async fn accepted_message_with_a_failed_receipt_stays_unconfirmed_after_reopen() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let id = test.session.clone();
    let session = Some(id.as_str());
    let mut arrivals = test.providers.hold_children();
    let first = test
        .client
        .call(session, START, assignment("inspect"))
        .await?;
    let child = arrivals.recv().await.context("missing child")?;
    let message =
        json!({"operation_id":"lost","target":first["agent"]["id"],"message":"Read the change"});
    #[expect(
        clippy::disallowed_methods,
        reason = "reject one inbox receipt on the disposable history database"
    )]
    let db =
        forge_harness_storage::database::HistoryConnection::open(&test.state.path().join("data"))?;
    db.execute_batch(
        "CREATE TRIGGER reject_message_delete BEFORE DELETE ON pending_messages
        BEGIN SELECT RAISE(ABORT,'receipt unavailable'); END;",
    )?;
    let result = test.client.call(session, SEND, message.clone()).await;
    db.execute_batch("DROP TRIGGER reject_message_delete")?;
    drop(db);
    assert!(result.is_err(), "{result:?}");
    child.release().await?;
    let tasks = wait_for_children(&test.store, &id, 1).await?;
    let response = tasks[0]
        .final_response
        .as_deref()
        .context("missing child response")?;
    assert_eq!(response.matches("Read the change").count(), 1);
    let state = test.state.clone();
    test.shutdown().await?;
    let mut test = Test::new().state(state).resume(id.clone()).await?;
    let replay = test.client.call(session, SEND, message).await?;
    assert_eq!(replay["outcome"], "unconfirmed", "{replay}");
    test.shutdown().await
}

#[tokio::test]
async fn rejected_goal_progress_pauses_the_goal_and_releases_the_next_prompt() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .call(
            Some(&test.session),
            "session.active.goal.set",
            json!({
                "operation_id":"goal","objective":"Fail while recording progress"
            }),
        )
        .await?;
    test.client.wait(&test.session, &hold).await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "reject the progress update after admission on a disposable database"
    )]
    let db =
        forge_harness_storage::database::HistoryConnection::open(&test.state.path().join("data"))?;
    db.execute_batch(
        "CREATE TRIGGER refuse_goal_observation BEFORE UPDATE OF task ON session
        WHEN json_type(NEW.task,'$.observed_turn')='object'
        BEGIN SELECT RAISE(ABORT,'goal observation refused'); END;",
    )?;
    test.client.release(&test.session, &hold).await?;
    let failed = settled(&test.store, &test.session, 1).await?.remove(0);
    db.execute_batch("DROP TRIGGER refuse_goal_observation")?;
    assert_eq!(failed.state(), ExchangeState::Failed);
    loop {
        let state = test
            .client
            .call(Some(&test.session), "session.active.state.get", json!({}))
            .await?;
        if state["session"]["active_task"]["status"] == "paused" {
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client
        .submit(&test.session, "next", "Check the failure")
        .await?;
    let exchanges = settled(&test.store, &test.session, 2).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    test.shutdown().await
}
