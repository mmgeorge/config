use super::super::*;
use super::input::{
    InputSession, admit_fixture_turn, apply_fixture_turn_start, native_fixture_address,
    start_fixture_session,
};

/// Commit a completed tool run and its admission through the active history boundary.
fn retain_completed_check_fixture(
    store: &mut HistoryStore,
    data_root: &std::path::Path,
    exchange: &crate::session::Exchange,
    scope: &crate::session::provider::InvocationScope,
    mut run: crate::session::checks::CheckRun,
) -> Result<()> {
    #[derive(serde::Serialize)]
    #[serde(tag = "state", rename_all = "snake_case")]
    enum Receipt<'a> {
        Admitted {
            scope: &'a crate::session::provider::InvocationScope,
            call_id: &'a str,
            request: crate::session::checks::RunRequest,
            run_id: &'a str,
        },
    }
    let receipt = Receipt::Admitted {
        scope,
        call_id: &run.id,
        request: Default::default(),
        run_id: &run.id,
    };
    *run.placement = crate::session::timeline::TimelinePlacement::exchange(exchange);
    let pending = store
        .save_check_run(&run, Some(&crate::codec::to_vec(&receipt)?))?
        .context("check fixture has no exchange")?;
    let writer = crate::history::writer::HistoryWriter::for_root(data_root)?;
    if let Some(pending_inputs) = writer.pending(run.placement.session_id()) {
        for message in pending {
            pending_inputs.publish(message);
        }
    }
    Ok(())
}

/// Create deterministic successful check evidence without executing a command.
fn completed_check_fixture(session: &str, id: &str) -> crate::session::checks::CheckRun {
    crate::session::checks::CheckRun {
        id: id.into(),
        placement: Box::new(crate::session::timeline::TimelinePlacement::session(session)),
        revision: 0,
        context: None,
        lifecycle: Vec::new(),
        shell: forge_checks::CheckShell::System,
        executable: None,
        workspace: ".".into(),
        environment_digest: "fixture".into(),
        started_at_ms: 1,
        completed_at_ms: Some(2),
        cancelled_inputs: None,
        cancelled_run_id: None,
        state: crate::session::checks::CheckState::Passed,
        progress: Default::default(),
        planned_tests: None,
        workspace_identity: None,
        workspace_digest: Default::default(),
        commands: Vec::new(),
    }
}


/// Submit a finished check run through the same session queue as check collection.
fn submit_check_result(handle: &SessionHandle, exchange_id: &str, run: &str) -> Result<()> {
    let result = forge_provider_api::forge::CheckResult {
        run_id: run.into(),
        exchange_id: exchange_id.into(),
        state: forge_provider_api::forge::CheckResultState::Failed,
        complete: true,
        checks: Vec::new(),
    };
    enqueue_check_result(handle, result)
}

fn enqueue_check_result(
    handle: &SessionHandle,
    result: forge_provider_api::forge::CheckResult,
) -> Result<()> {
    use crate::history::pending_messages;
    use forge_provider_api::forge::TurnKind;
    let id = forge_exchange::checks::result::result_message_id(&result.run_id);
    let session_id = handle.services.observer.session_id();
    let message = pending_messages::PendingMessage::prepare(
        id,
        session_id.to_owned(),
        &crate::session::provider::ProviderInput::kind(TurnKind::CheckResult { result }),
    )?;
    handle.services.observer.input.pending.publish(message);
    Ok(())
}

/// Preserve the pending check result when Stop rolls back.
#[tokio::test]
async fn failed_stop_keeps_the_check_result_for_the_waiting_exchange() -> Result<()> {
    use crate::session::command::{
        CancelExchangeRequest, Command, CommandId, CommandRequest,
    };

    let root = tempfile::tempdir()?;
    let handle = start_fixture_session(root.path(), "waiting-check", None)?;
    let session = handle.services.observer.snapshot()?.session;
    let mut exchange = crate::history::test::running_exchange("waiting-for-check");
    exchange.session_id = session.id;
    exchange.agent_id = session.primary_agent_id;
    let mut store = HistoryStore::open(&handle.services.observer.data_root)?;
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let scope = admit_fixture_turn(
        &mut store,
        &*handle.session.lock().await,
        &exchange,
        0,
    )?;
    let address = native_fixture_address(scope);
    apply_fixture_turn_start(&mut store, &mut exchange, &address, 1)?;
    let run = "collected-before-stop";
    let checks_root = handle.services.observer.data_root.clone();
    let collected = completed_check_fixture(&exchange.session_id, run);
    retain_completed_check_fixture(
        &mut store,
        &checks_root,
        &exchange,
        &address.scope,
        collected,
    )?;
    let result = forge_provider_api::TurnResult::new(
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        3,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 3)?
        .context("provider turn result")?;
    exchange.apply_terminal_turn(&terminal);
    exchange.pause(100);
    let writer = crate::history::writer::HistoryWriter::for_root(&handle.services.observer.data_root)?;
    {
        let mut live = handle.session.lock().await;
        crate::session::test::wait_for_input(&mut live, &exchange)?;
        writer.exclusive(|store| {
            crate::history::test::execute_fixture_sql(
                store,
                &format!(
                "CREATE TEMP TRIGGER reject_waiting_stop BEFORE UPDATE OF close_cause ON exchange
             WHEN NEW.close_cause='stopped' AND OLD.id={}
             BEGIN SELECT RAISE(ABORT,'mock waiting Stop commit failure'); END;",
                exchange.id
            ),
            )
        })??;
    }

    let (sink, _output) = forge_protocol::outbound::channel();
    let stopped = handle
        .sender
        .execute_identified(
            CommandRequest {
                id: CommandId::new("stop-with-uncommitted-close")?,
                command: Command::CancelExchange(CancelExchangeRequest::default()),
            },
            sink,
        )
        .await;
    writer.exclusive(|store| {
        crate::history::test::execute_fixture_sql(store, "DROP TRIGGER reject_waiting_stop")
    })??;
    assert!(
        stopped.is_err(),
        "Stop committed its rejected close: {stopped:?}"
    );
    let retained = store
        .load_exchange(&exchange.id)?
        .context("retained check exchange")?;
    assert!(retained.is_waiting());
    assert!(
        handle
            .services.observer
            .input.pending
            .contains(&forge_exchange::checks::result::result_message_id(run)),
        "the failed Stop retired the pending result"
    );
    handle.finish_session_task().await
}


/// Keep the first exchange open until the provider answers its check result.
#[tokio::test]
async fn check_follow_up_finishes_before_the_next_exchange_opens() -> Result<()> {
    use crate::session::ExchangeState;
    use crate::session::input::InputIntent;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    const STEER: &str = "Review the output when it arrives";

    let final_response = |block: &forge_buffer::block::BufferBlock| {
        block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
    };
    let steer_count = |blocks: &[forge_buffer::block::BufferBlock]| {
        blocks
            .iter()
            .filter(|block| block.text.rows().any(|row| row.contains(STEER)))
            .count()
    };
    let fixture = InputSession::start("check-before-next-exchange").await?;
    let handle = &fixture.handle;
    let history = crate::history::ReadStore::current(&handle.services.observer.data_root)?;
    let timeline = handle.session.lock().await.timeline();
    let document = DocumentId("check-response-document".into());
    timeline.lock().expect("transcript lock").open(
        document.clone(),
        ViewId("check-response-view".into()),
        WidthProfile::default(),
    )?;
    let initial = "check-before-reply";
    let steering = "steering-before-check";
    let follow_up = "check-follow-up-before-reply";
    let interim = "The check is still being collected.";
    let steering_reply = "I will review the output when the check completes.";
    let final_reply = "The check passed.";
    fixture.held_reply(initial, interim).await?;
    fixture.held_reply(steering, steering_reply).await?;
    fixture.held_reply(follow_up, final_reply).await?;
    fixture.submit("first", "Run the check")?;
    fixture.wait(initial).await?;
    let original = fixture.started_exchange(&history).await?;
    let scope = &original.turn[0].provider().scope;
    let check = "verify-first-exchange";
    let finish_check = crate::session::checks::hold_tool_check(
        handle.services.observer.check_runner.clone(),
        &original,
        scope,
        check,
    )?;

    // Let the first provider turn settle while the check result is still pending.
    let permit = fixture.park_after_reply(initial).await?;
    let waiting = fixture
        .live_exchange(&original.id)
        .context("waiting check exchange")?;
    assert!(
        waiting.is_waiting(),
        "the check result was still pending at {:?}",
        waiting.state()
    );
    let interim_message = waiting.turn[0]
        .messages()
        .iter()
        .find(|message| message.text() == interim)
        .context("missing interim reply")?;
    assert_eq!(interim_message.pending_check_results, [check]);
    assert!(
        waiting.response().is_none(),
        "the interim reply became the exchange response"
    );
    let live = timeline
        .lock()
        .expect("transcript lock")
        .snapshot(&document)?;
    assert!(
        !live.block.iter().any(final_response),
        "interim reply presented as final"
    );

    // The provider finished its turn. Also wait for the input receipt to retire.
    let submissions = &handle.services.observer.input;
    loop {
        let changed = submissions.changed.notified();
        if submissions
            .snapshot()?
            .messages
            .iter()
            .all(|message| message.id.as_str() != "first")
        {
            break;
        }
        changed.await;
    }

    // Queue a new exchange, then submit a steer while the original exchange owns the result.
    let next = InputSession::submission("next", "Start the next exchange", InputIntent::Queue)?;
    submissions.apply(next)?;
    let steer = InputSession::submission("steer", STEER, InputIntent::Auto)?;
    handle
        .input_request(
            forge_protocol::message::Request::new(2, "session.active.input.apply", steer)?,
            crate::protocol::RuntimeMethod::SessionInputApply,
            &fixture.sink,
        )
        .await?;
    drop(permit);
    handle
        .sender
        .schedule_next_message(fixture.sink.clone())
        .await?;
    // Wait for the provider barrier to confirm the prompt was sent.
    fixture.wait(steering).await?;
    assert!(
        !submissions.snapshot()?.messages.iter().any(|message| {
            message.id.as_str() == "steer"
                && message.status() == crate::session::input::InputStatus::Queued
        }),
        "Ctrl-S stayed queued while its exchange waited for the check"
    );
    // Wait for the provider turn to start, then read the pending document update.
    let live = loop {
        let live = handle.session.lock().await;
        let started = fixture.live_exchange(&original.id).is_some_and(|exchange| {
            exchange.turn.len() == 2
                && exchange.turn[1].state() == forge_exchange::turn::TurnState::Running
        });
        if started {
            let mut opened = timeline.lock().expect("transcript lock");
            opened.flush_document()?;
            let thinking = opened
                .snapshot(&document)?
                .block
                .into_iter()
                .filter_map(|block| block.metadata.node)
                .find(|node| node.id.0 == format!("{}:exchange", original.id))
                .context("live Thinking heading")?;
            assert_eq!(thinking.display, forge_buffer::node::NodeDisplay::Heading);
            drop(opened);
            crate::session::timeline::SessionTimeline::apply_request(
                &timeline,
                crate::session::timeline::ViewRequest::Node {
                    request: forge_transcript::nodes::NodeRequest {
                        document: document.clone(),
                        view: ViewId("check-response-view".into()),
                        sequence: 1,
                        node: thinking.id.0,
                        generation: thinking.generation,
                        action: forge_transcript::nodes::NodeAction::SetExpansion {
                            expanded: true,
                        },
                        rows: 64,
                        width: WidthProfile::default(),
                    },
                },
            )?;
            let mut opened = timeline.lock().expect("transcript lock");
            opened.flush_document()?;
            break opened.snapshot(&document)?;
        }
        drop(live);
        tokio::task::yield_now().await;
    };
    assert_eq!(
        steer_count(&live.block),
        1,
        "the live steer should appear once"
    );
    let permit = fixture.park_after_reply(steering).await?;
    let waiting = fixture
        .live_exchange(&original.id)
        .context("exchange awaiting the check result")?;
    assert!(waiting.is_waiting());
    assert_eq!(waiting.turn.len(), 2);
    assert!(
        waiting.response().is_none(),
        "the steering reply became the exchange response"
    );
    assert_eq!(history.list_exchange(&fixture.session)?.len(), 1);

    // Deliver the final result to the same exchange before allowing the queued exchange.
    finish_check()?;
    handle
        .sender
        .schedule_next_message(fixture.sink.clone())
        .await?;
    drop(permit);
    fixture.wait(follow_up).await?;
    let live_exchange = loop {
        let exchanges = history.list_exchange(&fixture.session)?;
        if exchanges.len() != 1 {
            crate::error::bail!("the next exchange opened before check settlement");
        }
        if let Some(live) = fixture.live_exchange(&original.id)
            && live.turn.len() == 3
        {
            break live;
        }
        tokio::task::yield_now().await;
    };
    assert_eq!(live_exchange.id, original.id);
    assert_eq!(
        live_exchange.turn.len(),
        3,
        "the result did not continue its original exchange"
    );
    assert_eq!(live_exchange.state(), ExchangeState::Running);
    let queued = handle.services.observer.input.snapshot()?;
    let next = queued
        .messages
        .iter()
        .find(|message| message.id.as_str() == "next")
        .context("next input")?;
    assert_eq!(
        next.status(),
        crate::session::input::InputStatus::Queued
    );

    // The provider barrier confirms the send. Wait for the session to accept it before
    // releasing the reply that this case expects to follow the check result.
    while !handle
        .services.observer
        .input.pending
        .finished_check_ids(&original.id)
        .is_empty()
    {
        tokio::task::yield_now().await;
    }
    fixture.release(follow_up).await?;
    let exchanges = fixture.settled_exchanges(2).await?;
    let [checked, next] = exchanges.as_slice() else {
        crate::error::bail!("expected exactly the check exchange and its successor");
    };
    assert_eq!(checked.id, original.id);
    assert_eq!(checked.state(), ExchangeState::Complete);
    assert_eq!(checked.turn.len(), 3);
    assert_eq!(
        checked.input_node("steer").map(|input| input.text.as_str()),
        Some(STEER),
        "reopened history should retain the resumed steer"
    );
    let (_, answer) = checked.response().context("missing final reply")?;
    assert_eq!(answer.text(), final_reply);
    assert_eq!(next.prompt, "Start the next exchange");
    let page = history.history_window(
        forge_transcript::history::entry::HistoryView {
            session_id: &fixture.session,
            width: &WidthProfile::default(),
            heading_display: Default::default(),
        },
        forge_history::reader::HistorySource::Root,
        None,
        Some(8),
    )?;
    let check_entry = page
        .entries
        .iter()
        .find(|entry| entry.entry.id == checked.id)
        .context("check exchange document entry")?;
    let finals = check_entry
        .entry
        .block
        .iter()
        .filter(|block| final_response(block))
        .collect::<Vec<_>>();
    assert_eq!(
        finals.len(),
        1,
        "saved check exchange needs its final response"
    );
    assert!(finals[0].text.rows().any(|row| row.contains(final_reply)));
    let with_thoughts = history
        .indexed_transcript_expansion(
            &fixture.session,
            &checked.id,
            &WidthProfile::default(),
            &std::collections::HashSet::from([forge_buffer::identity::FoldId(format!(
                "{}:exchange",
                checked.id,
            ))]),
        )?
        .context("expanded check exchange")?;
    let blocks = &with_thoughts.entry.block;
    assert!(
        blocks
            .iter()
            .any(|block| block.text.rows().any(|row| row.contains(interim)))
    );
    assert_eq!(steer_count(blocks), 1, "the saved steer should appear once");
    let close = checked
        .completed_at_ms()
        .context("missing check close time")?;
    let start = next
        .turn
        .iter()
        .map(|turn| turn.started_at_ms())
        .min()
        .context("missing successor turn")?;
    assert!(
        close <= start,
        "the next native turn began before the check exchange closed"
    );
    fixture.finish().await
}

/// A result addressed to a closed exchange cannot reach another exchange's provider turn.
#[tokio::test]
async fn check_result_waits_for_its_own_exchange() -> Result<()> {
    let fixture = InputSession::start("check-for-closed-exchange").await?;
    fixture.submit("original", "Start checks")?;
    let origin = fixture.settled_exchanges(1).await?[0].id.clone();
    let barrier = fixture.hold().await?;
    fixture.submit("question", "What command ran?")?;
    fixture.wait(&barrier).await?;
    let handle = &fixture.handle;
    let control = handle.services.control.clone().acquire_owned().await?;
    submit_check_result(handle, &origin, "deferred")?;
    let pending_inputs = &handle.services.observer.input.pending;
    drop(control);
    fixture.release(&barrier).await?;
    let exchanges = fixture.settled_exchanges(2).await?;
    assert_eq!(exchanges[0].id, origin);
    assert_eq!(exchanges[0].turn.len(), 1);
    assert_eq!(exchanges[1].turn.len(), 1);
    assert!(pending_inputs.contains("check-result:deferred"));
    fixture.finish().await
}
