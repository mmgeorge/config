use super::completed_event;
use forge_exchange::turn::test_support::{
    self, NativeEvent, item_event, turn_event,
};
use forge_exchange::*;
use forge_plan::{PlanElicitation, PlanQuestion, PlanQuestionResponse, PlanQuestionSet};
use forge_provider_api::{
    AgentMessageRole, InspectableArguments, FinishedItem, ItemEvent, ItemStart, ToolSnapshot,
    ToolDescriptor, ToolItemEvent,
};

/// Build one inspectable native tool descriptor for lifecycle fixtures.
fn descriptor() -> ToolDescriptor {
    ToolDescriptor {
        semantics: Default::default(),
        name: "probe".into(),
        title: "Probe".into(),
        arguments: InspectableArguments::empty(),
    }
}

fn interaction() -> Exchange {
    let mut exchange = forge_exchange::test_support::running_exchange("interaction-one");
    exchange.agent_id = "primary".into();
    exchange.session_id = "session-one".into();
    exchange.prompt = "inspect the repository".into();
    exchange.opening = forge_exchange::ExchangeOpening::user_text(exchange.prompt.clone());
    exchange.created_at_ms = 1;
    exchange.clock = forge_exchange::ExchangeClock::Paused { elapsed_ms: 0 };
    exchange
}

fn started(name: &str) -> (Exchange, forge_provider_api::TurnAddress) {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, name, 1);
    (exchange, address)
}

pub(super) fn finish_turn(
    exchange: &mut Exchange,
    address: &forge_provider_api::TurnAddress,
    at: i64,
) {
    let outcome = forge_exchange::turn::TurnOutcome::Completed {
        stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
    };
    assert!(
        exchange
            .apply_event(&completed_event(address, outcome, at), at)
            .unwrap()
    );
}

fn completed_response(
    exchange: &mut Exchange,
    address: &forge_provider_api::TurnAddress,
    id: &str,
    text: &str,
    at: i64,
    pending: &[&str],
) -> forge_exchange::error::Result<()> {
    let NativeEvent { scope, event } =
        test_support::message(address, id, Some(AgentMessageRole::Response), text);
    exchange.update(
        &scope,
        &event,
        at,
        pending.iter().map(|id| (*id).to_owned()).collect(),
    )?;
    exchange.apply_event(&test_support::message_completed(address, id, text), at)?;
    Ok(())
}

#[test]
fn replacing_an_exchange_uses_its_provider_turns() -> forge_exchange::error::Result<()> {
    let mut exchange = interaction();
    assert_eq!(exchange.outcome_when_replaced(), ExchangeOutcome::Cancelled);

    exchange.resume(1)?;
    let address = running_turn(&mut exchange, "first", 2);
    assert_eq!(exchange.outcome_when_replaced(), ExchangeOutcome::Interrupted);

    finish_turn(&mut exchange, &address, 3);
    assert_eq!(exchange.outcome_when_replaced(), ExchangeOutcome::Complete);
    Ok(())
}

/// Reject a start at both writer failure boundaries and retry under the same invocation.
#[test]
fn rejected_start_restores_stop_flags_and_turn_indexes() -> forge_exchange::error::Result<()> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    exchange.cancellation_requested = true;
    exchange.stop_unrecorded_provider_work = true;
    let address = test_support::address(&exchange, "first");
    let start = forge_provider_api::turn::TurnStarted::new(2);
    let before = exchange.clone();
    for result in [
        Ok((false, false)),
        Err(forge_exchange::ExchangeError::Rejected(
            "start write failed".into(),
        )),
    ] {
        let rejected = exchange.edit(&address.scope)?.apply_start(
            &address,
            &start,
            Some("workspace"),
            |record, _| {
                assert!(record.has_turn(&address));
                assert!(!record.cancellation_requested);
                assert!(!record.stop_unrecorded_provider_work);
                result
            },
        );
        assert!(rejected.is_err());
        assert!(!exchange.has_invocation(&address.scope));
        assert!(exchange.turn_by_address(&address).is_none());
        assert!(exchange.cancellation_requested);
        assert!(exchange.stop_unrecorded_provider_work);
        assert_eq!(exchange, before);
    }
    let mut edit = exchange.edit(&address.scope)?;
    assert!(matches!(
        edit.apply_start(&address, &start, None, |_, _| Ok::<
            _,
            forge_exchange::ExchangeError,
        >((true, false)))?,
        ExchangeChange::Started {
            resumed_steering: false
        }
    ));
    assert!(matches!(
        edit.apply_start::<forge_exchange::ExchangeError>(&address, &start, None, |_, _| panic!(
            "duplicate start"
        ))?,
        ExchangeChange::Unchanged
    ));
    Ok(())
}

/// A stop requested during one turn describes only that turn. An exchange that a later turn
/// reopens, such as a check result delivered after a cancel, recovers as interrupted when an
/// editor exit ends that later turn, because the user cancelled nothing it did.
#[test]
fn new_turn_clears_the_cancellation_of_the_previous_turn() {
    let mut exchange = interaction();
    let first = test_support::address(&exchange, "first");
    exchange.start_turn(first.clone(), 10).unwrap();
    exchange.cancellation_requested = true;
    exchange.start_turn(first.clone(), 10).unwrap();
    assert!(
        exchange.cancellation_requested,
        "repeating the running turn's start forgot its cancellation"
    );
    finish_turn(&mut exchange, &first, 20);
    exchange
        .start_turn(test_support::address(&exchange, "second"), 30)
        .unwrap();
    assert!(
        !exchange.cancellation_requested,
        "the next turn inherited the previous turn's cancellation"
    );
}

/// Preserve native steering evidence arriving after completion without reopening input admission.
#[test]
fn finalizing_exchange_retains_acknowledged_input_without_reopening() {
    let mut exchange = interaction();
    let invocation = test_support::address(&exchange, "first").scope;
    exchange.resume(10).unwrap();
    exchange
        .begin_finalization(ExchangeOutcome::Complete, 30)
        .unwrap();
    let acknowledge = |exchange: &mut Exchange, id: &str, text: &str, at| {
        exchange.append_acknowledged_input(
            &invocation,
            Some(id.into()),
            None,
            InputIntent::user_text(text.into()),
            text.into(),
            at,
        )
    };
    let prompt = acknowledge(&mut exchange, "late-steering", "accepted", 40).unwrap();
    assert_eq!(prompt.id, "late-steering");
    assert_eq!(exchange.state(), ExchangeState::Finalizing);
    assert_eq!(exchange.elapsed(100), 20);
    assert!(
        exchange
            .append_input(InputIntent::user_text("new".into()), "new".into(), 50)
            .is_err()
    );
    exchange.finish(ExchangeOutcome::Complete, 60).unwrap();
    let node_count = exchange.node_list.len();
    assert!(acknowledge(&mut exchange, "late-steering", "accepted", 70).is_ok());
    assert_eq!(exchange.node_list.len(), node_count);
    assert!(acknowledge(&mut exchange, "after-terminal", "late", 70).is_err());
    assert_eq!(exchange.state(), ExchangeState::Complete);
}

fn submission(id: &str) -> forge_provider_api::SubmissionId {
    forge_provider_api::SubmissionId::try_from(id.to_owned()).unwrap()
}

/// Start one native turn of the fixture exchange under its own invocation.
fn running_turn(
    exchange: &mut Exchange,
    name: &str,
    now_ms: i64,
) -> forge_provider_api::TurnAddress {
    let address = test_support::address(exchange, name);
    let started = turn_event(
        &address,
        forge_provider_api::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(now_ms)),
    );
    assert!(exchange.apply_event(&started, now_ms).unwrap());
    address
}

/// Report one native user item that carries a Forge submission, as providers do at consumption.
fn echo(
    address: &forge_provider_api::TurnAddress,
    item_id: &str,
    submission_id: &forge_provider_api::SubmissionId,
) -> NativeEvent {
    item_event(
        address,
        item_id,
        ItemEvent::Started(ItemStart::UserMessage(
            forge_provider_api::UserMessageStart {
                text: "prefer the short form".into(),
                submission_id: Some(submission_id.clone()),
            },
        )),
    )
}

fn observe(exchange: &mut Exchange, event: &NativeEvent, now_ms: i64) -> ExchangeChange {
    let NativeEvent { scope, event } = event;
    exchange.update(scope, event, now_ms, Vec::new()).unwrap()
}

/// Get any input consumed by an accepted message fixture.
fn consumed_input(change: ExchangeChange) -> Option<ExchangeInput> {
    let ExchangeChange::Message(message) = change else {
        panic!("expected an input echo")
    };
    message.consumed.map(|prompt| *prompt)
}

fn acknowledge(
    exchange: &mut Exchange,
    address: &forge_provider_api::TurnAddress,
    submission_id: &forge_provider_api::SubmissionId,
    now_ms: i64,
) -> ExchangeInput {
    exchange
        .append_acknowledged_input(
            &address.scope,
            Some(format!("input:{}", submission_id.as_str())),
            Some(submission_id.clone()),
            InputIntent::user_text("prefer the short form".into()),
            "prefer the short form".into(),
            now_ms,
        )
        .unwrap()
}

/// Name the displayed nodes in order, which is the transcript's exchange order.
fn displayed(exchange: &Exchange) -> Vec<String> {
    exchange
        .node_list
        .iter()
        .filter(|node| exchange.displays_node(node))
        .map(|node| node.id().to_owned())
        .collect()
}

fn consumption(exchange: &Exchange, id: &str) -> InputConsumption {
    exchange
        .node_list
        .iter()
        .find_map(|node| match node {
            ExchangeNode::ExchangeInput { prompt } if prompt.id == id => {
                Some(prompt.consumption.clone())
            }
            _ => None,
        })
        .expect("input node")
}

#[test]
fn pending_checks_keep_steering_with_the_request_until_the_complete_results()
-> forge_exchange::error::Result<()> {
    let (mut exchange, original) = started("original");
    let runs = ["build", "test"];
    completed_response(
        &mut exchange,
        &original,
        "waiting",
        "Waiting for results",
        2,
        &runs,
    )?;
    assert!(exchange.response().is_none());
    let steer = submission("steer");
    acknowledge(&mut exchange, &original, &steer, 3);
    observe(&mut exchange, &echo(&original, "steer-echo", &steer), 4);
    let result = |id: &str, complete| forge_provider_api::forge::CheckResult {
        run_id: id.to_owned(),
        exchange_id: "interaction-one".into(),
        state: forge_provider_api::forge::CheckResultState::Failed,
        complete,
        checks: Vec::new(),
    };
    let check_input = |complete| InputIntent::User {
        content: forge_exchange::input::UserInputContent::CheckResult {
            result: Box::new(result("build", true)),
            additional_results: vec![result("test", complete)],
        },
    };
    exchange.append_input(check_input(false), "Partial results".into(), 5)?;
    completed_response(
        &mut exchange,
        &original,
        "partial",
        "Test still running",
        2,
        &runs,
    )?;
    assert!(exchange.response().is_none());
    finish_turn(&mut exchange, &original, 6);
    let continuation = running_turn(&mut exchange, "continuation", 7);
    completed_response(
        &mut exchange,
        &continuation,
        "answer",
        "Completed work",
        2,
        &runs,
    )?;
    assert!(exchange.response().is_none());
    exchange.append_fallback_prompt(
        &continuation.scope,
        Some("results".into()),
        Some(submission("results")),
        check_input(true),
        "Complete results".into(),
        8,
    )?;
    let reopened: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    assert_eq!(reopened.response().unwrap().1.text(), "Completed work");
    Ok(())
}

#[test]
fn replaced_response_yields_to_the_first_streaming_text() -> forge_exchange::error::Result<()> {
    let (mut exchange, original) = started("original");
    completed_response(
        &mut exchange,
        &original,
        "answer",
        "Original response",
        2,
        &[],
    )?;
    assert_eq!(exchange.response().unwrap().1.text(), "Original response");

    exchange.pause_for_restart(3)?;
    exchange.retire_responses_through(0);
    assert!(exchange.response().is_none());
    exchange.resume(4)?;
    let replacement = running_turn(&mut exchange, "replacement", 4);
    assert!(exchange.response().is_none());
    exchange.apply_event(
        &test_support::message(
            &replacement,
            "answer",
            Some(AgentMessageRole::Response),
            "Replacement response",
        ),
        5,
    )?;
    let (_, response) = exchange.response().unwrap();
    assert_eq!(
        response.state(),
        forge_exchange::turn::MessageState::Streaming
    );
    assert_eq!(response.text(), "Replacement response");
    Ok(())
}

#[test]
fn continuation_keeps_the_previous_answer_until_its_checks_arrive()
-> forge_exchange::error::Result<()> {
    let (mut exchange, first) = started("first");
    let result = |run: &str, complete| InputIntent::User {
        content: forge_exchange::input::UserInputContent::CheckResult {
            result: Box::new(forge_provider_api::forge::CheckResult {
                run_id: run.into(),
                exchange_id: "interaction-one".into(),
                state: forge_provider_api::forge::CheckResultState::Failed,
                complete,
                checks: Vec::new(),
            }),
            additional_results: Vec::new(),
        },
    };
    exchange.append_input(result("first-build", true), "First results".into(), 2)?;
    completed_response(
        &mut exchange,
        &first,
        "first-answer",
        "First answer",
        3,
        &[],
    )?;
    finish_turn(&mut exchange, &first, 4);
    let second = running_turn(&mut exchange, "second", 5);
    exchange.append_fallback_prompt(
        &second.scope,
        Some("follow-up".into()),
        Some(submission("follow-up")),
        InputIntent::user_text("Next request".into()),
        "Next request".into(),
        5,
    )?;
    exchange.append_input(result("next-build", false), "Partial results".into(), 6)?;

    let respond = |exchange: &mut Exchange, id, text, at| -> forge_exchange::error::Result<()> {
        let NativeEvent { scope, event } =
            test_support::message(&second, id, Some(AgentMessageRole::Response), text);
        exchange.update(&scope, &event, at, vec!["next-build".into()])?;
        Ok(())
    };
    respond(&mut exchange, "waiting", "Waiting", 7)?;
    let read_last = |exchange: &Exchange| {
        exchange
            .response()
            .map(|(_, message)| message.text().to_owned())
    };
    assert_eq!(read_last(&exchange).as_deref(), Some("First answer"));
    exchange.append_input(result("next-build", true), "Complete results".into(), 8)?;
    assert_eq!(read_last(&exchange).as_deref(), Some("First answer"));
    respond(&mut exchange, "last-answer", "Final answer", 9)?;
    assert_eq!(read_last(&exchange).as_deref(), Some("Final answer"));
    let reopened: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    assert_eq!(read_last(&reopened).as_deref(), Some("Final answer"));
    Ok(())
}

/// Keep a deferred steer's prompt ahead of the continuation's already published output.
#[test]
fn dispatched_steer_precedes_output_that_arrived_before_acknowledgement() {
    let (mut exchange, original) = started("original");
    test_support::tool(
        &mut exchange,
        &original,
        "background",
        ItemStart::CommandExecution(descriptor()),
        [
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            ItemEvent::Tool {
                event: ToolItemEvent::Backgrounded,
            },
        ],
        1,
    )
    .unwrap();
    completed_response(
        &mut exchange,
        &original,
        "original-response",
        "Original response",
        2,
        &[],
    )
    .unwrap();
    let mut expected_rows = displayed(&exchange);
    finish_turn(&mut exchange, &original, 3);

    let continuation = running_turn(&mut exchange, "continuation", 4);
    let continuation_commentary = test_support::message(
        &continuation,
        "continuation-progress",
        Some(AgentMessageRole::Commentary),
        "Checking the next request",
    );
    assert!(exchange.apply_event(&continuation_commentary, 5).unwrap());
    let continuation_row = displayed(&exchange).last().unwrap().clone();
    let prompt = exchange
        .append_fallback_prompt(
            &continuation.scope,
            Some("deferred-steer".into()),
            Some(submission("deferred-steer")),
            InputIntent::user_text("Prefer the short form".into()),
            "Prefer the short form".into(),
            6,
        )
        .unwrap();

    assert_eq!(prompt.consumption, InputConsumption::Consumed);
    expected_rows.extend([prompt.id, continuation_row]);
    assert_eq!(displayed(&exchange), expected_rows);
    let late = item_event(
        &original,
        "background",
        ItemEvent::Tool {
            event: ToolItemEvent::Output(forge_provider_api::TextUpdate::Append(
                "Late output".into(),
            )),
        },
    );
    assert!(exchange.apply_event(&late, 7).unwrap());
    assert_eq!(exchange.response().unwrap().1.text(), "Original response");
    let (turn, tool) = exchange.tools().next().expect("original tool");
    assert_eq!(turn.provider(), &original);
    assert_eq!(&*tool.output, "Late output");
    assert!(
        exchange
            .turn_by_address(&continuation)
            .unwrap()
            .messages()
            .iter()
            .any(|message| message.text() == "Checking the next request")
    );
}

/// Only the matching replacement echo confirms the steer; neither echo creates a user row.
#[test]
fn replacement_echo_confirms_the_existing_steer() {
    let (mut exchange, first) = started("first");
    let prompt = acknowledge(&mut exchange, &first, &submission("steer"), 2);
    exchange.pause_for_restart(3).unwrap();
    exchange.resume(4).unwrap();
    let next = running_turn(&mut exchange, "second", 4);
    assert!(
        exchange
            .pending_status_inputs()
            .any(|input| input.id == prompt.id)
    );
    let replacement = submission("replacement");
    exchange
        .bind_restarted_steering(&prompt.id, replacement.clone())
        .unwrap();
    assert!(
        exchange
            .pending_status_inputs()
            .all(|input| input.id != prompt.id)
    );
    observe(
        &mut exchange,
        &echo(&next, "foreign", &submission("other")),
        5,
    );
    assert_eq!(
        consumption(&exchange, &prompt.id),
        InputConsumption::Unconfirmed
    );
    observe(
        &mut exchange,
        &echo(&next, "replacement-echo", &replacement),
        6,
    );
    assert_eq!(
        consumption(&exchange, &prompt.id),
        InputConsumption::Consumed
    );
    assert_eq!(
        displayed(&exchange)
            .iter()
            .filter(|id| **id == prompt.id)
            .count(),
        1
    );
}

/// Acknowledgement waits for consumption, and the echo places the row where it arrived.
#[test]
fn steering_echo_consumes_acknowledged_input_at_its_position() {
    let (mut exchange, address) = started("first");
    let steer = submission("steer");
    let before = test_support::message(
        &address,
        "before",
        Some(AgentMessageRole::Commentary),
        "Reading files",
    );
    assert!(exchange.apply_event(&before, 2).unwrap());
    let prompt = acknowledge(&mut exchange, &address, &steer, 3);
    assert_eq!(
        prompt.consumption,
        InputConsumption::AwaitingConsumption {
            invocation: address.scope.clone()
        }
    );
    assert!(!displayed(&exchange).contains(&prompt.id));
    assert_eq!(exchange.awaiting_inputs().count(), 1);
    // Acknowledgement leaves the current message streaming, so a delta still extends it.
    let delta = item_event(
        &address,
        "before",
        ItemEvent::Message {
            event: forge_provider_api::MessageItemEvent::Delta(" and tests".into()),
        },
    );
    assert!(exchange.apply_event(&delta, 4).unwrap());
    assert_eq!(
        exchange.turn[0].messages()[0].text(),
        "Reading files and tests"
    );

    let consumed = observe(&mut exchange, &echo(&address, "echo", &steer), 5);
    assert_eq!(
        consumed_input(consumed).map(|input| input.id),
        Some(prompt.id.clone())
    );
    assert_eq!(
        consumption(&exchange, &prompt.id),
        InputConsumption::Consumed
    );
    let after = test_support::message(
        &address,
        "after",
        Some(AgentMessageRole::Response),
        "Short form",
    );
    assert!(exchange.apply_event(&after, 6).unwrap());
    let order = displayed(&exchange);
    let row = order.iter().position(|id| *id == prompt.id).unwrap();
    let response = order
        .iter()
        .position(|id| id.ends_with(":message:3"))
        .unwrap();
    assert!(row < response, "{order:?}");

    // Neither a repeated report nor a repeated acknowledgement moves the row or closes output.
    let repeated = observe(&mut exchange, &echo(&address, "echo-again", &steer), 7);
    assert!(consumed_input(repeated).is_none());
    let streaming = item_event(
        &address,
        "after",
        ItemEvent::Message {
            event: forge_provider_api::MessageItemEvent::Delta(" answer".into()),
        },
    );
    assert!(exchange.apply_event(&streaming, 8).unwrap());
    assert_eq!(exchange.turn[0].messages()[2].text(), "Short form answer");
    assert_eq!(
        acknowledge(&mut exchange, &address, &steer, 9).id,
        prompt.id
    );
    assert_eq!(displayed(&exchange), order);
}

/// A tool that starts after a consumed steering message is owned after that message, not by
/// the reasoning paragraph written before it.
#[test]
fn tools_after_a_steering_message_are_owned_after_it() {
    let (mut exchange, address) = started("first");
    let before = test_support::message(
        &address,
        "before",
        Some(AgentMessageRole::Commentary),
        "Reading files",
    );
    assert!(exchange.apply_event(&before, 2).unwrap());
    let start = |name: &str| {
        ItemStart::CommandExecution(ToolDescriptor {
            name: name.into(),
            title: name.into(),
            ..descriptor()
        })
    };
    test_support::tool(&mut exchange, &address, "earlier", start("earlier"), [], 3).unwrap();
    let steer = submission("steer");
    let prompt = acknowledge(&mut exchange, &address, &steer, 4);
    observe(&mut exchange, &echo(&address, "echo", &steer), 5);
    test_support::tool(&mut exchange, &address, "later", start("later"), [], 6).unwrap();
    let owner = |tool_id: &str| {
        exchange
            .entry
            .iter()
            .position(|entry| {
                matches!(entry, forge_exchange::ExchangeEntry::Commentary { commentary }
                    if commentary.tool.iter().any(|tools| tools.store.get(tool_id).is_some()))
            })
            .unwrap()
    };
    let steering = exchange
        .entry
        .iter()
        .position(|entry| entry.id() == prompt.id)
        .unwrap();
    assert!(owner("earlier") < steering, "{:#?}", exchange.entry);
    assert!(steering < owner("later"), "{:#?}", exchange.entry);
}

#[test]
fn rejected_first_tool_event_leaves_the_item_unadmitted() -> forge_exchange::error::Result<()> {
    use forge_provider_api::{ItemEvent, ItemStart, TextUpdate, ToolDescriptor, ToolItemEvent};

    let mut exchange = interaction();
    let address = running_turn(&mut exchange, "first", 1);
    let start = item_event(
        &address,
        "command",
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            title: "Run command".into(),
            name: "shell".into(),
            semantics: Default::default(),
            arguments: forge_provider_api::InspectableArguments::empty(),
        })),
    );
    let output = item_event(
        &address,
        "command",
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("output".into())),
        },
    );
    let before = exchange.clone();
    assert!(exchange.apply_event(&output, 2).is_err());
    assert_eq!(exchange, before);
    assert!(exchange.apply_event(&start, 3)?);
    assert!(!exchange.apply_event(&start, 4)?);
    assert!(exchange.apply_event(&output, 5)?);
    assert_eq!(exchange.tool_counter.total, 1);
    assert_eq!(exchange.tools().count(), 1);
    Ok(())
}

#[test]
fn repeated_tool_lifecycle_events_preserve_one_call() -> forge_exchange::error::Result<()> {
    let (mut exchange, turn) = started("first");
    let mut final_descriptor = descriptor();
    final_descriptor.title = "Completed survey".into();
    let finished = ToolSnapshot {
        outcome: forge_provider_api::ToolOutcome::Succeeded,
        descriptor: Some(final_descriptor),
        output: Some("survey results".to_owned()),
        changes: Default::default(),
    };
    for event in [
        ItemEvent::Started(ItemStart::CommandExecution(descriptor())),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded,
        },
        ItemEvent::Completed(FinishedItem::CommandExecution(finished)),
    ] {
        let event = item_event(&turn, "survey", event);
        assert!(exchange.apply_event(&event, 8)?);
        assert!(!exchange.apply_event(&event, 9)?);
    }
    let call = forge_exchange::turn::ToolAddress {
        turn,
        item_id: forge_provider_api::ItemId::new("survey")?,
    };
    let (_, tool, execution) = exchange.tool_history_record(&call).unwrap();
    assert_eq!(tool.output, "survey results");
    assert_eq!(execution.descriptor.title, "Completed survey");
    assert_eq!(tool.completed_at_ms, Some(8));
    assert_eq!(exchange.tool_counter.total, 1);
    assert_eq!(exchange.tool_counter.completed, 1);
    Ok(())
}

#[test]
fn conflicting_tool_result_preserves_tool_outcome_and_output() -> forge_exchange::error::Result<()>
{
    let (mut exchange, turn) = started("first");
    let finished = |output: &str| {
        ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
            outcome: forge_provider_api::ToolOutcome::Succeeded,
            descriptor: None,
            output: Some(output.to_owned()),
            changes: Default::default(),
        }))
    };
    let event = |event| item_event(&turn, "survey", event);
    exchange.apply_event(
        &event(ItemEvent::Started(ItemStart::CommandExecution(descriptor()))),
        2,
    )?;
    exchange.apply_event(&event(finished("rye")), 3)?;
    let before = exchange.clone();
    assert!(exchange.apply_event(&event(finished("wheat")), 4).is_err());
    assert_eq!(exchange, before);
    Ok(())
}

#[test]
fn running_tool_index_preserves_ties_and_detached_owners_after_reload()
-> forge_exchange::error::Result<()> {
    use forge_provider_api::ToolOutcome;
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};

    let (mut exchange, address) = started("first");
    let tool_event = |id, event| item_event(&address, id, ItemEvent::Tool { event });
    for (id, title) in [("earlier", "Earlier"), ("later", "Later")] {
        exchange.apply_event(
            &item_event(
                &address,
                id,
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    title: title.into(),
                    ..descriptor()
                })),
            ),
            2,
        )?;
    }
    assert_eq!(exchange.running_tool_label().as_deref(), Some("Later (+1)"));
    exchange.apply_event(&tool_event("later", ToolItemEvent::ExecutionStarted), 3)?;
    exchange.apply_event(&tool_event("earlier", ToolItemEvent::ExecutionStarted), 3)?;
    assert_eq!(exchange.running_tool_label().as_deref(), Some("Later (+1)"));

    exchange.apply_event(&tool_event("earlier", ToolItemEvent::Backgrounded), 4)?;
    exchange.apply_event(
        &completed_event(
            &address,
            TurnOutcome::Completed {
                stop_reason: TurnEndReason::Normal,
            },
            5,
        ),
        5,
    )?;
    assert_eq!(exchange.running_tool_label().as_deref(), Some("Earlier"));
    let mut restored: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    assert_eq!(restored.running_tool_label().as_deref(), Some("Earlier"));
    restored.apply_event(
        &item_event(
            &address,
            "earlier",
            ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        ),
        6,
    )?;
    assert_eq!(restored.running_tool_label(), None);
    Ok(())
}

#[test]
fn finished_compaction_updates_the_original_row_once() -> forge_exchange::error::Result<()> {
    let mut source = interaction();
    source.resume(1)?;
    let mut timeline = interaction();
    timeline.resume(1)?;
    let compaction = forge_provider_api::Compaction {
        id: "compaction".into(),
        thread_id: "thread".into(),
        state: forge_provider_api::CompactionState::Running,
        manual: false,
        started_at_ms: Some(2),
        completed_at_ms: None,
        result: Default::default(),
    };
    let position = source.record_compaction(compaction.clone(), 2);
    assert_eq!(
        timeline.update_compaction(&source.node_list[position]),
        Some((position, true))
    );
    let position = source.record_compaction(
        forge_provider_api::Compaction {
            state: forge_provider_api::CompactionState::Completed,
            completed_at_ms: Some(3),
            ..compaction
        },
        3,
    );
    assert_eq!(
        timeline.update_compaction(&source.node_list[position]),
        Some((position, true))
    );
    assert_eq!(
        timeline.update_compaction(&source.node_list[position]),
        Some((position, false))
    );
    assert_eq!(timeline.source_node_count(), 1);
    let Some(ExchangeNode::Compaction { id, compaction }) = timeline.node_list.last() else {
        panic!("missing timeline compaction");
    };
    let Some(ExchangeNode::Compaction {
        id: source_id,
        compaction: expected,
    }) = source.node_list.last()
    else {
        panic!("missing source compaction");
    };
    assert_eq!(id, source_id);
    assert_eq!(compaction, expected);
    Ok(())
}

#[test]
fn unacknowledged_echo_preserves_order_after_reload() -> forge_exchange::error::Result<()> {
    let (mut exchange, address) = started("first");
    exchange.apply_event(
        &test_support::message(
            &address,
            "answer",
            Some(AgentMessageRole::Response),
            "First answer",
        ),
        2,
    )?;
    exchange.apply_event(
        &test_support::message_completed(&address, "answer", "First answer"),
        3,
    )?;
    let first = submission("first-steer");
    let second = submission("second-steer");
    observe(&mut exchange, &echo(&address, "first-echo", &first), 4);
    let mut exchange: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    observe(&mut exchange, &echo(&address, "second-echo", &second), 5);
    let second_input = acknowledge(&mut exchange, &address, &second, 6);
    let first_input = acknowledge(&mut exchange, &address, &first, 7);
    assert!(first_input.consumption.is_consumed());
    assert!(second_input.consumption.is_consumed());
    assert_eq!(
        exchange
            .input_nodes()
            .map(|input| input.id.as_str())
            .collect::<Vec<_>>(),
        [first_input.id.as_str(), second_input.id.as_str()]
    );
    Ok(())
}

/// An echo that precedes acknowledgement reserves the input's position, even past completion.
#[test]
fn early_echo_anchors_acknowledgement_before_later_output() {
    let (mut exchange, address) = started("first");
    let steer = submission("steer");
    let early = observe(&mut exchange, &echo(&address, "echo", &steer), 2);
    assert!(consumed_input(early).is_none());
    let after = test_support::message(
        &address,
        "after",
        Some(AgentMessageRole::Response),
        "Short form",
    );
    assert!(exchange.apply_event(&after, 3).unwrap());
    let completed = test_support::message_completed(&address, "after", "Short form");
    assert!(exchange.apply_event(&completed, 3).unwrap());
    finish_turn(&mut exchange, &address, 4);
    assert!(
        displayed(&exchange)
            .iter()
            .all(|id| !id.ends_with(":message:1")),
        "the anchor rendered as a native user row"
    );
    // The retained anchor survives serialization with its turn and submission identity.
    let mut exchange: Exchange =
        serde_json::from_slice(&serde_json::to_vec(&exchange).unwrap()).unwrap();
    let messages_before = exchange.turn[0].messages().len();
    let prompt = acknowledge(&mut exchange, &address, &steer, 5);
    assert_eq!(prompt.consumption, InputConsumption::Consumed);
    assert_eq!(exchange.turn[0].messages().len(), messages_before);
    let order = displayed(&exchange);
    let row = order.iter().position(|id| *id == prompt.id).unwrap();
    let response = order
        .iter()
        .position(|id| id.ends_with(":message:2"))
        .unwrap();
    assert!(row < response, "{order:?}");
    let rows = exchange
        .node_list
        .iter()
        .filter(|node| matches!(node, ExchangeNode::ExchangeInput { .. }))
        .count();
    acknowledge(&mut exchange, &address, &steer, 6);
    assert_eq!(
        exchange
            .node_list
            .iter()
            .filter(|node| matches!(node, ExchangeNode::ExchangeInput { .. }))
            .count(),
        rows
    );
}

#[test]
fn question_answers_close_the_wait_and_update_the_transcript() -> forge_exchange::error::Result<()> {
    let (exchange, questions) = exchange_with_answered_question()?;
    let previous = exchange.clone();
    let answered = exchange.with_question_answers(questions, 2)?;
    assert_eq!(exchange, previous);
    assert!(!answered.awaiting_input());
    assert!(answered.elicitation().is_none());
    assert_eq!(answered.check_setup, Some(checks::CheckSetupState::Reviewed));

    let feedback = "Planning feedback:\n- Drying rack: North wall";
    assert!(answered.node_list.iter().any(|node| matches!(
        node,
        ExchangeNode::QuestionPresented { question, answer, .. }
            if question.id == "ink-room" && answer.as_deref() == Some(feedback)
    )));
    let input = answered.input_nodes().next().expect("answer input");
    let target = input.question.as_ref().expect("answer target");
    assert_eq!(input.intent, InputIntent::Answer);
    assert_eq!(input.text, feedback);
    assert_eq!(target.set_id, "ink-room");
    assert_eq!(
        target.answer,
        previous.elicitation().expect("saved questions").answer
    );
    Ok(())
}

#[test]
fn question_answers_do_not_change_a_finalizing_exchange() -> forge_exchange::error::Result<()> {
    let (mut exchange, questions) = exchange_with_answered_question()?;
    exchange.begin_finalization(ExchangeOutcome::Complete, 2)?;
    let previous = exchange.clone();
    let error = exchange.with_question_answers(questions, 3).unwrap_err();
    assert!(error.to_string().contains("state=Finalizing"));
    assert_eq!(exchange, previous);
    Ok(())
}

fn exchange_with_answered_question() -> forge_exchange::error::Result<(Exchange, PlanElicitation)> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    exchange.check_setup = Some(checks::CheckSetupState::Discovery);
    let mut questions = PlanElicitation::new(PlanQuestionSet {
        id: "ink-room".into(),
        questions: vec![PlanQuestion {
            id: "rack".into(),
            header: "Drying rack".into(),
            question: "Where should the rack go?".into(),
            options: Vec::new(),
            allow_freeform: true,
        }],
    });
    exchange.append_content_node(ExchangeNode::question_row(
        "rack",
        questions.question_set.clone(),
        None,
    ));
    questions.answer(
        "rack",
        PlanQuestionResponse::Other { text: "North wall".into() },
    )?;
    exchange.set_elicitation(Some(questions.clone()));
    exchange.set_awaiting_input(true);
    Ok((exchange, questions))
}

#[test]
fn stop_preserves_completed_messages_and_restores_streaming_on_rejection()
-> forge_exchange::error::Result<()> {
    use forge_exchange::turn::{MessageState, TurnOutcome, TurnState};

    let (mut exchange, address) = started("first");
    exchange.apply_event(
        &test_support::message(
            &address,
            "complete",
            Some(AgentMessageRole::Response),
            "Complete answer",
        ),
        2,
    )?;
    exchange.apply_event(
        &test_support::message_completed(&address, "complete", "Complete answer"),
        3,
    )?;
    exchange.apply_event(
        &test_support::message(&address, "streaming", None, "Draft"),
        4,
    )?;
    exchange.cancellation_requested = true;
    let before = exchange.clone();
    let error = exchange.commit_finish(ExchangeOutcome::Cancelled, 5, |stopped| {
        assert_eq!(stopped.state(), ExchangeState::Cancelled);
        let turn = &stopped.turn[0];
        assert_eq!(
            turn.state(),
            TurnState::Finished {
                outcome: TurnOutcome::Interrupted,
            }
        );
        assert_eq!(turn.messages()[0].state(), MessageState::Completed);
        assert_eq!(turn.messages()[1].state(), MessageState::Interrupted);
        Err::<(), _>(forge_exchange::ExchangeError::Rejected(
            "Stop write refused".into(),
        ))
    });
    assert_eq!(error.unwrap_err().to_string(), "Stop write refused");
    assert_eq!(exchange, before);
    Ok(())
}

#[test]
fn checkpoint_finish_restores_running_execution_on_commit_failure()
-> forge_exchange::error::Result<()> {
    let running = || -> forge_exchange::error::Result<Exchange> {
        let (mut exchange, address) = started("first");
        exchange.apply_event(
            &item_event(
                &address,
                "command",
                ItemEvent::Started(ItemStart::CommandExecution(descriptor())),
            ),
            2,
        )?;
        exchange.apply_event(
            &item_event(
                &address,
                "command",
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            ),
            3,
        )?;
        exchange.apply_event(
            &test_support::message(&address, "prose", None, "Pending answer"),
            4,
        )?;
        Ok(exchange)
    };
    let mut exchange = running()?;
    let before = exchange.clone();
    let tool_duration = exchange.tool_duration(8);
    let failure = exchange.commit_finish(ExchangeOutcome::Failed, 9, |staged| {
        assert!(staged.is_finished());
        assert_eq!(staged.tool_counter.running, 0);
        assert_eq!(staged.tool_counter.failed, 1);
        assert_eq!(
            staged.turn[0].messages()[0].state(),
            forge_exchange::turn::MessageState::Interrupted
        );
        assert!(staged.has_final_assistant());
        Err::<(), _>(forge_exchange::ExchangeError::Rejected(
            "checkpoint write refused".into(),
        ))
    });
    assert_eq!(failure.unwrap_err().to_string(), "checkpoint write refused");
    assert_eq!(exchange, before);
    assert_eq!(exchange.tool_duration(8), tool_duration);
    assert_eq!(exchange.running_tools().count(), 1);
    assert_eq!(exchange.turn[0].streaming_message_ids().count(), 1);
    assert!(!exchange.has_final_assistant());
    assert_eq!(exchange.tool_counter.failed, 0);

    let mut expected = running()?;
    expected.finish(ExchangeOutcome::Failed, 9)?;
    exchange.commit_finish(ExchangeOutcome::Failed, 9, |_| {
        Ok::<_, forge_exchange::ExchangeError>(())
    })?;
    assert_eq!(exchange, expected);
    assert_eq!(exchange.tool_duration(9), expected.tool_duration(9));
    Ok(())
}

#[test]
fn covered_input_without_echo_waits_until_settlement() {
    for outcome in [
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        forge_exchange::turn::TurnOutcome::Interrupted,
    ] {
        let (mut exchange, address) = started("first");
        let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
        let completed = completed_event(&address, outcome, 3);
        assert!(exchange.apply_event(&completed, 3).unwrap());
        assert!(matches!(
            consumption(&exchange, &prompt.id),
            InputConsumption::AwaitingConsumption { .. }
        ));
        let exchange_outcome = match outcome {
            forge_exchange::turn::TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
            _ => ExchangeOutcome::Interrupted,
        };
        exchange.finish(exchange_outcome, 4).unwrap();
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::Unconfirmed
        );
        assert!(displayed(&exchange).contains(&prompt.id));
    }
    // A failed exchange settles a still-running turn and its awaiting input together.
    let (mut exchange, address) = started("first");
    let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
    exchange.finish(ExchangeOutcome::Failed, 3).unwrap();
    assert_eq!(
        consumption(&exchange, &prompt.id),
        InputConsumption::Unconfirmed
    );
}

/// Evidence from another invocation or turn cannot consume or position an input.
#[test]
fn foreign_evidence_cannot_consume_input() {
    let (mut exchange, first) = started("first");
    let steer = submission("steer");
    let prompt = acknowledge(&mut exchange, &first, &steer, 2);
    // A turn the exchange never admitted reports nothing.
    let unknown = test_support::address(&exchange, "unknown");
    assert!(matches!(
        observe(&mut exchange, &echo(&unknown, "echo", &steer), 3),
        ExchangeChange::Unchanged
    ));
    let mut foreign = interaction();
    foreign.id = "interaction-two".into();
    let foreign_address = test_support::address(&foreign, "first");
    assert!(matches!(
        observe(&mut exchange, &echo(&foreign_address, "echo", &steer), 3),
        ExchangeChange::Unchanged
    ));
    // A later invocation of the same exchange cannot consume the first invocation's input.
    let completed = completed_event(&first, forge_exchange::turn::TurnOutcome::Interrupted, 4);
    assert!(exchange.apply_event(&completed, 4).unwrap());
    let second = running_turn(&mut exchange, "second", 5);
    let report = observe(&mut exchange, &echo(&second, "echo", &steer), 6);
    assert!(consumed_input(report).is_none());
    assert!(matches!(
        consumption(&exchange, &prompt.id),
        InputConsumption::AwaitingConsumption { invocation } if invocation == first.scope
    ));
}

#[test]
fn instruction_read_reports_its_source_position_and_ignores_duplicates()
-> forge_exchange::error::Result<()> {
    let (mut exchange, address) = started("first");
    let event = turn_event(
        &address,
        forge_provider_api::TurnEvent::InstructionRead(forge_provider_api::InstructionRead {
            path: "/garden/AGENTS.md".into(),
            file_name: "AGENTS.md".into(),
        }),
    );
    let source_position = exchange.source_node_count();
    assert!(matches!(
        observe(&mut exchange, &event, 5),
        ExchangeChange::Read { turn, source_start }
            if turn == address && source_start == source_position
    ));
    assert!(matches!(
        exchange.source_node(source_position),
        Some(ExchangeNode::InstructionRead { .. })
    ));
    assert!(!exchange.apply_event(&event, 6)?);
    assert_eq!(exchange.source_node_count(), source_position + 1);
    finish_turn(&mut exchange, &address, 7);
    let completed_rows = exchange.source_node_count();
    assert!(exchange.apply_event(&event, 8).is_err());
    assert_eq!(exchange.source_node_count(), completed_rows);
    Ok(())
}

#[test]
fn completed_turn_accepts_its_first_model_confirmation() -> forge_exchange::error::Result<()> {
    use forge_provider_api::{
        TurnEvent,
        model::{ModelId, ResolvedModel},
    };

    let (mut exchange, address) = started("first");
    finish_turn(&mut exchange, &address, 2);
    let confirmation = |name: &str, confirmed_at_ms| -> forge_exchange::error::Result<_> {
        Ok(turn_event(
            &address,
            TurnEvent::ModelResolved(ResolvedModel {
                model_id: ModelId::new(name)?,
                confirmed_at_ms,
            }),
        ))
    };
    assert!(exchange.apply_event(&confirmation("garden", 3)?, 3)?);
    assert!(!exchange.apply_event(&confirmation("garden", 4)?, 4)?);
    assert!(exchange.apply_event(&confirmation("orchard", 5)?, 5).is_err());
    let retained = exchange
        .turn_by_address(&address)
        .unwrap()
        .resolved_model()
        .unwrap();
    assert_eq!(retained.model_id.as_str(), "garden");
    assert_eq!(retained.confirmed_at_ms, 3);
    Ok(())
}

#[test]
fn repeated_turn_diagnostic_is_recorded_once() -> forge_exchange::error::Result<()> {
    use forge_provider_api::{ProviderOperationError, ProviderErrorKind, ProviderOperation, TurnEvent};

    let (mut exchange, address) = started("first");
    let error = ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Runtime);
    let diagnostic = turn_event(
        &address,
        TurnEvent::Error { error, message: None },
    );
    assert!(exchange.apply_event(&diagnostic, 2)?);
    assert!(!exchange.apply_event(&diagnostic, 3)?);
    assert_eq!(exchange.turn_by_address(&address).unwrap().errors(), &[error]);
    Ok(())
}

#[test]
fn interaction_appends_to_commentary_only_while_its_turn_is_running()
-> forge_exchange::error::Result<()> {
    use forge_provider_api::agent::{AgentEvent, AgentId, AgentInteraction};
    let (mut exchange, address) = started("first");
    let event = forge_provider_api::ProviderEvent::Agent {
        agent_id: AgentId::new("seed-cataloger").unwrap(),
        event: AgentEvent::Interaction(AgentInteraction {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            sender_label: None,
            target_label: Some("Seed Cataloger".into()),
            summary: forge_provider_api::SanitizedMessage::new("Asked Seed Cataloger").unwrap(),
            detail: Some("Check the rye seed count".into()),
        }),
    };
    let event = NativeEvent { scope: address.scope.clone().into(), event };
    let position = exchange.source_node_count();
    assert!(exchange.apply_event(&event, 2)?);
    assert!(matches!(
        exchange.source_node(position),
        Some(ExchangeNode::AgentInteraction { turn_id, .. }) if turn_id == exchange.turn[0].id()
    ));
    finish_turn(&mut exchange, &address, 3);
    assert!(!exchange.apply_event(&event, 4)?);
    Ok(())
}

#[test]
fn failed_native_echo_admission_restores_steering_and_source_order()
-> forge_exchange::error::Result<()> {
    let (mut exchange, address) = started("first");
    let pending = submission("pending");
    let prompt = acknowledge(&mut exchange, &address, &pending, 2);
    exchange.apply_event(
        &test_support::message(&address, "later", None, "Later content"),
        3,
    )?;
    let before = exchange.clone();
    let early = submission("early");
    for submission in [&pending, &early] {
        let item = forge_provider_api::ItemId::new("rejected-echo")?;
        let event = ItemEvent::Started(ItemStart::UserMessage(
            forge_provider_api::UserMessageStart {
                text: "prefer the short form".into(),
                submission_id: Some(submission.clone()),
            },
        ));
        let rejected = exchange.edit(&address.scope)?.apply_message(
            &address,
            &item,
            &event,
            4,
            Vec::new(),
            |_, change| {
                assert!(change.inputs_changed());
                Err(forge_exchange::ExchangeError::Rejected(
                    "rejected native input".into(),
                ))
            },
        );
        assert_eq!(rejected.unwrap_err().to_string(), "rejected native input");
        assert_eq!(exchange, before);
        assert_eq!(
            exchange
                .awaiting_inputs()
                .map(|input| input.id.as_str())
                .collect::<Vec<_>>(),
            [prompt.id.as_str()]
        );
    }
    let report = observe(&mut exchange, &echo(&address, "rejected-echo", &pending), 5);
    assert_eq!(
        consumed_input(report).map(|input| input.id),
        Some(prompt.id)
    );
    let later = acknowledge(&mut exchange, &address, &early, 6);
    assert!(matches!(
        later.consumption,
        InputConsumption::AwaitingConsumption { .. }
    ));
    Ok(())
}

/// Recovery closes consumption evidence, so late acknowledgement cannot recreate waiting state.
#[test]
fn closed_consumption_settles_late_acknowledgement() {
    let (mut exchange, address) = started("first");
    let waiting = acknowledge(&mut exchange, &address, &submission("waiting"), 2);
    exchange
        .begin_finalization(ExchangeOutcome::Complete, 3)
        .unwrap();
    assert!(exchange.close_input_consumption());
    assert!(!exchange.close_input_consumption());
    assert_eq!(
        consumption(&exchange, &waiting.id),
        InputConsumption::Unconfirmed
    );
    let mut exchange: Exchange =
        serde_json::from_slice(&serde_json::to_vec(&exchange).unwrap()).unwrap();
    let late = acknowledge(&mut exchange, &address, &submission("late"), 4);
    assert_eq!(late.consumption, InputConsumption::Unconfirmed);
    assert_eq!(exchange.awaiting_inputs().count(), 0);
    // Without closure, a finalizing exchange still waits for its normal finish.
    let mut open = interaction();
    open.resume(1).unwrap();
    let address = running_turn(&mut open, "first", 1);
    open.begin_finalization(ExchangeOutcome::Complete, 2)
        .unwrap();
    let late = acknowledge(&mut open, &address, &submission("late"), 3);
    assert!(late.is_awaiting_consumption());
}

/// A continuation paused after the provider echoed its instruction, and perhaps reasoned
/// without a visible summary, still produced nothing to show. Visible reasoning counts.
#[test]
fn echo_and_empty_reasoning_leave_a_continuation_output_free() {
    let continuation = |name: &str| {
        let mut exchange = interaction();
        exchange.opening = forge_exchange::ExchangeOpening::TaskFollowUp {
            reason: "The active task requires another turn".into(),
        };
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, name, 1);
        observe(&mut exchange, &echo(&address, "echo", &submission(name)), 2);
        (exchange, address)
    };
    let (mut echoed, address) = continuation("echoed");
    assert!(echoed.is_empty_task_follow_up());
    observe(
        &mut echoed,
        &forge_exchange::turn::test_support::reasoning(
            &address,
            "hidden",
            forge_provider_api::ReasoningKind::Summary,
            "",
        ),
        3,
    );
    assert!(echoed.is_empty_task_follow_up());
    let (mut reasoned, address) = continuation("reasoned");
    observe(
        &mut reasoned,
        &forge_exchange::turn::test_support::reasoning(
            &address,
            "summary",
            forge_provider_api::ReasoningKind::Summary,
            "**Continuing forward**",
        ),
        3,
    );
    assert!(!reasoned.is_empty_task_follow_up());
}

/// Report one native user item the way Codex does: the start carries no text and the
/// item's content follows as a delta, then the completion repeats it.
fn streamed_native_input(
    exchange: &mut Exchange,
    address: &forge_provider_api::TurnAddress,
    item_id: &str,
    text: &str,
) {
    let events = [
        ItemEvent::Started(ItemStart::UserMessage(
            forge_provider_api::UserMessageStart {
                text: String::new(),
                submission_id: None,
            },
        )),
        ItemEvent::Message {
            event: forge_provider_api::MessageItemEvent::Delta(text.into()),
        },
        ItemEvent::Completed(forge_provider_api::FinishedItem::UserMessage(
            forge_provider_api::MessageSnapshot {
                text: text.to_owned().into(),
                outcome: forge_provider_api::MessageOutcome::Completed,
            },
        )),
    ];
    for event in events {
        observe(exchange, &item_event(address, item_id, event), 2);
    }
}

/// Harness-authored input that a provider echoes without a submission, such as a
/// message carrying child results to a running parent, is never a transcript row,
/// even when the provider reports its text only after the item starts. Native input that
/// Harness did not author keeps its row.
#[test]
fn harness_authored_input_echoed_after_its_start_draws_no_row() {
    let (mut exchange, address) = started("first");
    let child_input = forge_provider_api::forge::TurnInput::from_child_results(vec![
        forge_provider_api::forge::AgentResult {
            agent: "/root/code-explorer-1".into(),
            task_id: "task".into(),
            status: "completed".into(),
            response: Some("Read every file.".into()),
            error: None,
        },
    ])
    .unwrap();
    streamed_native_input(
        &mut exchange,
        &address,
        "continuation",
        &forge_provider_api::forge::input_block(&child_input),
    );
    assert_eq!(displayed(&exchange), Vec::<String>::new());
    streamed_native_input(
        &mut exchange,
        &address,
        "other-client",
        "typed in another client",
    );
    let shown = exchange
        .node_list
        .iter()
        .filter(|node| exchange.displays_node(node))
        .map(|node| match node {
            ExchangeNode::TurnContent {
                item: forge_exchange::turn::TurnItem::Message { id },
                ..
            } => exchange.turn[0]
                .messages()
                .iter()
                .find(|message| message.id() == id)
                .map(|message| message.text().to_owned()),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(shown, vec![Some("typed in another client".to_owned())]);
}

/// Distinguish identical steering messages by their provider-reported identity.
#[test]
fn identical_steers_require_distinct_submission_evidence() {
    for identified in [true, false] {
        let (mut exchange, address) = started("invocation");
        let first_id = submission("first");
        let first = acknowledge(&mut exchange, &address, &first_id, 2);
        observe(&mut exchange, &echo(&address, "echo-one", &first_id), 2);
        assert_eq!(
            consumption(&exchange, &first.id),
            InputConsumption::Consumed
        );

        let second_id = submission("second");
        let second = acknowledge(&mut exchange, &address, &second_id, 3);
        if identified {
            observe(&mut exchange, &echo(&address, "echo-two", &second_id), 4);
        } else {
            streamed_native_input(&mut exchange, &address, "echo-two", "prefer the short form");
        }
        exchange.settle_input_consumption();
        let expected = if identified {
            InputConsumption::Consumed
        } else {
            InputConsumption::Unconfirmed
        };
        assert_eq!(consumption(&exchange, &second.id), expected);
    }
}

#[test]
fn unattributed_steering_echo_remains_visible() {
    for streamed in [false, true] {
        let (mut exchange, address) = started("first");
        let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
        if streamed {
            streamed_native_input(&mut exchange, &address, "echo", "prefer the short form");
        } else {
            observe(
                &mut exchange,
                &item_event(
                    &address,
                    "echo",
                    ItemEvent::Started(ItemStart::UserMessage(
                        forge_provider_api::UserMessageStart {
                            text: "prefer the short form".into(),
                            submission_id: None,
                        },
                    )),
                ),
                3,
            );
        }
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::AwaitingConsumption {
                invocation: address.scope.clone()
            },
            "streamed={streamed}"
        );
        let visible = displayed(&exchange);
        assert_eq!(visible.len(), 1, "streamed={streamed}");
        assert_ne!(visible[0], prompt.id, "the visible item is the native echo");
        exchange.settle_input_consumption();
        assert_eq!(
            consumption(&exchange, &prompt.id),
            InputConsumption::Unconfirmed
        );
        assert_eq!(displayed(&exchange).len(), 1, "streamed={streamed}");
        finish_turn(&mut exchange, &address, 4);
        exchange.finish(ExchangeOutcome::Complete, 5).unwrap();
        assert_eq!(displayed(&exchange).len(), 2, "streamed={streamed}");
    }
}
