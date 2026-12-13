use super::*;
use crate::turn::test_support::{NativeEvent, ObserveEvent as _, item_event, turn_event};
use forge_provider_api::{
    AgentMessageRole, InspectableArguments, ItemCompletion, ItemEvent, ItemStart, ToolCompletion,
    ToolDescriptor, ToolItemEvent,
};

/// Build one inspectable native tool descriptor for lifecycle fixtures.
fn descriptor() -> ToolDescriptor {
    ToolDescriptor {
        semantics: Default::default(),
        name: "probe".into(),
        title: "Probe".into(),
        arguments: InspectableArguments::new(serde_json::json!({})),
    }
}

fn interaction() -> Exchange {
    let mut exchange = crate::test_support::running_exchange("interaction-one");
    exchange.agent_id = "primary".into();
    exchange.session_id = "session-one".into();
    exchange.prompt = "inspect the repository".into();
    exchange.opening = crate::ExchangeOpening::user_text(exchange.prompt.clone());
    exchange.created_at_ms = 1;
    exchange.clock = crate::ExchangeClock::Paused { elapsed_ms: 0 };
    exchange
}

/// Reject a start at both writer failure boundaries and retry under the same invocation.
#[test]
fn rejected_start_restores_stop_flags_and_turn_indexes() -> anyhow::Result<()> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    exchange.cancellation_requested = true;
    exchange.stop_unrecorded_provider_work = true;
    let address = crate::turn::test_support::address(&exchange, "first");
    let start = forge_provider_api::turn::TurnStarted::new(2);
    let before = serde_json::to_value(&exchange)?;
    for result in [
        Ok((false, false)),
        Err(anyhow::anyhow!("start write failed")),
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
        assert_eq!(serde_json::to_value(&exchange)?, before);
    }
    let mut edit = exchange.edit(&address.scope)?;
    assert!(matches!(
        edit.apply_start(&address, &start, None, |_, _| Ok((true, false)))?,
        ExchangeChange::Started {
            resumed_steering: false
        }
    ));
    assert!(matches!(
        edit.apply_start(&address, &start, None, |_, _| panic!("duplicate start"))?,
        ExchangeChange::Unchanged
    ));
    Ok(())
}

/// A stop requested during one turn describes only that turn. An exchange that a later turn
/// reopens, such as a check result delivered after a cancel, recovers as interrupted when an
/// editor exit ends that later turn, because the user cancelled nothing it did.
#[test]
fn new_turn_clears_the_cancellation_of_the_previous_turn() {
    use crate::turn::TurnOutcome;
    let mut exchange = interaction();
    let first = crate::turn::test_support::address(&exchange, "first");
    exchange.start_turn(first.clone(), 10).unwrap();
    exchange.cancellation_requested = true;
    exchange.start_turn(first.clone(), 10).unwrap();
    assert!(
        exchange.cancellation_requested,
        "repeating the running turn's start forgot its cancellation"
    );
    let completed = crate::turn::test_support::completed_event(
        &first,
        TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        20,
    );
    assert!(exchange.observe_event(&completed, 20).unwrap());
    exchange
        .start_turn(crate::turn::test_support::address(&exchange, "second"), 30)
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
    let invocation = crate::turn::test_support::address(&exchange, "first").scope;
    exchange.resume(10).unwrap();
    exchange
        .begin_finalization(ExchangeOutcome::Complete, 30)
        .unwrap();
    let prompt = exchange
        .append_acknowledged_input(
            &invocation,
            Some("late-steering".into()),
            None,
            InputIntent::user_text("accepted".into()),
            "accepted".into(),
            40,
        )
        .unwrap();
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
    assert!(
        exchange
            .append_acknowledged_input(
                &invocation,
                Some("late-steering".into()),
                None,
                InputIntent::user_text("accepted".into()),
                "accepted".into(),
                70,
            )
            .is_ok()
    );
    assert_eq!(exchange.node_list.len(), node_count);
    assert!(
        exchange
            .append_acknowledged_input(
                &invocation,
                Some("after-terminal".into()),
                None,
                InputIntent::user_text("late".into()),
                "late".into(),
                70,
            )
            .is_err()
    );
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
    let address = crate::turn::test_support::address(exchange, name);
    let started = turn_event(
        &address,
        forge_provider_api::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(now_ms)),
    );
    assert!(exchange.observe_event(&started, now_ms).unwrap());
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
    exchange
        .observe_provider_evidence(scope, event, now_ms, Vec::new())
        .unwrap()
}

/// Get any input consumed by an accepted message fixture.
fn consumed_input(change: ExchangeChange) -> Option<ExchangeInput> {
    let ExchangeChange::Message(message) = change else {
        panic!("expected an input echo")
    };
    message.input.and_then(|input| input.consumed)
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
fn pending_checks_keep_steering_with_the_request_until_the_complete_results() -> anyhow::Result<()>
{
    let mut exchange = interaction();
    exchange.resume(1)?;
    let original = running_turn(&mut exchange, "original", 1);
    let response = |exchange: &mut Exchange, address, id, text, pending| -> anyhow::Result<()> {
        let NativeEvent { scope, event } =
            crate::turn::test_support::message(address, id, Some(AgentMessageRole::Response), text);
        exchange.observe_provider_evidence(&scope, &event, 2, pending)?;
        exchange.observe_event(
            &crate::turn::test_support::message_completed(address, id, text),
            2,
        )?;
        Ok(())
    };
    let runs = vec!["build".to_owned(), "test".to_owned()];
    response(
        &mut exchange,
        &original,
        "waiting",
        "Waiting for results",
        runs.clone(),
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
    let delivery = |complete| InputIntent::User {
        content: crate::input::UserInputContent::CheckResult {
            result: Box::new(result("build", true)),
            additional_results: vec![result("test", complete)],
        },
    };
    exchange.append_input(delivery(false), "Partial results".into(), 5)?;
    response(
        &mut exchange,
        &original,
        "partial",
        "Test still running",
        runs.clone(),
    )?;
    assert!(exchange.response().is_none());
    exchange.observe_event(
        &crate::turn::test_support::completed_event(
            &original,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            6,
        ),
        6,
    )?;
    let continuation = running_turn(&mut exchange, "continuation", 7);
    response(
        &mut exchange,
        &continuation,
        "answer",
        "Completed work",
        runs,
    )?;
    assert!(exchange.response().is_none());
    exchange.append_dispatched_input(
        &continuation.scope,
        Some("results".into()),
        Some(submission("results")),
        delivery(true),
        "Complete results".into(),
        8,
    )?;
    let reopened: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
    assert_eq!(reopened.response().unwrap().1.text(), "Completed work");
    Ok(())
}

#[test]
fn replaced_response_yields_to_the_first_streaming_text() -> anyhow::Result<()> {
    use crate::turn::test_support;

    let mut exchange = interaction();
    exchange.resume(1)?;
    let original = running_turn(&mut exchange, "original", 1);
    exchange.observe_event(
        &test_support::message(
            &original,
            "answer",
            Some(AgentMessageRole::Response),
            "Original response",
        ),
        2,
    )?;
    exchange.observe_event(
        &test_support::message_completed(&original, "answer", "Original response"),
        2,
    )?;
    assert_eq!(exchange.response().unwrap().1.text(), "Original response");

    exchange.pause_for_restart(3)?;
    exchange.retire_responses_through(0);
    assert!(exchange.response().is_none());
    exchange.resume(4)?;
    let replacement = running_turn(&mut exchange, "replacement", 4);
    assert!(exchange.response().is_none());
    exchange.observe_event(
        &test_support::message(
            &replacement,
            "answer",
            Some(AgentMessageRole::Response),
            "Replacement response",
        ),
        5,
    )?;
    let (_, response) = exchange.response().unwrap();
    assert_eq!(response.state(), crate::turn::MessageState::Streaming);
    assert_eq!(response.text(), "Replacement response");
    Ok(())
}

#[test]
fn continuation_keeps_the_previous_answer_until_its_checks_arrive() -> anyhow::Result<()> {
    use crate::turn::test_support;

    let mut exchange = interaction();
    exchange.resume(1)?;
    let first = running_turn(&mut exchange, "first", 1);
    let result = |run: &str, complete| InputIntent::User {
        content: crate::input::UserInputContent::CheckResult {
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
    exchange.observe_event(
        &test_support::message(
            &first,
            "first-answer",
            Some(AgentMessageRole::Response),
            "First answer",
        ),
        3,
    )?;
    exchange.observe_event(
        &test_support::message_completed(&first, "first-answer", "First answer"),
        3,
    )?;
    exchange.observe_event(
        &test_support::completed_event(
            &first,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            4,
        ),
        4,
    )?;
    let second = running_turn(&mut exchange, "second", 5);
    exchange.append_dispatched_input(
        &second.scope,
        Some("follow-up".into()),
        Some(submission("follow-up")),
        InputIntent::user_text("Next request".into()),
        "Next request".into(),
        5,
    )?;
    exchange.append_input(result("next-build", false), "Partial results".into(), 6)?;

    let respond = |exchange: &mut Exchange, id, text, at| -> anyhow::Result<()> {
        let NativeEvent { scope, event } =
            test_support::message(&second, id, Some(AgentMessageRole::Response), text);
        exchange.observe_provider_evidence(&scope, &event, at, vec!["next-build".into()])?;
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
    let reopened: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
    assert_eq!(read_last(&reopened).as_deref(), Some("Final answer"));
    Ok(())
}

/// Keep a deferred steer's prompt ahead of the continuation's already published output.
#[test]
fn dispatched_steer_precedes_output_that_arrived_before_acknowledgement() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let original = running_turn(&mut exchange, "original", 1);
    crate::turn::test_support::tool(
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
    let original_response = crate::turn::test_support::message(
        &original,
        "original-response",
        Some(AgentMessageRole::Response),
        "Original response",
    );
    assert!(exchange.observe_event(&original_response, 2).unwrap());
    let original_response_completed = crate::turn::test_support::message_completed(
        &original,
        "original-response",
        "Original response",
    );
    assert!(
        exchange
            .observe_event(&original_response_completed, 2)
            .unwrap()
    );
    let mut expected_rows = displayed(&exchange);
    let original_finished = crate::turn::test_support::completed_event(
        &original,
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        3,
    );
    assert!(exchange.observe_event(&original_finished, 3).unwrap());

    let continuation = running_turn(&mut exchange, "continuation", 4);
    let continuation_commentary = crate::turn::test_support::message(
        &continuation,
        "continuation-progress",
        Some(AgentMessageRole::Commentary),
        "Checking the next request",
    );
    assert!(exchange.observe_event(&continuation_commentary, 5).unwrap());
    let continuation_row = displayed(&exchange).last().unwrap().clone();
    let prompt = exchange
        .append_dispatched_input(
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
    assert!(exchange.observe_event(&late, 7).unwrap());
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
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let first = running_turn(&mut exchange, "first", 1);
    let prompt = acknowledge(&mut exchange, &first, &submission("steer"), 2);
    exchange.pause_for_restart(3).unwrap();
    exchange.resume(4).unwrap();
    let next = running_turn(&mut exchange, "second", 4);
    let replacement = submission("replacement");
    exchange
        .bind_restarted_steering(&prompt.id, replacement.clone())
        .unwrap();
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

/// A Ctrl-I steer leaves the status area as soon as the replacement turn adopts it as its
/// prompt, before the replacement reports consumption.
#[test]
fn steer_carried_into_a_replacement_leaves_the_status_area() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let first = running_turn(&mut exchange, "first", 1);
    let prompt = acknowledge(&mut exchange, &first, &submission("steer"), 2);
    exchange.pause_for_restart(3).unwrap();
    exchange.resume(4).unwrap();
    assert!(
        exchange
            .pending_status_inputs()
            .any(|input| input.id == prompt.id),
        "the unread steer waits in status until a replacement adopts it"
    );
    exchange
        .bind_restarted_steering(&prompt.id, submission("replacement"))
        .unwrap();
    assert!(
        exchange
            .pending_status_inputs()
            .all(|input| input.id != prompt.id)
    );
    assert!(displayed(&exchange).contains(&prompt.id));
}

/// Acknowledgement waits for consumption, and the echo places the row where it arrived.
#[test]
fn steering_echo_consumes_acknowledged_input_at_its_position() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
    let steer = submission("steer");
    let before = crate::turn::test_support::message(
        &address,
        "before",
        Some(AgentMessageRole::Commentary),
        "Reading files",
    );
    assert!(exchange.observe_event(&before, 2).unwrap());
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
    assert!(exchange.observe_event(&delta, 4).unwrap());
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
    let after = crate::turn::test_support::message(
        &address,
        "after",
        Some(AgentMessageRole::Response),
        "Short form",
    );
    assert!(exchange.observe_event(&after, 6).unwrap());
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
    assert!(exchange.observe_event(&streaming, 8).unwrap());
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
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
    let before = crate::turn::test_support::message(
        &address,
        "before",
        Some(AgentMessageRole::Commentary),
        "Reading files",
    );
    assert!(exchange.observe_event(&before, 2).unwrap());
    let start = |name: &str| {
        forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: name.into(),
            title: name.into(),
            arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
        })
    };
    crate::turn::test_support::tool(&mut exchange, &address, "earlier", start("earlier"), [], 3)
        .unwrap();
    let steer = submission("steer");
    let prompt = acknowledge(&mut exchange, &address, &steer, 4);
    observe(&mut exchange, &echo(&address, "echo", &steer), 5);
    crate::turn::test_support::tool(&mut exchange, &address, "later", start("later"), [], 6)
        .unwrap();
    let owner = |tool_id: &str| {
        exchange
            .entry
            .iter()
            .position(|entry| {
                matches!(entry, super::super::ExchangeEntry::Commentary { commentary }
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
fn steering_move_preserves_unrelated_source_placements() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
    let steer = submission("steer");
    let prompt = acknowledge(&mut exchange, &address, &steer, 2);
    let input = exchange.content_node_handle(&prompt.id).unwrap();
    let tool_id = forge_provider_api::ItemId::new("tool").unwrap();
    crate::turn::test_support::tool(
        &mut exchange,
        &address,
        tool_id.as_str(),
        forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            name: "shell".into(),
            title: "Read files".into(),
            arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
        }),
        [],
        3,
    )
    .unwrap();
    let turn = exchange.turn[0].id().to_owned();
    let tool_node = format!("{turn}:content:{tool_id}");
    let tool = exchange.content_node_handle(&tool_node).unwrap();
    let tool_position = exchange.node_list.position(tool);
    let owner = exchange
        .tool_history_location(&turn, &tool_id)
        .unwrap()
        .0
        .to_owned();
    assert!(exchange.node_list.rank(input) < exchange.node_list.rank(tool));

    observe(&mut exchange, &echo(&address, "echo", &steer), 4);

    assert_eq!(exchange.content_node_handle(&prompt.id), Some(input));
    assert_eq!(exchange.content_node_handle(&tool_node), Some(tool));
    assert_eq!(exchange.node_list.position(tool), tool_position);
    assert!(exchange.node_list.rank(tool) < exchange.node_list.rank(input));
    assert_eq!(
        exchange.tool_history_location(&turn, &tool_id),
        Some((owner.as_str(), 0, 0))
    );
    assert_eq!(
        exchange.running_tools().next().map(|(_, item, _)| item),
        Some(&tool_id)
    );
    let entry_position = |id: &str| {
        exchange
            .entry
            .iter()
            .position(|entry| entry.id() == id)
            .unwrap()
    };
    assert!(entry_position(&owner) < entry_position(&prompt.id));
}

#[test]
fn rejected_first_tool_event_leaves_the_item_unadmitted() -> anyhow::Result<()> {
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
            arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
        })),
    );
    let output = item_event(
        &address,
        "command",
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("output".into())),
        },
    );
    let before = serde_json::to_value(&exchange)?;
    assert!(exchange.observe_event(&output, 2).is_err());
    assert_eq!(serde_json::to_value(&exchange)?, before);
    assert!(exchange.observe_event(&start, 3)?);
    assert!(!exchange.observe_event(&start, 4)?);
    assert!(exchange.observe_event(&output, 5)?);
    assert_eq!(exchange.tool_counter.total, 1);
    assert_eq!(exchange.tools().count(), 1);
    Ok(())
}

/// Reject each durable transition and verify that its retry still changes the original call.
#[test]
fn rejected_tool_lifecycle_restores_call_timing_and_counters() -> anyhow::Result<()> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    let turn = running_turn(&mut exchange, "first", 1);
    let call = crate::turn::ToolAddress {
        turn,
        item_id: forge_provider_api::ItemId::new("command")?,
    };
    let mut final_descriptor = descriptor();
    final_descriptor.title = "Completed command".into();
    for event in [
        ItemEvent::Started(ItemStart::CommandExecution(descriptor())),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded,
        },
        ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
            outcome: forge_provider_api::ToolOutcome::Succeeded,
            descriptor: Some(final_descriptor),
            output: Some("authoritative".to_owned()),
            changes: Default::default(),
        })),
    ] {
        let before = serde_json::to_value(&exchange)?;
        let label = exchange.running_tool_label();
        let counters = exchange.tool_counter;
        let rejected = exchange
            .edit(&call.turn.scope)?
            .apply_tool(&call, &event, 8, |_, edit| {
                assert!(matches!(edit, ToolEdit::Lifecycle(_)));
                anyhow::bail!("rejected tool write")
            });
        assert_eq!(rejected.unwrap_err().to_string(), "rejected tool write");
        assert_eq!(serde_json::to_value(&exchange)?, before);
        assert_eq!(exchange.running_tool_label(), label);
        assert_eq!(exchange.tool_counter.total, counters.total);
        assert_eq!(exchange.tool_counter.completed, counters.completed);
        assert_eq!(exchange.tool_counter.running, counters.running);
        assert!(matches!(
            exchange
                .edit(&call.turn.scope)?
                .apply_tool(&call, &event, 9, |_, _| Ok(()))?,
            ExchangeChange::Tool(ToolEdit::Lifecycle(_))
        ));
        assert!(matches!(
            exchange
                .edit(&call.turn.scope)?
                .apply_tool(&call, &event, 10, |_, _| panic!("duplicate write"))?,
            ExchangeChange::Unchanged
        ));
    }
    let (_, tool, execution) = exchange.tool_history_record(&call).unwrap();
    assert_eq!(tool.output, "authoritative");
    assert_eq!(execution.descriptor.title, "Completed command");
    Ok(())
}

#[test]
fn running_tool_index_preserves_ties_and_detached_owners_after_reload() -> anyhow::Result<()> {
    use forge_provider_api::ToolOutcome;
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

    let mut exchange = interaction();
    exchange.resume(1)?;
    let address = running_turn(&mut exchange, "first", 1);
    let tool_event = |id, event| item_event(&address, id, ItemEvent::Tool { event });
    for (id, title) in [("earlier", "Earlier"), ("later", "Later")] {
        exchange.observe_event(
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
    exchange.observe_event(&tool_event("later", ToolItemEvent::ExecutionStarted), 3)?;
    exchange.observe_event(&tool_event("earlier", ToolItemEvent::ExecutionStarted), 3)?;
    assert_eq!(exchange.running_tool_label().as_deref(), Some("Later (+1)"));

    exchange.observe_event(&tool_event("earlier", ToolItemEvent::Backgrounded), 4)?;
    exchange.observe_event(
        &crate::turn::test_support::completed_event(
            &address,
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            5,
        ),
        5,
    )?;
    assert_eq!(exchange.running_tool_label().as_deref(), Some("Earlier"));
    let mut restored: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
    assert_eq!(restored.running_tool_label().as_deref(), Some("Earlier"));
    restored.observe_event(
        &item_event(
            &address,
            "earlier",
            ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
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
fn compaction_projection_updates_one_retained_source_row() -> anyhow::Result<()> {
    let mut source = interaction();
    source.resume(1)?;
    let mut projected = interaction();
    projected.resume(1)?;
    let prompt = projected.prompt.as_ptr();
    let compaction = forge_provider_api::Compaction {
        id: "compaction".into(),
        thread_id: "thread".into(),
        state: forge_provider_api::CompactionState::Running,
        manual: false,
        started_at_ms: Some(2),
        completed_at_ms: None,
        result: Default::default(),
    };
    let position = source.observe_compaction(compaction.clone(), 2);
    assert_eq!(projected.project_compaction(&source, position)?, Some(true));
    let position = source.observe_compaction(
        forge_provider_api::Compaction {
            state: forge_provider_api::CompactionState::Completed,
            completed_at_ms: Some(3),
            ..compaction
        },
        3,
    );
    assert_eq!(projected.project_compaction(&source, position)?, Some(true));
    assert_eq!(
        projected.project_compaction(&source, position)?,
        Some(false)
    );
    assert_eq!(projected.source_node_count(), 1);
    assert_eq!(projected.prompt.as_ptr(), prompt);
    assert_eq!(
        serde_json::to_value(&projected.node_list)?,
        serde_json::to_value(&source.node_list)?
    );
    Ok(())
}

#[test]
fn unacknowledged_echo_preserves_order_after_reload() -> anyhow::Result<()> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    let address = running_turn(&mut exchange, "first", 1);
    exchange.observe_event(
        &crate::turn::test_support::message(
            &address,
            "answer",
            Some(AgentMessageRole::Response),
            "First answer",
        ),
        2,
    )?;
    exchange.observe_event(
        &crate::turn::test_support::message_completed(&address, "answer", "First answer"),
        3,
    )?;
    let first = submission("first-steer");
    let second = submission("second-steer");
    observe(&mut exchange, &echo(&address, "first-echo", &first), 4);
    let mut exchange: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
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
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
    let steer = submission("steer");
    let early = observe(&mut exchange, &echo(&address, "echo", &steer), 2);
    assert!(consumed_input(early).is_none());
    let after = crate::turn::test_support::message(
        &address,
        "after",
        Some(AgentMessageRole::Response),
        "Short form",
    );
    assert!(exchange.observe_event(&after, 3).unwrap());
    let completed = crate::turn::test_support::message_completed(&address, "after", "Short form");
    assert!(exchange.observe_event(&completed, 3).unwrap());
    let completed = crate::turn::test_support::completed_event(
        &address,
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        4,
    );
    assert!(exchange.observe_event(&completed, 4).unwrap());
    assert!(
        displayed(&exchange)
            .iter()
            .all(|id| !id.ends_with(":message:1")),
        "the anchor rendered as a native user row"
    );
    // The retained anchor survives serialization with its turn and submission identity.
    let mut exchange: Exchange =
        serde_json::from_value(serde_json::to_value(&exchange).unwrap()).unwrap();
    let anchor = exchange.node_list.handle_at(0).unwrap();
    let response = exchange.node_list.handle_at(1).unwrap();
    let response_position = exchange.node_list.position(response);
    let messages_before = exchange.turn[0].messages().len();
    let prompt = acknowledge(&mut exchange, &address, &steer, 5);
    assert_eq!(prompt.consumption, InputConsumption::Consumed);
    assert_eq!(exchange.turn[0].messages().len(), messages_before);
    assert_eq!(exchange.content_node_handle(&prompt.id), Some(anchor));
    assert_eq!(exchange.node_list.position(response), response_position);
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
fn rejected_question_feedback_restores_the_input_tail() -> anyhow::Result<()> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    let question = QuestionInput {
        set_id: "review".into(),
        question_id: None,
        answer: Vec::new(),
    };
    let prompt = format!("{}:input:1", exchange.id);
    let previous = serde_json::to_value(&exchange)?;
    let error = exchange
        .commit_question_feedback("feedback".into(), question.clone(), 2, |staged| {
            assert!(staged.has_input_node(&prompt));
            Err::<(), _>(anyhow::anyhow!("feedback rejected"))
        })
        .unwrap_err();
    assert_eq!(error.to_string(), "feedback rejected");
    assert_eq!(serde_json::to_value(&exchange)?, previous);
    assert!(!exchange.has_input_node(&prompt));
    assert_eq!(exchange.input_nodes().count(), 0);

    exchange.commit_question_feedback("feedback".into(), question, 2, |staged| {
        assert_eq!(staged.input_nodes().count(), 1);
        assert!(staged.has_input_node(&prompt));
        Ok(())
    })?;
    assert!(exchange.has_input_node(&prompt));
    Ok(())
}

#[test]
fn stop_receipt_owns_only_messages_still_streaming() -> anyhow::Result<()> {
    use crate::turn::MessageState;
    use forge_provider_api::{AgentMessageRole, ItemCompletion, MessageCompletion, MessageOutcome};

    let mut exchange = interaction();
    exchange.resume(1)?;
    let address = running_turn(&mut exchange, "first", 1);
    exchange.observe_event(
        &crate::turn::test_support::message(
            &address,
            "complete",
            Some(AgentMessageRole::Response),
            "Complete answer",
        ),
        2,
    )?;
    exchange.observe_event(
        &item_event(
            &address,
            "complete",
            ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                text: "Complete answer".to_owned().into(),
                outcome: MessageOutcome::Completed,
            })),
        ),
        3,
    )?;
    exchange.observe_event(
        &crate::turn::test_support::message(&address, "streaming", None, "Draft"),
        4,
    )?;
    exchange.cancellation_requested = true;
    let before = serde_json::to_value(&exchange)?;
    let error = exchange.commit_stop(5, |stopped, edits| {
        assert_eq!(stopped.state(), ExchangeState::Cancelled);
        let mut turns = edits.interrupted_turns();
        let (turn, ids) = turns.next().expect("Stop owns the running turn");
        assert_eq!(ids.len(), 1);
        assert_eq!(turn.messages()[0].state(), MessageState::Completed);
        assert_eq!(turn.messages()[1].state(), MessageState::Interrupted);
        assert_eq!(ids[0], turn.messages()[1].id());
        assert!(turns.next().is_none());
        Err::<(), _>(anyhow::anyhow!("Stop write refused"))
    });
    assert_eq!(error.unwrap_err().to_string(), "Stop write refused");
    assert_eq!(serde_json::to_value(&exchange)?, before);
    Ok(())
}

#[test]
fn checkpoint_finish_restores_running_execution_on_commit_failure() -> anyhow::Result<()> {
    let running = || -> anyhow::Result<Exchange> {
        let mut exchange = interaction();
        exchange.resume(1)?;
        let address = running_turn(&mut exchange, "first", 1);
        exchange.observe_event(
            &item_event(
                &address,
                "command",
                ItemEvent::Started(ItemStart::CommandExecution(descriptor())),
            ),
            2,
        )?;
        exchange.observe_event(
            &item_event(
                &address,
                "command",
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            ),
            3,
        )?;
        exchange.observe_event(
            &crate::turn::test_support::message(&address, "prose", None, "Pending answer"),
            4,
        )?;
        Ok(exchange)
    };
    let mut exchange = running()?;
    let before = serde_json::to_value(&exchange)?;
    let original_prompt = exchange.prompt.as_ptr();
    let tool_duration = exchange.tool_duration(8);
    let failure = exchange.commit_finish(ExchangeOutcome::Failed, 9, |staged, receipt| {
        assert!(receipt.is_none());
        assert!(staged.is_finished());
        assert_eq!(staged.tool_counter.running, 0);
        assert_eq!(staged.tool_counter.failed, 1);
        assert_eq!(
            staged.turn[0].messages()[0].state(),
            crate::turn::MessageState::Interrupted
        );
        assert!(staged.has_final_assistant());
        Err::<(), _>(anyhow::anyhow!("checkpoint write refused"))
    });
    assert_eq!(failure.unwrap_err().to_string(), "checkpoint write refused");
    assert_eq!(serde_json::to_value(&exchange)?, before);
    assert_eq!(exchange.tool_duration(8), tool_duration);
    assert_eq!(exchange.running_tools().count(), 1);
    assert_eq!(exchange.turn[0].streaming_message_ids().count(), 1);
    assert!(!exchange.has_final_assistant());
    assert_eq!(exchange.tool_counter.failed, 0);

    let mut expected = running()?;
    expected.finish(ExchangeOutcome::Failed, 9)?;
    exchange.commit_finish(ExchangeOutcome::Failed, 9, |_, _| Ok(()))?;
    assert_eq!(
        serde_json::to_value(&exchange)?,
        serde_json::to_value(&expected)?
    );
    assert_eq!(exchange.tool_duration(9), expected.tool_duration(9));
    assert_eq!(exchange.prompt.as_ptr(), original_prompt);
    Ok(())
}

#[test]
fn covered_input_without_echo_waits_until_settlement() {
    for outcome in [
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        crate::turn::TurnOutcome::Interrupted,
    ] {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
        let prompt = acknowledge(&mut exchange, &address, &submission("steer"), 2);
        let completed = crate::turn::test_support::completed_event(&address, outcome, 3);
        assert!(exchange.observe_event(&completed, 3).unwrap());
        assert!(matches!(
            consumption(&exchange, &prompt.id),
            InputConsumption::AwaitingConsumption { .. }
        ));
        let exchange_outcome = match outcome {
            crate::turn::TurnOutcome::Completed { .. } => ExchangeOutcome::Complete,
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
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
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
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let first = running_turn(&mut exchange, "first", 1);
    let steer = submission("steer");
    let prompt = acknowledge(&mut exchange, &first, &steer, 2);
    // A turn the exchange never admitted reports nothing.
    let unknown = crate::turn::test_support::address(&exchange, "unknown");
    assert!(matches!(
        observe(&mut exchange, &echo(&unknown, "echo", &steer), 3),
        ExchangeChange::Unchanged
    ));
    let mut foreign = interaction();
    foreign.id = "interaction-two".into();
    let foreign_address = crate::turn::test_support::address(&foreign, "first");
    assert!(matches!(
        observe(&mut exchange, &echo(&foreign_address, "echo", &steer), 3),
        ExchangeChange::Unchanged
    ));
    // A later invocation of the same exchange cannot consume the first invocation's input.
    let completed = crate::turn::test_support::completed_event(
        &first,
        crate::turn::TurnOutcome::Interrupted,
        4,
    );
    assert!(exchange.observe_event(&completed, 4).unwrap());
    let second = running_turn(&mut exchange, "second", 5);
    let report = observe(&mut exchange, &echo(&second, "echo", &steer), 6);
    assert!(consumed_input(report).is_none());
    assert!(matches!(
        consumption(&exchange, &prompt.id),
        InputConsumption::AwaitingConsumption { invocation } if invocation == first.scope
    ));
}

/// Roll back the source and entry indexes before accepting the same read once.
#[test]
fn rejected_instruction_read_restores_indexes_and_elapsed_time() -> anyhow::Result<()> {
    use crate::ReadEvidence;
    let mut exchange = interaction();
    exchange.resume(1)?;
    let address = running_turn(&mut exchange, "first", 1);
    let read = forge_provider_api::InstructionRead {
        path: "D:/work/AGENTS.md".into(),
        file_name: "AGENTS.md".into(),
    };
    let before = serde_json::to_value(&exchange)?;
    let source_start = exchange.source_node_count();
    let rejected = exchange.edit(&address.scope)?.apply_read(
        &address,
        ReadEvidence::Instruction(&read),
        4,
        |_, _| Ok(false),
    );
    assert!(rejected.is_err());
    assert_eq!(serde_json::to_value(&exchange)?, before);
    let mut edit = exchange.edit(&address.scope)?;
    let change = edit.apply_read(&address, ReadEvidence::Instruction(&read), 5, |_, start| {
        assert_eq!(start, source_start);
        Ok(true)
    })?;
    assert!(matches!(change, ExchangeChange::Read { .. }));
    assert!(matches!(
        edit.apply_read(
            &address,
            ReadEvidence::Instruction(&read),
            6,
            |_, _| panic!("duplicate read")
        )?,
        ExchangeChange::Unchanged
    ));
    Ok(())
}

#[test]
fn failed_native_echo_admission_restores_steering_and_source_order() -> anyhow::Result<()> {
    let mut exchange = interaction();
    exchange.resume(1)?;
    let address = running_turn(&mut exchange, "first", 1);
    let pending = submission("pending");
    let prompt = acknowledge(&mut exchange, &address, &pending, 2);
    exchange.observe_event(
        &crate::turn::test_support::message(&address, "later", None, "Later content"),
        3,
    )?;
    let before = serde_json::to_value(&exchange)?;
    let early = submission("early");
    for submission in [&pending, &early] {
        let owner = MessageAddress::new(
            address.clone(),
            forge_provider_api::ItemId::new("rejected-echo")?,
        );
        let event = ItemEvent::Started(ItemStart::UserMessage(
            forge_provider_api::UserMessageStart {
                text: "prefer the short form".into(),
                submission_id: Some(submission.clone()),
            },
        ));
        let rejected = exchange.edit(&address.scope)?.apply_message(
            &owner,
            &event,
            4,
            Vec::new(),
            |_, change| {
                assert!(change.input.is_some());
                anyhow::bail!("rejected native input")
            },
        );
        assert_eq!(rejected.unwrap_err().to_string(), "rejected native input");
        assert_eq!(serde_json::to_value(&exchange)?, before);
        assert!(
            exchange
                .consumption_anchor(&address.scope, submission)
                .is_none()
        );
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
    Ok(())
}

/// Recovery closes consumption evidence, so late acknowledgement cannot recreate waiting state.
#[test]
fn closed_consumption_settles_late_acknowledgement() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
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
        serde_json::from_value(serde_json::to_value(&exchange).unwrap()).unwrap();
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
        exchange.opening = crate::ExchangeOpening::TaskContinuation {
            reason: "The active task requires another turn".into(),
        };
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, name, 1);
        observe(&mut exchange, &echo(&address, "echo", &submission(name)), 2);
        (exchange, address)
    };
    let (mut echoed, address) = continuation("echoed");
    assert!(echoed.is_output_free_continuation());
    observe(
        &mut echoed,
        &crate::turn::test_support::reasoning(
            &address,
            "hidden",
            forge_provider_api::ReasoningKind::Summary,
            "",
        ),
        3,
    );
    assert!(echoed.is_output_free_continuation());
    let (mut reasoned, address) = continuation("reasoned");
    observe(
        &mut reasoned,
        &crate::turn::test_support::reasoning(
            &address,
            "summary",
            forge_provider_api::ReasoningKind::Summary,
            "**Continuing forward**",
        ),
        3,
    );
    assert!(!reasoned.is_output_free_continuation());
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
        ItemEvent::Completed(forge_provider_api::ItemCompletion::UserMessage(
            forge_provider_api::MessageCompletion {
                text: text.to_owned().into(),
                outcome: forge_provider_api::MessageOutcome::Completed,
            },
        )),
    ];
    for event in events {
        observe(exchange, &item_event(address, item_id, event), 2);
    }
}

/// Harness-authored input that a provider echoes without a submission, such as the
/// continuation that delivers child results to a running parent, is never a transcript row,
/// even when the provider reports its text only after the item starts. Native input that
/// Harness did not author keeps its row.
#[test]
fn harness_authored_input_echoed_after_its_start_draws_no_row() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
    let continuation = forge_provider_api::forge::TurnInput::child_continuation(vec![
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
        &forge_provider_api::forge::input_block(&continuation),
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
                item: crate::turn::TurnItem::Message { id },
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
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "invocation", 1);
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

/// Keep an unattributed input from confirming an unrelated local submission.
#[test]
fn matching_foreign_text_cannot_confirm_a_local_steer() {
    let mut exchange = interaction();
    exchange.resume(1).unwrap();
    let address = running_turn(&mut exchange, "first", 1);
    let pending = acknowledge(&mut exchange, &address, &submission("mine"), 2);
    streamed_native_input(
        &mut exchange,
        &address,
        "different-client-item",
        "prefer the short form",
    );
    assert!(
        matches!(
            consumption(&exchange, &pending.id),
            InputConsumption::AwaitingConsumption { .. }
        ),
        "an unattributed matching item confirmed my input"
    );
}

#[test]
fn unattributed_steering_echo_remains_visible() {
    for streamed in [false, true] {
        let mut exchange = interaction();
        exchange.resume(1).unwrap();
        let address = running_turn(&mut exchange, "first", 1);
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
        let completed = crate::turn::test_support::completed_event(
            &address,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            4,
        );
        assert!(exchange.observe_event(&completed, 4).unwrap());
        exchange.finish(ExchangeOutcome::Complete, 5).unwrap();
        assert_eq!(displayed(&exchange).len(), 2, "streamed={streamed}");
    }
}
