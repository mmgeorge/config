use super::completed_event;
use forge_exchange::error::Result;
use forge_exchange::turn::test_support::{NativeEvent, ObserveEvent as _};
use forge_exchange::{Exchange, ExchangeNode, InputIntent};

use forge_exchange::turn::test_support;
use forge_provider_api::{
    AgentMessageRole, ItemEvent, MessageClassification, MessageItemEvent, TurnAddress,
};

fn dependent_text<'exchange>(exchange: &'exchange Exchange, input: &str) -> Vec<&'exchange str> {
    let handle = exchange
        .content_node(input)
        .expect("retained check result");
    exchange
        .check_result_dependents(handle)
        .into_iter()
        .map(|node| {
            exchange
                .message_for_node(node)
                .expect("dependent message")
                .text()
        })
        .collect()
}

fn messages_awaiting_checks() -> Result<(Exchange, TurnAddress)> {
    let mut exchange = forge_exchange::test_support::running_exchange("check-dependencies");
    let address = test_support::address(&exchange, "native");
    exchange.start_turn(address.clone(), 30)?;
    for (item, role, text, runs) in [
        (
            "answer",
            Some(AgentMessageRole::Response),
            "Answer",
            vec!["build", "test"],
        ),
        ("unclassified", None, "Draft", vec!["build"]),
        (
            "unrelated",
            Some(AgentMessageRole::Response),
            "Other run",
            vec!["lint"],
        ),
        ("later", None, "Later answer", Vec::new()),
    ] {
        let NativeEvent { scope, event } = test_support::message(&address, item, role, text);
        exchange.update(
            &scope,
            &event,
            31,
            runs.into_iter().map(str::to_owned).collect(),
        )?;
    }
    Ok((exchange, address))
}

fn accept_checks(exchange: &mut Exchange, runs: &[(&str, bool)], at: i64) -> Result<String> {
    let result = |run: &str, complete| forge_provider_api::forge::CheckResult {
        run_id: run.to_owned(),
        exchange_id: "check-dependencies".into(),
        state: forge_provider_api::forge::CheckResultState::Passed,
        complete,
        checks: Vec::new(),
    };
    let mut results = runs.iter().map(|(run, complete)| result(run, *complete));
    let intent = InputIntent::User {
        content: forge_exchange::input::UserInputContent::CheckResult {
            result: Box::new(results.next().expect("check result required")),
            additional_results: results.collect(),
        },
    };
    Ok(exchange
        .append_input(intent, "Received check results".into(), at)?
        .id
        .clone())
}

#[test]
fn check_result_dependents_follow_message_eligibility_and_source_order() -> Result<()> {
    let (mut exchange, address) = messages_awaiting_checks()?;
    let result_id = accept_checks(
        &mut exchange,
        &[("build", true), ("test", true), ("lint", false)],
        32,
    )?;
    assert_eq!(dependent_text(&exchange, &result_id), ["Answer", "Draft"]);
    assert!(exchange.check_result_changes_previous_boundary(
        exchange.content_node(&result_id).expect("first check result")
    ));

    let classify = |item, role| {
        test_support::item_event(
            &address,
            item,
            ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(role)),
            },
        )
    };
    exchange.observe_event(&classify("unclassified", AgentMessageRole::Commentary), 33)?;
    let NativeEvent { scope, event } = classify("later", AgentMessageRole::Response);
    exchange.update(&scope, &event, 34, vec!["test".into()])?;
    assert_eq!(
        dependent_text(&exchange, &result_id),
        ["Answer", "Later answer"]
    );

    exchange.observe_event(&test_support::message_completed(&address, "answer", ""), 35)?;
    assert_eq!(dependent_text(&exchange, &result_id), ["Later answer"]);
    let reopened: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    assert_eq!(dependent_text(&reopened, &result_id), ["Later answer"]);

    let next_result_id = accept_checks(&mut exchange, &[("lint", true)], 36)?;
    for input in [result_id, next_result_id] {
        let handle = exchange.content_node(&input).expect("retained check result");
        assert!(!exchange.check_result_changes_previous_boundary(handle));
    }
    Ok(())
}

#[test]
fn commentary_tool_groups_retain_order_after_reload() -> Result<()> {
    use forge_exchange::turn::test_support::{address, item_event};
    use forge_provider_api::{InspectableArguments, ItemEvent, ItemId, ItemStart, ToolDescriptor};

    let mut exchange = forge_exchange::test_support::running_exchange("tool-groups");
    let first = address(&exchange, "first");
    exchange.resume(1)?;
    exchange.start_turn(first.clone(), 1)?;
    let tool = || {
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "view".into(),
            title: "View".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        }))
    };
    assert!(exchange.observe_event(&item_event(&first, "one", tool()), 2)?);
    let mut exchange: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    assert!(exchange.observe_event(&item_event(&first, "two", tool()), 3)?);
    let first_id = exchange.turn_by_address(&first).unwrap().id().to_owned();
    let one = ItemId::new("one")?;
    let (commentary, group, position) = exchange.tool_history_location(&first_id, &one).unwrap();
    assert_eq!((group, position), (0, 0));
    let commentary = commentary.to_owned();
    assert_eq!(
        exchange.tool_history_location(&first_id, &ItemId::new("two")?),
        Some((commentary.as_str(), 0, 1))
    );
    let completed = completed_event(
        &first,
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        4,
    );
    assert!(exchange.observe_event(&completed, 4)?);

    let second = address(&exchange, "second");
    exchange.start_turn(second.clone(), 5)?;
    let second_id = exchange.turn_by_address(&second).unwrap().id().to_owned();
    assert!(exchange.observe_event(&item_event(&second, "three", tool()), 6)?);
    assert!(exchange.observe_event(&item_event(&second, "four", tool()), 7)?);
    assert_eq!(
        exchange.tool_history_location(&second_id, &ItemId::new("three")?),
        Some((commentary.as_str(), 1, 0))
    );
    assert_eq!(
        exchange.tool_history_location(&second_id, &ItemId::new("four")?),
        Some((commentary.as_str(), 1, 1))
    );
    Ok(())
}

#[test]
fn rejected_amendment_leaves_the_exchange_unchanged_for_retry() -> Result<()> {
    let mut exchange = forge_exchange::test_support::running_exchange("execution");
    let artifact = |id: &str| forge_exchange::ArtifactChange {
        id: id.into(),
        path: "src.rs".into(),
        diff_text: "change".into(),
        created_at_ms: 1,
        revision_request: true,
        declaration: None,
    };
    exchange.append_content_node(ExchangeNode::ArtifactChange { change: artifact("previous") });
    let previous = exchange.clone();
    let error = exchange
        .commit_amendment(artifact("new"), |staged, change| -> Result<()> {
            assert_eq!(change.id, "new");
            assert_eq!(staged.node_list.last().unwrap().id(), change.id);
            Err(forge_exchange::ExchangeError::Rejected("amendment refused".into()))
        })
        .unwrap_err();
    assert_eq!(error.to_string(), "amendment refused");
    assert_eq!(exchange, previous);
    assert!(!exchange.has_content_node("new"));

    exchange.commit_amendment(artifact("new"), |_, _| Ok::<_, forge_exchange::ExchangeError>(()))?;
    assert_eq!(exchange.node_list.last().unwrap().id(), "new");
    Ok(())
}
