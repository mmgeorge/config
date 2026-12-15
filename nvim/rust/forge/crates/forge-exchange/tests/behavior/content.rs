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
        .expect("retained result delivery");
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
        exchange.observe_provider_evidence(
            &scope,
            &event,
            31,
            runs.into_iter().map(str::to_owned).collect(),
        )?;
    }
    Ok((exchange, address))
}

fn deliver_checks(exchange: &mut Exchange, runs: &[(&str, bool)], at: i64) -> Result<String> {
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
    let delivery_id = deliver_checks(
        &mut exchange,
        &[("build", true), ("test", true), ("lint", false)],
        32,
    )?;
    assert_eq!(dependent_text(&exchange, &delivery_id), ["Answer", "Draft"]);
    assert!(exchange.check_delivery_changes_previous_boundary(
        exchange.content_node(&delivery_id).expect("first delivery")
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
    exchange.observe_provider_evidence(&scope, &event, 34, vec!["test".into()])?;
    assert_eq!(
        dependent_text(&exchange, &delivery_id),
        ["Answer", "Later answer"]
    );

    exchange.observe_event(&test_support::message_completed(&address, "answer", ""), 35)?;
    assert_eq!(dependent_text(&exchange, &delivery_id), ["Later answer"]);
    let reopened: Exchange = serde_json::from_slice(&serde_json::to_vec(&exchange)?)?;
    assert_eq!(dependent_text(&reopened, &delivery_id), ["Later answer"]);

    let next_delivery_id = deliver_checks(&mut exchange, &[("lint", true)], 36)?;
    for input in [delivery_id, next_delivery_id] {
        let handle = exchange.content_node(&input).expect("retained delivery");
        assert!(!exchange.check_delivery_changes_previous_boundary(handle));
    }
    Ok(())
}

#[test]
fn commentary_tool_groups_retain_order_after_reload_and_admission_rollback() -> Result<()> {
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
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        4,
    );
    assert!(exchange.observe_event(&completed, 4)?);

    let second = address(&exchange, "second");
    exchange.start_turn(second.clone(), 5)?;
    let second_id = exchange.turn_by_address(&second).unwrap().id().to_owned();
    let call = forge_exchange::turn::ToolAddress {
        turn: second.clone(),
        item_id: ItemId::new("three")?,
    };
    let rejected = exchange
        .edit(&second.scope)?
        .apply_tool(&call, &tool(), 6, |staged, _| {
            assert_eq!(
                staged.tool_history_location(&second_id, &call.item_id),
                Some((commentary.as_str(), 1, 0))
            );
            Err(forge_exchange::ExchangeError::Rejected(
                "reject second tool group".into(),
            ))
        });
    assert_eq!(
        rejected.unwrap_err().to_string(),
        "reject second tool group"
    );
    assert!(
        exchange
            .tool_history_location(&second_id, &call.item_id)
            .is_none()
    );

    assert!(exchange.observe_event(&item_event(&second, "three", tool()), 7)?);
    assert!(exchange.observe_event(&item_event(&second, "four", tool()), 8)?);
    assert_eq!(
        exchange.tool_history_location(&second_id, &call.item_id),
        Some((commentary.as_str(), 1, 0))
    );
    assert_eq!(
        exchange.tool_history_location(&second_id, &ItemId::new("four")?),
        Some((commentary.as_str(), 1, 1))
    );
    Ok(())
}

#[test]
fn failed_child_admission_removes_only_the_staged_delegation() -> Result<()> {
    let mut exchange = forge_exchange::test_support::running_exchange("parent");
    let task = forge_exchange::agent::AgentTask {
        id: "child-task".into(),
        session_id: exchange.session_id.clone(),
        agent_id: "child-agent".into(),
        operation_id: "spawn".into(),
        ordinal: 1,
        source: forge_exchange::agent::AgentSource::Model,
        parent_exchange_id: exchange.id.clone(),
        message: "Inspect the source".into(),
        state: forge_exchange::ExchangeState::Queued,
        final_response: None,
        error: None,
        parent_reported: false,
        cancelled_by: None,
        created_at_ms: 3,
        last_activity_at_ms: None,
        completed_at_ms: None,
    };
    let prior = exchange.clone();
    let order = exchange.source_node_count();
    let error = exchange
        .commit_agent_task::<(), forge_exchange::ExchangeError>(&task, |staged| {
            assert!(
                matches!(staged.node_list.last(), Some(ExchangeNode::AgentReference { agent })
            if agent.child_exchange_id == task.id)
            );
            Err(forge_exchange::ExchangeError::Rejected(
                "child admission refused".into(),
            ))
        })
        .unwrap_err();
    assert_eq!(error.to_string(), "child admission refused");
    assert_eq!(exchange, prior);
    assert_eq!(exchange.source_node_count(), order);
    assert!(!exchange.has_content_node("parent:agent:child-agent:spawn"));
    exchange.commit_agent_task(&task, |_| Ok::<_, forge_exchange::ExchangeError>(()))?;
    assert_eq!(exchange.source_node_count(), order + 1);
    Ok(())
}

#[test]
fn failed_execution_content_restores_report_position_and_entry() -> Result<()> {
    let mut exchange = forge_exchange::test_support::running_exchange("execution");
    let report = |object_id: &str| ExchangeNode::ImplementationReport {
        id: "execution:implementation-report".into(),
        reference: forge_plan::implementation_report::ImplementationReportRef {
            object_id: object_id.into(),
            files: 0,
            helpers: 0,
            incomplete: false,
        },
        report: None,
    };
    let artifact = |id: &str| ExchangeNode::ArtifactChange {
        change: forge_exchange::ArtifactChange {
            id: id.into(),
            path: "src.rs".into(),
            diff_text: "change".into(),
            created_at_ms: 1,
            revision_request: true,
            declaration: None,
        },
    };
    exchange.append_content_node(report("previous"));
    exchange.append_content_node(artifact("retained"));
    let report_id = "execution:implementation-report";
    let previous = exchange.clone();
    let position =
        |record: &Exchange, id: &str| record.node_list.iter().position(|node| node.id() == id);
    let error = exchange
        .commit_execution_content(
            vec![artifact("new")],
            Some(report("replacement")),
            |staged| -> Result<()> {
                assert_eq!(position(staged, "retained"), Some(0));
                assert_eq!(position(staged, "new"), Some(1));
                assert_eq!(position(staged, report_id), Some(2));
                Err(forge_exchange::ExchangeError::Rejected(
                    "execution commit refused".into(),
                ))
            },
        )
        .unwrap_err();
    assert_eq!(error.to_string(), "execution commit refused");
    assert_eq!(exchange, previous);
    assert_eq!(position(&exchange, report_id), Some(0));
    assert_eq!(position(&exchange, "new"), None);

    exchange.commit_execution_content(
        vec![artifact("new")],
        Some(report("replacement")),
        |_| Ok::<_, forge_exchange::ExchangeError>(()),
    )?;
    assert_eq!(position(&exchange, report_id), Some(2));
    assert!(matches!(
        exchange.node_list.last(),
        Some(ExchangeNode::ImplementationReport { reference, .. })
            if reference.object_id == "replacement"
    ));
    Ok(())
}
