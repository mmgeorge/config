use super::*;
use crate::turn::test_support::{NativeEvent, ObserveEvent as _};

#[test]
fn check_result_dependents_follow_message_eligibility_and_source_order() -> Result<()> {
    use crate::turn::test_support;
    use forge_provider_api::{
        AgentMessageRole, ItemEvent, MessageClassification, MessageItemEvent,
    };

    fn dependent_text<'exchange>(
        exchange: &'exchange Exchange,
        input: &str,
    ) -> Vec<&'exchange str> {
        let handle = exchange
            .content_node_handle(input)
            .expect("retained result delivery");
        exchange
            .check_result_dependents(&exchange.node_list[handle])
            .into_iter()
            .map(|node| {
                exchange
                    .message_for_node(node)
                    .expect("dependent message")
                    .text()
            })
            .collect()
    }

    let mut exchange = crate::test_support::running_exchange("check-dependencies");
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
    let result = |run: &str, complete| forge_provider_api::forge::CheckResult {
        run_id: run.to_owned(),
        exchange_id: "check-dependencies".into(),
        state: forge_provider_api::forge::CheckResultState::Passed,
        complete,
        checks: Vec::new(),
    };
    let delivery_id = exchange
        .append_input(
            InputIntent::User {
                content: crate::input::UserInputContent::CheckResult {
                    result: Box::new(result("build", true)),
                    additional_results: vec![result("test", true), result("lint", false)],
                },
            },
            "Received check results".into(),
            32,
        )?
        .id
        .clone();
    assert_eq!(dependent_text(&exchange, &delivery_id), ["Answer", "Draft"]);
    assert!(
        exchange.check_delivery_changes_previous_boundary(
            &exchange.node_list[exchange
                .content_node_handle(&delivery_id)
                .expect("first delivery")]
        )
    );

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
    let reopened: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
    assert_eq!(dependent_text(&reopened, &delivery_id), ["Later answer"]);

    let next_delivery_id = exchange
        .append_input(
            InputIntent::User {
                content: crate::input::UserInputContent::CheckResult {
                    result: Box::new(result("lint", true)),
                    additional_results: Vec::new(),
                },
            },
            "Received more results".into(),
            36,
        )?
        .id
        .clone();
    for input in [delivery_id, next_delivery_id] {
        let handle = exchange
            .content_node_handle(&input)
            .expect("retained delivery");
        assert!(!exchange.check_delivery_changes_previous_boundary(&exchange.node_list[handle]));
    }
    Ok(())
}

#[test]
fn commentary_tool_groups_retain_order_after_reload_and_admission_rollback() -> Result<()> {
    use crate::turn::test_support::{address, completed_event, item_event};
    use forge_provider_api::{InspectableArguments, ItemEvent, ItemId, ItemStart, ToolDescriptor};

    let mut exchange = crate::test_support::running_exchange("tool-groups");
    let first = address(&exchange, "first");
    exchange.resume(1)?;
    exchange.start_turn(first.clone(), 1)?;
    let tool = || {
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "view".into(),
            title: "View".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(serde_json::Value::Null),
        }))
    };
    assert!(exchange.observe_event(&item_event(&first, "one", tool()), 2)?);
    let mut exchange: Exchange =
        forge_protocol::codec::from_value(forge_protocol::codec::to_value(&exchange)?)?;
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
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        4,
    );
    assert!(exchange.observe_event(&completed, 4)?);

    let second = address(&exchange, "second");
    exchange.start_turn(second.clone(), 5)?;
    let second_id = exchange.turn_by_address(&second).unwrap().id().to_owned();
    let call = crate::turn::ToolAddress {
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
            anyhow::bail!("reject second tool group")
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
    let mut exchange = crate::test_support::running_exchange("parent");
    let task = crate::agent::AgentTask {
        id: "child-task".into(),
        session_id: exchange.session_id.clone(),
        agent_id: "child-agent".into(),
        operation_id: "spawn".into(),
        ordinal: 1,
        source: crate::agent::AgentSource::Model,
        parent_exchange_id: exchange.id.clone(),
        message: "Inspect the source".into(),
        state: crate::ExchangeState::Queued,
        final_response: None,
        error: None,
        parent_reported: false,
        cancelled_by: None,
        created_at_ms: 3,
        last_activity_at_ms: None,
        completed_at_ms: None,
    };
    let prompt = exchange.prompt.as_ptr();
    let prior = forge_protocol::codec::to_value(&exchange)?;
    let order = exchange.source_node_count();
    let error = exchange
        .commit_agent_task::<()>(&task, |staged| {
            assert!(
                matches!(staged.node_list.last(), Some(ExchangeNode::AgentReference { agent })
            if agent.child_exchange_id == task.id)
            );
            anyhow::bail!("child admission refused")
        })
        .unwrap_err();
    assert_eq!(error.to_string(), "child admission refused");
    assert_eq!(forge_protocol::codec::to_value(&exchange)?, prior);
    assert_eq!(exchange.source_node_count(), order);
    assert!(!exchange.has_content_node("parent:agent:child-agent:spawn"));
    exchange.commit_agent_task(&task, |_| Ok(()))?;
    assert_eq!(exchange.source_node_count(), order + 1);
    assert_eq!(exchange.prompt.as_ptr(), prompt);
    Ok(())
}

#[test]
fn failed_execution_content_restores_report_position_and_entry() -> Result<()> {
    let mut exchange = crate::test_support::running_exchange("execution");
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
        change: crate::ArtifactChange {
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
    let previous = serde_json::to_value(&exchange)?;
    let previous_report = exchange.entry.by_id[report_id].clone();
    let previous_artifact = exchange.entry.by_id["retained"].clone();
    let report_handle = exchange.content_node_handle(report_id).unwrap();
    let artifact_handle = exchange.content_node_handle("retained").unwrap();
    let report_placement = exchange.node_list.position(report_handle);
    let artifact_placement = exchange.node_list.position(artifact_handle);

    let error = exchange
        .commit_execution_content(
            vec![artifact("new")],
            Some(report("replacement")),
            |staged| -> Result<()> {
                assert_eq!(staged.content_node_position("retained"), Some(0));
                assert_eq!(staged.content_node_position("new"), Some(1));
                assert_eq!(staged.content_node_position(report_id), Some(2));
                assert_eq!(staged.content_node_handle(report_id), Some(report_handle));
                assert_eq!(
                    staged.node_list.position(artifact_handle),
                    artifact_placement
                );
                assert_eq!(staged.entry.by_id[report_id].1, previous_report.1);
                anyhow::bail!("execution commit refused")
            },
        )
        .unwrap_err();
    assert_eq!(error.to_string(), "execution commit refused");
    assert_eq!(serde_json::to_value(&exchange)?, previous);
    assert_eq!(exchange.entry.by_id[report_id], previous_report);
    assert_eq!(exchange.entry.by_id["retained"], previous_artifact);
    assert_eq!(exchange.node_list.position(report_handle), report_placement);
    assert_eq!(
        exchange.node_list.position(artifact_handle),
        artifact_placement
    );
    assert_eq!(exchange.content_node_position(report_id), Some(0));
    assert_eq!(exchange.content_node_position("new"), None);

    exchange.commit_execution_content(
        vec![artifact("new")],
        Some(report("replacement")),
        |_| Ok(()),
    )?;
    assert_eq!(exchange.content_node_position(report_id), Some(2));
    assert_eq!(exchange.content_node_handle(report_id), Some(report_handle));
    assert_eq!(
        exchange.node_list.position(artifact_handle),
        artifact_placement
    );
    assert!(matches!(
        exchange.node_list.last(),
        Some(ExchangeNode::ImplementationReport { reference, .. })
            if reference.object_id == "replacement"
    ));
    Ok(())
}
