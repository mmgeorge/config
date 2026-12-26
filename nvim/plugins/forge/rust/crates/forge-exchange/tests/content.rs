use super::completed_event;
use forge_exchange::error::Result;
use forge_exchange::turn::test_support::NativeEvent;
use forge_exchange::{Exchange, ExchangeNode};

use forge_exchange::turn::test_support;
use forge_provider_api::{
    AgentMessageRole, ItemEvent, MessageClassification, MessageItemEvent, TurnAddress,
};

fn dependent_text<'exchange>(exchange: &'exchange Exchange, input: &str) -> Vec<&'exchange str> {
    let handle = exchange.content_node(input).expect("retained check result");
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

fn accept_check(exchange: &mut Exchange, run: &str, at: i64) -> Result<String> {
    let content = forge_exchange::input::UserInputContent::CheckResult {
        result: Box::new(forge_provider_api::forge::CheckResult {
            run_id: run.to_owned(),
            exchange_id: "check-dependencies".into(),
            state: forge_provider_api::forge::CheckResultState::Passed,
            checks: Vec::new(),
        }),
    };
    let invocation = test_support::address(exchange, "native").scope;
    Ok(exchange
        .append_acknowledged_input(&invocation, None, None, content, at)?
        .id)
}

#[test]
fn check_result_dependents_follow_message_eligibility_and_source_order() -> Result<()> {
    let (mut exchange, address) = messages_awaiting_checks()?;
    let build_id = accept_check(&mut exchange, "build", 32)?;
    assert_eq!(dependent_text(&exchange, &build_id), ["Answer", "Draft"]);
    assert!(
        exchange.check_result_changes_previous_boundary(
            exchange
                .content_node(&build_id)
                .expect("first check result")
        )
    );
    let test_id = accept_check(&mut exchange, "test", 32)?;
    assert_eq!(dependent_text(&exchange, &test_id), ["Answer"]);

    let classify = |item, role| {
        test_support::item_event(
            &address,
            item,
            ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(role)),
            },
        )
    };
    exchange.apply_event(&classify("unclassified", AgentMessageRole::Commentary), 33)?;
    let NativeEvent { scope, event } = classify("later", AgentMessageRole::Response);
    exchange.update(&scope, &event, 34, vec!["test".into()])?;
    assert_eq!(
        dependent_text(&exchange, &test_id),
        ["Answer", "Later answer"]
    );
    assert_eq!(dependent_text(&exchange, &build_id), ["Answer"]);

    exchange.apply_event(&test_support::message_completed(&address, "answer", ""), 35)?;
    assert_eq!(dependent_text(&exchange, &test_id), ["Later answer"]);

    let lint_id = accept_check(&mut exchange, "lint", 36)?;
    for input in [build_id, test_id, lint_id] {
        let handle = exchange
            .content_node(&input)
            .expect("retained check result");
        assert!(!exchange.check_result_changes_previous_boundary(handle));
    }
    Ok(())
}

#[test]
fn commentary_tool_groups_retain_order() -> Result<()> {
    use forge_exchange::turn::test_support::{address, item_event};
    use forge_provider_api::{InspectableArguments, ItemEvent, ItemStart, ToolDescriptor};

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
    assert!(exchange.apply_event(&item_event(&first, "one", tool()), 2)?);
    assert!(exchange.apply_event(&item_event(&first, "two", tool()), 3)?);
    let completed = completed_event(
        &first,
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        4,
    );
    assert!(exchange.apply_event(&completed, 4)?);

    let second = address(&exchange, "second");
    exchange.start_turn(second.clone(), 5)?;
    assert!(exchange.apply_event(&item_event(&second, "three", tool()), 6)?);
    assert!(exchange.apply_event(&item_event(&second, "four", tool()), 7)?);
    let nodes = exchange.node_list.iter().collect::<Vec<_>>();
    let content = exchange.content(&nodes, true)?;
    assert_eq!(content.commentary.len(), 1);
    assert_eq!(
        content.commentary[0]
            .tools
            .call
            .iter()
            .map(|call| call.tool.id.as_str())
            .collect::<Vec<_>>(),
        ["one", "two", "three", "four"]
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
        declaration: forge_exchange::DeclarationRevision {
            reason: None,
            plan_id: "plan".into(),
            revision: 2,
            document_diff: String::new(),
            baseline_paths: Default::default(),
        },
    };
    exchange.append_content_node(ExchangeNode::ArtifactChange {
        change: artifact("previous"),
    });
    let previous = exchange.clone();
    let error = exchange
        .commit_amendment(artifact("new"), |staged, change| -> Result<()> {
            assert_eq!(change.id, "new");
            assert_eq!(staged.node_list.last().unwrap().id(), change.id);
            Err(forge_exchange::ExchangeError::Rejected(
                "amendment refused".into(),
            ))
        })
        .unwrap_err();
    assert_eq!(error.to_string(), "amendment refused");
    assert_eq!(exchange, previous);
    assert!(!exchange.has_content_node("new"));

    exchange.commit_amendment(artifact("new"), |_, _| {
        Ok::<_, forge_exchange::ExchangeError>(())
    })?;
    assert_eq!(exchange.node_list.last().unwrap().id(), "new");
    Ok(())
}
