use super::*;
use crate::descriptor;
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::provider::EventFixtureProvider;

#[tokio::test]
async fn rejected_tool_requests_keep_their_reasons_in_the_exchange() -> Result<()> {
    let providers = crate::MockProvider::default();
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |request, sink, start, _cancelled| async move {
            use forge_provider_api::permissions::{
                PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
            };
            start.observed(1).await?;
            for (index, command) in ["[int]1", "probe 'unfinished", "probe"].iter().enumerate() {
                let item_id = forge_provider_api::ItemId::new(format!("command-{index}")).unwrap();
                let event = |event| forge_provider_api::AdapterActivity::Item {
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                    item_id: item_id.clone(),
                    event,
                };
                sink.send_wait(event(forge_provider_api::ItemEvent::Started(
                    forge_provider_api::ItemStart::CommandExecution(
                        forge_provider_api::ToolDescriptor {
                            semantics: Default::default(),
                            name: "shell".into(),
                            title: command.to_string(),
                            arguments: forge_provider_api::InspectableArguments::new(
                                json!({"command":command}),
                            ),
                        },
                    ),
                )))
                .await?;
                let response = request
                    .permissions
                    .authorize(
                        &request.scope,
                        PermissionRequest {
                            id: format!("permission-{index}"),
                            provider: forge_test::provider::catalog().nonselectable_id().unwrap(),
                            subject: PermissionSubject::Tool(item_id.clone()),
                            reason: None,
                            target_list: vec![PermissionTarget::Command {
                                command: command.to_string(),
                                shell: Some(
                                    forge_harness::permissions::shell::CommandShell::PowerShell,
                                ),
                            }],
                        },
                    )
                    .await;
                let PermissionResponse::Deny {
                    reason: Some(reason),
                } = response
                else {
                    panic!("fixture command was not rejected: {response:?}");
                };
                sink.send_wait(event(forge_provider_api::ItemEvent::Completed(
                    forge_provider_api::ItemCompletion::CommandExecution(
                        forge_provider_api::ToolCompletion {
                            outcome: forge_provider_api::ToolOutcome::Denied {
                                reason: forge_provider_api::SanitizedMessage::new(reason).unwrap(),
                            },
                            descriptor: None,
                            output: None,
                            changes: Default::default(),
                        },
                    ),
                )))
                .await?;
            }
            Ok(forge_test::provider::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    test.client
        .call(
            Some(&test.session),
            "session.active.configure",
            json!({"approval_mode":"deny"}),
        )
        .await?;
    test.client
        .submit(
            &test.session,
            "reject",
            "Reject unsupported and disallowed commands",
        )
        .await?;
    let exchange = settled(&test.store, &test.session, 1).await?.remove(0);
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.tools().count(), 3);
    for ((_, tool), reason) in exchange.tools().zip([
        "shell_command_unsupported",
        "shell_command_parse_error",
        "Denied by approval mode",
    ]) {
        assert_eq!(tool.state(), forge_harness::turn::ToolState::Denied);
        assert!(
            tool.saved_diagnostic()
                .is_some_and(|text| text.contains(reason)),
            "{tool:?}"
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn preparation_barrier_keeps_the_opening_visible_until_acceptance() -> Result<()> {
    let providers = crate::MockProvider::default();
    let entered = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Notify::new());
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(forge_test::provider::native_result(
            &request,
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
        ))
    })
    .with_pre_dispatch({
        let entered = entered.clone();
        let release = release.clone();
        move |_| {
            let entered = entered.clone();
            let release = release.clone();
            async move {
                entered.notify_one();
                release.notified().await;
                Ok(())
            }
        }
    });
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    let prompt = "Visible before provider preparation";
    test.client.submit(&test.session, "start", prompt).await?;
    entered.notified().await;
    let opening = test.store.list_exchange(&test.session)?;
    assert_eq!(opening.len(), 1);
    assert_eq!(opening[0].prompt, prompt);
    assert_eq!(opening[0].state(), ExchangeState::Running);
    release.notify_one();
    let completed = settled(&test.store, &test.session, 1).await?.remove(0);
    assert_eq!(completed.id, opening[0].id);
    assert_eq!(completed.state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test]
async fn a_generated_title_cannot_replace_a_committed_manual_name() -> Result<()> {
    let providers = crate::MockProvider::default();
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(forge_test::provider::native_result(
            &request,
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
        ))
    });
    providers.session(crate::with_models(native.clone())?);
    let mut test = Test::new().provider(providers).await?;
    test.client
        .submit(&test.session, "open", "First prompt")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let rename = "session.active.rename";
    test.client
        .call(
            Some(&test.session),
            rename,
            json!({"session_id":test.session, "name":"Manual"}),
        )
        .await?;
    let stale = json!({"session_id":test.session,"name":"Generated","expected_name":""});
    assert!(
        test.client
            .call(Some(&test.session), rename, stale)
            .await
            .is_err()
    );
    assert_eq!(
        test.store
            .load_session(&test.session)?
            .context("missing session")?
            .name,
        "Manual"
    );
    let names = native.take_names();
    assert_eq!(
        names.last().context("native conversation name missing")?.1,
        "Manual"
    );
    assert!(!names.iter().any(|(_, name)| name == "Generated"));
    test.shutdown().await
}

#[tokio::test]
async fn child_failure_waits_for_provider_collection() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let collecting = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Notify::new());
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(forge_test::provider::native_result(
            &request,
            TurnOutcome::Failed {
                error: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Rejected,
                ),
                retry: forge_provider_api::turn::RetryDecision::NotAllowed,
            },
        ))
    })
    .with_shutdown({
        let collecting = collecting.clone();
        let release = release.clone();
        move || {
            let collecting = collecting.clone();
            let release = release.clone();
            async move {
                collecting.notify_one();
                release.notified().await;
                Ok(())
            }
        }
    });
    test.providers.child(native);
    test.client
        .call(Some(&test.session), START, assignment("fail"))
        .await?;
    collecting.notified().await;
    let tasks = test.store.list_agent_task(&test.session)?;
    assert_eq!(tasks.len(), 1);
    assert!(tasks[0].completed_at_ms.is_none());
    release.notify_one();
    assert_eq!(
        wait_for_children(&test.store, &test.session, 1).await?[0].state,
        ExchangeState::Failed
    );
    test.shutdown().await
}
