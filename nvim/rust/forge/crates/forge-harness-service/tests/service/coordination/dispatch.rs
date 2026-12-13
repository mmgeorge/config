use super::*;
use crate::{descriptor, install};
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_provider_fixtures::EventFixtureProvider;

#[tokio::test]
async fn rejected_tool_requests_keep_their_reasons_in_the_exchange() -> Result<()> {
    let root = tempfile::tempdir()?;
    let native = forge_provider_fixtures::EventFixtureProvider::new(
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
                            provider: forge_provider_fixtures::catalog()
                                .nonselectable_id()
                                .unwrap(),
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
            Ok(forge_provider_fixtures::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    let _registration = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = client.open_session(&root).await?;
    client
        .call(
            Some(&id),
            "session.active.configure",
            json!({"approval_mode":"deny"}),
        )
        .await?;
    client
        .submit(&id, "reject", "Reject unsupported and disallowed commands")
        .await?;
    let exchange = settled(&store, &id, 1).await?.remove(0);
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
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn preparation_barrier_keeps_the_opening_visible_until_acceptance() -> Result<()> {
    let root = tempfile::tempdir()?;
    let entered = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Notify::new());
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(forge_provider_fixtures::native_result(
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
    let _registration = install(&root, native)?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = client.open_session(&root).await?;
    let prompt = "Visible before provider preparation";
    client.submit(&id, "start", prompt).await?;
    entered.notified().await;
    let opening = store.list_exchange(&id)?;
    assert_eq!(opening.len(), 1);
    assert_eq!(opening[0].prompt, prompt);
    assert_eq!(opening[0].state(), ExchangeState::Running);
    release.notify_one();
    let completed = settled(&store, &id, 1).await?.remove(0);
    assert_eq!(completed.id, opening[0].id);
    assert_eq!(completed.state(), ExchangeState::Complete);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn a_generated_title_cannot_replace_a_committed_manual_name() -> Result<()> {
    let root = tempfile::tempdir()?;
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(forge_provider_fixtures::native_result(
            &request,
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
        ))
    });
    let _registration = install(&root, native.clone())?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = client.open_session(&root).await?;
    client.submit(&id, "open", "First prompt").await?;
    settled(&store, &id, 1).await?;
    let rename = "session.active.rename";
    client
        .call(Some(&id), rename, json!({"session_id":id, "name":"Manual"}))
        .await?;
    let stale = json!({"session_id":id,"name":"Generated","expected_name":""});
    assert!(client.call(Some(&id), rename, stale).await.is_err());
    assert_eq!(
        store.load_session(&id)?.context("missing session")?.name,
        "Manual"
    );
    let names = native.take_names();
    assert_eq!(
        names.last().context("native conversation name missing")?.1,
        "Manual"
    );
    assert!(!names.iter().any(|(_, name)| name == "Generated"));
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn child_failure_waits_for_provider_collection() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (id, store) = open(&mut client, &root, 1).await?;
    let collecting = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Notify::new());
    let native = EventFixtureProvider::new(descriptor(), |request, _, start, _| async move {
        start.observed(1).await?;
        Ok(forge_provider_fixtures::native_result(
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
    let _registration = forge_provider_fixtures::install(root.path(), native);
    client.call(Some(&id), START, assignment("fail")).await?;
    collecting.notified().await;
    let tasks = store.list_agent_task(&id)?;
    assert_eq!(tasks.len(), 1);
    assert!(tasks[0].completed_at_ms.is_none());
    release.notify_one();
    assert_eq!(
        wait_for_children(&store, &id, 1).await?[0].state,
        ExchangeState::Failed
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}
