use super::*;
use crate::descriptor;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::provider::{EventFixtureProvider, HeldTurn, held_provider, recording_provider};

#[tokio::test]
async fn rejected_tool_requests_keep_their_reasons_in_the_exchange() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(forge_harness::session::ApprovalMode::Deny),
        )
        .await?;
    let prompt = test
        .submit("Reject unsupported and disallowed commands")
        .await?;
    let turn = turns.recv().await.context("missing command turn")?;
    let cases = [
        ("[int]1", "shell_command_unsupported"),
        ("probe 'unfinished", "shell_command_parse_error"),
        ("probe", "Denied by approval mode"),
    ];
    for (index, (command, _)) in cases.iter().enumerate() {
        denied_command(&turn, index, command).await?;
    }
    turn.finish(TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    })?;
    let exchange = test.settled(&prompt).await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert_eq!(exchange.tools().count(), cases.len());
    for ((_, tool), (_, reason)) in exchange.tools().zip(cases) {
        assert_eq!(tool.state(), forge_harness::turn::ToolState::Denied);
        assert!(
            tool.saved_diagnostic()
                .is_some_and(|text| text.contains(reason)),
            "{tool:?}"
        );
    }
    test.shutdown().await
}

async fn denied_command(turn: &HeldTurn, index: usize, command: &str) -> Result<()> {
    use forge_provider_api::permissions::{
        PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
    };
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, SanitizedMessage,
        ToolCompletion, ToolDescriptor, ToolOutcome,
    };
    #[derive(serde::Serialize)]
    struct ShellCommand<'a> {
        command: &'a str,
    }
    let id = ItemId::new(format!("command-{index}"))?;
    let descriptor = ToolDescriptor {
        semantics: Default::default(),
        name: "shell".into(),
        title: command.into(),
        arguments: InspectableArguments::capture(ShellCommand { command })?,
    };
    turn.item(
        &id,
        ItemEvent::Started(ItemStart::CommandExecution(descriptor)),
    )
    .await?;
    let permission = PermissionRequest {
        id: format!("permission-{index}"),
        provider: forge_test::provider::catalog().nonselectable_id().unwrap(),
        subject: PermissionSubject::Tool(id.clone()),
        reason: None,
        target_list: vec![PermissionTarget::Command {
            command: command.into(),
            shell: Some(forge_harness::permissions::shell::CommandShell::PowerShell),
        }],
    };
    let response = turn
        .request
        .permissions
        .authorize(&turn.request.scope, permission)
        .await;
    let PermissionResponse::Deny {
        reason: Some(reason),
    } = response
    else {
        forge_harness::bail!("expected rejection for {command}: {response:?}");
    };
    let completion = ToolCompletion {
        outcome: ToolOutcome::Denied {
            reason: SanitizedMessage::new(reason)?,
        },
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    turn.item(
        &id,
        ItemEvent::Completed(ItemCompletion::CommandExecution(completion)),
    )
    .await?;
    Ok(())
}

#[derive(Clone, Default)]
struct Gate {
    entered: Arc<tokio::sync::Notify>,
    release: Arc<tokio::sync::Notify>,
}

impl Gate {
    async fn hold(self) -> Result<(), forge_provider_api::ProviderError> {
        self.entered.notify_one();
        self.release.notified().await;
        Ok(())
    }
}

#[tokio::test]
async fn preparation_barrier_keeps_the_opening_visible_until_acceptance() -> Result<()> {
    let providers = crate::MockProvider::default();
    let preparation = Gate::default();
    let gate = preparation.clone();
    let (native, _) = recording_provider(descriptor());
    native.with_pre_dispatch(move |_| gate.clone().hold());
    providers.session(crate::with_models(native)?);
    let mut test = Test::new().provider(providers).await?;
    let prompt = "Visible before provider preparation";
    let input = test.submit(prompt).await?;
    preparation.entered.notified().await;
    let opening = test.store.list_exchange(&test.session)?;
    assert_eq!(opening.len(), 1);
    assert_eq!(opening[0].prompt, prompt);
    assert_eq!(opening[0].state(), ExchangeState::Running);
    preparation.release.notify_one();
    let completed = test.settled(&input).await?;
    assert_eq!(completed.id, opening[0].id);
    assert_eq!(completed.state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test]
async fn a_generated_title_cannot_replace_a_committed_manual_name() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, _) = recording_provider(descriptor());
    providers.session(crate::with_models(native.clone())?);
    let mut test = Test::new().provider(providers).await?;
    let opening = test.chat("First prompt").await?;
    use forge_harness::protocol::session::RenameSession;
    test.client
        .rpc(
            Some(&test.session),
            RenameSession::new(&test.session, "Manual"),
        )
        .await?;
    let mut stale = RenameSession::new(&test.session, "Generated");
    stale.expected_name = Some(String::new());
    assert!(test.client.rpc(Some(&test.session), stale).await.is_err());
    let mut automatic = RenameSession::new(&test.session, "Automatic");
    automatic.opening_exchange_id = Some(opening.id);
    assert!(
        test.client
            .rpc(Some(&test.session), automatic)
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
    assert!(
        !names
            .iter()
            .any(|(_, name)| matches!(name.as_str(), "Generated" | "Automatic" | "First prompt"))
    );
    test.shutdown().await
}

#[tokio::test]
async fn child_failure_waits_for_provider_collection() -> Result<()> {
    let mut test = open(Test::new(), 1).await?;
    let collection = Gate::default();
    let gate = collection.clone();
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
    .with_shutdown(move || gate.clone().hold());
    test.providers.child(native);
    test.client
        .rpc(Some(&test.session), assignment("fail"))
        .await?;
    collection.entered.notified().await;
    let tasks = test.store.list_agent_task(&test.session)?;
    assert_eq!(tasks.len(), 1);
    assert!(tasks[0].completed_at_ms.is_none());
    collection.release.notify_one();
    assert_eq!(
        wait_for_children(&test.store, &test.session, 1).await?[0].state,
        ExchangeState::Failed
    );
    test.shutdown().await
}

#[tokio::test]
async fn parent_report_keeps_child_failure_and_both_shutdown_attempts() -> Result<()> {
    use forge_provider_api::{
        ObservationFailure, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    };
    use std::sync::atomic::{AtomicUsize, Ordering};

    let mut test = open(Test::new(), 1).await?;
    let attempts = AtomicUsize::new(0);
    let child = EventFixtureProvider::new(descriptor(), |_, _, start, _| async move {
        start.observed(1).await?;
        Err(ProviderError::Observation(
            ObservationFailure::Protocol.with_cause(
                "missing tool completion identity",
                std::io::Error::other("private native payload"),
            ),
        ))
    })
    .with_shutdown(move || {
        let attempt = attempts.fetch_add(1, Ordering::SeqCst);
        async move {
            let reason = match attempt {
                0 => "reader join failed",
                1 => "binding release failed",
                _ => return Ok(()),
            };
            Err(ProviderError::from_failure(
                ProviderFailure::new(ProviderOperation::Shutdown, ProviderFailureKind::Runtime),
                Some(reason.into()),
            ))
        }
    });
    test.providers.child(child);
    test.client
        .rpc(Some(&test.session), assignment("failure"))
        .await?;
    let task = &wait_for_children(&test.store, &test.session, 1).await?[0];
    let report = test
        .store
        .pending_messages(&test.session)?
        .into_iter()
        .find(|message| message.id == AgentTask::report_id(&task.id))
        .context("parent did not receive a child report")?;
    let (input, _) = report.decode()?.into_input_and_source()?;
    let result = &input.turn().child_results()[0];
    assert_eq!(result.status, "failed");
    let diagnostic = result.error.as_deref().context("missing failure")?;
    assert!(!diagnostic.contains("private native payload"));
    for reason in [
        "violated its protocol",
        "missing tool completion identity",
        "reader join failed",
        "binding release failed",
    ] {
        assert!(
            diagnostic.contains(reason),
            "missing {reason} in {diagnostic}"
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn collected_child_observation_failure_releases_its_execution_slot() -> Result<()> {
    use forge_provider_api::{ObservationFailure, ProviderError};
    use std::sync::atomic::{AtomicBool, Ordering};

    let mut test = open(Test::new(), 1).await?;
    let (native, _requests) = recording_provider(descriptor());
    let first = AtomicBool::new(true);
    test.providers.child(native.with_shutdown(move || {
        let failed = first.swap(false, Ordering::SeqCst);
        async move {
            if failed {
                return Err(ProviderError::Observation(ObservationFailure::Protocol));
            }
            Ok(())
        }
    }));
    test.client
        .rpc(Some(&test.session), assignment("observe"))
        .await?;
    let tasks = wait_for_children(&test.store, &test.session, 1).await?;
    test.providers.child(recording_provider(descriptor()).0);
    test.client
        .rpc(Some(&test.session), assignment("replacement"))
        .await?;
    wait_for_children(&test.store, &test.session, 2).await?;
    assert_eq!(tasks[0].state, ExchangeState::Failed);
    test.shutdown().await
}

/// An uncollected child keeps the session available for a second termination request.
#[tokio::test(start_paused = true)]
async fn termination_retries_a_child_whose_adapter_could_not_shut_down() -> Result<()> {
    use forge_harness::protocol::session::TerminateSession;
    use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};
    use std::sync::atomic::{AtomicBool, Ordering};

    let mut test = open(Test::new(), 1).await?;
    let (native, _requests) = recording_provider(descriptor());
    let ready = Arc::new(AtomicBool::new(false));
    let may_close = ready.clone();
    test.providers.child(native.with_shutdown(move || {
        let collected = may_close.load(Ordering::SeqCst);
        async move {
            if !collected {
                return Err(ProviderError::failure(
                    ProviderOperation::Shutdown,
                    ProviderFailureKind::Transport,
                ));
            }
            Ok(())
        }
    }));
    let session = Some(test.session.as_str());
    test.client.rpc(session, assignment("retained")).await?;
    let tasks = wait_for_children(&test.store, &test.session, 1).await?;
    assert_eq!(tasks[0].state, ExchangeState::Failed);
    let error = test
        .client
        .rpc(session, TerminateSession {})
        .await
        .unwrap_err();
    assert!(
        matches!(
            error.kind(),
            forge_harness::HarnessError::ProviderError(cause)
                if matches!(cause.as_ref(), ProviderError::Failure { failure, .. }
                    if failure.operation() == ProviderOperation::Shutdown
                        && failure.kind() == ProviderFailureKind::Transport)
        ),
        "{error:?}"
    );
    ready.store(true, Ordering::SeqCst);
    let stopped = test.client.rpc(session, TerminateSession {}).await?;
    assert_eq!(stopped.stopped, test.session);
    assert_eq!(
        test.store.list_agent_task(&test.session)?[0].error,
        tasks[0].error
    );
    test.shutdown().await
}
