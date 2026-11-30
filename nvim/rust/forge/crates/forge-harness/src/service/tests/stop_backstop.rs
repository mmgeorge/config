//! Explicit Stop commits the exchange outcome without an acknowledgment from native interrupt.

use super::bootstrap::{initialize, service};
use super::owner_transition::submit_input;
use crate::exchange::command::{
    CancelExchangeRequest, CancellationOutcome, Command, CommandId, CommandOutcome, CommandRequest,
    InputControl,
};
use crate::provider::mock_response::MockResponseCommand;
use crate::storage::SqliteStore;
use anyhow::{Context, Result};
use std::time::Duration;

/// Bound each wait; the paused clock runs it out at once when the awaited state never arrives.
const BOUND: Duration = Duration::from_secs(600);
/// Poll on the paused clock, which lets the bound expire instead of starving it.
const POLL: Duration = Duration::from_secs(1);

/// A Stop whose native interrupt never settles terminates and restarts the provider.
#[tokio::test(start_paused = true)]
async fn a_stop_whose_interrupt_never_returns_settles_cancelled() -> Result<()> {
    let trace = stop_held_turn(HeldTurn::InterruptHeld).await?;
    anyhow::ensure!(
        trace
            .iter()
            .any(|event| event == "exchange.restart.finished"),
        "an unanswered interrupt did not restart the provider: {trace:?}"
    );
    anyhow::ensure!(
        !trace
            .iter()
            .any(|event| event == "exchange.stop.interrupted"),
        "an unanswered interrupt was recorded as settled: {trace:?}"
    );
    Ok(())
}

/// A Stop whose native interrupt settles keeps the provider process and its conversation.
#[tokio::test(start_paused = true)]
async fn a_stop_whose_interrupt_settles_keeps_the_provider() -> Result<()> {
    let trace = stop_held_turn(HeldTurn::Interruptible).await?;
    anyhow::ensure!(
        trace
            .iter()
            .any(|event| event == "exchange.stop.interrupted"),
        "a settled interrupt was not recorded: {trace:?}"
    );
    anyhow::ensure!(
        !trace
            .iter()
            .any(|event| event == "exchange.restart.requested"),
        "a settled interrupt still restarted the provider: {trace:?}"
    );
    Ok(())
}

/// A Stop of a running turn whose start the provider has not answered terminates the provider.
///
/// The turn reports its native start and runs while its start request stays open. An interrupt
/// sent then failed with the open request, the bridge closed the binding under the fallback
/// termination, and the restart failed, which left the session unavailable.
#[tokio::test(start_paused = true)]
async fn a_stop_with_an_unanswered_start_restarts_the_provider() -> Result<()> {
    let trace = stop_held_turn(HeldTurn::StartUnanswered).await?;
    anyhow::ensure!(
        trace
            .iter()
            .any(|event| event == "exchange.restart.finished"),
        "the provider did not restart after the Stop: {trace:?}"
    );
    anyhow::ensure!(
        !trace.iter().any(|event| {
            event == "exchange.stop.interrupted" || event == "exchange.restart.failed"
        }),
        "the Stop interrupted an unanswered start or failed its restart: {trace:?}"
    );
    Ok(())
}

/// A Stop of a turn that ran a shell command terminates the provider.
///
/// A provider's interrupt ends the wrapper it launched for a command and can leave the command
/// itself running, so an interrupted Stop left `nu -c "sleep 40sec; ..."` alive on Codex and
/// Copilot. Only the termination sweeps the provider's process tree.
#[tokio::test(start_paused = true)]
async fn a_stop_of_a_turn_that_ran_a_command_restarts_the_provider() -> Result<()> {
    let trace = stop_held_turn(HeldTurn::RanCommand).await?;
    anyhow::ensure!(
        trace
            .iter()
            .any(|event| event == "exchange.restart.finished"),
        "the provider did not restart after the Stop: {trace:?}"
    );
    anyhow::ensure!(
        !trace.iter().any(|event| {
            event == "exchange.stop.interrupted" || event == "exchange.restart.failed"
        }),
        "the Stop interrupted a turn that ran a command or failed its restart: {trace:?}"
    );
    Ok(())
}

/// A Stop terminates the provider while a command of an earlier turn may still run on it.
///
/// Antigravity ended a turn with its command still running in the background and listed no
/// terminal for it, so a later Stop interrupted, or did nothing, and the command ran on.
#[tokio::test(start_paused = true)]
async fn a_stop_after_an_earlier_turn_ran_a_command_restarts_the_provider() -> Result<()> {
    let trace = stop_held_turn(HeldTurn::AfterCommandTurn).await?;
    anyhow::ensure!(
        trace
            .iter()
            .any(|event| event == "exchange.restart.finished"),
        "the provider did not restart after the Stop: {trace:?}"
    );
    anyhow::ensure!(
        !trace.iter().any(|event| {
            event == "exchange.stop.interrupted" || event == "exchange.restart.failed"
        }),
        "the Stop kept a provider that may still run a command: {trace:?}"
    );
    Ok(())
}

/// A Stop that meets a steer its provider has not answered terminates the provider.
///
/// An interrupt aborts the open steer request. Antigravity, which answers a steer only when the
/// turn ends, then failed both requests, so the Stop showed "TurnStart failed: Protocol" and
/// "Session observation failed" before the provider restarted anyway.
#[tokio::test(start_paused = true)]
async fn a_stop_with_an_unanswered_steer_restarts_the_provider() -> Result<()> {
    let trace = stop_held_turn(HeldTurn::SteerUnanswered).await?;
    anyhow::ensure!(
        trace
            .iter()
            .any(|event| event == "exchange.restart.finished"),
        "the provider did not restart after the Stop: {trace:?}"
    );
    anyhow::ensure!(
        !trace.iter().any(|event| {
            event == "provider.interrupt.started"
                || event == "exchange.stop.interrupted"
                || event == "exchange.restart.failed"
        }),
        "the Stop interrupted a turn with an unanswered steer or failed its restart: {trace:?}"
    );
    Ok(())
}

/// Script a turn that answers, runs one shell command to completion when `command` is set,
/// then holds at `barrier` when one is named.
fn answering_script(
    command: bool,
    barrier: Option<&str>,
) -> Result<forge_provider_api::testing::TestPromptScript> {
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal, TestToolEvent,
    };
    let id = forge_provider_api::ItemId::new("ran-command")?;
    let mut steps = vec![
        TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: "Running".into(),
        },
        TestPromptStep::ToolEvent {
            id: id.clone(),
            event: TestToolEvent::Announced {
                descriptor: forge_provider_api::ToolDescriptor {
                    name: "shell".into(),
                    title: "nu -c 1".into(),
                    semantics: forge_provider_api::tool::ToolSemantics::Command {
                        text: "nu -c 1".into(),
                        shell: None,
                        directory: None,
                    },
                    arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
                },
            },
        },
        TestPromptStep::ToolEvent {
            id: id.clone(),
            event: TestToolEvent::ExecutionStarted,
        },
        TestPromptStep::ToolEvent {
            id,
            event: TestToolEvent::Completed {
                outcome: forge_provider_api::ToolOutcome::Succeeded,
            },
        },
    ];
    if !command {
        steps.truncate(1);
    }
    if let Some(barrier) = barrier {
        steps.push(TestPromptStep::Barrier {
            id: TestHoldId::new(barrier)?,
        });
    }
    Ok(TestPromptScript {
        acceptance: TestInputAcceptance::BeforeResponse,
        steps,
        terminal: TestPromptTerminal::Completed,
    })
}

/// Select the provider state a Stop meets.
enum HeldTurn {
    /// The turn's start is answered and the provider settles an interrupt.
    Interruptible,
    /// The turn's start is answered and the provider never settles an interrupt.
    InterruptHeld,
    /// The turn runs while the provider has not answered its start.
    StartUnanswered,
    /// The turn answered and ran a shell command to completion before the Stop.
    RanCommand,
    /// An earlier turn ran a shell command and ended; the stopped turn ran none.
    AfterCommandTurn,
    /// The turn answered, and the provider holds a steer sent to it.
    SteerUnanswered,
}

/// Stop a held turn, inspect history at acknowledgment, then run a new prompt.
///
/// Returns the session trace's event names.
async fn stop_held_turn(held_turn: HeldTurn) -> Result<Vec<String>> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    controller
        .trace
        .configure_default(crate::trace::LogLevel::Trace)?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let errors = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
    let reported = errors.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] == "provider_event" && event["payload"]["kind"] == "error" {
                reported.lock().unwrap().push(event["payload"].clone());
            }
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let scenario = async {
        tokio::time::timeout(BOUND, async {
            while !controller.provider_ready().await {
                tokio::time::sleep(POLL).await;
            }
        })
        .await
        .context("provider startup never finished")?;
        let script = controller
            .provider_handle()
            .mock_response_control()
            .context("mock controls missing")?;
        if matches!(held_turn, HeldTurn::AfterCommandTurn) {
            script
                .dispatch(
                    &session,
                    MockResponseCommand::Script {
                        script: answering_script(true, None)?,
                    },
                )
                .await?;
            submit_input(
                &service,
                &controller,
                &session,
                9,
                "command-input",
                "Command",
                &sink,
            )
            .await?;
            tokio::time::timeout(BOUND, async {
                loop {
                    let finished = SqliteStore::read_only(&controller.data_root)?
                        .list_exchange(&session)?
                        .iter()
                        .any(|exchange| {
                            exchange.input_message_id.as_deref() == Some("command-input")
                                && exchange.is_finished()
                        });
                    if finished {
                        return Ok::<(), anyhow::Error>(());
                    }
                    tokio::time::sleep(POLL).await;
                }
            })
            .await
            .context("the command turn never finished")??;
        }
        let hold = if matches!(
            held_turn,
            HeldTurn::RanCommand | HeldTurn::AfterCommandTurn | HeldTurn::SteerUnanswered
        ) {
            script
                .dispatch(
                    &session,
                    MockResponseCommand::Script {
                        script: answering_script(
                            matches!(held_turn, HeldTurn::RanCommand),
                            Some("answered"),
                        )?,
                    },
                )
                .await?;
            "answered".to_owned()
        } else if matches!(held_turn, HeldTurn::StartUnanswered) {
            use forge_provider_api::testing::{
                TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep,
                TestPromptTerminal,
            };
            script
                .dispatch(
                    &session,
                    MockResponseCommand::Script {
                        script: TestPromptScript {
                            acceptance: TestInputAcceptance::AfterResponse,
                            steps: vec![TestPromptStep::Barrier {
                                id: TestHoldId::new("start-unanswered")?,
                            }],
                            terminal: TestPromptTerminal::Completed,
                        },
                    },
                )
                .await?;
            "start-unanswered".to_owned()
        } else {
            let held = script
                .dispatch(
                    &session,
                    MockResponseCommand::Hold {
                        mode: None,
                        any_session: false,
                    },
                )
                .await?;
            held["id"].as_str().context("hold has no id")?.to_owned()
        };
        if matches!(held_turn, HeldTurn::InterruptHeld) {
            script
                .dispatch(&session, MockResponseCommand::HoldInterrupt)
                .await?;
        }
        submit_input(
            &service,
            &controller,
            &session,
            2,
            "held-input",
            "Held",
            &sink,
        )
        .await?;
        script
            .dispatch(&session, MockResponseCommand::Wait { id: hold })
            .await?;
        // Let the owner apply the turn's native start, which the provider reported before the
        // hold, so the Stop meets a running turn rather than a send in flight. A Stop that
        // outran the owner terminated by design and failed the interrupt cases under load.
        tokio::time::sleep(POLL).await;
        if matches!(held_turn, HeldTurn::SteerUnanswered) {
            script
                .dispatch(&session, MockResponseCommand::HoldSteer)
                .await?;
            submit_input(
                &service,
                &controller,
                &session,
                8,
                "open-steer",
                "Open steer",
                &sink,
            )
            .await?;
            // Let the owner offer the steer, which the provider then holds.
            tokio::time::sleep(POLL).await;
        }
        let started = tokio::time::Instant::now();
        let cancelled = controller
            .exchange_owner
            .execute_identified(
                CommandRequest {
                    id: CommandId::new("stuck-cancel")?,
                    command: Command::CancelExchange(CancelExchangeRequest::default()),
                    input_control: InputControl::AtExecution,
                },
                sink.clone(),
            )
            .await;
        let cancelled = cancelled.context("Stop must acknowledge with native interrupt held")?;
        anyhow::ensure!(
            matches!(
                cancelled.outcome,
                CommandOutcome::Cancelled(CancellationOutcome::Cancelled { .. })
            ),
            "Stop returned an unexpected outcome: {:?}",
            cancelled.outcome
        );
        anyhow::ensure!(started.elapsed().is_zero(), "Stop waited on the clock");
        let exchange = SqliteStore::read_only(&controller.data_root)?
            .list_exchange(&session)?
            .into_iter()
            .find(|exchange| exchange.input_message_id.as_deref() == Some("held-input"))
            .context("the stopped input is missing from history")?;
        anyhow::ensure!(
            exchange.is_finished() && exchange.state() == crate::exchange::ExchangeState::Cancelled,
            "Stop acknowledged before committing cancellation: {:?}",
            exchange.state()
        );
        anyhow::ensure!(
            controller.coordinator.submissions.snapshot()?.suspended,
            "Stop acknowledged before pausing queued input"
        );
        submit_input(
            &service,
            &controller,
            &session,
            3,
            "after-stop",
            "After",
            &sink,
        )
        .await?;
        tokio::time::timeout(BOUND, async {
            loop {
                let finished = SqliteStore::read_only(&controller.data_root)?
                    .list_exchange(&session)?
                    .iter()
                    .any(|exchange| {
                        exchange.input_message_id.as_deref() == Some("after-stop")
                            && exchange.is_finished()
                    });
                if finished {
                    return Ok::<(), anyhow::Error>(());
                }
                tokio::time::sleep(POLL).await;
            }
        })
        .await
        .context("the session ran no prompt after Stop")??;
        let errors = errors.lock().unwrap().clone();
        anyhow::ensure!(
            errors.is_empty(),
            "the Stop or the prompt after it reported an error: {errors:?}"
        );
        controller.trace.flush()?;
        let path = controller.trace.session_status(&session).path;
        Ok::<_, anyhow::Error>(
            std::fs::read_to_string(path)?
                .lines()
                .filter_map(|line| serde_json::from_str::<serde_json::Value>(line).ok())
                .filter_map(|record| {
                    // Name the interrupt request, which the event name alone does not.
                    if record["event"] == "provider.operation.started"
                        && record["payload"]["operation"] == "turn_interrupt"
                    {
                        return Some("provider.interrupt.started".to_owned());
                    }
                    record["event"].as_str().map(str::to_owned)
                })
                .collect::<Vec<_>>(),
        )
    }
    .await;
    let stopped = tokio::time::timeout(BOUND, service.shutdown(Duration::from_secs(5))).await;
    reader.abort();
    let trace = scenario?;
    stopped.context("the host never shut down")??;
    Ok(trace)
}

/// Stop a turn that still holds a steer its provider refused, then submit a new prompt.
///
/// An ACP agent refuses a steer that arrives before its first activity for the running prompt,
/// so the turn keeps that input to send as the prompt of a continuation. A stop takes the turn
/// away and the owner retains it until the provider restarts, while the restart waits for the
/// steer's delivery to settle. The retained turn once kept the steer, so neither ever finished:
/// the session accepted no prompt until its editor restarted.
#[tokio::test(start_paused = true)]
async fn a_stop_releases_the_steer_its_turn_deferred() -> Result<()> {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (refused, mut refusals) = tokio::sync::mpsc::unbounded_channel();
    let native = crate::provider::test_support::EventFixtureProvider::new(
        forge_providers::registry::descriptor(
            &forge_providers::registry::nonselectable_id().unwrap(),
        )
        .unwrap(),
        move |request, _sink, start, mut cancelled| {
            let started = started.clone();
            async move {
                start.observed(1).await?;
                let held = request.input.user_input().is_some_and(|input| {
                    matches!(input, forge_provider_api::PromptInput::Text(text) if text == "Held")
                });
                let _ = started.send(());
                if !held {
                    return Ok(crate::provider::test_support::native_result(
                        &request,
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                    ));
                }
                // A killed provider reports nothing further.
                while !*cancelled.borrow() {
                    cancelled
                        .changed()
                        .await
                        .map_err(|_| crate::provider::ProviderError::Cancelled)?;
                }
                Ok(crate::provider::test_support::native_result(
                    &request,
                    TurnOutcome::Interrupted,
                ))
            }
        },
    );
    native.with_steering(move |_| {
        let refused = refused.clone();
        async move {
            let _ = refused.send(());
            Err(crate::provider::ProviderError::NotConsumed)
        }
    });
    let provider = crate::provider::test_support::ProviderTestSession::from_native(native)?;
    *controller.provider.write().unwrap() = provider.provider_handle();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider.provider_handle());
    let (sink, mut output) = forge_protocol::outbound::channel();
    let errors = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
    let reported = errors.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] == "provider_event" && event["payload"]["kind"] == "error" {
                reported.lock().unwrap().push(event["payload"].clone());
            }
        }
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let finished = |input: &'static str| -> Result<bool> {
        Ok(SqliteStore::read_only(&controller.data_root)?
            .list_exchange(&session)?
            .iter()
            .any(|exchange| {
                exchange.input_message_id.as_deref() == Some(input) && exchange.is_finished()
            }))
    };
    let scenario = async {
        submit_input(
            &service,
            &controller,
            &session,
            2,
            "held-input",
            "Held",
            &sink,
        )
        .await?;
        starts.recv().await.context("the held turn never started")?;
        while !controller.parent_input.is_active() {
            tokio::task::yield_now().await;
        }
        submit_input(
            &service,
            &controller,
            &session,
            3,
            "refused-steer",
            "Refused steer",
            &sink,
        )
        .await?;
        refusals
            .recv()
            .await
            .context("the second prompt was not offered as steering")?;
        let cancelled = controller
            .exchange_owner
            .execute_identified(
                CommandRequest {
                    id: CommandId::new("stop-with-deferred-steer")?,
                    command: Command::CancelExchange(CancelExchangeRequest::default()),
                    input_control: InputControl::AtExecution,
                },
                sink.clone(),
            )
            .await?;
        anyhow::ensure!(
            matches!(
                cancelled.outcome,
                CommandOutcome::Cancelled(CancellationOutcome::Cancelled { .. })
            ),
            "Stop returned an unexpected outcome: {:?}",
            cancelled.outcome
        );
        let returned = controller.coordinator.submissions.snapshot()?;
        anyhow::ensure!(
            returned.suspended
                && returned.messages.iter().any(|message| {
                    message.id == "refused-steer" && message.text == "Refused steer"
                }),
            "Stop did not return the refused steer to the paused queue: {:?}",
            returned.messages
        );
        tokio::time::timeout(
            BOUND,
            submit_input(
                &service,
                &controller,
                &session,
                4,
                "after-stop",
                "After",
                &sink,
            ),
        )
        .await
        .context("the prompt submitted after Stop was never answered")??;
        tokio::time::timeout(BOUND, async {
            while !(finished("after-stop")? && finished("refused-steer")?) {
                tokio::time::sleep(POLL).await;
            }
            Ok::<(), anyhow::Error>(())
        })
        .await
        .context("the session did not run the new prompt and the returned steer after Stop")??;
        let order = SqliteStore::read_only(&controller.data_root)?
            .list_exchange(&session)?
            .into_iter()
            .filter_map(|exchange| exchange.input_message_id)
            .collect::<Vec<_>>();
        anyhow::ensure!(
            order == ["held-input", "after-stop", "refused-steer"],
            "the new prompt did not run ahead of the returned steer: {order:?}"
        );
        let errors = errors.lock().unwrap().clone();
        anyhow::ensure!(
            errors.is_empty(),
            "releasing the refused steer reported an error: {errors:?}"
        );
        Ok::<(), anyhow::Error>(())
    }
    .await;
    let stopped = tokio::time::timeout(BOUND, service.shutdown(Duration::from_secs(5))).await;
    reader.abort();
    scenario?;
    stopped.context("the host never shut down")??;
    Ok(())
}
