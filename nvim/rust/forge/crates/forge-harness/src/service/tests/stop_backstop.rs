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

/// A Stop whose native interrupt never returns warns, then reports the interrupt timeout.
///
/// The Stop itself acknowledges at once, and the prompt behind it waits for the interrupt.
/// The status hides that wait: it reads idle from the Stop and working from the prompt.
/// The user reads a warning after five seconds and the interrupt timeout after twenty. Only
/// then is the provider, whose state is unknown, restarted, and the waiting prompt runs.
#[tokio::test(start_paused = true)]
async fn a_stop_whose_interrupt_never_returns_reports_the_timeout() -> Result<()> {
    let stopped = stop_held_turn(HeldTurn::InterruptHeld).await?;
    // The interrupt stays unanswered for twenty seconds, and the status shows none of it.
    stopped.ensure_instant_status(Duration::from_millis(1))?;
    let StoppedTurn {
        trace,
        errors,
        unavailable,
        followed,
        timeline: _,
        resend_rows: _,
    } = stopped;
    anyhow::ensure!(
        followed == Some(crate::exchange::ExchangeState::Complete),
        "the prompt behind the timed-out interrupt did not run on the restarted provider: {followed:?}"
    );
    let codes: Vec<_> = errors
        .iter()
        .filter_map(|error| error["code"].as_str())
        .collect();
    anyhow::ensure!(
        codes == ["stop_interrupt_slow", "stop_interrupt_timeout"],
        "the unanswered interrupt was not reported as a warning and then a timeout: {errors:?}"
    );
    anyhow::ensure!(
        errors[0]["data"]["severity"] != "error" && errors[1]["data"]["severity"] == "error",
        "the warning and the timeout carry the wrong severities: {errors:?}"
    );
    let timeout = errors[1]["text"].as_str().unwrap_or_default();
    anyhow::ensure!(
        timeout.contains("Interrupt timeout") && timeout.contains("20 seconds"),
        "the timeout does not name itself or its deadline: {timeout}"
    );
    anyhow::ensure!(
        unavailable.is_none(),
        "the session closed after the timeout: {unavailable:?}"
    );
    let position = |event: &str| {
        trace
            .iter()
            .position(|traced| traced == event)
            .with_context(|| format!("the trace does not record {event}: {trace:?}"))
    };
    let slow = position("exchange.stop.interrupt.slow")?;
    let finished = position("exchange.stop.interrupt.finished")?;
    let restarted = position("exchange.restart.finished")?;
    anyhow::ensure!(
        position("exchange.stop.interrupt.started")? < slow
            && slow < finished
            && finished < restarted,
        "the provider restarted before the interrupt deadline: {trace:?}"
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
    stop_held_turn(HeldTurn::Interruptible)
        .await?
        .ensure_interrupted()
}

/// A Stop after an earlier turn called a tool that is no shell command keeps the provider.
#[tokio::test(start_paused = true)]
async fn a_stop_after_an_earlier_turn_ran_another_tool_keeps_the_provider() -> Result<()> {
    stop_held_turn(HeldTurn::AfterReadTurn)
        .await?
        .ensure_interrupted()
}

/// A prompt submitted directly behind a Stop runs once the Stop settles, without a resume.
///
/// The prompt reaches the owner while the Stop is still collecting the turn. It follows the Stop,
/// so it resumes the queue the Stop paused instead of waiting in it.
#[tokio::test(start_paused = true)]
async fn a_prompt_submitted_behind_a_stop_runs_without_a_resume() -> Result<()> {
    stop_held_turn(HeldTurn::PromptBehindStop)
        .await?
        .ensure_interrupted()
}

/// A Stop of a running turn whose start the provider has not answered interrupts it.
///
/// The turn reports its native start and runs while its start request stays open, as an ACP
/// prompt does for the whole turn. The Stop discards the send, the provider acknowledges it
/// afterwards, and the interrupt ends the turn that acknowledgment started. The provider
/// keeps its process, and the copy the Stop queued for resend is withdrawn.
///
/// The editor never draws that copy. The Stop cannot know yet whether the provider took the
/// prompt, so it publishes the copy as unsettled, and the acknowledgment withdraws it before
/// any publication calls it final. Published as final at the Stop, the copy showed as a
/// `delivery unknown` queue row until the acknowledgment removed it a moment later.
#[tokio::test(start_paused = true)]
async fn a_stop_with_an_unanswered_start_keeps_the_provider() -> Result<()> {
    let stopped = stop_held_turn(HeldTurn::StartUnanswered).await?;
    stopped.ensure_interrupted()?;
    anyhow::ensure!(
        stopped.resend_rows.is_empty(),
        "the editor drew a resend copy of a prompt the provider acknowledged: {:?}",
        stopped.resend_rows
    );
    Ok(())
}

/// A Stop of a turn that ran a shell command interrupts and keeps the provider.
///
/// The provider owns the processes of the commands it starts. A Stop sends the provider's own
/// interrupt and does not end the provider to sweep its process tree, so a command the
/// interrupt leaves running stays the provider's to end.
#[tokio::test(start_paused = true)]
async fn a_stop_of_a_turn_that_ran_a_command_keeps_the_provider() -> Result<()> {
    stop_held_turn(HeldTurn::RanCommand)
        .await?
        .ensure_interrupted()
}

/// A Stop after an earlier turn ran a shell command interrupts and keeps the provider.
///
/// A command an earlier turn ran does not change how a later Stop ends the turn. Remembering
/// it made every later Stop of the session terminate and restart the provider.
#[tokio::test(start_paused = true)]
async fn a_stop_after_an_earlier_turn_ran_a_command_keeps_the_provider() -> Result<()> {
    stop_held_turn(HeldTurn::AfterCommandTurn)
        .await?
        .ensure_interrupted()
}

/// A Stop that meets a steer its provider has not answered interrupts and keeps the provider.
#[tokio::test(start_paused = true)]
async fn a_stop_with_an_unanswered_steer_keeps_the_provider() -> Result<()> {
    stop_held_turn(HeldTurn::SteerUnanswered)
        .await?
        .ensure_interrupted()
}

/// Script a turn that answers, runs one shell command to completion when `command` is set,
/// then holds at `barrier` when one is named.
/// Select the tool call an answered script makes before it ends or holds.
#[derive(Clone, Copy, PartialEq)]
enum ScriptTool {
    None,
    /// A shell command, which can outlive its call.
    Command,
    /// A file read, which leaves nothing behind.
    Read,
}

fn answering_script(
    tool: ScriptTool,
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
                    semantics: if tool == ScriptTool::Read {
                        forge_provider_api::tool::ToolSemantics::Read {
                            paths: vec!["README.md".into()],
                            directory: None,
                        }
                    } else {
                        forge_provider_api::tool::ToolSemantics::Command {
                            text: "nu -c 1".into(),
                            shell: None,
                            directory: None,
                        }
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
    if tool == ScriptTool::None {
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
    /// An earlier turn ran a tool that is no shell command and ended; the stopped turn ran none.
    AfterReadTurn,
    /// The turn answered, and the provider holds a steer sent to it.
    SteerUnanswered,
    /// As `Interruptible`, and the next prompt is submitted directly behind the Stop: it reaches
    /// the owner before the Stop acknowledges, names the Stop it follows, and carries the queue
    /// control revision from before the Stop.
    PromptBehindStop,
}

/// Stop a held turn, inspect history at acknowledgment, then submit a new prompt and wait until
/// it ran or the session closed.
async fn stop_held_turn(held_turn: HeldTurn) -> Result<StoppedTurn> {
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
    let timeline = std::sync::Arc::new(std::sync::Mutex::new(
        Vec::<(String, tokio::time::Instant)>::new(),
    ));
    let published = timeline.clone();
    let resend_rows = std::sync::Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
    let drawn = resend_rows.clone();
    let reader = tokio::spawn(async move {
        while let Some(frame) = output.recv().await? {
            let event: serde_json::Value = serde_json::from_slice(frame.bytes())?;
            if event["event"] == "provider_event" && event["payload"]["kind"] == "error" {
                reported.lock().unwrap().push(event["payload"].clone());
            }
            // Every resend copy the editor is told to draw, from a queue snapshot or an upsert.
            for messages in [
                &event["payload"]["snapshot"]["messages"],
                &event["payload"]["upsert"],
            ] {
                for message in messages.as_array().into_iter().flatten() {
                    if message["resend_of"].is_string()
                        && message["delivery"] == "queued"
                        && message["resend_unsettled"] != true
                    {
                        drawn
                            .lock()
                            .unwrap()
                            .push(message["text"].as_str().unwrap_or_default().to_owned());
                    }
                }
            }
            // Every status the editor is told, from either publication that carries one.
            let payload = &event["payload"];
            let status = match payload["status"]["kind"].as_str() {
                Some(_) => &payload["status"],
                None => &payload["snapshot"]["status"],
            };
            if let Some(kind) = status["kind"].as_str() {
                let mut published = published.lock().unwrap();
                if published.last().map(|(last, _)| last.as_str()) != Some(kind) {
                    published.push((kind.to_owned(), tokio::time::Instant::now()));
                }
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
        if matches!(
            held_turn,
            HeldTurn::AfterCommandTurn | HeldTurn::AfterReadTurn
        ) {
            script
                .dispatch(
                    &session,
                    MockResponseCommand::Script {
                        script: answering_script(
                            if matches!(held_turn, HeldTurn::AfterReadTurn) {
                                ScriptTool::Read
                            } else {
                                ScriptTool::Command
                            },
                            None,
                        )?,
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
            HeldTurn::RanCommand
                | HeldTurn::AfterCommandTurn
                | HeldTurn::AfterReadTurn
                | HeldTurn::SteerUnanswered
        ) {
            script
                .dispatch(
                    &session,
                    MockResponseCommand::Script {
                        script: answering_script(
                            if matches!(held_turn, HeldTurn::RanCommand) {
                                ScriptTool::Command
                            } else {
                                ScriptTool::None
                            },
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
        // hold, so the Stop meets a running turn rather than a send in flight.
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
        timeline
            .lock()
            .unwrap()
            .push((STOP_REQUESTED.into(), started));
        let stale_control_revision = controller
            .coordinator
            .submissions
            .snapshot()?
            .control_revision;
        let stop = controller.exchange_owner.execute_identified(
            CommandRequest {
                id: CommandId::new("stuck-cancel")?,
                command: Command::CancelExchange(CancelExchangeRequest::default()),
                input_control: InputControl::AtExecution,
            },
            sink.clone(),
        );
        let behind_stop = matches!(held_turn, HeldTurn::PromptBehindStop);
        let cancelled = if behind_stop {
            let (cancelled, submitted) = tokio::join!(
                stop,
                service.dispatch(
                    Some(session.clone()),
                    forge_protocol::message::Request {
                        id: 3,
                        method: "session.input.apply".into(),
                        params: serde_json::json!({"id":"after-stop",
                            "control_revision":stale_control_revision,
                            "after_control":"stuck-cancel",
                            "action":{"kind":"submit","message":{
                            "id":"after-stop","text":"After","intent":"auto","attachments":[]}}}),
                    },
                    &sink,
                ),
            );
            submitted?;
            cancelled
        } else {
            stop.await
        };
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
        if !behind_stop {
            anyhow::ensure!(
                controller.coordinator.submissions.snapshot()?.suspended,
                "Stop acknowledged before pausing queued input"
            );
            // Let the reader take what the Stop published before the prompt follows it.
            tokio::time::sleep(Duration::from_millis(1)).await;
            timeline
                .lock()
                .unwrap()
                .push((PROMPT_SUBMITTED.into(), tokio::time::Instant::now()));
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
        }
        // The prompt after the Stop runs, or the session closes and says why.
        let unavailable = tokio::time::timeout(BOUND, async {
            loop {
                let finished = SqliteStore::read_only(&controller.data_root)?
                    .list_exchange(&session)?
                    .iter()
                    .any(|exchange| {
                        exchange.input_message_id.as_deref() == Some("after-stop")
                            && exchange.is_finished()
                    });
                if finished {
                    return Ok::<_, anyhow::Error>(None);
                }
                let activity = controller
                    .observer
                    .activity
                    .read()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .clone();
                if activity.phase == crate::exchange::ActivityPhase::Unavailable {
                    return Ok(Some(activity.unavailable_reason.unwrap_or_default()));
                }
                tokio::time::sleep(POLL).await;
            }
        })
        .await
        .context("the session neither ran a prompt after Stop nor closed")??;
        let followed = SqliteStore::read_only(&controller.data_root)?
            .list_exchange(&session)?
            .iter()
            .find(|exchange| exchange.input_message_id.as_deref() == Some("after-stop"))
            .map(|exchange| exchange.state());
        let errors = errors.lock().unwrap().clone();
        controller.trace.flush()?;
        let path = controller.trace.session_status(&session).path;
        Ok::<_, anyhow::Error>(StoppedTurn {
            trace: std::fs::read_to_string(path)?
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
            errors,
            unavailable,
            followed,
            timeline: timeline.lock().unwrap().clone(),
            resend_rows: resend_rows.lock().unwrap().clone(),
        })
    }
    .await;
    let stopped = tokio::time::timeout(BOUND, service.shutdown(Duration::from_secs(5))).await;
    reader.abort();
    let outcome = scenario?;
    stopped.context("the host never shut down")??;
    Ok(outcome)
}

/// Report what a stopped turn left behind.
struct StoppedTurn {
    /// The session trace's event names, in order.
    trace: Vec<String>,
    /// The error events the host published.
    errors: Vec<serde_json::Value>,
    /// Why the session stopped accepting prompts, when it did.
    unavailable: Option<String>,
    /// How the prompt submitted after the Stop ended, when it ran.
    followed: Option<crate::exchange::ExchangeState>,
    /// Each change of the status kind the editor was told and when, with [`STOP_REQUESTED`]
    /// and [`PROMPT_SUBMITTED`] marking where the Stop and the prompt after it entered.
    timeline: Vec<(String, tokio::time::Instant)>,
    /// The text of each resend copy the editor was told to draw, once per publication.
    resend_rows: Vec<String>,
}

impl StoppedTurn {
    /// Require that the status hid the time the provider took to stop.
    ///
    /// The status reads idle from the Stop on and working from the next prompt on, each
    /// within `within` of its cause, and never names the collection in between.
    fn ensure_instant_status(&self, within: Duration) -> Result<()> {
        let timeline = &self.timeline;
        anyhow::ensure!(
            timeline.iter().all(|(kind, _)| kind != "stopping"),
            "the status named the Stop's collection: {timeline:?}"
        );
        let follows = |marker: &str, expected: &str| {
            let at = timeline
                .iter()
                .position(|(kind, _)| kind == marker)
                .with_context(|| format!("the timeline has no {marker}: {timeline:?}"))?;
            let (kind, when) = timeline
                .get(at + 1)
                .with_context(|| format!("no status followed {marker}: {timeline:?}"))?;
            anyhow::ensure!(
                kind == expected && when.duration_since(timeline[at].1) <= within,
                "the status after {marker} was not {expected} within {within:?}: {timeline:?}"
            );
            Ok(())
        };
        follows(STOP_REQUESTED, "idle")?;
        follows(PROMPT_SUBMITTED, "working")
    }
}

/// Mark the Stop request in a [`StoppedTurn::timeline`].
const STOP_REQUESTED: &str = "<stop>";
/// Mark the submission of the prompt after the Stop in a [`StoppedTurn::timeline`].
const PROMPT_SUBMITTED: &str = "<prompt>";

impl StoppedTurn {
    /// Require that the Stop interrupted, kept the provider, and ran the next prompt.
    fn ensure_interrupted(&self) -> Result<()> {
        let Self {
            trace,
            errors,
            unavailable,
            followed,
            timeline,
            resend_rows: _,
        } = self;
        anyhow::ensure!(
            timeline.iter().all(|(kind, _)| kind != "stopping"),
            "the status named the Stop's collection: {timeline:?}"
        );
        anyhow::ensure!(
            *followed == Some(crate::exchange::ExchangeState::Complete),
            "the prompt after the Stop did not complete: {followed:?}"
        );
        anyhow::ensure!(
            trace
                .iter()
                .any(|event| event == "exchange.stop.interrupted"),
            "the Stop did not interrupt: {trace:?}"
        );
        anyhow::ensure!(
            !trace
                .iter()
                .any(|event| event == "exchange.restart.requested"),
            "the Stop restarted the provider: {trace:?}"
        );
        anyhow::ensure!(
            errors.is_empty(),
            "the Stop or the prompt after it reported an error: {errors:?}"
        );
        anyhow::ensure!(
            unavailable.is_none(),
            "the Stop closed the session: {unavailable:?}"
        );
        Ok(())
    }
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
    let provider = crate::provider::test_support::host_fixture_provider(
        &controller.data_root,
        controller.permission.clone(),
        controller.trace.clone(),
        native,
    );
    *controller.provider.write().unwrap() = provider.clone();
    controller
        .broker
        .lock()
        .await
        .set_provider_for_test(provider);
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
