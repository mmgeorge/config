//! Drive one session owner through a sequence of actions and observe it after each.

use super::super::super::{HarnessBroker, SessionController, cancellation};
use super::provider::{DeliveryLog, ScriptedProvider, Stage};
use super::{Action, Violation, invariants};
use crate::exchange::{ActivityPhase, ExchangeNode, ExchangeState};
use crate::input::{InputDelivery, InputIntent};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use forge_protocol::outbound::MessageSender;
use serde_json::{Value, json};
use std::collections::BTreeMap;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use std::time::Duration;

/// Advance past every cleanup, restart, delivery, and command deadline of the owner.
const ADVANCE: Duration = Duration::from_secs(300);
/// Bound a host stop, which the paused clock runs out at once when the stop never finishes.
const STOP_BOUND: Duration = Duration::from_secs(300);
/// Bound the rounds one settle takes before the owner counts as still changing.
const SETTLE_ROUNDS: usize = 64;
/// Bound the inputs one sequence submits, which bounds its queue and transcript.
const INPUT_LIMIT: usize = 3;
/// Bound the interrupts one sequence sends.
const STOP_LIMIT: usize = 2;
/// Name the prompt the closing probe submits.
pub(super) const PROBE: &str = "probe";

/// One input the editor submitted.
#[derive(Clone, Debug)]
pub(super) struct Submitted {
    /// The words, unique within the sequence, that identify the input wherever it rests.
    pub(super) text: String,
    pub(super) intent: InputIntent,
    /// Whether Remove or Stop discarded the waiting input.
    pub(super) removed: bool,
    /// The request that carried the submission.
    pub(super) request: u64,
}

/// What the user did, which the invariant checks compare the owner's state against.
#[derive(Clone, Debug, Default)]
pub(super) struct Editor {
    pub(super) inputs: Vec<Submitted>,
    pub(super) stop_count: usize,
    pub(super) restart_count: usize,
}

/// One queue entry as the editor's status split lists it.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct QueueEntry {
    pub(super) id: String,
    pub(super) revision: u64,
    pub(super) text: String,
    pub(super) intent: InputIntent,
    pub(super) delivery: InputDelivery,
    pub(super) error: Option<String>,
    pub(super) returned_by_stop: bool,
}

impl QueueEntry {
    /// Report whether the entry is the copy a Stop queued for a prompt of unknown delivery.
    pub(super) fn is_resend(&self) -> bool {
        self.id.starts_with("resend:")
    }

    /// Report whether the entry waits in the queue rather than with a delivery in flight.
    pub(super) fn waits(&self) -> bool {
        matches!(self.delivery, InputDelivery::Queued | InputDelivery::Failed)
    }
}

/// One transcript exchange.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct ExchangeView {
    pub(super) id: String,
    pub(super) state: ExchangeState,
    pub(super) prompt: String,
    /// Words of every input row in the exchange, such as accepted steering.
    pub(super) inputs: Vec<String>,
    pub(super) unconfirmed_steers: Vec<String>,
    pub(super) has_output: bool,
}

impl ExchangeView {
    /// Report whether the exchange shows `text` as its prompt or as one of its input rows.
    pub(super) fn holds(&self, text: &str) -> bool {
        self.prompt == text || self.inputs.iter().any(|input| input == text)
    }

    pub(super) fn finished(&self) -> bool {
        !matches!(
            self.state,
            ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing
        )
    }
}

/// How the host answered one request.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) enum Answer {
    Succeeded,
    /// The host refused the request with this reason.
    Refused(String),
}

/// One request the editor sent.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(super) struct RequestView {
    pub(super) id: u64,
    pub(super) action: Action,
    pub(super) answer: Option<Answer>,
}

/// Everything the checks read after one action settled.
#[derive(Clone, Debug)]
pub(super) struct World {
    pub(super) queue: Vec<QueueEntry>,
    pub(super) suspended: bool,
    control_revision: u64,
    control_operation_id: Option<String>,
    pub(super) exchanges: Vec<ExchangeView>,
    pub(super) phase: ActivityPhase,
    pub(super) unavailable_reason: Option<String>,
    foreground_id: Option<uuid::Uuid>,
    last_foreground_id: Option<uuid::Uuid>,
    pub(super) log: DeliveryLog,
    pub(super) requests: Vec<RequestView>,
    /// Texts of the error events the host published.
    pub(super) errors: Vec<String>,
    /// Whether the owner still changed when the settle bound ran out.
    pub(super) unsettled: bool,
}

impl World {
    /// Describe the state without identities that differ between equal runs.
    pub(super) fn fingerprint(&self) -> String {
        let queue: Vec<_> = self
            .queue
            .iter()
            .map(|entry| {
                (
                    &entry.text,
                    &entry.intent,
                    entry.delivery,
                    entry.is_resend(),
                    entry.revision,
                )
            })
            .collect();
        let exchanges: Vec<_> = self
            .exchanges
            .iter()
            .map(|exchange| {
                (
                    &exchange.prompt,
                    exchange.state,
                    &exchange.inputs,
                    exchange.has_output,
                )
            })
            .collect();
        format!(
            "{queue:?} {} {} {exchanges:?} {:?} {:?} {} {:?} {:?} {:?}",
            self.suspended,
            self.control_revision,
            self.phase,
            self.unavailable_reason,
            self.foreground_id.is_some(),
            self.log,
            self.requests,
            self.errors,
        )
    }

    /// Describe the durable state an idle interrupt must leave unchanged.
    pub(super) fn durable(&self) -> String {
        format!(
            "queue {:?} suspended {} exchanges {:?}",
            self.queue, self.suspended, self.exchanges
        )
    }

    /// Summarize the state for a violation report.
    pub(super) fn summary(&self) -> String {
        let queue: Vec<_> = self
            .queue
            .iter()
            .map(|entry| {
                format!(
                    "{}[{:?} {:?}{}]",
                    entry.text,
                    entry.intent,
                    entry.delivery,
                    if entry.is_resend() { " resend" } else { "" }
                )
            })
            .collect();
        let exchanges: Vec<_> = self
            .exchanges
            .iter()
            .map(|exchange| {
                format!(
                    "{}{:?}[{:?}{}]",
                    exchange.prompt,
                    exchange.inputs,
                    exchange.state,
                    if exchange.has_output { " output" } else { "" }
                )
            })
            .collect();
        let deliveries: Vec<_> = self
            .log
            .deliveries
            .iter()
            .map(|delivery| {
                format!(
                    "{}[{}{:?}{}]",
                    delivery.text,
                    if delivery.steering { "steer " } else { "" },
                    delivery.reached,
                    if delivery.live { " live" } else { "" }
                )
            })
            .collect();
        let unanswered: Vec<_> = self
            .requests
            .iter()
            .filter(|request| request.answer.is_none())
            .map(|request| request.action)
            .collect();
        format!(
            "queue{} {queue:?}; transcript {exchanges:?}; owner {:?}{}; provider saw \
             {deliveries:?}; unanswered {unanswered:?}; errors {:?}",
            if self.suspended { " (paused)" } else { "" },
            self.phase,
            self.unavailable_reason
                .as_ref()
                .map(|reason| format!(" ({reason})"))
                .unwrap_or_default(),
            self.errors,
        )
    }
}

/// What one sequence did and found.
pub(super) struct Outcome {
    /// Broken rules, each with the index of the action it followed or `None` for the probe.
    pub(super) violations: Vec<(Option<usize>, Violation)>,
    /// Actions enabled after the last action, in exploration order.
    pub(super) enabled: Vec<Action>,
    /// Whether the last action changed nothing observable.
    pub(super) stuttered: bool,
    /// The first action that was not enabled when its turn came.
    pub(super) disabled_step: Option<usize>,
    /// Wall-clock cost of setup, actions, probe, and teardown.
    pub(super) timing: [Duration; 4],
}

impl Outcome {
    /// Report whether extensions of this sequence add nothing to the exploration.
    pub(super) fn blocks_extension(&self) -> bool {
        self.stuttered
            || self.disabled_step.is_some()
            || self.violations.iter().any(|(step, _)| step.is_some())
    }
}

/// One host generation: the owner, its provider bridge, and the editor's connection to it.
struct Host {
    controller: Arc<SessionController>,
    provider: Arc<crate::provider::Provider>,
    sink: MessageSender,
    frames: Arc<std::sync::Mutex<Vec<Value>>>,
    reader: tokio::task::JoinHandle<()>,
}

impl Host {
    /// Start an owner for a new session, or reopen `session` from storage.
    async fn start(
        root: &std::path::Path,
        session: Option<&str>,
        script: &Arc<ScriptedProvider>,
    ) -> Result<Self> {
        let mut initialize = json!({
            "workspace":root,
            "data_root":root.join("data"),
            "client_id":"stop-exploration",
            "provider":{"kind":"mock","command":[]},
        });
        if let Some(session) = session {
            initialize["session_id"] = json!(session);
        }
        let mut broker = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            serde_json::from_value(initialize)?,
        )?;
        let provider = crate::provider::test_support::host_fixture_provider(
            &broker.data_root,
            broker.permission_coordinator(),
            broker.trace.clone(),
            script.native()?,
        );
        broker.set_provider_for_test(provider.clone());
        let controller = SessionController::new(broker).await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let frames = Arc::new(std::sync::Mutex::new(Vec::new()));
        let received = frames.clone();
        let reader = tokio::spawn(async move {
            while let Ok(Some(frame)) = output.recv().await {
                if let Ok(frame) = serde_json::from_slice::<Value>(frame.bytes()) {
                    received
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .push(frame);
                }
            }
        });
        controller.start_provider(&sink).await;
        controller.attach_input(&sink).await?;
        Ok(Self {
            controller,
            provider,
            sink,
            frames,
            reader,
        })
    }

    /// Stop the owner and its provider as an editor exit does.
    async fn stop(&self) -> Result<()> {
        self.controller
            .input_stopping
            .store(true, Ordering::Release);
        self.controller.coordinator.submissions.changed.notify_one();
        self.controller.finish_exchange_owner().await?;
        self.provider.shutdown().await?;
        self.controller.finish_session_events().await
    }
}

/// One sequence in progress.
pub(super) struct Run {
    script: Arc<ScriptedProvider>,
    host: Host,
    session: String,
    editor: Editor,
    requests: Vec<(u64, Action)>,
    /// Requests whose transport ended without a response frame, with the reason.
    transport: Arc<std::sync::Mutex<BTreeMap<u64, String>>>,
    tasks: Vec<tokio::task::JoinHandle<()>>,
    next_request: u64,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    root: tempfile::TempDir,
}

impl Run {
    /// Run one sequence from a fresh session, then the closing probe, and report what broke.
    pub(super) async fn execute(sequence: &[Action]) -> Result<Outcome> {
        let started = std::time::Instant::now();
        let mut run = Self::start().await?;
        let setup = started.elapsed();
        let started = std::time::Instant::now();
        let mut world = run.settle().await?;
        let mut violations = Vec::new();
        let mut stuttered = false;
        let mut disabled_step = None;
        let mut last = None;
        for (step, action) in sequence.iter().enumerate() {
            if !run.enabled(&world, last).contains(action) {
                disabled_step = Some(step);
                break;
            }
            let before = world;
            run.apply(*action, &before, None).await?;
            world = run.settle().await?;
            stuttered = before.fingerprint() == world.fingerprint();
            violations.extend(
                invariants::after_action(&run.editor, *action, &before, &world)
                    .into_iter()
                    .map(|violation| (Some(step), violation)),
            );
            last = Some(*action);
        }
        let enabled = run.enabled(&world, last);
        let actions = started.elapsed();
        let started = std::time::Instant::now();
        if disabled_step.is_none() && !violations.iter().any(|(step, _)| step.is_some()) {
            violations.extend(
                run.probe(world)
                    .await?
                    .into_iter()
                    .map(|violation| (None, violation)),
            );
        }
        let probe = started.elapsed();
        let started = std::time::Instant::now();
        if let Some(violation) = run.finish().await {
            violations.push((None, violation));
        }
        Ok(Outcome {
            violations,
            enabled,
            stuttered,
            disabled_step,
            timing: [setup, actions, probe, started.elapsed()],
        })
    }

    async fn start() -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let script = ScriptedProvider::new();
        let host = Host::start(root.path(), None, &script).await?;
        let session = host.controller.observer.session_id().to_owned();
        Ok(Self {
            script,
            host,
            session,
            editor: Editor::default(),
            requests: Vec::new(),
            transport: Arc::default(),
            tasks: Vec::new(),
            next_request: 1,
            root,
        })
    }

    /// List the actions the sequence may take next, in exploration order.
    fn enabled(&self, world: &World, last: Option<Action>) -> Vec<Action> {
        let live = world.log.live_turn();
        Action::ALL
            .into_iter()
            .filter(|action| {
                // Two provider moves in a row equal the second alone, which jumps there.
                if action.moves_provider() && last.is_some_and(Action::moves_provider) {
                    return false;
                }
                match action {
                    Action::Send | Action::Queue => self.editor.inputs.len() < INPUT_LIMIT,
                    Action::Stop => self.editor.stop_count < STOP_LIMIT,
                    Action::Resume => world.suspended,
                    Action::Retry => world
                        .queue
                        .iter()
                        .any(|entry| entry.delivery == InputDelivery::Failed),
                    Action::Remove => world.queue.iter().any(QueueEntry::waits),
                    Action::Dispatch => live.is_some_and(|turn| turn.reached < Stage::Sending),
                    Action::Accept => live.is_some_and(|turn| turn.reached < Stage::Accepted),
                    Action::Output => live.is_some_and(|turn| turn.reached < Stage::Output),
                    Action::Finish => live.is_some(),
                    Action::Advance => last != Some(Action::Advance),
                    // Disabled: `Run::restart` reopens the session while the stopped owner still
                    // holds its lease, so the reopen fails with "session is controlled by another
                    // Neovim instance". The stopped `Host` must be dropped, and every task that
                    // holds its controller joined, before `Host::start` runs again.
                    Action::Restart => false,
                }
            })
            .collect()
    }

    /// Apply one action as the editor, the provider, or the clock performs it.
    ///
    /// `text` names the input a submission carries; sequences name theirs by position.
    async fn apply(&mut self, action: Action, world: &World, text: Option<&str>) -> Result<()> {
        match action {
            Action::Send | Action::Queue => {
                let intent = if action == Action::Send {
                    InputIntent::Auto
                } else {
                    InputIntent::Queue
                };
                let text = text.map(str::to_owned).unwrap_or_else(|| {
                    format!(
                        "{}-{}",
                        if intent == InputIntent::Auto {
                            "sent"
                        } else {
                            "queued"
                        },
                        self.editor.inputs.len() + 1
                    )
                });
                let request = self.input(
                    action,
                    world,
                    json!({"kind":"submit","message":{
                        "id":format!("input-{text}"),"text":text,"intent":intent,"attachments":[],
                    }}),
                );
                self.editor.inputs.push(Submitted {
                    text,
                    intent,
                    removed: false,
                    request,
                });
            }
            Action::Stop => {
                self.editor.stop_count += 1;
                for input in &mut self.editor.inputs {
                    if world.queue.iter().any(|entry| {
                        entry.text == input.text
                            && entry.intent == InputIntent::Queue
                            && entry.delivery == InputDelivery::Queued
                    }) {
                        input.removed = true;
                    }
                }
                let id = self.request_id(action);
                // The editor names the foreground it shows, or reports that it shows none.
                let mut params = json!({
                    "operation_id":format!("stop-{id}"),
                    "restore_prompt_if_no_output":true,
                    "runtime_epoch":self.host.controller.observer.runtime_epoch(),
                    "last_foreground_id":world.last_foreground_id,
                });
                let submitting = !world.suspended
                    && world.queue.iter().any(|entry| {
                        entry.intent == InputIntent::Auto
                            && matches!(
                                entry.delivery,
                                InputDelivery::Queued | InputDelivery::Delivering
                            )
                    });
                if let Some(foreground) = world.foreground_id {
                    params["foreground_id"] = json!(foreground);
                } else if !submitting && world.phase != ActivityPhase::Working {
                    params["foreground_id"] = Value::Null;
                }
                let controller = self.host.controller.clone();
                let sink = self.host.sink.clone();
                let transport = self.transport.clone();
                self.tasks.push(tokio::spawn(async move {
                    let request = Request {
                        id,
                        method: "session.active.turn.cancel".into(),
                        params,
                    };
                    if let Err(error) = cancellation::apply(&controller, &request, &sink).await {
                        transport
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)
                            .insert(id, format!("{error:#}"));
                    }
                }));
            }
            Action::Resume => {
                self.input(action, world, json!({"kind":"resume"}));
            }
            Action::Retry => {
                let entry = world
                    .queue
                    .iter()
                    .find(|entry| entry.delivery == InputDelivery::Failed)
                    .context("retry needs a failed entry")?;
                self.input(
                    action,
                    world,
                    json!({"kind":"retry","id":entry.id,"revision":entry.revision}),
                );
            }
            Action::Remove => {
                let entry = world
                    .queue
                    .iter()
                    .find(|entry| entry.waits())
                    .context("remove needs a waiting entry")?;
                self.input(
                    action,
                    world,
                    json!({"kind":"remove","id":entry.id,"revision":entry.revision}),
                );
                for input in &mut self.editor.inputs {
                    if input.text == entry.text {
                        input.removed = true;
                    }
                }
            }
            Action::Dispatch => self.script.advance(Stage::Sending),
            Action::Accept => self.script.advance(Stage::Accepted),
            Action::Output => self.script.advance(Stage::Output),
            Action::Finish => self.script.advance(Stage::Finished),
            Action::Advance => tokio::time::sleep(ADVANCE).await,
            Action::Restart => {
                self.editor.restart_count += 1;
                self.restart().await?;
            }
        }
        Ok(())
    }

    fn request_id(&mut self, action: Action) -> u64 {
        let id = self.next_request;
        self.next_request += 1;
        self.requests.push((id, action));
        id
    }

    /// Send one `session.active.input.apply` under the queue control the editor has seen.
    fn input(&mut self, action: Action, world: &World, input_action: Value) -> u64 {
        let id = self.request_id(action);
        let params = json!({
            "id":format!("operation-{id}"),
            "control_revision":world.control_revision,
            "after_control":world.control_operation_id,
            "action":input_action,
        });
        let controller = self.host.controller.clone();
        let sink = self.host.sink.clone();
        let transport = self.transport.clone();
        self.tasks.push(tokio::spawn(async move {
            let request = Request {
                id,
                method: "session.active.input.apply".into(),
                params,
            };
            let sent = controller
                .input_request(
                    request,
                    crate::protocol::RuntimeMethod::SessionInputApply,
                    &sink,
                )
                .await;
            if let Err(error) = sent {
                transport
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .insert(id, format!("{error:#}"));
            }
        }));
        id
    }

    /// Stop the host as an editor exit does and reopen the session from storage.
    async fn restart(&mut self) -> Result<()> {
        self.disconnect().await;
        if tokio::time::timeout(STOP_BOUND, self.host.stop())
            .await
            .is_err()
        {
            // The exiting host process takes its provider with it.
            self.script.release();
            tokio::time::timeout(STOP_BOUND, self.host.stop())
                .await
                .context("the host never stopped for its restart")??;
        }
        self.host.reader.abort();
        let host = Host::start(self.root.path(), Some(&self.session), &self.script).await?;
        self.host = host;
        Ok(())
    }

    /// End the editor's requests, which an exiting editor never hears answered.
    async fn disconnect(&mut self) {
        for task in self.tasks.drain(..) {
            task.abort();
            let _ = task.await;
        }
    }

    /// Let the owner run until nothing changes at the current instant, then observe it.
    async fn settle(&mut self) -> Result<World> {
        let mut world = self.observe()?;
        for _ in 0..SETTLE_ROUNDS {
            tokio::time::sleep(Duration::from_millis(1)).await;
            let next = self.observe()?;
            if next.fingerprint() == world.fingerprint() {
                return Ok(next);
            }
            world = next;
        }
        world.unsettled = true;
        Ok(world)
    }

    fn observe(&self) -> Result<World> {
        let controller = &self.host.controller;
        let input = controller.coordinator.submissions.snapshot()?;
        let exchanges = crate::storage::HistoryReader::current(&controller.data_root)?
            .list_exchange(&self.session)?;
        let activity = controller
            .observer
            .activity
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        let frames = self
            .host
            .frames
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let transport = self
            .transport
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let requests = self
            .requests
            .iter()
            .map(|(id, action)| {
                let answer = frames
                    .iter()
                    .find(|frame| frame["id"] == *id && frame.get("event").is_none())
                    .map(|frame| match frame.get("error") {
                        Some(error) if !error.is_null() => Answer::Refused(error.to_string()),
                        _ => Answer::Succeeded,
                    })
                    .or_else(|| transport.get(id).cloned().map(Answer::Refused));
                RequestView {
                    id: *id,
                    action: *action,
                    answer,
                }
            })
            .collect();
        let errors = frames
            .iter()
            .filter(|frame| {
                frame["event"] == "provider_event" && frame["payload"]["kind"] == "error"
            })
            .map(|frame| {
                frame["payload"]["text"]
                    .as_str()
                    .unwrap_or_default()
                    .to_owned()
            })
            .collect();
        Ok(World {
            queue: input
                .messages
                .iter()
                .map(|message| QueueEntry {
                    id: message.id.clone(),
                    revision: message.revision,
                    text: message.text.clone(),
                    intent: message.intent.clone(),
                    delivery: message.delivery(),
                    error: message.error().map(str::to_owned),
                    returned_by_stop: message.is_stop_return(),
                })
                .collect(),
            suspended: input.suspended,
            control_revision: input.control_revision,
            control_operation_id: input.control_operation_id,
            exchanges: exchanges
                .iter()
                .map(|exchange| ExchangeView {
                    id: exchange.id.clone(),
                    state: exchange.state(),
                    prompt: exchange.prompt.clone(),
                    inputs: exchange
                        .node_list
                        .iter()
                        .filter_map(|node| match node {
                            ExchangeNode::ExchangeInput { prompt } => Some(prompt.text.clone()),
                            _ => None,
                        })
                        .collect(),
                    unconfirmed_steers: exchange
                        .input_nodes()
                        .filter(|prompt| {
                            prompt.consumption == crate::exchange::InputConsumption::Unconfirmed
                        })
                        .map(|prompt| prompt.text.clone())
                        .collect(),
                    has_output: exchange
                        .turn
                        .iter()
                        .flat_map(|turn| turn.messages())
                        .next()
                        .is_some(),
                })
                .collect(),
            phase: activity.phase,
            unavailable_reason: activity.unavailable_reason,
            foreground_id: activity.foreground_id,
            last_foreground_id: activity.last_foreground_id,
            log: self.script.log(),
            requests,
            errors,
            unsettled: false,
        })
    }

    /// Release the provider, pass every deadline, and require that a new prompt runs.
    async fn probe(&mut self, world: World) -> Result<Vec<Violation>> {
        self.script.release();
        self.apply(Action::Advance, &world, None).await?;
        let rested = self.settle().await?;
        let mut violations = invariants::at_rest(&self.editor, &rested);
        if rested.phase == ActivityPhase::Unavailable {
            return Ok(violations);
        }
        self.apply(Action::Send, &rested, Some(PROBE)).await?;
        self.settle().await?;
        self.apply(Action::Advance, &rested, None).await?;
        let closed = self.settle().await?;
        violations.extend(invariants::after_probe(&self.editor, &closed));
        Ok(violations)
    }

    /// Stop the host and report a stop that never finished.
    async fn finish(mut self) -> Option<Violation> {
        self.script.release();
        self.disconnect().await;
        let stopped = tokio::time::timeout(STOP_BOUND, self.host.stop()).await;
        self.host.reader.abort();
        match stopped {
            Ok(Ok(())) => None,
            Ok(Err(error)) => Some(Violation {
                guarantee: "G7",
                rule: "host-stop-failed",
                detail: format!("stopping the host after the sequence failed: {error:#}"),
            }),
            Err(_) => Some(Violation {
                guarantee: "G7",
                rule: "host-stop-hung",
                detail: "the host did not stop within its bound after the sequence".into(),
            }),
        }
    }
}
