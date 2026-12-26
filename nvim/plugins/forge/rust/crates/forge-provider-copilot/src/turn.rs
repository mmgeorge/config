mod send;
use forge_provider_runtime::running_operation;
use send::PendingSend;
pub(super) use send::TurnReaderGuard;

use crate::failure::Result;
use copilot_sdk::SessionEvent;
use forge_provider_api::{InvocationScope, ProviderError};
use forge_provider_runtime::error::LockUnpoisoned;
use std::collections::{HashMap, HashSet};
use std::sync::Mutex;
use tokio::sync::Notify;

/// Describe the terminal state established by a native idle event.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum IdleOutcome {
    Completed,
    Aborted,
}

impl IdleOutcome {
    /// Permit an unfinished native root only after interruption established its terminal idle.
    fn interrupted(self) -> bool {
        matches!(self, Self::Aborted)
    }
}

#[derive(Clone, Eq, PartialEq)]
struct NativeRootTurnId(String);

#[derive(Clone)]
enum RootTurnPhase {
    Running,
    Finished { event_id: String },
}

#[derive(Clone)]
struct RootTurnEvidence {
    native_id: NativeRootTurnId,
    start_event: String,
    phase: RootTurnPhase,
}

struct ConsumedInput {
    native_turn: NativeRootTurnId,
    placement: InputPlacement,
}

enum InputPlacement {
    AwaitingStart,
    ExistingTurn { start_event: String },
    FollowingStart { start_event: String },
}

struct IdleEvidence {
    event_id: String,
    completed_at_ms: i64,
    outcome: IdleOutcome,
    root_turns: Vec<RootTurnEvidence>,
    /// Accepted inputs that Copilot still queued when the root abort arrived.
    ///
    /// Copilot delivers a queued message only at its next turn boundary, and an abort discards
    /// the queue without a `user.message`, so these inputs end interrupted without a turn.
    discarded_inputs: HashSet<String>,
}

/// Coordinates prompt admission, interruption, and rewind identity for one thread's current invocation.
#[derive(Default)]
pub(crate) struct TurnLedger {
    state: Mutex<CopilotTurnState>,
    sends_changed: Notify,
}

impl TurnLedger {
    /// Clear retained native history before configuring a binding.
    pub(crate) fn reset(&self) -> Result<()> {
        self.reset_to(TurnSlot::Idle)
    }

    /// Attach the native invocation before submitting its prompt.
    pub(crate) fn activate(
        self: &std::sync::Arc<Self>,
        scope: InvocationScope,
    ) -> Result<TurnReaderGuard> {
        self.reset_to(TurnSlot::Active(scope))?;
        Ok(TurnReaderGuard { turn: self.clone() })
    }

    fn reset_to(&self, slot: TurnSlot) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        crate::failure::ensure!(
            !matches!(state.slot, TurnSlot::Active(_)) && state.pending_sends == 0,
            "Copilot turn or send is already active"
        );
        *state = CopilotTurnState {
            slot,
            ..Default::default()
        };
        Ok(())
    }

    pub(crate) fn is_active(&self) -> bool {
        matches!(
            self.state.lock().expect("Copilot turn lock poisoned").slot,
            TurnSlot::Active(_)
        )
    }

    /// Wait for the native prompt owner to release execution, independently of callback collection.
    pub(crate) async fn wait_inactive(&self) {
        loop {
            let changed = self.sends_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if !self.is_active() {
                return;
            }
            changed.await;
        }
    }

    /// Track a steering send on the selected invocation through native acknowledgement.
    pub(crate) async fn send_steer(
        &self,
        scope: &InvocationScope,
        submission: forge_provider_api::SubmissionId,
        send: impl Future<Output = Result<(String, String)>>,
    ) -> Result<()> {
        let pending = PendingSend::admit(self, submission, Some(scope))?;
        let reply = send.await;
        pending.finish(reply.map(|(message_id, prompt)| (message_id, Some(prompt))))
    }

    /// Poll the SDK writer once while holding the same lock as Stop.
    pub(super) fn send_to_writer<T>(
        &self,
        write: impl FnOnce() -> T,
    ) -> std::result::Result<T, ProviderError> {
        let state = self.state.lock().map_err(|_| {
            ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Runtime,
            )
        })?;
        if state.cancelled || state.terminal_event.is_some() || state.slot.scope().is_none() {
            return Err(ProviderError::InputNotConsumed(None));
        }
        running_operation::start_mutation()?;
        Ok(write())
    }

    /// Freeze terminal idle and its first SDK receipt time before any acknowledgement wait.
    pub(crate) fn record_idle(
        &self,
        event: &SessionEvent,
        outcome: IdleOutcome,
        completed_at_ms: i64,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        crate::failure::ensure!(
            event.agent_id.is_none()
                && matches!(event.event_type.as_str(), "assistant.idle" | "session.idle")
                && state.live_events.contains(&event.id),
            "Copilot terminal idle is missing from the live root stream"
        );
        if let Some(previous) = state.idle_outcomes.get(&event.id) {
            crate::failure::ensure!(
                *previous == outcome,
                "Copilot idle replay conflicts with its native outcome"
            );
            return Ok(());
        }
        state.idle_outcomes.insert(event.id.clone(), outcome);
        record_terminal(&mut state, &event.id, completed_at_ms, outcome);
        drop(state);
        self.sends_changed.notify_waiters();
        Ok(())
    }

    /// Settle an interrupted execution on its root abort when Copilot discarded queued input.
    ///
    /// Copilot queues a sent message until its next turn boundary, for example a steer during a
    /// model call or input sent while an MCP load is in flight. An abort discards that
    /// queue and reports no `user.message` for it, and whether an idle follows is not part of the
    /// native contract. Once every send has settled and no root turn is still running after the
    /// abort, the abort is terminal evidence: each accepted input that never reached a turn ends
    /// interrupted. Returns whether this event established that terminal state.
    pub(crate) fn settle_on_abort(
        &self,
        event: &SessionEvent,
        completed_at_ms: i64,
    ) -> Result<bool> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        let settles = event.agent_id.is_none()
            && state.live_events.contains(&event.id)
            && state.abort_event.is_some()
            && state.terminal_event.is_none()
            && state.pending_sends == 0
            && state.send_failure.is_none()
            && state
                .root_turns
                .iter()
                .all(|root| matches!(root.phase, RootTurnPhase::Finished { .. }))
            && state
                .accepted_inputs
                .iter()
                .any(|message| !state.consumed_inputs.contains(message))
            && state
                .accepted_inputs
                .iter()
                .filter(|message| state.consumed_inputs.contains(*message))
                .all(|message| {
                    state
                        .input_turns
                        .get(message)
                        .and_then(|input| input_root(&state.root_turns, input))
                        .is_some()
                });
        if !settles {
            return Ok(false);
        }
        record_terminal(&mut state, &event.id, completed_at_ms, IdleOutcome::Aborted);
        drop(state);
        self.sends_changed.notify_waiters();
        Ok(true)
    }

    /// Retain a host-checked input attempt before its native send can be admitted.
    pub(crate) fn register_input(
        &self,
        scope: &forge_provider_api::InvocationScope,
        input: forge_provider_api::CoveredInput,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        let TurnSlot::Active(active_scope) = &state.slot else {
            crate::failure::bail!("Copilot input has no active turn");
        };
        crate::failure::ensure!(
            state.terminal_event.is_none() && active_scope == scope,
            "Copilot input has a different or closed invocation"
        );
        if let Some(attempt) = state.input_attempts.get(input.submission_id()) {
            crate::failure::ensure!(
                attempt == input.attempt_id(),
                "Copilot input attempt conflicts with retained authority"
            );
        } else {
            state
                .input_attempts
                .insert(input.submission_id().clone(), input.attempt_id().clone());
        }
        Ok(())
    }

    /// Create the turn's result from its terminal native idle and the inputs that idle covers.
    pub(crate) fn turn_result(
        &self,
        checkpoint: Option<String>,
    ) -> Result<forge_provider_api::TurnResult> {
        use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
        let protocol_failure = || {
            ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Protocol,
            )
        };
        let state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        let idle = state.terminal_event.as_ref().ok_or_else(|| {
            crate::CopilotError::Rejected("Copilot terminal outcome is absent".into())
        })?;
        let outcome = match idle.outcome {
            IdleOutcome::Completed => TurnOutcome::Completed {
                stop_reason: TurnEndReason::Normal,
            },
            IdleOutcome::Aborted => TurnOutcome::Interrupted,
        };
        let mut inputs = Vec::new();
        for submission in terminal_coverage(&state)? {
            let attempt = state.input_attempts.get(&submission).ok_or_else(|| {
                crate::CopilotError::Rejected(
                    "Copilot terminal input lacks its registered attempt".into(),
                )
            })?;
            inputs.push(forge_provider_api::CoveredInput::new(
                submission,
                attempt.clone(),
            ));
        }
        let checkpoint = checkpoint
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|error| protocol_failure().with_source(error))?;
        forge_provider_api::TurnResult::new(
            outcome,
            idle.completed_at_ms,
            None,
            inputs,
            Vec::new(),
            checkpoint,
        )
        .map_err(|error| protocol_failure().with_source(error).into())
    }

    /// Wait until native idle covers all sends admitted before its write fence.
    pub(crate) async fn idle_settled(&self) -> Result<()> {
        loop {
            let changed = self.sends_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self.state.lock().map_err(|_| {
                    crate::CopilotError::Rejected("Copilot turn lock poisoned".into())
                })?;
                if let Some(failure) = &state.send_failure {
                    return Err(failure.clone().into());
                }
                if terminal_coverage(&state).is_ok() {
                    return Ok(());
                }
            }
            changed.await;
        }
    }

    /// Resolve the host submission whose accepted native message this user event consumes.
    pub(crate) fn accepted_submission(
        &self,
        message_id: &str,
    ) -> Result<Option<forge_provider_api::lifecycle::SubmissionId>> {
        Ok(self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?
            .accepted_submissions
            .get(message_id)
            .cloned())
    }

    /// Get the positively correlated terminal idle after its delivery coverage settles.
    pub(crate) fn terminal_outcome(&self) -> Result<IdleOutcome> {
        self.state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?
            .terminal_event
            .as_ref()
            .map(|idle| idle.outcome)
            .ok_or_else(|| {
                crate::CopilotError::Rejected("Copilot terminal outcome is absent".into())
            })
    }

    /// Revoke handoff only if this operation still owns the exact retained native invocation.
    pub(crate) fn request_stop_for(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        if state.slot.scope() == Some(scope) {
            state.cancelled = true;
        }
        Ok(())
    }

    /// Fence new sends immediately; retained execution owns collection.
    pub(crate) fn request_stop(&self) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        state.cancelled = true;
        Ok(())
    }

    /// Fence abort behind every native send admitted before stop closed new input.
    pub(crate) async fn finish_pending_sends(
        &self,
    ) -> std::result::Result<(), forge_provider_api::ProviderError> {
        loop {
            let changed = self.sends_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self.state.lock().map_err(|_| {
                    forge_provider_api::ProviderError::from(
                        forge_provider_api::ProviderOperationError::new(
                            forge_provider_api::ProviderOperation::TurnInterrupt,
                            forge_provider_api::ProviderErrorKind::Runtime,
                        ),
                    )
                })?;
                if state.pending_sends == 0 {
                    return state.send_failure.clone().map_or(Ok(()), Err);
                }
            }
            changed.await;
        }
    }

    /// Wait until Copilot starts the turn for an input it accepted, or until no such start can
    /// still arrive.
    ///
    /// Copilot acknowledges a sent message before it begins the turn for it. An abort in that
    /// moment reaches a session with no turn running: Copilot reports the abort and then runs the
    /// message anyway, after the caller recorded the input as discarded, so the
    /// late turn has no owner and fails the client generation. Stopping after the start instead
    /// interrupts a running turn. The wait ends once a root turn started, the invocation reached
    /// its terminal boundary, its caller left, or no accepted input awaits a turn.
    /// A send still in flight may yet be accepted, so it is waited for as well.
    pub(crate) async fn wait_native_start(&self) {
        loop {
            let changed = self.sends_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let Ok(state) = self.state.lock() else {
                    return;
                };
                let awaiting_start = matches!(state.slot, TurnSlot::Active(_))
                    && state.terminal_event.is_none()
                    && state.send_failure.is_none()
                    && state.root_turns.is_empty()
                    && (state.pending_sends != 0 || !state.accepted_inputs.is_empty());
                if !awaiting_start {
                    return;
                }
            }
            changed.await;
        }
    }

    /// Take unconsumed steering receipts after Stop fences and collects pending sends.
    pub(crate) fn queued_steers(&self) -> HashMap<String, Option<String>> {
        let mut state = self.state.lock_unpoisoned();
        std::mem::take(&mut state.steer_prompts)
            .into_iter()
            .map(|(id, prompt)| {
                let queued = !state.consumed_inputs.contains(&id);
                (id, queued.then_some(prompt))
            })
            .collect()
    }

    /// Wait for a steer that raced queue withdrawal to reach its own native turn.
    pub(crate) async fn wait_steer_start(&self, message: &str) {
        loop {
            let changed = self.sends_changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            {
                let state = self.state.lock_unpoisoned();
                if !matches!(state.slot, TurnSlot::Active(_))
                    || state
                        .input_turns
                        .get(message)
                        .and_then(|input| input_root(&state.root_turns, input))
                        .is_some()
                {
                    return;
                }
            }
            changed.await;
        }
    }

    /// Retain the actual first root user event rather than an SDK request or reminder identity.
    pub(crate) fn record_event(&self, event: &SessionEvent) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::CopilotError::Rejected("Copilot turn lock poisoned".into()))?;
        let identity: crate::transport::wire::Identity =
            crate::transport::wire::fields(&event.data);
        let envelope_root = event.agent_id.is_none() && identity.parent_tool_call_id.is_none();
        let lifecycle = matches!(
            event.event_type.as_str(),
            "assistant.turn_start" | "assistant.turn_end"
        );
        let child_lifecycle = lifecycle
            && event
                .parent_id
                .as_ref()
                .is_some_and(|parent| state.child_events.contains(parent));
        let root = envelope_root && !child_lifecycle;
        let native_turn = identity.turn_id.map(|id| NativeRootTurnId(id.to_owned()));

        // Validate immutable identities and ordered root lifecycle before mutation.
        if let Some(parent) = state.event_parents.get(&event.id) {
            crate::failure::ensure!(
                parent == &event.parent_id,
                "Copilot live event conflicts with retained ancestry"
            );
        }
        if state.live_events.contains(&event.id) {
            if root && event.event_type == "assistant.turn_start" {
                crate::failure::ensure!(
                    state
                        .root_turns
                        .iter()
                        .any(|turn| turn.start_event == event.id
                            && Some(&turn.native_id) == native_turn.as_ref()),
                    "Copilot replayed root start conflicts with its native identity"
                );
            }
            if root && event.event_type == "assistant.turn_end" {
                let identical = state.root_turns.iter().any(|turn| {
                    Some(&turn.native_id) == native_turn.as_ref()
                        && matches!(&turn.phase, RootTurnPhase::Finished { event_id } if event_id == &event.id)
                });
                crate::failure::ensure!(
                    identical,
                    "Copilot replayed root finish conflicts with its native identity"
                );
            }
            return Ok(());
        }
        if root && event.event_type == "assistant.turn_start" {
            crate::failure::ensure!(
                native_turn.is_some(),
                "Copilot root start lacks its native turn identity"
            );
            crate::failure::ensure!(
                state
                    .root_turns
                    .last()
                    .is_none_or(|turn| matches!(turn.phase, RootTurnPhase::Finished { .. })),
                "Copilot root starts overlap before native finish"
            );
        }
        if root && event.event_type == "assistant.turn_end" {
            crate::failure::ensure!(
                state
                    .root_turns
                    .last()
                    .is_some_and(|turn| Some(&turn.native_id) == native_turn.as_ref()
                        && matches!(turn.phase, RootTurnPhase::Running)),
                "Copilot root finish does not match its live start"
            );
        }
        state
            .event_parents
            .insert(event.id.clone(), event.parent_id.clone());
        state.live_events.insert(event.id.clone());
        if !envelope_root || child_lifecycle {
            state.child_events.insert(event.id.clone());
        }
        if root && event.event_type == "abort" && state.abort_event.is_none() {
            state.abort_event = Some(event.id.clone());
        }

        // Bind consumption to an already-running instance, or retain the input for its later start.
        // Root inputs may carry parentAgentTaskId; only envelope/causal child ownership excludes them.
        if root && event.event_type == "user.message" {
            if let Some(message_id) = identity.message_id {
                state.consumed_inputs.insert(message_id.to_owned());
                state
                    .input_events
                    .insert(message_id.to_owned(), event.id.clone());
                if let Some(native_turn) = native_turn.clone() {
                    let placement = state
                        .root_turns
                        .last()
                        .filter(|turn| {
                            turn.native_id == native_turn
                                && matches!(turn.phase, RootTurnPhase::Running)
                        })
                        .map_or(InputPlacement::AwaitingStart, |turn| {
                            InputPlacement::ExistingTurn {
                                start_event: turn.start_event.clone(),
                            }
                        });
                    state.input_turns.insert(
                        message_id.to_owned(),
                        ConsumedInput {
                            native_turn,
                            placement,
                        },
                    );
                }
            }
        }
        // Pair live starts and ends; hidden durable accounting records are not terminal authority.
        if root && event.event_type == "assistant.turn_start" {
            let native_id = native_turn.expect("root start identity validated before mutation");
            for input in state.input_turns.values_mut() {
                if input.native_turn == native_id
                    && matches!(input.placement, InputPlacement::AwaitingStart)
                {
                    input.placement = InputPlacement::FollowingStart {
                        start_event: event.id.clone(),
                    };
                }
            }
            state.root_turns.push(RootTurnEvidence {
                native_id,
                start_event: event.id.clone(),
                phase: RootTurnPhase::Running,
            });
        }
        if root && event.event_type == "assistant.turn_end" {
            state
                .root_turns
                .last_mut()
                .expect("root finish has a validated live start")
                .phase = RootTurnPhase::Finished {
                event_id: event.id.clone(),
            };
        }
        if root
            && matches!(
                event.event_type.as_str(),
                "assistant.turn_start" | "user.message"
            )
        {
            let CopilotTurnState {
                steer_prompts,
                input_turns,
                root_turns,
                ..
            } = &mut *state;
            steer_prompts.retain(|id, _| {
                input_turns
                    .get(id)
                    .and_then(|input| input_root(root_turns, input))
                    .is_none()
            });
        }
        drop(state);
        if root
            && matches!(
                event.event_type.as_str(),
                "assistant.turn_start" | "user.message"
            )
        {
            // A stop may be waiting for this start before it aborts.
            self.sends_changed.notify_waiters();
        }
        Ok(())
    }
}

/// Retain native send and history facts for one invocation.
#[derive(Default)]
struct CopilotTurnState {
    slot: TurnSlot,
    cancelled: bool,
    pending_sends: usize,
    accepted_inputs: HashSet<String>,
    steer_prompts: HashMap<String, String>,
    accepted_submissions: HashMap<String, forge_provider_api::lifecycle::SubmissionId>,
    input_attempts: HashMap<forge_provider_api::SubmissionId, forge_provider_api::SendAttemptId>,
    input_turns: HashMap<String, ConsumedInput>,
    input_events: HashMap<String, String>,
    root_turns: Vec<RootTurnEvidence>,
    terminal_event: Option<IdleEvidence>,
    idle_outcomes: HashMap<String, IdleOutcome>,
    live_events: HashSet<String>,
    child_events: HashSet<String>,
    event_parents: HashMap<String, Option<String>>,
    consumed_inputs: HashSet<String>,
    terminal_inputs: Option<HashSet<String>>,
    /// The live root `abort`, after which Copilot never delivers still-queued input.
    abort_event: Option<String>,
    send_failure: Option<ProviderError>,
}

/// Close admission and freeze one terminal boundary with the inputs it covers.
///
/// After a root abort, every accepted input that no `user.message` reported was discarded from
/// Copilot's queue; the boundary covers it as interrupted rather than waiting for a turn.
fn record_terminal(
    state: &mut CopilotTurnState,
    event_id: &str,
    completed_at_ms: i64,
    outcome: IdleOutcome,
) {
    let discarded_inputs = if outcome == IdleOutcome::Aborted && state.abort_event.is_some() {
        state
            .accepted_inputs
            .difference(&state.consumed_inputs)
            .cloned()
            .collect()
    } else {
        HashSet::new()
    };
    let mut covered = state.consumed_inputs.clone();
    covered.extend(discarded_inputs.iter().cloned());
    state.terminal_inputs = Some(covered);
    state.terminal_event = Some(IdleEvidence {
        event_id: event_id.to_owned(),
        completed_at_ms,
        outcome,
        root_turns: state.root_turns.clone(),
        discarded_inputs,
    });
}

#[derive(Default)]
enum TurnSlot {
    #[default]
    Idle,
    Active(InvocationScope),
    Retained(InvocationScope),
}

impl TurnSlot {
    fn scope(&self) -> Option<&InvocationScope> {
        match self {
            Self::Idle => None,
            Self::Active(scope) | Self::Retained(scope) => Some(scope),
        }
    }
}

/// Get the exact consumed instance without treating missing ancestry as unfinished native work.
fn input_root<'a>(
    turns: &'a [RootTurnEvidence],
    input: &ConsumedInput,
) -> Option<&'a RootTurnEvidence> {
    let start_event = match &input.placement {
        InputPlacement::ExistingTurn { start_event }
        | InputPlacement::FollowingStart { start_event } => start_event,
        InputPlacement::AwaitingStart => return None,
    };
    turns
        .iter()
        .find(|root| root.native_id == input.native_turn && &root.start_event == start_event)
}

/// Prove cancelled consumption without a start only along the exact input-to-idle ancestry.
fn cancelled_before_start(state: &CopilotTurnState, idle: &IdleEvidence, message: &str) -> bool {
    if idle.outcome != IdleOutcome::Aborted
        || state
            .input_turns
            .get(message)
            .and_then(|input| input_root(&idle.root_turns, input))
            .is_some()
    {
        return false;
    }
    let Some(input_event) = state.input_events.get(message) else {
        return false;
    };
    let mut cursor = Some(idle.event_id.as_str());
    let mut seen = HashSet::new();
    while let Some(event) = cursor {
        if event == input_event {
            return true;
        }
        if !seen.insert(event) {
            return false;
        }
        cursor = state.event_parents.get(event).and_then(Option::as_deref);
    }
    false
}

/// Get the submissions the terminal idle covers, or fail while any accepted input is unresolved.
fn terminal_coverage(state: &CopilotTurnState) -> Result<Vec<forge_provider_api::SubmissionId>> {
    let idle = state.terminal_event.as_ref().ok_or_else(|| {
        crate::CopilotError::Rejected("Copilot idle lacks a terminal event".into())
    })?;
    let covered = state
        .terminal_inputs
        .as_ref()
        .ok_or_else(|| crate::CopilotError::Rejected("Copilot idle lacks input coverage".into()))?;
    crate::failure::ensure!(
        state.pending_sends == 0
            && state.send_failure.is_none()
            && state.accepted_inputs.is_subset(covered),
        "Copilot terminal boundary has unresolved inputs"
    );
    crate::failure::ensure!(
        idle.outcome.interrupted()
            || idle
                .root_turns
                .iter()
                .all(|root| matches!(root.phase, RootTurnPhase::Finished { .. })),
        "Copilot completed idle precedes a live root turn finish"
    );
    let mut result = Vec::new();
    for (message, submission) in &state.accepted_submissions {
        let root = state
            .input_turns
            .get(message)
            .and_then(|input| input_root(&idle.root_turns, input));
        let proven = covered.contains(message)
            && (root.is_some_and(|root| match idle.outcome {
                IdleOutcome::Completed => matches!(root.phase, RootTurnPhase::Finished { .. }),
                IdleOutcome::Aborted => true,
            }) || cancelled_before_start(state, idle, message)
                || idle.discarded_inputs.contains(message));
        crate::failure::ensure!(
            proven,
            "Copilot idle {} does not cover the accepted input's completed turn",
            idle.event_id
        );
        result.push(submission.clone());
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scope() -> InvocationScope {
        InvocationScope::new(
            forge_provider_api::testing::root_thread("garden"),
            "seedbed",
        )
    }

    /// Register an input attempt on the active turn.
    fn input(
        turn: &TurnLedger,
        scope: &InvocationScope,
        name: &str,
    ) -> Result<forge_provider_api::CoveredInput> {
        let input = forge_provider_api::CoveredInput::new(
            name.try_into()?,
            forge_provider_api::SendAttemptId::new(format!("{name}-attempt")).unwrap(),
        );
        turn.register_input(scope, input.clone())?;
        Ok(input)
    }

    /// Create metadata-only native evidence without copying session prompts or tool payloads.
    fn live_event(
        id: &str,
        parent: Option<&str>,
        kind: &str,
        data: impl serde::Serialize,
    ) -> Result<SessionEvent> {
        Ok(crate::test_peer::event(
            id,
            parent,
            None,
            kind,
            "2026-11-02T17:33:08Z",
            data,
        ))
    }

    /// Preserve host-to-native identity and require each completed turn in the idle chain.
    #[tokio::test]
    async fn terminal_outcome_covers_only_inputs_with_completed_turns() -> Result<()> {
        let turn = std::sync::Arc::new(TurnLedger::default());
        let scope = scope();
        let guard = turn.activate(scope.clone())?;
        let first = input(&turn, &scope, "first")?;
        let second = input(&turn, &scope, "second")?;
        guard
            .send_prompt(first.submission_id().clone(), async {
                Ok("native-first".into())
            })
            .await?;
        turn.send_steer(&scope, second.submission_id().clone(), async {
            Ok(("native-second".into(), String::new()))
        })
        .await?;
        let events = [
            live_event(
                "user-a",
                None,
                "user.message",
                crate::fixture::task_input("native-first", "a", "first-task"),
            )?,
            live_event(
                "start-a",
                Some("user-a"),
                "assistant.turn_start",
                crate::test_peer::turn("a"),
            )?,
            live_event(
                "end-a",
                Some("start-a"),
                "assistant.turn_end",
                crate::test_peer::turn("a"),
            )?,
            live_event(
                "user-b",
                Some("end-a"),
                "user.message",
                crate::fixture::task_input("native-second", "b", "second-task"),
            )?,
            live_event(
                "start-b",
                Some("user-b"),
                "assistant.turn_start",
                crate::test_peer::turn("b"),
            )?,
            live_event(
                "end-b",
                Some("start-b"),
                "assistant.turn_end",
                crate::test_peer::turn("b"),
            )?,
            live_event(
                "idle",
                Some("end-b"),
                "assistant.idle",
                crate::test_peer::Empty {},
            )?,
        ];
        for event in events {
            turn.record_event(&event)?;
            if event.id == "idle" {
                turn.record_idle(&event, IdleOutcome::Completed, 7)?;
            }
        }
        turn.idle_settled().await?;
        let result = turn.turn_result(None)?;
        assert_eq!(result.completed_at_ms(), 7);
        assert!(matches!(
            result.outcome(),
            forge_provider_api::turn::TurnOutcome::Completed { .. }
        ));
        let covered = result.covered_inputs();
        assert_eq!(covered.len(), 2);
        assert!(covered.contains(&first) && covered.contains(&second));
        Ok(())
    }

    /// A discarded steer lets the last root finish settle an abort even if no idle follows.
    #[tokio::test(start_paused = true)]
    async fn abort_covers_discarded_inputs_and_waits_for_the_running_root() -> Result<()> {
        for (queued, idle) in [(true, false), (true, true), (false, true)] {
            let turn = std::sync::Arc::new(TurnLedger::default());
            let scope = scope();
            let guard = turn.activate(scope.clone())?;
            let prompt = input(&turn, &scope, "prompt")?;
            let steer = input(&turn, &scope, "steer")?;
            guard
                .send_prompt(prompt.submission_id().clone(), async {
                    Ok("native-prompt".into())
                })
                .await?;
            if queued {
                turn.send_steer(&scope, steer.submission_id().clone(), async {
                    Ok(("native-steer".into(), String::new()))
                })
                .await?;
            }
            turn.record_event(&live_event(
                "user",
                None,
                "user.message",
                crate::test_peer::message("native-prompt", Some("0")),
            )?)?;
            turn.record_event(&live_event(
                "start",
                Some("user"),
                "assistant.turn_start",
                crate::test_peer::turn("0"),
            )?)?;
            let abort = live_event("abort", Some("start"), "abort", crate::fixture::abort())?;
            turn.record_event(&abort)?;
            assert!(!turn.settle_on_abort(&abort, 1)?);
            let end = live_event(
                "end",
                Some("abort"),
                "assistant.turn_end",
                crate::test_peer::turn("0"),
            )?;
            turn.record_event(&end)?;
            if idle {
                if !queued {
                    assert!(!turn.settle_on_abort(&end, 2)?);
                }
                let event = live_event(
                    "idle",
                    Some("end"),
                    "session.idle",
                    crate::fixture::aborted(),
                )?;
                turn.record_event(&event)?;
                turn.record_idle(&event, IdleOutcome::Aborted, 2)?;
            } else {
                assert!(turn.settle_on_abort(&end, 2)?);
            }
            turn.idle_settled().await?;
            let result = turn.turn_result(None)?;
            assert_eq!(result.completed_at_ms(), 2);
            assert_eq!(
                result.outcome(),
                forge_provider_api::turn::TurnOutcome::Interrupted
            );
            let covered = result.covered_inputs();
            assert_eq!(covered.len(), if queued { 2 } else { 1 });
            assert!(covered.contains(&prompt));
            assert_eq!(covered.contains(&steer), queued);
        }
        Ok(())
    }
}
