//! Track admitted input and native turn results per invocation.
use forge_provider_api::{
    CompletedTurn, InvocationScope, SendAttemptId, ThreadId, TurnId,
    lifecycle::{ExecutionError, LifecycleError, SubmissionId},
};
use forge_thread_identity::{ThreadIdentity, ThreadScope};
use std::collections::HashMap;

/// How the adapter call that sent an input ended, independently of the native turn result.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SendResult {
    Pending,
    Accepted,
    NotConsumed,
    Failed,
}
/// Identify why a turn cannot finish.
#[derive(Clone, Debug)]
pub enum SettlementStatus {
    Waiting,
    Ready,
    ProviderFailed(ExecutionError),
    InputFailed,
}
/// Track the provider invocations assigned to one thread.
pub struct InvocationLedger {
    thread: ThreadIdentity,
    invocations: HashMap<TurnId, InvocationState>,
}
struct InvocationState {
    scope: InvocationScope,
    submissions: HashMap<SubmissionId, InputState>,
    turn: NativeTurnState,
    provider_failure: Option<ExecutionError>,
}

impl InvocationState {
    fn active(&self) -> bool {
        matches!(self.turn, NativeTurnState::Running)
            || self
                .submissions
                .values()
                .any(|input| match input.send_result {
                    SendResult::Pending | SendResult::Failed => true,
                    SendResult::Accepted => {
                        !matches!(self.turn, NativeTurnState::NotStarted) && !input.covered
                    }
                    SendResult::NotConsumed => false,
                })
    }
}

/// Preserve the distinction between native lifecycle and an operation collected before native start.
enum NativeTurnState {
    /// Retain admission while the provider has yet to report a start.
    AwaitingStart,
    /// Retain confirmed native work until the provider returns its result.
    Running,
    /// Preserve the authoritative collected native outcome.
    Completed(CompletedTurn),
    /// Preserve confirmed operation cancellation without inventing a native turn.
    NotStarted,
}

struct InputState {
    attempt_id: SendAttemptId,
    send_result: SendResult,
    covered: bool,
}
impl InvocationLedger {
    /// Track invocations for a thread.
    pub fn new(thread: ThreadIdentity) -> Self {
        Self {
            thread,
            invocations: HashMap::new(),
        }
    }
    /// Register an input attempt before sending it to the provider.
    pub fn admit(
        &mut self,
        scope: InvocationScope,
        submission: SubmissionId,
        attempt_id: SendAttemptId,
    ) -> Result<(), LifecycleError> {
        if scope.thread() != self.thread {
            return Err(LifecycleError::OwnershipMismatch);
        }
        if let Some(state) = self.invocations.get(&scope.turn_id) {
            if state.scope != scope
                || matches!(
                    state.turn,
                    NativeTurnState::Completed(_) | NativeTurnState::NotStarted
                )
            {
                return Err(LifecycleError::OwnershipMismatch);
            }
            if state.submissions.contains_key(&submission) {
                return Err(LifecycleError::DuplicateSubmission(submission));
            }
        }
        let state = self
            .invocations
            .entry(scope.turn_id.clone())
            .or_insert_with(|| InvocationState {
                scope,
                submissions: HashMap::new(),
                turn: NativeTurnState::AwaitingStart,
                provider_failure: None,
            });
        state.submissions.insert(
            submission,
            InputState {
                attempt_id,
                send_result: SendResult::Pending,
                covered: false,
            },
        );
        Ok(())
    }
    /// Get the original scope while native work or input remains unresolved.
    pub fn active_scope(&self) -> Option<&InvocationScope> {
        self.invocations
            .values()
            .find(|state| state.active())
            .map(|state| &state.scope)
    }

    /// Check whether native work or input remains unresolved for this exact invocation.
    pub fn is_active(&self, scope: &InvocationScope) -> bool {
        self.invocations
            .get(&scope.turn_id)
            .is_some_and(|state| &state.scope == scope && state.active())
    }

    /// Recognize a tracked invocation after the turn ends.
    pub fn contains(&self, scope: &InvocationScope) -> bool {
        self.invocations
            .get(&scope.turn_id)
            .is_some_and(|state| &state.scope == scope)
    }
    /// Record the result only for the exact attempt admitted under this submission.
    pub fn record_send(
        &mut self,
        scope: &InvocationScope,
        submission: &SubmissionId,
        attempt_id: &SendAttemptId,
        send_result: SendResult,
    ) -> Result<(), LifecycleError> {
        let state = self.invocation_mut(scope)?;
        let input = state
            .submissions
            .get_mut(submission)
            .ok_or_else(|| LifecycleError::UnknownSubmission(submission.clone()))?;
        if input.attempt_id != *attempt_id {
            return Err(LifecycleError::SendConflict(submission.clone()));
        }
        if input.send_result != SendResult::Pending
            && input.send_result != send_result
            && !(input.send_result == SendResult::Failed && send_result == SendResult::Accepted)
        {
            return Err(LifecycleError::SendConflict(submission.clone()));
        }
        if send_result == SendResult::Accepted
            && matches!(state.turn, NativeTurnState::Completed(_))
            && !input.covered
        {
            return Err(LifecycleError::TerminalConflict);
        }
        input.send_result = send_result;
        Ok(())
    }

    /// Validate identity and the retained result before consumption or mutation.
    pub fn validate_turn(
        &self,
        scope: &InvocationScope,
        thread_id: &ThreadId,
        turn_id: &TurnId,
        completed: Option<&CompletedTurn>,
    ) -> Result<(), LifecycleError> {
        let state = self
            .invocations
            .get(&scope.turn_id)
            .filter(|state| &state.scope == scope)
            .ok_or(LifecycleError::OwnershipMismatch)?;
        if !scope.matches_turn(thread_id, turn_id) {
            return Err(LifecycleError::OwnershipMismatch);
        }
        if let Some(completed) = completed {
            match &state.turn {
                NativeTurnState::AwaitingStart | NativeTurnState::NotStarted => {
                    return Err(LifecycleError::UnknownExecution);
                }
                NativeTurnState::Completed(previous) if previous != completed => {
                    return Err(LifecycleError::TerminalConflict);
                }
                NativeTurnState::Running | NativeTurnState::Completed(_) => {}
            }
            if state.submissions.iter().any(|(id, input)| {
                input.send_result == SendResult::Accepted
                    && !completed
                        .result()
                        .covered_inputs()
                        .iter()
                        .any(|covered| covered.submission_id() == id)
            }) {
                return Err(LifecycleError::TerminalConflict);
            }
            for covered in completed.result().covered_inputs() {
                let input = state
                    .submissions
                    .get(covered.submission_id())
                    .ok_or_else(|| {
                        LifecycleError::UnknownSubmission(covered.submission_id().clone())
                    })?;
                if &input.attempt_id != covered.attempt_id()
                    || input.send_result == SendResult::NotConsumed
                {
                    return Err(LifecycleError::SendConflict(
                        covered.submission_id().clone(),
                    ));
                }
            }
        } else if matches!(
            state.turn,
            NativeTurnState::Completed(_) | NativeTurnState::NotStarted
        ) {
            return Err(LifecycleError::TerminalConflict);
        }
        Ok(())
    }
    /// Record a confirmed native start independently of input acceptance.
    pub fn started(
        &mut self,
        scope: &InvocationScope,
        thread_id: &ThreadId,
        turn_id: &TurnId,
    ) -> Result<(), LifecycleError> {
        self.validate_turn(scope, thread_id, turn_id, None)?;
        self.invocation_mut(scope)?.turn = NativeTurnState::Running;
        Ok(())
    }
    /// Retain the authoritative result after exact attempt validation.
    pub fn completed(
        &mut self,
        scope: &InvocationScope,
        thread_id: &ThreadId,
        turn_id: &TurnId,
        completed: CompletedTurn,
    ) -> Result<(), LifecycleError> {
        self.validate_turn(scope, thread_id, turn_id, Some(&completed))?;
        let state = self.invocation_mut(scope)?;
        for covered in completed.result().covered_inputs() {
            state
                .submissions
                .get_mut(covered.submission_id())
                .expect("covered input was validated")
                .covered = true;
        }
        state.turn = NativeTurnState::Completed(completed);
        Ok(())
    }
    /// Resolve only an exact collected operation whose watermark contained no positive native start.
    pub fn cancel_unstarted(&mut self, scope: &InvocationScope) -> Result<bool, LifecycleError> {
        let state = self.invocation_mut(scope)?;
        match state.turn {
            NativeTurnState::AwaitingStart => {
                state.turn = NativeTurnState::NotStarted;
                Ok(true)
            }
            NativeTurnState::NotStarted => Ok(true),
            NativeTurnState::Running | NativeTurnState::Completed(_) => Ok(false),
        }
    }

    /// Identify collected no-start operations without assigning them a native outcome.
    pub fn not_started(&self, scope: &InvocationScope) -> bool {
        self.invocations.get(&scope.turn_id).is_some_and(|state| {
            &state.scope == scope && matches!(state.turn, NativeTurnState::NotStarted)
        })
    }

    /// Fence affected waits without inventing a native result.
    pub fn unavailable(&mut self, failure: ExecutionError) {
        for state in self.invocations.values_mut() {
            state
                .provider_failure
                .get_or_insert_with(|| failure.clone());
        }
    }
    /// Require acceptance and exact terminal coverage before host settlement.
    pub fn settlement_status(
        &self,
        scope: &InvocationScope,
    ) -> Result<SettlementStatus, LifecycleError> {
        let state = self
            .invocations
            .get(&scope.turn_id)
            .filter(|state| &state.scope == scope)
            .ok_or(LifecycleError::OwnershipMismatch)?;
        if let Some(failure) = &state.provider_failure {
            return Ok(SettlementStatus::ProviderFailed(failure.clone()));
        }
        if state
            .submissions
            .values()
            .any(|input| input.send_result == SendResult::Failed)
        {
            return Ok(SettlementStatus::InputFailed);
        }
        if state.active() {
            return Ok(SettlementStatus::Waiting);
        }
        Ok(SettlementStatus::Ready)
    }
    /// Get the invocation matching the exact scope.
    fn invocation_mut(
        &mut self,
        scope: &InvocationScope,
    ) -> Result<&mut InvocationState, LifecycleError> {
        self.invocations
            .get_mut(&scope.turn_id)
            .filter(|state| &state.scope == scope)
            .ok_or(LifecycleError::OwnershipMismatch)
    }
}
