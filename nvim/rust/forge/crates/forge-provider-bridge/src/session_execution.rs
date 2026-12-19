//! Reduce admitted input attempts and the sole native turn completion.
use forge_provider_api::{
    CompletedTurn, DeliveryAttemptId, InvocationScope, ThreadId, TurnId,
    lifecycle::{LifecycleError, ObservationFailure, SubmissionId},
};
use forge_thread_identity::{ScopeOwner, ThreadOwner};
use std::collections::{HashMap, HashSet};

/// Preserve delivery independently of native completion.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DeliveryState {
    Pending,
    Accepted,
    NotConsumed,
    Failed,
}
/// Identify the outstanding settlement barrier.
#[derive(Clone, Debug)]
pub enum ExecutionReadiness {
    Waiting,
    Complete,
    ObservationLost(ObservationFailure),
    InputFailed,
}
/// Retain original ownership and exact attempted-input coverage.
pub struct ExecutionState {
    owner: ThreadOwner,
    invocations: HashMap<TurnId, InvocationState>,
}
struct InvocationState {
    scope: InvocationScope,
    submissions: HashMap<SubmissionId, InputState>,
    turn: NativeTurnState,
    covered: HashSet<SubmissionId>,
    observation_failure: Option<ObservationFailure>,
}
/// Preserve the distinction between native lifecycle and an operation collected before native start.
enum NativeTurnState {
    /// Retain admission while no positive native work has been observed.
    Preparing,
    /// Retain positively observed native work until its sole completed result.
    Running,
    /// Preserve the authoritative collected native outcome.
    Completed(CompletedTurn),
    /// Preserve confirmed operation cancellation without inventing a native turn.
    NotStarted,
}

struct InputState {
    attempt_id: DeliveryAttemptId,
    delivery: DeliveryState,
}
impl ExecutionState {
    /// Create one reducer for an independently controlled owner.
    pub fn new(owner: ThreadOwner) -> Self {
        Self {
            owner,
            invocations: HashMap::new(),
        }
    }
    /// Register an independently delivered journal input before native dispatch.
    pub fn admit(
        &mut self,
        scope: InvocationScope,
        submission: SubmissionId,
        attempt_id: DeliveryAttemptId,
    ) -> Result<(), LifecycleError> {
        if scope.owner() != self.owner {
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
                turn: NativeTurnState::Preparing,
                covered: HashSet::new(),
                observation_failure: None,
            });
        state.submissions.insert(
            submission,
            InputState {
                attempt_id,
                delivery: DeliveryState::Pending,
            },
        );
        Ok(())
    }
    /// Get the original scope while native work or input remains unresolved.
    pub fn active_scope(&self) -> Option<&InvocationScope> {
        self.invocations
            .values()
            .find(|state| {
                matches!(state.turn, NativeTurnState::Running)
                    || state
                        .submissions
                        .iter()
                        .any(|(id, input)| match input.delivery {
                            DeliveryState::Pending | DeliveryState::Failed => true,
                            DeliveryState::Accepted => {
                                !matches!(state.turn, NativeTurnState::NotStarted)
                                    && !state.covered.contains(id)
                            }
                            DeliveryState::NotConsumed => false,
                        })
            })
            .map(|state| &state.scope)
    }
    /// Recognize retained original ownership after foreground completion.
    pub fn contains(&self, scope: &InvocationScope) -> bool {
        self.invocations
            .get(&scope.turn_id)
            .is_some_and(|state| &state.scope == scope)
    }
    /// Commit delivery while preserving each input's native coverage requirement.
    pub fn delivery(
        &mut self,
        scope: &InvocationScope,
        submission: &SubmissionId,
        delivery: DeliveryState,
    ) -> Result<(), LifecycleError> {
        let state = self.invocation_mut(scope)?;
        let input = state
            .submissions
            .get_mut(submission)
            .ok_or_else(|| LifecycleError::UnknownSubmission(submission.clone()))?;
        if input.delivery != DeliveryState::Pending
            && input.delivery != delivery
            && !(input.delivery == DeliveryState::Failed && delivery == DeliveryState::Accepted)
        {
            return Err(LifecycleError::DeliveryConflict(submission.clone()));
        }
        if delivery == DeliveryState::Accepted
            && matches!(state.turn, NativeTurnState::Completed(_))
            && !state.covered.contains(submission)
        {
            return Err(LifecycleError::TerminalConflict);
        }
        input.delivery = delivery;
        Ok(())
    }
    /// Validate a presentation receipt against the exact attempt already accepted by this owner.
    pub fn validate_acceptance(
        &self,
        scope: &InvocationScope,
        submission: &SubmissionId,
        attempt_id: &DeliveryAttemptId,
    ) -> Result<(), LifecycleError> {
        let state = self
            .invocations
            .get(&scope.turn_id)
            .filter(|state| &state.scope == scope)
            .ok_or(LifecycleError::OwnershipMismatch)?;
        let input = state
            .submissions
            .get(submission)
            .ok_or_else(|| LifecycleError::UnknownSubmission(submission.clone()))?;
        if &input.attempt_id != attempt_id || input.delivery != DeliveryState::Accepted {
            return Err(LifecycleError::DeliveryConflict(submission.clone()));
        }
        Ok(())
    }

    /// Validate identity and immutable completion before consumption or mutation.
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
        if &scope.owner().thread_id() != thread_id
            || scope
                .turn_id()
                .map_err(|_| LifecycleError::OwnershipMismatch)?
                != *turn_id
        {
            return Err(LifecycleError::OwnershipMismatch);
        }
        if let Some(completed) = completed {
            match &state.turn {
                NativeTurnState::Preparing | NativeTurnState::NotStarted => {
                    return Err(LifecycleError::UnknownExecution);
                }
                NativeTurnState::Completed(previous) if previous != completed => {
                    return Err(LifecycleError::TerminalConflict);
                }
                NativeTurnState::Running | NativeTurnState::Completed(_) => {}
            }
            if state.submissions.iter().any(|(id, input)| {
                input.delivery == DeliveryState::Accepted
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
                    || input.delivery == DeliveryState::NotConsumed
                {
                    return Err(LifecycleError::DeliveryConflict(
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
    /// Record positively observed native work independently of acceptance.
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
    /// Retain the authoritative completion after exact attempt validation.
    pub fn completed(
        &mut self,
        scope: &InvocationScope,
        thread_id: &ThreadId,
        turn_id: &TurnId,
        completed: CompletedTurn,
    ) -> Result<(), LifecycleError> {
        self.validate_turn(scope, thread_id, turn_id, Some(&completed))?;
        let state = self.invocation_mut(scope)?;
        state.covered.extend(
            completed
                .result()
                .covered_inputs()
                .iter()
                .map(|input| input.submission_id().clone()),
        );
        state.turn = NativeTurnState::Completed(completed);
        Ok(())
    }
    /// Resolve only an exact collected operation whose watermark contained no positive native start.
    pub fn cancel_unstarted(&mut self, scope: &InvocationScope) -> Result<bool, LifecycleError> {
        let state = self.invocation_mut(scope)?;
        match state.turn {
            NativeTurnState::Preparing => {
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
    pub fn unavailable(&mut self, failure: ObservationFailure) {
        for state in self.invocations.values_mut() {
            state
                .observation_failure
                .get_or_insert_with(|| failure.clone());
        }
    }
    /// Require acceptance and exact terminal coverage before host settlement.
    pub fn readiness(&self, scope: &InvocationScope) -> Result<ExecutionReadiness, LifecycleError> {
        let state = self
            .invocations
            .get(&scope.turn_id)
            .filter(|state| &state.scope == scope)
            .ok_or(LifecycleError::OwnershipMismatch)?;
        if let Some(failure) = &state.observation_failure {
            return Ok(ExecutionReadiness::ObservationLost(failure.clone()));
        }
        if state
            .submissions
            .values()
            .any(|input| input.delivery == DeliveryState::Failed)
        {
            return Ok(ExecutionReadiness::InputFailed);
        }
        if matches!(state.turn, NativeTurnState::Running)
            || state
                .submissions
                .iter()
                .any(|(id, input)| match input.delivery {
                    DeliveryState::Pending | DeliveryState::Failed => true,
                    DeliveryState::Accepted => {
                        !matches!(state.turn, NativeTurnState::NotStarted)
                            && !state.covered.contains(id)
                    }
                    DeliveryState::NotConsumed => false,
                })
        {
            return Ok(ExecutionReadiness::Waiting);
        }
        Ok(ExecutionReadiness::Complete)
    }
    /// Resolve a retained invocation without accepting owner aliases.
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
