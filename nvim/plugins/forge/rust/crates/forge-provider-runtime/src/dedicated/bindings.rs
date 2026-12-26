//! Open, interrupt and close the bindings of one provider instance.

use super::{DedicatedBinding, DedicatedThread};
use crate::{
    error::{LockUnpoisoned, failure},
    operations::{Interruption, Operations, without_cleanup},
    pending_input::PendingInputs,
    resource_cleanup::ResourceCleanup,
    retained_task::RetainedTask,
};
use forge_provider_api::{
    BindingId, CancelRequest, EventSequence, FailureDisposition, InvocationScope, OperationContext,
    OperationId, PromptRequest, ProviderError, ProviderErrorKind, ProviderOperation, ProviderPhase,
    ProviderSessionId, ThreadId, error::combine_errors,
};
use std::{
    collections::HashMap,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};
use tokio::sync::{Mutex, MutexGuard};

/// Every binding of one provider instance, with the operations and processes they started.
pub struct DedicatedBindings<Thread: DedicatedThread> {
    /// Operations that outlive their callers.
    pub operations: Operations,
    /// Native processes, including those of unfinished opens.
    pub cleanup: ResourceCleanup,
    /// Whether the instance accepts work, shared with each binding's callback gate.
    pub admission: Arc<AtomicBool>,
    bindings: std::sync::Mutex<HashMap<BindingId, Arc<DedicatedBinding<Thread>>>>,
    owners: Mutex<HashMap<ThreadId, BindingId>>,
    history_admission: Mutex<()>,
    history_reservations: Mutex<HashMap<ProviderSessionId, Vec<HistoryReservation>>>,
    pub(super) pending_inputs: PendingInputs,
    shutdown_task: Mutex<Option<Arc<RetainedTask>>>,
}

/// Claim of one open on native history before its binding exists.
#[derive(Clone)]
pub struct HistoryReservation {
    /// Open that made the claim.
    pub operation_id: OperationId,
    /// Thread that writes the history.
    pub owner: ThreadId,
    /// Processes that can still write it.
    pub cleanup: ResourceCleanup,
}

impl<Thread: DedicatedThread> Default for DedicatedBindings<Thread> {
    fn default() -> Self {
        Self {
            operations: Operations::default(),
            cleanup: ResourceCleanup::default(),
            admission: Arc::new(AtomicBool::new(true)),
            bindings: Default::default(),
            owners: Default::default(),
            history_admission: Default::default(),
            history_reservations: Default::default(),
            pending_inputs: PendingInputs::new(),
            shutdown_task: Default::default(),
        }
    }
}

impl<Thread: DedicatedThread> DedicatedBindings<Thread> {
    /// Get a binding, which stays available after it closes.
    pub fn get(
        &self,
        id: &BindingId,
        operation: ProviderOperation,
    ) -> Result<Arc<DedicatedBinding<Thread>>, ProviderError> {
        self.bindings
            .lock_unpoisoned()
            .get(id)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))
    }

    /// Find the first binding that satisfies `matches`.
    pub fn find(
        &self,
        matches: impl Fn(&DedicatedBinding<Thread>) -> bool,
    ) -> Option<Arc<DedicatedBinding<Thread>>> {
        self.bindings
            .lock_unpoisoned()
            .values()
            .find(|binding| matches(binding))
            .cloned()
    }

    /// Get whether the instance accepts work.
    pub fn is_admitting(&self) -> bool {
        self.admission.load(Ordering::Acquire)
    }

    // ----- Open ------------------------------------------------------------------------------

    /// Reject work that was cancelled or that arrived after shutdown began.
    pub fn check_admission(
        &self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        context.check_admission(operation)?;
        if !self.is_admitting() {
            return Err(failure(operation, ProviderErrorKind::BindingClosed));
        }
        Ok(())
    }

    /// Serialize the work that decides which process writes a native history.
    pub async fn lock_history(
        &self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<MutexGuard<'_, ()>, ProviderError> {
        let guard = self.history_admission.lock().await;
        self.check_admission(context, operation)?;
        Ok(guard)
    }

    /// Close the thread's previous binding once no other thread can write the resumed history.
    pub async fn replace_binding(
        &self,
        owner: &ThreadId,
        resume: Option<&ProviderSessionId>,
    ) -> Result<(), ProviderError> {
        if let Some(resume) = resume {
            let reserved = self
                .history_reservations
                .lock()
                .await
                .get(resume)
                .is_some_and(|reservations| {
                    reservations.iter().any(|reservation| {
                        &reservation.owner != owner && !reservation.cleanup.is_collected()
                    })
                });
            let bound = self.find(|binding| {
                &binding.binding.thread_id != owner
                    && binding.binding.provider_session_id.as_ref() == Some(resume)
                    && !binding.history_released()
            });
            if reserved || bound.is_some() {
                return Err(history_conflict());
            }
        }
        let previous = self.owners.lock().await.get(owner).cloned();
        if let Some(previous) = previous
            && let Err(error) = self.close(&previous).await
            // A failed close that collected the process still permits a replacement writer.
            && !self
                .get(&previous, ProviderOperation::ThreadOpen)?
                .history_released()
        {
            return Err(error);
        }
        Ok(())
    }

    /// Claim `history` after collecting the processes of earlier claims.
    pub async fn reserve_history(
        &self,
        history: ProviderSessionId,
        reservation: HistoryReservation,
    ) -> Result<(), ProviderError> {
        let mut reservations = self.history_reservations.lock().await;
        let claims = reservations.entry(history).or_default();
        for claim in claims.iter() {
            if !claim.cleanup.is_collected() {
                claim.cleanup.shutdown().await?;
            }
        }
        claims.push(reservation);
        Ok(())
    }

    /// Claim the history the provider chose, unless another thread's open already holds it.
    pub async fn claim_opened_history(
        &self,
        history: ProviderSessionId,
        reservation: HistoryReservation,
    ) -> Result<(), ProviderError> {
        let mut reservations = self.history_reservations.lock().await;
        let claims = reservations.entry(history).or_default();
        let conflict = claims.iter().any(|claim| {
            claim.operation_id != reservation.operation_id
                && claim.owner != reservation.owner
                && !claim.cleanup.is_collected()
        });
        if claims
            .iter()
            .all(|claim| claim.operation_id != reservation.operation_id)
        {
            claims.push(reservation);
        }
        if conflict {
            return Err(history_conflict());
        }
        Ok(())
    }

    /// Make an opened binding available under its ID.
    pub async fn insert(&self, binding: Arc<DedicatedBinding<Thread>>) {
        let id = binding.binding.id.clone();
        let owner = binding.binding.thread_id.clone();
        self.bindings.lock_unpoisoned().insert(id.clone(), binding);
        self.owners.lock().await.insert(owner, id);
    }

    /// Close a binding whose open failed with `cause`, and get the error to report.
    pub async fn abandon(
        &self,
        binding: &DedicatedBinding<Thread>,
        cause: ProviderError,
    ) -> ProviderError {
        binding.gate().retain_failure(cause.clone()).await;
        match self.close(&binding.binding.id).await {
            Ok(()) => cause,
            Err(cleanup) => cause.with_secondary(cleanup),
        }
    }

    // ----- Turns -----------------------------------------------------------------------------

    /// Send a prompt and wait for the provider to accept and start it.
    pub async fn start_turn(
        self: &Arc<Self>,
        context: OperationContext,
        id: &BindingId,
        request: PromptRequest,
    ) -> Result<(), ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::TurnStart;
        // Register before the worker runs, so a stop that arrives first still finds this prompt.
        let pending = self
            .pending_inputs
            .register_prompt(id, &context, &request)?;
        let scope = request.scope.clone();
        let worker_context = context.clone();
        let (worker, worker_id) = (self.clone(), id.clone());
        let (interrupted, interrupted_id) = (self.clone(), id.clone());
        self.operations
            .run(
                context,
                OPERATION,
                async move {
                    let binding = worker.get(&worker_id, OPERATION)?;
                    binding.submit(&worker_context, request, pending).await
                },
                move |reason| {
                    Interruption::new(
                        reason.failure(
                            OPERATION,
                            ProviderPhase::Dispatch,
                            FailureDisposition::Uncertain,
                        ),
                        async move { interrupted.stop_input(&interrupted_id, &scope).await },
                    )
                },
            )
            .await
    }

    /// Stop one turn and wait for it to settle.
    pub async fn interrupt_turn(
        self: &Arc<Self>,
        context: OperationContext,
        id: &BindingId,
        request: CancelRequest,
    ) -> Result<EventSequence, ProviderError> {
        let bindings = self.clone();
        let id = id.clone();
        self.operations
            .run(
                context,
                ProviderOperation::TurnInterrupt,
                async move { bindings.stop(&id, &request.scope).await },
                without_cleanup(
                    ProviderOperation::TurnInterrupt,
                    ProviderPhase::Collection,
                    FailureDisposition::Uncertain,
                ),
            )
            .await
    }

    /// Stop a prompt whose caller gave up, which may never have reached its binding.
    async fn stop_input(
        &self,
        id: &BindingId,
        scope: &InvocationScope,
    ) -> Result<(), ProviderError> {
        match self.stop(id, scope).await {
            Err(ProviderError::Failure { failure, .. })
                if failure.kind() == ProviderErrorKind::WrongInvocation =>
            {
                Ok(())
            }
            result => result.map(drop),
        }
    }

    async fn stop(
        &self,
        id: &BindingId,
        scope: &InvocationScope,
    ) -> Result<EventSequence, ProviderError> {
        self.pending_inputs.cancel(id, scope).await;
        self.get(id, ProviderOperation::TurnInterrupt)?
            .interrupt(scope)
            .await
    }

    /// Run a change that closes the binding when an interruption leaves its state unknown.
    pub async fn change<Output: Send + 'static>(
        self: &Arc<Self>,
        context: OperationContext,
        operation: ProviderOperation,
        id: &BindingId,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        let bindings = self.clone();
        let id = id.clone();
        self.operations
            .run(context, operation, work, move |reason| {
                let failure = reason.failure(
                    operation,
                    ProviderPhase::ReadingResult,
                    FailureDisposition::Invalidated,
                );
                // Refuse new work before the caller learns that the change was interrupted.
                let binding = bindings.get(&id, operation);
                if let Ok(binding) = &binding {
                    binding.close_admission();
                }
                Interruption::new(failure.clone(), async move {
                    binding?.invalidate(failure).await;
                    bindings.close(&id).await
                })
            })
            .await
    }

    // ----- Close -----------------------------------------------------------------------------

    /// Close one binding on behalf of the host.
    pub async fn close_thread(
        self: &Arc<Self>,
        context: OperationContext,
        id: &BindingId,
    ) -> Result<(), ProviderError> {
        let bindings = self.clone();
        let id = id.clone();
        self.operations
            .run(
                context,
                ProviderOperation::ThreadClose,
                async move { bindings.close(&id).await },
                without_cleanup(
                    ProviderOperation::ThreadClose,
                    ProviderPhase::Close,
                    FailureDisposition::Invalidated,
                ),
            )
            .await
    }

    /// Stop a binding's work and collect its process, joining a close already in progress.
    pub async fn close(&self, id: &BindingId) -> Result<(), ProviderError> {
        let binding = self.get(id, ProviderOperation::ThreadClose)?;
        binding.close_admission();
        let pending = self.pending_inputs.fence_binding(id);
        binding.gate().revoke_authority().await;
        pending.await;
        let result = join_or_retry(
            &binding.close_task,
            ProviderOperation::ThreadClose,
            binding.clone().collect(),
        )
        .await;
        if binding.history_released() {
            let mut owners = self.owners.lock().await;
            if owners.get(&binding.binding.thread_id) == Some(id) {
                owners.remove(&binding.binding.thread_id);
            }
        }
        result
    }

    /// Close every binding, then join the remaining operations and unfinished opens.
    pub async fn shutdown(
        self: &Arc<Self>,
        context: OperationContext,
    ) -> Result<(), ProviderError> {
        let bindings = self.clone();
        self.operations
            .run(
                context,
                ProviderOperation::Shutdown,
                async move {
                    bindings.admission.store(false, Ordering::Release);
                    join_or_retry(
                        &bindings.shutdown_task,
                        ProviderOperation::Shutdown,
                        bindings.clone().collect(),
                    )
                    .await
                },
                without_cleanup(
                    ProviderOperation::Shutdown,
                    ProviderPhase::Close,
                    FailureDisposition::Invalidated,
                ),
            )
            .await
    }

    async fn collect(self: Arc<Self>) -> Result<(), ProviderError> {
        self.operations.close_admission();
        let mut errors = self.close_all().await;
        errors.extend(self.operations.join_all().await.err());
        // An open that was still running can have added a binding.
        errors.extend(self.close_all().await);
        combine_errors(errors)
    }

    async fn close_all(&self) -> Vec<ProviderError> {
        let ids = self
            .bindings
            .lock_unpoisoned()
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        let mut errors = Vec::new();
        for id in ids {
            errors.extend(self.close(&id).await.err());
        }
        errors.extend(self.cleanup.shutdown().await.err());
        errors
    }

    /// Kill every native process without waiting for its turn to end.
    pub async fn terminate(&self, context: OperationContext) -> Result<(), ProviderError> {
        context.check_admission(ProviderOperation::Shutdown)?;
        self.admission.store(false, Ordering::Release);
        self.operations.close_admission();
        self.cleanup.close_admission();
        for (id, binding) in self.bindings.lock_unpoisoned().iter() {
            binding.close_admission();
            drop(self.pending_inputs.fence_binding(id));
        }
        self.cleanup.terminate().await?;
        self.release_terminated().await;
        let joined = self.operations.join_all().await;
        self.cleanup.terminate().await?;
        self.release_terminated().await;
        joined
    }

    /// Release the waits of bindings whose killed process cannot report its own end.
    async fn release_terminated(&self) {
        let bindings = self
            .bindings
            .lock_unpoisoned()
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for binding in bindings {
            binding.native.invalidate(ProviderError::Cancelled).await;
            binding.release_history();
        }
        self.owners.lock().await.clear();
    }
}

/// Join the work in `slot`, or run it again after a failure and report both failures.
async fn join_or_retry(
    slot: &Mutex<Option<Arc<RetainedTask>>>,
    operation: ProviderOperation,
    work: impl Future<Output = Result<(), ProviderError>> + Send + 'static,
) -> Result<(), ProviderError> {
    let (task, previous) = RetainedTask::acquire(slot, operation, work).await;
    match (previous, task.join().await) {
        (Some(first), Err(retry)) => Err(first.with_secondary(retry)),
        (_, result) => result,
    }
}

fn history_conflict() -> ProviderError {
    failure(
        ProviderOperation::ThreadOpen,
        ProviderErrorKind::HistoryConflict,
    )
}
