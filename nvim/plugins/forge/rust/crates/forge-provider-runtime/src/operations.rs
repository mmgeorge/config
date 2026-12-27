//! Run provider operations detached from the callers waiting for them.

use crate::error::{LockUnpoisoned, failure};
use crate::resource_cleanup::ResourceCleanup;
use crate::running_operation::RunningOperation;
use forge_provider_api::{
    FailureDisposition, OpenedSession, OperationContext, OperationId, OperationInterruption,
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError, ProviderPhase,
    ProviderSessionId, error::combine_errors,
};
pub use crate::running_operation::Interruption;
use std::{
    collections::HashMap,
    future::ready,
    sync::{Arc, Mutex},
};
use tokio::{sync::watch, task::JoinError};

/// Own every running operation of one provider until shutdown joins it.
///
/// Dropping a caller never stops its work. Cancelling or timing out an operation reports a
/// provisional failure at once while the work and its cleanup continue here.
#[derive(Default)]
pub struct Operations {
    state: Arc<watch::Sender<State>>,
    opens: Mutex<Workers<OpenedSession>>,
    forks: Mutex<Workers<ProviderSessionId>>,
}

type Workers<Output> = HashMap<OperationId, Arc<Worker<Output>>>;

impl Operations {
    /// Run `work` as the [`crate::running_operation::current`] operation.
    pub async fn run_native<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        self.run_change(context, operation, work, ready(Ok(())))
            .await
    }

    /// Run `work` as the [`crate::running_operation::current`] operation, and `cleanup` if it is interrupted after a change.
    pub async fn run_change<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
        cleanup: impl Future<Output = Result<(), ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        let running = RunningOperation::new(context.clone(), operation);
        let on_interrupt = running.clone().on_interrupt(cleanup);
        self.run(context, operation, running.run(work), on_interrupt)
            .await
    }

    /// Run `work` once and hand its result to this caller.
    pub async fn run<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
        on_interrupt: impl FnOnce(OperationInterruption) -> Interruption + Send + 'static,
    ) -> Result<Output, ProviderError> {
        self.start(context, operation, work, on_interrupt)?
            .wait(Outcome::take)
            .await
    }

    /// Open a session, or collect the earlier open that used the same operation ID.
    ///
    /// The session transfers once. A second successful collection reports
    /// [`ProviderErrorKind::OperationResultTaken`].
    pub async fn open(
        &self,
        context: OperationContext,
        work: impl Future<Output = Result<OpenedSession, ProviderError>> + Send + 'static,
        on_interrupt: impl FnOnce(OperationInterruption) -> Interruption + Send + 'static,
    ) -> Result<OpenedSession, ProviderError> {
        let id = context.id().clone();
        let worker = find_or_start(&self.opens, id, || {
            self.start(context, ProviderOperation::ThreadOpen, work, on_interrupt)
        })?;
        worker.wait(Outcome::take).await
    }

    /// Fork a session, or repeat the result of the earlier fork that used the same operation ID.
    pub async fn fork(
        &self,
        context: OperationContext,
        work: impl Future<Output = Result<ProviderSessionId, ProviderError>> + Send + 'static,
        on_interrupt: impl FnOnce(OperationInterruption) -> Interruption + Send + 'static,
    ) -> Result<ProviderSessionId, ProviderError> {
        let id = context.id().clone();
        let worker = find_or_start(&self.forks, id, || {
            self.start(context, ProviderOperation::ThreadFork, work, on_interrupt)
        })?;
        worker.wait(Outcome::copy).await
    }

    /// Reject new work except interrupts, closes, and shutdown.
    pub fn close_admission(&self) {
        self.state.send_modify(|state| state.closed = true);
    }

    /// Wait for every operation and its cleanup, then report those that panicked.
    ///
    /// Stop native producers first. Shutdown is not awaited, so it can call this itself.
    pub async fn join_all(&self) -> Result<(), ProviderError> {
        let mut state = self.state.subscribe();
        let panics = state
            .wait_for(|state| state.running == 0)
            .await
            .expect("operations own their state sender")
            .panics
            .clone();
        combine_errors(panics)
    }

    fn start<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
        on_interrupt: impl FnOnce(OperationInterruption) -> Interruption + Send + 'static,
    ) -> Result<Arc<Worker<Output>>, ProviderError> {
        let mut admitted = Ok(());
        self.state.send_if_modified(|state| {
            admitted = state.admit(&context, operation);
            admitted.is_ok()
        });
        admitted?;
        let worker = Arc::new(Worker {
            outcome: Mutex::new(Outcome::Running),
            changed: watch::Sender::new(()),
        });
        let supervised = worker.clone();
        let state = self.state.clone();
        tokio::spawn(async move {
            let panics = supervised
                .supervise(context, operation, work, on_interrupt)
                .await;
            state.send_modify(|state| state.finish(operation, panics));
        });
        Ok(worker)
    }
}

/// Reuse the worker recorded under `id`, or record the one that `start` admits.
fn find_or_start<Output>(
    workers: &Mutex<Workers<Output>>,
    id: OperationId,
    start: impl FnOnce() -> Result<Arc<Worker<Output>>, ProviderError>,
) -> Result<Arc<Worker<Output>>, ProviderError> {
    let mut workers = workers.lock_unpoisoned();
    if let Some(worker) = workers.get(&id) {
        return Ok(worker.clone());
    }
    let worker = start()?;
    workers.insert(id, worker.clone());
    Ok(worker)
}

/// Report an interruption whose worker needs no cleanup beyond its own result.
pub fn without_cleanup(
    operation: ProviderOperation,
    phase: ProviderPhase,
    disposition: FailureDisposition,
) -> impl FnOnce(OperationInterruption) -> Interruption + Send + 'static {
    move |reason| Interruption::new(reason.failure(operation, phase, disposition), ready(Ok(())))
}

/// Report an interruption whose worker launched only the processes of `cleanup`, and collect them.
pub fn collect_processes(
    cleanup: ResourceCleanup,
    operation: ProviderOperation,
    phase: ProviderPhase,
    disposition: FailureDisposition,
) -> impl FnOnce(OperationInterruption) -> Interruption + Send + 'static {
    move |reason| {
        cleanup.close_admission();
        Interruption::new(reason.failure(operation, phase, disposition), async move {
            cleanup.shutdown().await
        })
    }
}

#[derive(Default)]
struct State {
    closed: bool,
    running: usize,
    panics: Vec<ProviderError>,
}

impl State {
    fn admit(
        &mut self,
        context: &OperationContext,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        let ends_work = matches!(
            operation,
            ProviderOperation::TurnInterrupt
                | ProviderOperation::ThreadClose
                | ProviderOperation::Shutdown
        );
        if self.closed && !ends_work {
            return Err(
                ProviderOperationError::new(operation, ProviderErrorKind::BindingClosed)
                    .at_phase(ProviderPhase::Admission, FailureDisposition::Invalidated)
                    .into(),
            );
        }
        context.check_admission(operation)?;
        // Shutdown joins the other operations, so counting it would make it wait for itself.
        if operation != ProviderOperation::Shutdown {
            self.running += 1;
        }
        Ok(())
    }

    fn finish(&mut self, operation: ProviderOperation, panics: Vec<ProviderError>) {
        self.panics.extend(panics);
        if operation != ProviderOperation::Shutdown {
            self.running -= 1;
        }
    }
}

struct Worker<Output> {
    outcome: Mutex<Outcome<Output>>,
    changed: watch::Sender<()>,
}

impl<Output: Send + 'static> Worker<Output> {
    /// Finish the work and any interruption cleanup, returning the failures of panicked tasks.
    async fn supervise(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
        on_interrupt: impl FnOnce(OperationInterruption) -> Interruption + Send + 'static,
    ) -> Vec<ProviderError> {
        let mut native = tokio::spawn(work);
        let (result, cleanup) = tokio::select! {
            biased;
            result = &mut native => (result, Ok(Ok(()))),
            reason = context.interrupted() => {
                let Interruption { failure, cleanup } = on_interrupt(reason);
                self.publish(Outcome::Interrupted(failure.for_operation(operation)));
                tokio::join!(&mut native, tokio::spawn(cleanup))
            }
        };
        let mut panics = Vec::new();
        let result = join_result(result, operation, &mut panics);
        let cleanup = join_result(cleanup, operation, &mut panics);
        let result = match (result, cleanup) {
            (Ok(output), cleanup) => cleanup.map(|()| output),
            (Err(error), Ok(())) => Err(error),
            (Err(error), Err(cleanup)) => Err(error.with_secondary(cleanup)),
        };
        self.publish(Outcome::Finished(
            result.map_err(|error| error.for_operation(operation)),
        ));
        panics
    }

    fn publish(&self, outcome: Outcome<Output>) {
        *self.outcome.lock_unpoisoned() = outcome;
        self.changed.send_replace(());
    }

    async fn wait(
        &self,
        read: fn(&mut Outcome<Output>) -> Option<Result<Output, ProviderError>>,
    ) -> Result<Output, ProviderError> {
        let mut changed = self.changed.subscribe();
        loop {
            let result = read(&mut self.outcome.lock_unpoisoned());
            if let Some(result) = result {
                return result;
            }
            changed
                .changed()
                .await
                .expect("the worker owns its change sender");
        }
    }
}

fn join_result<Output>(
    result: Result<Result<Output, ProviderError>, JoinError>,
    operation: ProviderOperation,
    panics: &mut Vec<ProviderError>,
) -> Result<Output, ProviderError> {
    result.unwrap_or_else(|error| {
        let error = ProviderError::from(
            ProviderOperationError::new(operation, ProviderErrorKind::Runtime)
                .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated),
        )
        .with_source(error);
        panics.push(error.clone());
        Err(error)
    })
}

enum Outcome<Output> {
    Running,
    /// The caller stopped waiting before the work finished.
    Interrupted(ProviderError),
    Finished(Result<Output, ProviderError>),
    /// A successful open already transferred its session.
    Taken,
}

impl<Output> Outcome<Output> {
    /// Move a successful result out once while keeping failures readable.
    fn take(&mut self) -> Option<Result<Output, ProviderError>> {
        match self {
            Self::Running => return None,
            Self::Interrupted(error) | Self::Finished(Err(error)) => {
                return Some(Err(error.clone()));
            }
            Self::Finished(Ok(_)) | Self::Taken => {}
        }
        match std::mem::replace(self, Self::Taken) {
            Self::Finished(result) => Some(result),
            _ => Some(Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::OperationResultTaken,
            ))),
        }
    }

    fn copy(&mut self) -> Option<Result<Output, ProviderError>>
    where
        Output: Clone,
    {
        match self {
            Self::Finished(result) => Some(result.clone()),
            _ => self.take(),
        }
    }
}
