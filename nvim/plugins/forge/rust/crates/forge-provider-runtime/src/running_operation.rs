//! Track the native operation that the current task is running.

use crate::error::LockUnpoisoned;
use crate::operations::{Interruption, Operations};
use forge_provider_api::{
    FailureDisposition, OperationContext, OperationInterruption, ProviderError, ProviderErrorKind,
    ProviderOperation, ProviderOperationError, ProviderPhase,
};
use std::{
    future::ready,
    sync::{
        Arc, Mutex,
        atomic::{AtomicBool, Ordering},
    },
};
use tokio::sync::watch;

tokio::task_local! { static CURRENT: Option<Arc<RunningOperation>>; }

/// Record whether one operation has changed native state yet.
///
/// An interruption before the first change needs no cleanup and proves the state is unchanged.
pub struct RunningOperation {
    pub context: OperationContext,
    pub operation: ProviderOperation,
    changed: AtomicBool,
    fence: Mutex<Option<Box<dyn Fn() + Send + Sync>>>,
    finished: watch::Sender<bool>,
}

impl RunningOperation {
    pub fn new(context: OperationContext, operation: ProviderOperation) -> Arc<Self> {
        Arc::new(Self {
            context,
            operation,
            changed: AtomicBool::new(false),
            fence: Mutex::new(None),
            finished: watch::Sender::new(false),
        })
    }

    /// Run `work` with this operation as [`current`].
    pub async fn run<Output>(
        self: Arc<Self>,
        work: impl Future<Output = Result<Output, ProviderError>>,
    ) -> Result<Output, ProviderError> {
        let result = scope(Some(self.clone()), async {
            check()?;
            work.await
        })
        .await;
        self.finished.send_replace(true);
        result
    }

    /// Classify an interruption, and run `cleanup` if native state had already changed.
    pub fn on_interrupt(
        self: Arc<Self>,
        cleanup: impl Future<Output = Result<(), ProviderError>> + Send + 'static,
    ) -> impl FnOnce(OperationInterruption) -> Interruption + Send + 'static {
        move |reason| {
            let changed = self.changed();
            if changed && let Some(fence) = self.fence.lock_unpoisoned().as_ref() {
                fence();
            }
            let (phase, disposition) = if changed {
                changed_state(self.operation)
            } else {
                (ProviderPhase::Admission, FailureDisposition::Unchanged)
            };
            let failure = reason.failure(self.operation, phase, disposition);
            Interruption::new(failure, async move {
                if changed { cleanup.await } else { Ok(()) }
            })
        }
    }

    /// Wait until the work itself returns, whatever its result.
    pub async fn finished(&self) {
        self.finished
            .subscribe()
            .wait_for(|finished| *finished)
            .await
            .expect("the operation owns its completion sender");
    }

    /// Report whether native state may have changed.
    pub fn changed(&self) -> bool {
        self.changed.load(Ordering::Acquire)
    }

    pub fn mark_changed(&self) {
        self.changed.store(true, Ordering::Release);
    }

    fn start_mutation(&self) -> Result<(), ProviderError> {
        self.context.check_admission(self.operation)?;
        self.mark_changed();
        Ok(())
    }
}

/// Describe what an interruption leaves behind once `operation` changed native state.
fn changed_state(operation: ProviderOperation) -> (ProviderPhase, FailureDisposition) {
    use FailureDisposition::{Invalidated, Uncertain, Unchanged};
    match operation {
        ProviderOperation::ThreadClose | ProviderOperation::Shutdown => {
            (ProviderPhase::Close, Invalidated)
        }
        ProviderOperation::ThreadOpen
        | ProviderOperation::ThreadConfigure
        | ProviderOperation::ThreadCompact
        | ProviderOperation::ThreadRewind => (ProviderPhase::ReadingResult, Invalidated),
        ProviderOperation::TurnInterrupt => (ProviderPhase::Collection, Uncertain),
        ProviderOperation::TurnStart
        | ProviderOperation::TurnSteer
        | ProviderOperation::ThreadFork
        | ProviderOperation::TerminalTerminate => (ProviderPhase::ReadingResult, Uncertain),
        ProviderOperation::Inspect
        | ProviderOperation::UsageRead
        | ProviderOperation::ModelList
        | ProviderOperation::SkillList
        | ProviderOperation::McpList
        | ProviderOperation::GetTodos
        | ProviderOperation::TerminalList => (ProviderPhase::ReadingResult, Unchanged),
    }
}

impl Operations {
    /// Run `work` as the [`current`] operation.
    pub async fn run_native<Output: Send + 'static>(
        &self,
        context: OperationContext,
        operation: ProviderOperation,
        work: impl Future<Output = Result<Output, ProviderError>> + Send + 'static,
    ) -> Result<Output, ProviderError> {
        self.run_change(context, operation, work, ready(Ok(())))
            .await
    }

    /// Run `work` as the [`current`] operation, and `cleanup` if it is interrupted after a change.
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
}

/// Run `work` as part of `operation`, or as part of none.
///
/// Pass the current operation into a spawned task, which does not inherit it. Pass `None` for
/// cleanup that must finish after the operation was cancelled or timed out.
pub async fn scope<Output>(
    operation: Option<Arc<RunningOperation>>,
    work: impl Future<Output = Output>,
) -> Output {
    CURRENT.scope(operation, work).await
}

/// Get the operation this task is running.
pub fn current() -> Option<Arc<RunningOperation>> {
    CURRENT.try_with(Clone::clone).ok().flatten()
}

/// Fail if the current operation was cancelled or timed out.
pub fn check() -> Result<(), ProviderError> {
    current().map_or(Ok(()), |running| {
        running.context.check_admission(running.operation)
    })
}

/// Record that the current operation may have changed native state.
pub fn mark_changed() {
    if let Some(running) = current() {
        running.mark_changed();
    }
}

/// Report whether the current operation can still prove that it changed nothing.
pub fn unchanged() -> bool {
    current().is_some_and(|running| !running.changed())
}

/// Check the current operation, then record that it changes native state.
pub fn start_mutation() -> Result<(), ProviderError> {
    current().map_or(Ok(()), |running| running.start_mutation())
}

/// Start a mutation only if the current operation is `operation`, so cleanup can still run.
pub fn start_mutation_for(operation: ProviderOperation) -> Result<(), ProviderError> {
    current()
        .filter(|running| running.operation == operation)
        .map_or(Ok(()), |running| running.start_mutation())
}

/// Call `fence` at once if the current operation is interrupted after a change.
pub fn set_fence(fence: impl Fn() + Send + Sync + 'static) {
    if let Some(running) = current() {
        *running.fence.lock_unpoisoned() = Some(Box::new(fence));
    }
}

/// Await `work` until the current operation's deadline.
pub async fn wait<Output>(work: impl Future<Output = Output>) -> Result<Output, ProviderError> {
    let running = current();
    let Some((running, deadline)) =
        running.and_then(|running| running.context.deadline().map(|at| (running, at)))
    else {
        return Ok(work.await);
    };
    tokio::time::timeout_at(deadline, work)
        .await
        .map_err(|error| {
            ProviderError::from(
                ProviderOperationError::new(running.operation, ProviderErrorKind::Timeout)
                    .at_phase(ProviderPhase::ReadingResult, FailureDisposition::Uncertain),
            )
            .with_source(error)
        })
}
