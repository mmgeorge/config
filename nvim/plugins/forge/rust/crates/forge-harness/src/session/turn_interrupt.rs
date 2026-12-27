//! Interrupt a provider turn and collect what it leaves behind.
//!
//! The provider gets one native interrupt. Forge warns after five seconds without an answer, and
//! retires the provider thread after twenty.

use std::sync::Arc;

use tokio::sync::watch;

use super::TurnCancellationSignal;
use super::event::Severity;
use super::recovery::{BlockReason, RecoveryAction};
use super::provider::threads::{ExchangeCollection, ThreadHandle};
use super::provider::{
    InvocationScope, NativeInterrupt, Provider, ProviderError, ProviderReadGuard, ThreadIdentity,
    ThreadScope, interrupt_ownership_failure,
};
use super::services::{SessionServices, StopResources};

/// The deadline starts when Forge calls the provider, not when the user presses Stop.
const DEADLINE: std::time::Duration = std::time::Duration::from_secs(20);

const WARNING: std::time::Duration = std::time::Duration::from_secs(5);

/// The input's thread and invocation at the time of the interrupt request.
pub(super) struct InterruptTarget<'a> {
    pub(super) thread: &'a Arc<ThreadHandle>,
    pub(super) scope: Result<InvocationScope, ProviderError>,
}

/// The provider work selected to stop, even if the session's active thread changes later.
pub(super) struct TurnInterrupt {
    engine: Arc<ThreadHandle>,
    scope: InvocationScope,
    /// Background work that outlived its turn, interrupted when no turn is running.
    background: Option<Box<InvocationScope>>,
    provider: Arc<Provider>,
    /// Absent without a session loop, which leaves no editor to notify and no provider to replace.
    resources: Option<StopResources>,
    progress: watch::Sender<NativeInterrupt>,
}

/// Why the provider's work could not be collected, and what the session must do about it.
pub(super) struct InterruptFailure {
    pub(super) action: RecoveryAction,
    /// The refused or unanswered interrupt that the editor already shows.
    pub(super) reported: Option<Box<ReportedFailure>>,
    /// The failed thread is closed, so its terminals are gone.
    pub(super) retired: bool,
    /// Absent when the interrupt failed but closing the thread succeeded.
    pub(super) error: Option<ProviderError>,
}

/// An interrupt failure worded for the user, with its typed cause.
pub(super) struct ReportedFailure {
    pub(super) code: &'static str,
    pub(super) message: String,
    cause: ProviderError,
}

impl InterruptFailure {
    pub(super) fn new(action: RecoveryAction, error: ProviderError) -> Self {
        Self {
            action,
            reported: None,
            retired: false,
            error: Some(error),
        }
    }

    /// Get the error for a caller that needs the turn to have stopped.
    pub(super) fn into_error(self) -> ProviderError {
        let interrupt = self.reported.map(|reported| reported.cause);
        forge_provider_api::error::combine_errors(interrupt.into_iter().chain(self.error))
            .expect_err("a failed interrupt has a cause")
    }
}

impl TurnInterrupt {
    pub(super) fn new(
        engine: Arc<ThreadHandle>,
        scope: InvocationScope,
        background: Option<Box<InvocationScope>>,
        provider: Arc<Provider>,
        resources: Option<StopResources>,
    ) -> Self {
        Self {
            engine,
            scope,
            background,
            provider,
            resources,
            progress: watch::Sender::new(NativeInterrupt::NotStarted),
        }
    }

    /// Select the work to interrupt: the input's turn, or background work that outlived one.
    pub(super) fn select(
        target: Option<InterruptTarget<'_>>,
        background: Option<Box<InvocationScope>>,
        live: &super::Session,
        services: &SessionServices,
    ) -> Result<Option<Self>, InterruptFailure> {
        Self::find(target, background, live, services).map_err(|error| {
            services.editor.stop_interrupt(
                services.view.session_id(),
                "stop_scope_unavailable",
                &format!("Forge could not establish which invocation to stop. {error:#}"),
                Some(Severity::Error),
            );
            InterruptFailure::new(RecoveryAction::ReplaceSession, error)
        })
    }

    fn find(
        target: Option<InterruptTarget<'_>>,
        background: Option<Box<InvocationScope>>,
        live: &super::Session,
        services: &SessionServices,
    ) -> Result<Option<Self>, ProviderError> {
        let session = ThreadIdentity::root(services.view.session_id());
        let engine = live
            .provider_threads()
            .existing_thread(session.session_id())?;
        let scope = if let Some(target) = target {
            if !engine
                .as_ref()
                .is_some_and(|engine| Arc::ptr_eq(engine, target.thread))
            {
                return Err(unavailable("the provider thread changed during Stop"));
            }
            target.scope?
        } else {
            let Some(scope) = background.as_deref() else {
                return Ok(None);
            };
            scope.clone()
        };
        let engine = engine.ok_or_else(|| unavailable("Stop's binding is absent"))?;
        Ok(Some(Self::new(
            engine,
            scope,
            background,
            live.provider_handle(),
            Some(services.stop_resources()),
        )))
    }

    pub(super) fn scope(&self) -> &InvocationScope {
        &self.scope
    }

    pub(super) fn exchange_id(&self) -> &super::provider::ExchangeId {
        &self.scope.exchange_id
    }

    /// Interrupt the turn, then let the thread start another exchange without a settlement.
    pub(super) async fn abandon(&self) -> Result<(), InterruptFailure> {
        let release = self
            .engine
            .abandon_exchange(self.scope.exchange_id.clone())
            .await
            .map_err(|error| {
                InterruptFailure::new(RecoveryAction::Block(BlockReason::Host), error)
            })?;
        self.run(None).await?;
        release
            .released()
            .await
            .map_err(|error| InterruptFailure::new(RecoveryAction::ReplaceSession, error))
    }

    /// Interrupt the turn and wait until its callbacks and events are collected.
    ///
    /// Pass the caller's read guard if it holds one. Closing a failed thread needs it.
    pub(super) async fn run(
        &self,
        guard: Option<&ProviderReadGuard>,
    ) -> Result<Option<ExchangeCollection>, InterruptFailure> {
        self.run_unless(std::future::pending(), guard).await
    }

    /// Interrupt a turn that Forge ends itself, unless the user stops it first.
    ///
    /// Stop sends its own interrupt and reports on that one, so this one ends as cancelled.
    pub(super) async fn run_until_stopped(
        &self,
        user_stop: &TurnCancellationSignal,
    ) -> Result<(), ProviderError> {
        self.run_unless(user_stop.cancelled(), None)
            .await
            .map(drop)
            .map_err(InterruptFailure::into_error)
    }

    async fn run_unless(
        &self,
        taken_over: impl Future<Output = ()>,
        guard: Option<&ProviderReadGuard>,
    ) -> Result<Option<ExchangeCollection>, InterruptFailure> {
        let collection = self.collect();
        let unanswered = self.wait_for_answer();
        tokio::pin!(collection, unanswered);
        let (failure, collected) = tokio::select! {
            biased;
            () = taken_over => {
                return Err(InterruptFailure::new(RecoveryAction::Interrupt, ProviderError::Cancelled));
            }
            failure = &mut unanswered => (failure, None),
            collected = &mut collection => (self.answered_failure(), Some(collected)),
        };
        if let Some(failure) = failure {
            return Err(self.retire(failure, guard).await);
        }
        let collected = match collected {
            Some(collected) => collected,
            None => collection.await,
        };
        collected.map_err(|error| {
            // The provider stopped, so only Forge's own cleanup can have failed.
            let action = if self.answered() {
                RecoveryAction::Block(BlockReason::Host)
            } else {
                RecoveryAction::ReplaceSession
            };
            InterruptFailure::new(action, error)
        })
    }

    /// Check whether the provider confirmed the interrupt.
    pub(super) fn answered(&self) -> bool {
        matches!(
            &*self.progress.borrow(),
            NativeInterrupt::Answered { result: Ok(()), .. }
        )
    }

    /// Check whether the provider was asked to stop.
    pub(super) fn requested(&self) -> bool {
        !matches!(&*self.progress.borrow(), NativeInterrupt::NotStarted)
    }

    /// Let the exchange send again on this thread after a pause.
    pub(super) async fn resume(&self, collection: ExchangeCollection) -> Result<(), ProviderError> {
        self.engine.resume_exchange(collection).await
    }

    async fn collect(&self) -> Result<Option<ExchangeCollection>, ProviderError> {
        let progress = Some(self.progress.clone());
        if let Some(scope) = &self.background {
            return self
                .provider
                .interrupt_invocation((**scope).clone(), progress)
                .await
                .map(|_| None);
        }
        self.engine
            .collect_exchange(self.scope.clone(), progress)
            .await
            .map(Some)
    }

    /// Close the thread if it still runs the work that ignored or refused the interrupt.
    async fn retire(
        &self,
        failure: UnansweredInterrupt,
        guard: Option<&ProviderReadGuard>,
    ) -> InterruptFailure {
        let mut result = InterruptFailure {
            action: RecoveryAction::ReplaceSession,
            reported: Some(failure.report),
            retired: false,
            error: None,
        };
        if !failure.owns_invocation {
            return result;
        }
        match self.still_runs(&failure.scope) {
            Ok(true) => {}
            Ok(false) => return result,
            Err(error) => {
                result.error = Some(error);
                return result;
            }
        }
        let session_provider = self.resources.as_ref().map(|resources| &resources.provider);
        // A provider replacement already in progress closes this thread itself.
        let _lane = match session_provider.filter(|_| guard.is_none()) {
            None => None,
            Some(provider) => match provider.lane.try_read() {
                Ok(lane) => Some(lane),
                Err(_) => return result,
            },
        };
        if session_provider
            .is_some_and(|provider| !Arc::ptr_eq(&provider.snapshot(), &self.provider))
        {
            return result;
        }
        result.retired = true;
        result.error = self
            .provider
            .retire_interrupted_binding(&self.scope.thread(), &self.engine)
            .await
            .err();
        result
    }

    fn still_runs(&self, scope: &InvocationScope) -> Result<bool, ProviderError> {
        if let Some(expected) = &self.background {
            return Ok(expected.as_ref() == scope && scope.thread_id() == self.scope.thread_id());
        }
        Ok(scope.thread_id() == self.scope.thread_id()
            && scope.exchange_id == self.scope.exchange_id
            && self
                .engine
                .active_invocation_scope()?
                .is_none_or(|active| active == *scope))
    }

    /// Return `None` once the provider confirms the interrupt.
    ///
    /// Count only the time spent waiting for the provider, not for Forge's own cleanup.
    async fn wait_for_answer(&self) -> Option<UnansweredInterrupt> {
        let mut progress = self.progress.subscribe();
        let mut warned = false;
        loop {
            let current = progress.borrow_and_update().clone();
            let (scope, started_at) = match current {
                NativeInterrupt::NotStarted => {
                    progress.changed().await.ok()?;
                    continue;
                }
                NativeInterrupt::Answered { .. } => return self.answered_failure(),
                NativeInterrupt::Pending { scope, started_at } => (scope, started_at),
            };
            let delay = if warned { DEADLINE } else { WARNING };
            tokio::select! {
                biased;
                changed = progress.changed() => changed.ok()?,
                () = tokio::time::sleep_until(started_at + delay) => {
                    if warned {
                        let report = ReportedFailure {
                            code: "stop_interrupt_timeout",
                            message: format!(
                                "Interrupt timeout: the provider did not answer the interrupt within {} seconds. {REOPENING}",
                                DEADLINE.as_secs(),
                            ),
                            cause: interrupt_error(forge_provider_api::ProviderErrorKind::Timeout),
                        };
                        return Some(self.report(scope, report, true));
                    }
                    self.notify(
                        "stop_interrupt_slow",
                        &format!(
                            "The provider has not answered the interrupt after {} seconds. Forge keeps waiting for up to {} seconds.",
                            WARNING.as_secs(),
                            DEADLINE.as_secs(),
                        ),
                        None,
                    );
                    warned = true;
                }
            }
        }
    }

    fn answered_failure(&self) -> Option<UnansweredInterrupt> {
        let current = self.progress.borrow().clone();
        let NativeInterrupt::Answered {
            scope,
            result: Err(error),
        } = current
        else {
            return None;
        };
        let owns_invocation = !interrupt_ownership_failure(&error);
        let code = if owns_invocation {
            "stop_interrupt_failed"
        } else {
            "stop_scope_unavailable"
        };
        let message = format!("The provider failed to interrupt the turn. {error:#}. {REOPENING}");
        let kind = error
            .primary_failure()
            .map_or(forge_provider_api::ProviderErrorKind::Unknown, |failure| {
                failure.kind()
            });
        let report = ReportedFailure {
            code,
            message,
            cause: interrupt_error(kind).with_source(error),
        };
        Some(self.report(scope, report, owns_invocation))
    }

    fn report(
        &self,
        scope: InvocationScope,
        report: ReportedFailure,
        owns_invocation: bool,
    ) -> UnansweredInterrupt {
        let ReportedFailure { code, message, .. } = &report;
        tracing::warn!(?scope, cause = code, %message, "native interruption unconfirmed");
        self.notify(code, message, Some(Severity::Error));
        UnansweredInterrupt {
            scope,
            report: Box::new(report),
            owns_invocation,
        }
    }

    fn notify(&self, code: &'static str, message: &str, severity: Option<Severity>) {
        if let Some(resources) = &self.resources {
            resources
                .editor
                .stop_interrupt(&resources.session_id, code, message, severity);
        }
    }
}

/// Describe an interrupt that left the turn's callbacks and events uncollected.
fn interrupt_error(kind: forge_provider_api::ProviderErrorKind) -> ProviderError {
    forge_provider_api::ProviderOperationError::new(
        forge_provider_api::ProviderOperation::TurnInterrupt,
        kind,
    )
    .at_phase(
        forge_provider_api::ProviderPhase::Collection,
        forge_provider_api::FailureDisposition::Invalidated,
    )
    .into()
}

fn unavailable(reason: &'static str) -> ProviderError {
    ProviderError::Execution(
        forge_provider_api::ExecutionError::ownership_conflict()
            .with_cause(reason, std::io::Error::other(reason)),
    )
}

const REOPENING: &str = "Forge will reopen the session if cleanup succeeds. A command the stopped turn started may still be running.";

/// An interrupt the provider ignored or refused.
struct UnansweredInterrupt {
    scope: InvocationScope,
    report: Box<ReportedFailure>,
    /// The provider still names the invocation Forge asked it to stop.
    owns_invocation: bool,
}
