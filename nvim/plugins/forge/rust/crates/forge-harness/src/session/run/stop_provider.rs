//! Stop a turn, collect outstanding work and retain the cause of any failure.
use super::*;
use crate::session::provider::lifecycle_error::combine_cleanup_errors;

/// Bound how long an explicit Stop waits for the provider to answer its native interrupt.
///
/// The Stop is already committed and visible when the interrupt is sent, so this deadline only
/// bounds how long the next prompt can wait for a provider that ignores its interrupt. The
/// deadline begins when the adapter is called. An unanswered interrupt is reported as
/// `stop_interrupt_timeout` before the failed binding is retired.
const STOP_INTERRUPT_DEADLINE: std::time::Duration = std::time::Duration::from_secs(20);

/// Wait this long for the interrupt before warning the user that it is still outstanding.
const STOP_INTERRUPT_WARNING: std::time::Duration = std::time::Duration::from_secs(5);

/// Record how an explicit Stop ended the provider work it stopped.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StopResult {
    /// Collection completed without forcibly terminating the binding.
    Collected,
    /// Recovery retires the failed binding before the next turn.
    Retiring,
}

/// Choose how to stop the provider after an input ends.
pub(super) enum StopCleanupMode {
    /// The exchange already validated its tool changes and stopped the provider.
    Settled(Recovery),
    Interrupt,
    /// Finish an explicit Stop the session already saved.
    Stop {
        background_interrupt: Option<Box<crate::session::provider::InvocationScope>>,
        engine: Result<
            Option<Arc<crate::session::provider::threads::ThreadHandle>>,
            crate::session::provider::ProviderError,
        >,
        provider: Arc<crate::session::provider::Provider>,
        services: Arc<SessionServices>,
    },
}

type StopEngine = Arc<crate::session::provider::threads::ThreadHandle>;
type StopInvocation = (
    StopEngine,
    Result<
        Option<crate::session::provider::InvocationScope>,
        crate::session::provider::ProviderError,
    >,
);

/// Own the exchange to release and the invocation eligible for native interruption.
struct InterruptTarget {
    engine: StopEngine,
    scope: crate::session::provider::InvocationScope,
    background: Option<Box<crate::session::provider::InvocationScope>>,
}

impl InterruptTarget {
    fn resolve(
        engine: Result<Option<StopEngine>, crate::session::provider::ProviderError>,
        invocation: Option<StopInvocation>,
        background: Option<Box<crate::session::provider::InvocationScope>>,
    ) -> Result<Option<Self>, crate::session::provider::ProviderError> {
        let engine = engine?;
        let scope = if let Some((expected, scope)) = invocation {
            if !engine
                .as_ref()
                .is_some_and(|engine| Arc::ptr_eq(engine, &expected))
            {
                return Err(stop_scope_unavailable("the provider thread changed during Stop"));
            }
            scope?
        } else {
            None
        };
        let Some(scope) = scope.or_else(|| background.as_deref().cloned()) else {
            return Ok(None);
        };
        let engine = engine.ok_or_else(|| stop_scope_unavailable("Stop's binding is absent"))?;
        Ok(Some(Self {
            engine,
            scope,
            background,
        }))
    }

    async fn collect(
        &self,
        provider: &crate::session::provider::Provider,
        progress: tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>,
    ) -> Result<(), crate::session::provider::ProviderError> {
        if let Some(scope) = &self.background {
            return provider
                .collect_invocation((**scope).clone(), progress)
                .await
                .map(drop);
        }
        self.engine
            .collect_exchange(
                self.scope.clone(),
                forge_provider_api::operations::InterruptInput::Retain,
                Some(progress),
            )
            .await
            .map(drop)
    }

    fn can_retire(
        &self,
        scope: &crate::session::provider::InvocationScope,
    ) -> Result<bool, crate::session::provider::ProviderError> {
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
}

/// Retain the exact failed adapter call and its already published explanation.
struct StopInterruptFailure {
    scope: crate::session::provider::InvocationScope,
    code: &'static str,
    message: String,
    owns_invocation: bool,
}

/// Collect external work without mutating lifecycle state or notifying its waiter.
pub(super) async fn stop_request(
    mut runtime: Option<ScheduledInput>,
    original: crate::error::HarnessError,
    retirement: StopCleanupMode,
    permissions: Arc<crate::session::provider::approval::Approvals>,
    session: String,
) -> CleanupResult {
    if let Some(runtime) = runtime.as_mut() {
        if let Some(request) = &mut runtime.request {
            request.reject_callbacks();
        }
        runtime.release_steering();
        runtime.reject_pending_callbacks();
        runtime.jobs.pending.retain(|job| job.runs_during_stop());
        runtime.start_jobs(false);
    }
    let thread = crate::session::provider::ThreadIdentity::root(&session);
    let mut stop = None;
    let mut stop_failure = None;
    let settle_cancelled_tools = !matches!(retirement, StopCleanupMode::Settled(_));
    let mut recovery = match &retirement {
        StopCleanupMode::Settled(recovery) => *recovery,
        StopCleanupMode::Interrupt => Recovery::unsettled(&original),
        StopCleanupMode::Stop { .. } => Recovery::Interrupt,
    };
    let approvals = std::panic::AssertUnwindSafe(async {
        permissions
            .cancel_thread(&thread, None)
            .map_err(|error| {
                crate::session::provider::lifecycle_error::classify(
                    forge_provider_api::ProviderOperation::TurnStart,
                    error,
                )
            })
    })
    .catch_unwind();
    let invocation = runtime.as_ref().and_then(|input| input.request.as_ref()).and_then(|request| {
        let stream = request.stream.as_ref()?;
        Some((stream.engine.clone(), request.invocation_scope()))
    });
    let native = std::panic::AssertUnwindSafe(async {
        match retirement {
            StopCleanupMode::Settled(_) => Ok(()),
            StopCleanupMode::Stop {
                background_interrupt,
                engine,
                provider,
                services,
                ..
            } => {
                stop = Some(StopResult::Collected);
                let target = match InterruptTarget::resolve(engine, invocation, background_interrupt) {
                    Ok(Some(target)) => target,
                    Ok(None) => return Ok(()),
                    Err(error) => {
                        recovery = Recovery::ReplaceSession;
                        services.editor.stop_interrupt(services.view.session_id(), "stop_scope_unavailable", &format!(
                            "Forge could not establish which invocation to stop. {error:#}"
                        ), Some(crate::session::event::Severity::Error));
                        return Err(error);
                    }
                };
                let release = match target.engine.abandon_exchange(target.scope.exchange_id.clone()).await {
                    Ok(release) => release,
                    Err(error) => {
                        recovery = Recovery::Block(BlockReason::Host);
                        return Err(error);
                    }
                };
                let (progress, interrupts) = tokio::sync::watch::channel(Default::default());
                let evidence = interrupts.clone();
                let collection = target.collect(&provider, progress);
                let interrupt = wait_for_interrupt(&services.editor, services.view.session_id(), interrupts);
                tokio::pin!(collection, interrupt);
                let (failure, collected) = tokio::select! {
                    failure = &mut interrupt => (failure, None),
                    collected = &mut collection => (
                        answered_interrupt_failure(&services.editor, services.view.session_id(), evidence.borrow().clone()),
                        Some(collected),
                    ),
                };
                if let Some(failure) = failure {
                    recovery = Recovery::ReplaceSession;
                    stop_failure = Some((failure.code, failure.message));
                    if !failure.owns_invocation
                        || !target.can_retire(&failure.scope)?
                    {
                        return Ok(());
                    }
                    let Ok(_generation) = services.provider.lane.try_read() else {
                        return Ok(());
                    };
                    if !Arc::ptr_eq(&services.provider.snapshot(), &provider) {
                        return Ok(());
                    }
                    stop = Some(StopResult::Retiring);
                    provider.retire_interrupted_binding(&target.scope.thread(), &target.engine).await?;
                    return Ok(());
                }
                let result = match collected {
                    Some(result) => result,
                    None => collection.await,
                };
                if let Err(error) = result {
                    let interrupt_answered = matches!(
                        &*evidence.borrow(),
                        crate::session::provider::NativeInterrupt::Answered { result: Ok(()), .. }
                    );
                    recovery = if interrupt_answered {
                        Recovery::Block(BlockReason::Host)
                    } else {
                        Recovery::ReplaceSession
                    };
                    return Err(error);
                }
                if let Err(error) = release.released().await {
                    recovery = Recovery::ReplaceSession;
                    return Err(error);
                }
                Ok(())
            }
            StopCleanupMode::Interrupt => {
                if let Some((engine, scope)) = invocation
                    && let Some(scope) = scope?
                {
                    engine.cancel_exchange(scope).await?;
                }
                Ok(())
            }
        }
    })
    .catch_unwind();
    let (approvals, native) = tokio::join!(approvals, native);
    let approvals = approvals.unwrap_or(Err(
        crate::session::provider::ProviderError::MutationUnconfirmed,
    ));
    if approvals.is_err() && stop.is_some() && recovery != Recovery::Block(BlockReason::Storage) {
        recovery = Recovery::Block(BlockReason::Host);
    }
    let native = native.unwrap_or(Err(
        crate::session::provider::ProviderError::MutationUnconfirmed,
    ));
    let mut errors = native
        .err()
        .into_iter()
        .chain(approvals.err())
        .collect::<Vec<_>>();
    let mut catalog = None;
    let mut updates = Vec::new();
    if let Some(runtime) = runtime.as_mut() {
        let mut host_errors = Vec::new();
        if settle_cancelled_tools
            && let Some(stream) = runtime.request.as_mut().and_then(|request| request.stream.as_mut())
            && let Err(error) = stream.abort_prompt_wait().await
        {
            host_errors.push(error);
        }
        runtime.jobs.drain(|wake| match wake {
            Ok(ExchangeWake::Update(update)) => forward_failed_update(*update, &mut catalog, &mut updates),
            Ok(ExchangeWake::Event(event)) => runtime.unapplied.push(*event),
            Err(error) => host_errors.push(error),
        }).await;
        if settle_cancelled_tools && let Err(error) = runtime.finish_cancelled_tools() {
            host_errors.push(error);
        }
        // A steering job that finished during collection can return its input to this turn.
        runtime.release_steering();
        if !host_errors.is_empty()
            && settle_cancelled_tools
            && recovery != Recovery::Block(BlockReason::Storage)
        {
            recovery = Recovery::Block(BlockReason::Host);
        }
        errors.extend(host_errors.into_iter().map(|error| {
            crate::session::provider::lifecycle_error::classify(
                forge_provider_api::ProviderOperation::TurnStart,
                error,
            )
        }));
    }
    CleanupResult {
        recovery,
        runtime,
        original,
        cleanup: combine_cleanup_errors(errors),
        catalog,
        updates,
        stop,
        stop_failure,
    }
}

fn stop_scope_unavailable(reason: &'static str) -> crate::session::provider::ProviderError {
    crate::session::provider::ProviderError::Execution(
        forge_provider_api::ExecutionError::ownership_conflict()
            .with_cause(reason, std::io::Error::other(reason)),
    )
}

/// Report only time spent awaiting the adapter. Keep watching host collection separately.
async fn wait_for_interrupt(
    editor: &crate::session::editor::SessionEditor,
    session: &str,
    mut interrupts: tokio::sync::watch::Receiver<crate::session::provider::NativeInterrupt>,
) -> Option<StopInterruptFailure> {
    use crate::session::provider::NativeInterrupt;
    let mut warning_sent = false;
    loop {
        let interrupt = interrupts.borrow_and_update().clone();
        let (scope, started_at) = match interrupt {
            NativeInterrupt::NotStarted => {
                interrupts.changed().await.ok()?;
                continue;
            }
            answered @ NativeInterrupt::Answered { .. } => {
                return answered_interrupt_failure(editor, session, answered);
            }
            NativeInterrupt::Pending { scope, started_at } => (scope, started_at),
        };
        let delay = if warning_sent {
            STOP_INTERRUPT_DEADLINE
        } else {
            STOP_INTERRUPT_WARNING
        };
        tokio::select! {
            biased;
            changed = interrupts.changed() => changed.ok()?,
            () = tokio::time::sleep_until(started_at + delay) => {
                if warning_sent {
                    let message = format!(
                        "Interrupt timeout: the provider did not answer Stop within {} seconds. Forge will reopen the session if cleanup succeeds. A command the stopped turn started may still be running.",
                        STOP_INTERRUPT_DEADLINE.as_secs(),
                    );
                    return Some(report_interrupt_failure(editor, session, scope, "stop_interrupt_timeout", message, true));
                }
                editor.stop_interrupt(session, "stop_interrupt_slow", &format!(
                    "The provider has not answered the interrupt after {} seconds. Forge keeps waiting for up to {} seconds.",
                    STOP_INTERRUPT_WARNING.as_secs(),
                    STOP_INTERRUPT_DEADLINE.as_secs(),
                ), None);
                warning_sent = true;
            }
        }
    }
}

fn answered_interrupt_failure(
    editor: &crate::session::editor::SessionEditor,
    session: &str,
    interrupt: crate::session::provider::NativeInterrupt,
) -> Option<StopInterruptFailure> {
    let crate::session::provider::NativeInterrupt::Answered {
        scope,
        result: Err(error),
    } = interrupt
    else {
        return None;
    };
    let owns_invocation = !crate::session::provider::interrupt_ownership_failure(&error);
    let code = if owns_invocation {
        "stop_interrupt_failed"
    } else {
        "stop_scope_unavailable"
    };
    let message = format!(
        "The provider failed to interrupt the turn. {error:#}. Forge will reopen the session if cleanup succeeds. A command the stopped turn started may still be running."
    );
    Some(report_interrupt_failure(
        editor,
        session,
        scope,
        code,
        message,
        owns_invocation,
    ))
}

fn report_interrupt_failure(
    editor: &crate::session::editor::SessionEditor,
    session: &str,
    scope: crate::session::provider::InvocationScope,
    code: &'static str,
    message: String,
    owns_invocation: bool,
) -> StopInterruptFailure {
    tracing::warn!(session_id = %scope.thread().session_id(), ?scope, cause = code, %message, "native interruption unconfirmed");
    editor.stop_interrupt(
        session,
        code,
        &message,
        Some(crate::session::event::Severity::Error),
    );
    StopInterruptFailure {
        scope,
        code,
        message,
        owns_invocation,
    }
}

/// Forward only committed update facts; return changed catalog evidence for the mutation owner.
fn forward_failed_update(
    update: crate::session::updates::SessionUpdate,
    catalog: &mut Option<Box<crate::session::provider::ProviderSessionSettings>>,
    updates: &mut Vec<crate::session::updates::SessionUpdate>,
) {
    if let crate::session::updates::SessionUpdate::Configuration {
        catalog: next, ..
    } = &update
    {
        *catalog = Some(next.clone());
    }
    updates.push(update);
}
