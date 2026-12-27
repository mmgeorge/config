use std::sync::{Arc, atomic::Ordering};

use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::{BindingId, OperationContext, ProviderError};
use tracing::Instrument;

use super::super as provider;
use super::{
    OperationControl, Provider, ProviderThread, ThreadIdentity, failure,
    failure_with_source, trace,
};

/// Accept usage only while the same binding remains current.
pub(super) async fn read_bound_usage<T, F>(
    provider: &Provider,
    request: &provider::ProviderSessionSettings,
    read: impl FnOnce(
        forge_provider_api::registry::ProviderSession,
        forge_provider_api::OperationContext,
    ) -> F
    + Send
    + 'static,
) -> Result<Option<T>, ProviderError>
where
    T: Send + 'static,
    F: std::future::Future<Output = Result<Option<T>, ProviderError>> + Send + 'static,
{
    let operation = ProviderOperation::UsageRead;
    provider.ensure_admission(operation)?;
    let forge_provider_api::QueryContext::Binding(expected) =
        provider.query_context(request).await?
    else {
        return Ok(None);
    };
    let thread = request
        .thread()
        .map_err(|error| failure_with_source(operation, ProviderErrorKind::Rejected, error))?;
    read_current_binding(provider, operation, request, &thread, &expected, read)
        .await
}

/// Check that discovery still refers to this thread's current binding.
pub(super) async fn read_current_binding<T, F>(
    provider: &Provider,
    operation: ProviderOperation,
    request: &provider::ProviderSessionSettings,
    identity: &ThreadIdentity,
    expected: &BindingId,
    read: impl FnOnce(
        forge_provider_api::registry::ProviderSession,
        forge_provider_api::OperationContext,
    ) -> F
    + Send
    + 'static,
) -> Result<T, ProviderError>
where
    T: Send + 'static,
    F: std::future::Future<Output = Result<T, ProviderError>> + Send + 'static,
{
    let result = retain_binding_operation(provider, operation, identity, Some(expected), read)
        .await?;
    match provider.query_context(request).await? {
        forge_provider_api::QueryContext::Binding(binding) if &binding == expected => result,
        _ => Err(failure(operation, ProviderErrorKind::BindingClosed)),
    }
}

/// Keep a binding read alive even when its caller drops.
/// Return the native result separately so discovery can validate its binding after the read.
pub(super) async fn retain_binding_operation<T, F>(
    provider: &Provider,
    operation: ProviderOperation,
    identity: &ThreadIdentity,
    expected: Option<&BindingId>,
    work: impl FnOnce(
        forge_provider_api::registry::ProviderSession,
        forge_provider_api::OperationContext,
    ) -> F
    + Send
    + 'static,
) -> Result<Result<T, ProviderError>, ProviderError>
where
    T: Send + 'static,
    F: std::future::Future<Output = Result<T, ProviderError>> + Send + 'static,
{
    let (binding, read) = reserve_binding_read(provider, operation, identity, expected)
        .await?;
    let context = OperationControl::fresh(operation)?.context();
    let span = bound_operation_span(provider, &context, &binding, Some(identity))
        .await?;
    let native = provider.binding_collection.session(&binding);
    read.run(operation, span, move || work(native, context))
        .await
}

/// Retain a read operation without delaying immediate native admission revocation.
pub(super) async fn reserve_binding_read(
    provider: &Provider,
    operation: ProviderOperation,
    identity: &ThreadIdentity,
    expected: Option<&BindingId>,
) -> Result<(BindingId, BindingRead), ProviderError> {
    let thread = provider
        .threads
        .lock()
        .await
        .get(identity)
        .cloned()
        .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))?;
    BindingRead::acquire(thread, operation, expected)
}

/// Admit a query against its binding, if it names one, and trace it.
pub(super) async fn query_operation_span(
    provider: &Provider,
    context: &forge_provider_api::OperationContext,
    query: &forge_provider_api::QueryContext,
) -> Result<tracing::Span, ProviderError> {
    match query {
        forge_provider_api::QueryContext::Binding(binding) => {
            let span = bound_operation_span(provider, context, binding, None).await?;
            provider.binding_collection
                .lease()
                .admit(ProviderOperation::Inspect, Some(binding))?;
            Ok(span)
        }
        forge_provider_api::QueryContext::Workspace(_) => {
            Ok(operation_span(provider, Some(context), None, None, "workspace"))
        }
    }
}

/// Record the operation and its thread or workspace scope for tracing.
pub(super) fn operation_span(
    provider: &Provider,
    context: Option<&forge_provider_api::OperationContext>,
    identity: Option<&ThreadIdentity>,
    binding: Option<&BindingId>,
    method: &'static str,
) -> tracing::Span {
    tracing::trace_span!(
        "adapter",
        provider = provider.descriptor().kind.as_str(),
        operation_id = context.map(|context| context.id().as_str()),
        session_id = identity.map(|identity| identity.session_id().as_str()),
        binding_id = binding.map(BindingId::as_str),
        method,
    )
}

/// Trace an operation only while its binding still belongs to an open thread.
pub(super) async fn bound_operation_span(
    provider: &Provider,
    context: &forge_provider_api::OperationContext,
    binding: &BindingId,
    expected_thread: Option<&ThreadIdentity>,
) -> Result<tracing::Span, ProviderError> {
    let threads = provider.threads.lock().await;
    let matches_binding = |thread: &ProviderThread| {
        thread
            .open_binding
            .get()
            .is_some_and(|bound| &bound.binding.id == binding)
    };
    let identity = match expected_thread {
        Some(identity) => threads
            .get(identity)
            .filter(|thread| matches_binding(thread))
            .map(|_| identity),
        None => threads
            .iter()
            .find_map(|(identity, thread)| matches_binding(thread).then_some(identity)),
    }
    .ok_or_else(|| {
        ProviderError::Execution(forge_provider_api::ExecutionError::ownership_conflict())
    })?;
    Ok(operation_span(provider, Some(context), Some(identity), Some(binding), "binding"))
}

/// Retain a native read after caller cancellation and let thread close revoke it.
pub(super) struct BindingRead {
    thread: Arc<ProviderThread>,
}

impl BindingRead {
    /// Reserve a read without delaying immediate native admission revocation.
    fn acquire(
        thread: Arc<ProviderThread>,
        operation: ProviderOperation,
        expected: Option<&BindingId>,
    ) -> Result<(BindingId, Self), ProviderError> {
        let bound = thread
            .open_binding
            .get()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))?;
        let binding = bound.binding.id.clone();
        {
            let mut pending = thread
                .readers
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if thread.closing.load(Ordering::Acquire) || bound.is_retiring() {
                return Err(failure(operation, ProviderErrorKind::BindingClosed));
            }
            *pending = pending
                .checked_add(1)
                .ok_or_else(|| failure(operation, ProviderErrorKind::Runtime))?;
        }
        let permit = Self { thread };
        if expected.is_some_and(|expected| expected != &binding) {
            return Err(failure(operation, ProviderErrorKind::BindingClosed));
        }
        Ok((binding, permit))
    }

    /// Retain the native result even if its caller drops before completion.
    async fn run<T, F>(
        self,
        operation: ProviderOperation,
        span: tracing::Span,
        work: impl FnOnce() -> F + Send + 'static,
    ) -> Result<Result<T, ProviderError>, ProviderError>
    where
        T: Send + 'static,
        F: std::future::Future<Output = Result<T, ProviderError>> + Send + 'static,
    {
        tokio::spawn(async move {
            let _read = self;
            trace(operation, work()).instrument(span).await
        })
        .await
        .map_err(|error| failure_with_source(operation, ProviderErrorKind::Runtime, error))
    }

    /// Wait for every admitted read after native admission has closed.
    pub(super) async fn drain(thread: &ProviderThread) {
        loop {
            let changed = thread.event_progress.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if *thread
                .readers
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                == 0
            {
                break;
            }
            changed.await;
        }
    }
}

impl Drop for BindingRead {
    /// Release only this query's collection obligation and wake retained closure.
    fn drop(&mut self) {
        let mut pending = self
            .thread
            .readers
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *pending = pending
            .checked_sub(1)
            .expect("each binding read releases exactly one lease");
        drop(pending);
        self.thread.event_progress.changed.notify_waiters();
    }
}

/// A retired status refresh requests interruption of its own read only.
pub(super) struct TodoRead(OperationControl);

impl TodoRead {
    /// Create the cancellation scope for one live todo refresh.
    pub(super) fn start(operation: ProviderOperation) -> Result<Self, ProviderError> {
        OperationControl::fresh(operation).map(Self)
    }

    /// Borrow the operation's cancellation state for native dispatch.
    pub(super) fn context(&self) -> OperationContext {
        self.0.context()
    }
}

impl Drop for TodoRead {
    /// Signal cancellation when the live turn discards its outstanding read.
    fn drop(&mut self) {
        self.0.cancel();
    }
}
