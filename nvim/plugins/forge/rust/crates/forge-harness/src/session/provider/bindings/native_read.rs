use std::path::Path;
use std::sync::{Arc, atomic::Ordering};

use forge_provider_api::{BindingId, OperationContext, ProviderError};
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use tracing::Instrument;

use crate::error::Context;

use super::super as provider;
use super::{
    NativeBinding, OperationControl, Provider, ProviderThread, ThreadIdentity, failure,
    failure_with_source, trace,
};

impl Provider {
    /// Read the adapter's report for this thread without opening or replacing its binding.
    pub async fn capability_report(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        use forge_provider_api::capability::CapabilitySource;

        self.ensure_admission(ProviderOperation::Inspect)?;
        let closed = || {
            failure(
                ProviderOperation::Inspect,
                ProviderErrorKind::BindingClosed,
            )
        };
        let thread = self.threads.lock().await.get(identity).cloned();
        let binding = thread.as_ref().and_then(|thread| thread.open_binding.get());
        if thread
            .as_ref()
            .is_some_and(|thread| thread.closing.load(Ordering::Acquire))
            || binding.is_some_and(NativeBinding::is_retiring)
        {
            return Err(closed());
        }
        let binding_id = binding.map(|bound| &bound.binding.id);
        let span = self.operation_span(None, Some(identity), binding_id, "capabilities");
        let read = self
            .binding_collection
            .lease()
            .admit(ProviderOperation::Inspect, binding_id)?
            .capabilities(binding_id);
        let mut report = trace(ProviderOperation::Inspect, read)
            .instrument(span)
            .await?;

        // A delayed adapter read must never retarget a replacement session.
        self.ensure_admission(ProviderOperation::Inspect)?;
        let threads = self.threads.lock().await;
        let current = threads.get(identity);
        if report.provider != self.descriptor().kind
            || current.is_some_and(|thread| thread.closing.load(Ordering::Acquire))
        {
            return Err(closed());
        }
        match (binding, current.and_then(|thread| thread.open_binding.get())) {
            (None, None) if report.source == CapabilitySource::Registration => Ok(report),
            (Some(original), Some(active))
                if std::ptr::eq(original, active)
                    && !active.is_retiring()
                    && report.source == CapabilitySource::Binding =>
            {
                // Show only metadata the session has consumed during admission.
                let events = current
                    .ok_or_else(closed)?
                    .event_progress.state
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if events.is_closed() {
                    return Err(closed());
                }
                let snapshot = events.capabilities().ok_or_else(closed)?;
                report.apply_binding_capabilities(snapshot)?;
                Ok(report)
            }
            _ => Err(closed()),
        }
    }

    /// Read negotiated capabilities, using the registry baseline before the thread opens.
    pub async fn capabilities(
        &self,
        identity: &ThreadIdentity,
    ) -> forge_provider_api::CapabilityManifest {
        let thread = self.threads.lock().await.get(identity).cloned();
        thread
            .and_then(|thread| {
                thread.event_progress.state
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .capabilities()
                    .cloned()
            })
            .unwrap_or_else(|| {
                forge_provider_api::CapabilityManifest::from_descriptor(self.descriptor().clone())
            })
    }

    /// Select discovery context without opening or reconfiguring a session.
    pub async fn query_context(
        &self,
        request: &provider::ProviderSessionSettings,
    ) -> Result<forge_provider_api::QueryContext, ProviderError> {
        self.ensure_admission(ProviderOperation::Inspect)?;
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::Inspect,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let threads = self.threads.lock().await;
        Ok(
            match threads.get(&identity).and_then(|thread| thread.open_binding.get()) {
                Some(bound) if !bound.is_retiring() => {
                    forge_provider_api::QueryContext::Binding(bound.binding.id.clone())
                }
                Some(_) => {
                    return Err(failure(
                        ProviderOperation::Inspect,
                        ProviderErrorKind::BindingClosed,
                    ));
                }
                None => forge_provider_api::QueryContext::Workspace(
                    forge_provider_api::WorkspaceContext {
                        workspace: request.workspace.clone(),
                    },
                ),
            },
        )
    }

    /// Inspect available roles without launching a child or enumerating agent files.
    pub(crate) async fn agent_definition_list(
        &self,
        query: forge_provider_api::QueryContext,
    ) -> Result<Option<Vec<forge_provider_api::catalog::AgentDefinition>>, ProviderError> {
        self.ensure_admission(ProviderOperation::Inspect)?;
        let context = OperationControl::fresh(ProviderOperation::Inspect)?.context();
        let span = self.register_query_operation(&context, &query).await?;
        let read = self
            .binding_collection
            .lease()
            .adapter()
            .agent_definition_list(context, query);
        trace(ProviderOperation::Inspect, read)
            .instrument(span)
            .await
    }

    /// Read model choices through a read-only workspace or exact-binding context.
    pub async fn model_list(
        &self,
        context: forge_provider_api::QueryContext,
    ) -> Result<Vec<provider::ProviderModel>, ProviderError> {
        self.model_list_before(context, None).await
    }

    /// Preserve an enclosing configuration deadline while ordinary discovery receives its own budget.
    pub(crate) async fn model_list_before(
        &self,
        query: forge_provider_api::QueryContext,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<Vec<provider::ProviderModel>, ProviderError> {
        self.ensure_admission(ProviderOperation::ModelList)?;
        let operation = OperationControl::fresh(ProviderOperation::ModelList)?;
        let context = match deadline {
            Some(deadline) => operation.context().bounded_by(deadline),
            None => operation.context(),
        };
        context.check_admission(ProviderOperation::ModelList)?;
        let span = self.register_query_operation(&context, &query).await?;
        let read = self
            .binding_collection
            .lease()
            .adapter()
            .model_list(context, query);
        trace(ProviderOperation::ModelList, read)
            .instrument(span)
            .await
    }

    /// Read skill choices without changing enablement.
    pub async fn skill_list(
        &self,
        context: forge_provider_api::QueryContext,
    ) -> Result<Vec<provider::SkillDefinition>, ProviderError> {
        self.ensure_admission(ProviderOperation::SkillList)?;
        let operation = OperationControl::fresh(ProviderOperation::SkillList)?.context();
        let span = self.register_query_operation(&operation, &context).await?;
        let read = self
            .binding_collection
            .lease()
            .adapter()
            .skill_list(operation, context);
        trace(ProviderOperation::SkillList, read)
            .instrument(span)
            .await
    }

    /// Assign override keys only to rows returned by this provider.
    pub(crate) async fn reported_skills(
        &self,
        context: forge_provider_api::QueryContext,
    ) -> crate::error::Result<Vec<provider::SkillDefinition>> {
        let mut skills =
            tokio::time::timeout(std::time::Duration::from_secs(30), self.skill_list(context))
                .await
                .map_err(|_| {
                    crate::error::HarnessError::Rejected(
                        "skill discovery exceeded 30 seconds".into(),
                    )
                })??;
        for skill in &mut skills {
            skill
                .resource_id
                .get_or_insert_with(|| format!("native:{}:{}", self.descriptor().kind, skill.name));
        }
        Ok(skills)
    }

    /// Read configured definitions or observed readiness without hidden configuration writes.
    pub async fn mcp_list(
        &self,
        query: forge_provider_api::McpQuery,
    ) -> Result<Vec<provider::McpDefinition>, ProviderError> {
        self.ensure_admission(ProviderOperation::McpList)?;
        let context = OperationControl::fresh(ProviderOperation::McpList)?.context();
        let span = self
            .register_query_operation(&context, query.context())
            .await?;
        let read = self
            .binding_collection
            .lease()
            .adapter()
            .mcp_list(context, query);
        trace(ProviderOperation::McpList, read)
            .instrument(span)
            .await
    }

    /// Inspect or save a future instruction exclusion for the current Copilot binding.
    pub(crate) async fn instruction_catalog(
        &self,
        request: &provider::ProviderSessionSettings,
        selection: Option<forge_provider_api::catalog::InstructionSelection>,
    ) -> crate::error::Result<Vec<forge_provider_api::catalog::InstructionSource>> {
        crate::error::ensure!(
            self.descriptor().kind.as_str() == "copilot",
            "/instructions is not supported for {}.",
            self.descriptor().label
        );
        let query = self.query_context(request).await?;
        let forge_provider_api::QueryContext::Binding(binding) = &query else {
            crate::error::bail!(
                "Copilot is not connected yet. Open /instructions once the session connects."
            );
        };
        let context = OperationControl::fresh(ProviderOperation::Inspect)?.context();
        let span = self.register_query_operation(&context, &query).await?;
        let read = self
            .binding_collection
            .session(binding)
            .instruction_list(context);
        let mut sources = trace(ProviderOperation::Inspect, read)
            .instrument(span)
            .await?;
        let workspace = Path::new(&request.workspace);
        let preference = crate::history::preferences::WorkspaceExclusion::CopilotInstruction;
        let paths = match selection {
            Some(selection) => {
                let source = sources
                    .iter()
                    .find(|source| source.id == selection.id)
                    .context("Instruction source is no longer available")?;
                preference.set(&self.root, workspace, &source.path, selection.excluded)?
            }
            None => preference.load(&self.root, workspace)?,
        };
        for source in &mut sources {
            source.excluded = paths.contains(&source.path);
        }
        Ok(sources)
    }

    /// Read account and session usage only from the current native binding.
    pub(crate) async fn usage_read(
        &self,
        request: &provider::ProviderSessionSettings,
    ) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
        self.read_bound_usage(request, |native, context| async move {
            native.usage_read(context).await
        })
        .await
    }

    /// Read billing for the main binding or a history-owned Copilot session.
    pub(crate) async fn usage_breakdown(
        &self,
        request: &provider::ProviderSessionSettings,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<forge_provider_api::usage::NativeUsageBreakdown>, ProviderError> {
        let target = target.cloned();
        self.read_bound_usage(request, move |native, context| async move {
            native
                .usage_breakdown(context, target.as_ref(), include_token_credits)
                .await
        })
        .await
    }

    /// Capture one live binding for inspection.
    pub(crate) async fn context_target(
        &self,
        request: &provider::ProviderSessionSettings,
    ) -> Result<Option<BindingId>, ProviderError> {
        Ok(match self.query_context(request).await? {
            forge_provider_api::QueryContext::Binding(binding) => Some(binding),
            forge_provider_api::QueryContext::Workspace(_) => None,
        })
    }

    /// Read context accounting under the exact conversation's inspection lifetime.
    pub(crate) async fn context_breakdown(
        &self,
        request: &provider::ProviderSessionSettings,
        expected: &BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        let operation = ProviderOperation::Inspect;
        self.ensure_admission(operation)?;
        let identity = request.inspection_thread()?;
        self.read_current_binding(operation, request, &identity, expected, |native, context| async move {
            native.context_breakdown(context).await
        })
        .await
    }

    /// Read live todos only while the requesting turn still owns this binding.
    pub async fn get_todos(
        &self,
        identity: &ThreadIdentity,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        let operation = ProviderOperation::GetTodos;
        self.ensure_admission(operation)?;
        let (_, _permit) = self
            .reserve_binding_read(operation, identity, Some(binding))
            .await?;
        let read = TodoRead::start(operation)?;
        let context = read.context();
        let span = self
            .register_binding_operation(&context, binding, Some(identity))
            .await?;
        let read = self.binding_collection.session(binding).get_todos(context);
        trace(operation, read).instrument(span).await
    }

    /// Read terminals from an existing exact binding without opening a missing session.
    pub async fn terminal_list(
        &self,
        request: provider::ProviderSessionSettings,
    ) -> Result<provider::terminal::TerminalInventory, ProviderError> {
        self.ensure_admission(ProviderOperation::TerminalList)?;
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::TerminalList,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        // A thread opens its binding on input and has no native terminals before open.
        let thread = self.threads.lock().await.get(&identity).cloned();
        let Some(bound) = thread.as_ref().and_then(|thread| thread.open_binding.get()) else {
            return Ok(provider::terminal::TerminalInventory::complete(Vec::new()));
        };
        if bound.is_retiring() {
            return Ok(
                if bound.has_retired()
                {
                    provider::terminal::TerminalInventory::complete(Vec::new())
                } else {
                    provider::terminal::TerminalInventory::opening()
                },
            );
        }
        self.retain_binding_operation(
            ProviderOperation::TerminalList,
            &identity,
            None,
            |native, context| async move { native.terminal_list(context).await },
        )
        .await?
    }

    /// Stop an opaque terminal only in the explicitly selected live binding.
    pub async fn terminal_terminate(
        &self,
        request: provider::ProviderSessionSettings,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::TerminalTerminate)?;
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::TerminalTerminate,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let terminal = terminal.clone();
        self.retain_binding_operation(
            ProviderOperation::TerminalTerminate,
            &identity,
            None,
            move |native, context| async move { native.terminal_terminate(context, &terminal).await },
        )
        .await?
    }

    /// Accept usage only while the same binding remains current.
    async fn read_bound_usage<T, F>(
        &self,
        request: &provider::ProviderSessionSettings,
        read: impl FnOnce(
            forge_provider_api::registry::ProviderSession,
            forge_provider_api::OperationContext,
        ) -> F + Send + 'static,
    ) -> Result<Option<T>, ProviderError>
    where
        T: Send + 'static,
        F: std::future::Future<Output = Result<Option<T>, ProviderError>> + Send + 'static,
    {
        let operation = ProviderOperation::UsageRead;
        self.ensure_admission(operation)?;
        let forge_provider_api::QueryContext::Binding(expected) = self.query_context(request).await?
        else {
            return Ok(None);
        };
        let thread = request.thread().map_err(|error| {
            failure_with_source(operation, ProviderErrorKind::Rejected, error)
        })?;
        self.read_current_binding(operation, request, &thread, &expected, read)
            .await
    }

    /// Check that discovery still refers to this thread's current binding.
    async fn read_current_binding<T, F>(
        &self,
        operation: ProviderOperation,
        request: &provider::ProviderSessionSettings,
        identity: &ThreadIdentity,
        expected: &BindingId,
        read: impl FnOnce(
            forge_provider_api::registry::ProviderSession,
            forge_provider_api::OperationContext,
        ) -> F + Send + 'static,
    ) -> Result<T, ProviderError>
    where
        T: Send + 'static,
        F: std::future::Future<Output = Result<T, ProviderError>> + Send + 'static,
    {
        let result = self
            .retain_binding_operation(operation, identity, Some(expected), read)
            .await?;
        match self.query_context(request).await? {
            forge_provider_api::QueryContext::Binding(binding) if &binding == expected => result,
            _ => Err(failure(operation, ProviderErrorKind::BindingClosed)),
        }
    }

    /// Keep a binding read alive even when its caller drops.
    /// Return the native result separately so discovery can validate its binding after the read.
    async fn retain_binding_operation<T, F>(
        &self,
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
        let (binding, read) = self
            .reserve_binding_read(operation, identity, expected)
            .await?;
        let context = OperationControl::fresh(operation)?.context();
        let span = self
            .register_binding_operation(&context, &binding, Some(identity))
            .await?;
        let native = self.binding_collection.session(&binding);
        read
            .run(operation, span, move || work(native, context))
            .await
    }

    /// Retain a read operation without delaying immediate native admission revocation.
    pub(super) async fn reserve_binding_read(
        &self,
        operation: ProviderOperation,
        identity: &ThreadIdentity,
        expected: Option<&BindingId>,
    ) -> Result<(BindingId, BindingRead), ProviderError> {
        let thread = self
            .threads
            .lock()
            .await
            .get(identity)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderErrorKind::SessionMissing))?;
        BindingRead::acquire(thread, operation, expected)
    }

    /// Register discovery only when its explicit query targets an existing binding.
    async fn register_query_operation(
        &self,
        context: &forge_provider_api::OperationContext,
        query: &forge_provider_api::QueryContext,
    ) -> Result<tracing::Span, ProviderError> {
        match query {
            forge_provider_api::QueryContext::Binding(binding) => {
                let span = self
                    .register_binding_operation(context, binding, None)
                    .await?;
                self.binding_collection
                    .lease()
                    .admit(ProviderOperation::Inspect, Some(binding))?;
                Ok(span)
            }
            forge_provider_api::QueryContext::Workspace(_) => {
                Ok(self.operation_span(Some(context), None, None, "workspace"))
            }
        }
    }

    fn operation_span(
        &self,
        context: Option<&forge_provider_api::OperationContext>,
        identity: Option<&ThreadIdentity>,
        binding: Option<&BindingId>,
        method: &'static str,
    ) -> tracing::Span {
        tracing::trace_span!(
            "adapter",
            provider = self.descriptor().kind.as_str(),
            operation_id = context.map(|context| context.id().as_str()),
            session_id = identity.map(|identity| identity.session_id().as_str()),
            binding_id = binding.map(BindingId::as_str),
            method,
        )
    }

    /// Register an operation against its retained binding before calling the adapter.
    pub(super) async fn register_binding_operation(
        &self,
        context: &forge_provider_api::OperationContext,
        binding: &BindingId,
        expected_thread: Option<&ThreadIdentity>,
    ) -> Result<tracing::Span, ProviderError> {
        let threads = self.threads.lock().await;
        let matches_binding = |thread: &ProviderThread| {
            thread.open_binding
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
        self.operations.register(
            context.id().clone(),
            forge_provider_api::EventScope::Binding {
                thread_id: identity.thread_id(),
            },
            Some(binding.clone()),
        )?;
        Ok(self.operation_span(Some(context), Some(identity), Some(binding), "binding"))
    }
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
struct TodoRead(OperationControl);

impl TodoRead {
    /// Create the cancellation scope for one live todo refresh.
    fn start(operation: ProviderOperation) -> Result<Self, ProviderError> {
        OperationControl::fresh(operation).map(Self)
    }

    /// Borrow the operation's cancellation state for native dispatch.
    fn context(&self) -> OperationContext {
        self.0.context()
    }
}

impl Drop for TodoRead {
    /// Signal cancellation when the live turn discards its outstanding read.
    fn drop(&mut self) {
        self.0.cancel();
    }
}
