use crate::error::Context;
use super::{
    NativeEventSource, NativeInterrupt, ProviderPrompt, submission::Submission, threads::ThreadHandle,
    turn_callbacks::NativeInputAdmission,
};
use forge_provider_api::{
    Compaction, InvocationScope, OperationId, ProviderSessionId, submission::SendTracker,
};
use forge_provider_bindings::input::input_rejection;
use std::sync::atomic::Ordering;
use tracing::Instrument;
use super::ProviderLockError;
use crate::session::provider::ThreadScope;
use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;

use crate::session::provider::ThreadIdentity;
use forge_provider_api::{
    BindingId, ProviderError,
    error::{ProviderErrorKind, ProviderOperation, ProviderOperationError},
    events::EventSendError,
    session::{HostToolEndpoint, ResourceLease, ResourceOverrides, SessionMode, SessionRequest},
};
use tokio::sync::{Mutex, OnceCell, watch};

use crate::session::tools::mcp_endpoint::BindingTools;
use crate::session::tools::mcp_server::McpServer;

use super::{
    ProviderInput, ProviderRequest,
    operation::{OperationControl, trace},
};

use forge_provider_api::error::combine_errors;
mod binding_progress;
use binding_progress::BindingProgress;
mod configuration;
pub(crate) use configuration::SettingsChange;
pub(crate) use configuration::ThreadConfiguration;
pub(crate) use configuration::ThreadSettings;
mod event_reader;
pub(super) use event_reader::StopReading;
use event_reader::ThreadEvents;
mod fork_open;
mod history_operation;
mod input;
mod interrupt;
mod native_binding;
use native_binding::NativeBinding;
mod native_read;
pub(super) mod recovery;

#[cfg(test)]
pub(super) mod tests;

use super::events::QueueItem;
use forge_provider_bindings::binding::BindingCollection;
use forge_provider_bindings::binding_events::binding_metadata;
use forge_provider_bindings::ownership::NativeBindingStatus;

/// Connect one provider to its open threads, callbacks and native event streams.
pub struct Provider {
    startup_resources: configuration::StartupResources,
    utility: super::text_generation::TextGenerationJobs,
    history_operations: history_operation::HistoryOperations,
    root: std::path::PathBuf,
    threads: Mutex<HashMap<ThreadIdentity, Arc<ProviderThread>>>,
    binding_collection: Arc<BindingCollection>,
    /// All operations take this gate shared while setting up local thread state.
    /// Only shutdown takes it exclusively, after interrupting native waits.
    /// This keeps one session's slow provider call from blocking another session.
    admission: tokio::sync::RwLock<()>,
    resource_admission: tokio::sync::RwLock<()>,
    closed: Arc<std::sync::atomic::AtomicBool>,
}

impl Provider {
    /// Borrow the selected provider's baseline identity and registry capabilities.
    pub fn descriptor(&self) -> &forge_provider_api::ProviderDescriptor {
        self.binding_collection.lease().registered().descriptor()
    }

    /// Adapt deterministic provider controls without exposing any native protocol.
    pub(crate) fn mock_response_control(
        &self,
    ) -> Option<super::mock_response::MockResponseControl> {
        self.binding_collection
            .lease()
            .registered()
            .test_control()
            .cloned()
            .map(super::mock_response::MockResponseControl::new)
    }

    /// Acquire a native instance with callbacks and session routing scoped to this bridge.
    pub(crate) fn acquire(
        instances: &forge_provider_api::registry::ProviderInstanceRegistry,
        purpose: forge_provider_api::registry::ProviderPurpose,
        launch: forge_provider_api::ProviderLaunch,
        root: std::path::PathBuf,
        workspace: &Path,
    ) -> Result<Arc<Self>, ProviderError> {
        let canonical_root = dunce::canonicalize(&root).unwrap_or_else(|_| root.clone());
        let canonical_workspace =
            dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
        let process_root = canonical_root.clone();
        let instance = instances
            .with_processes(move || super::processes::ProviderProcesses::new(&process_root))
            .acquire(
                launch,
                crate::history::state::directory(&canonical_root),
                &canonical_workspace,
                purpose,
            )?;
        Ok(Arc::new(Self::from_lease(instance, root)))
    }

    /// Create a provider with fresh thread state after the registry selects a replacement.
    pub(crate) fn replacement(
        &self,
        instances: &forge_provider_api::registry::ProviderInstanceRegistry,
        launch: forge_provider_api::ProviderLaunch,
        workspace: &Path,
    ) -> Result<Arc<Self>, ProviderError> {
        let root = dunce::canonicalize(&self.root).unwrap_or_else(|_| self.root.clone());
        let workspace = dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
        let process_root = root.clone();
        let lease = instances
            .with_processes(move || super::processes::ProviderProcesses::new(&process_root))
            .replacement(
                self.binding_collection.lease(),
                launch,
                crate::history::state::directory(&root),
                &workspace,
            )?;
        Ok(Arc::new(Self::from_lease(lease, self.root.clone())))
    }

    /// Open or resume native history without creating an exchange.
    pub(crate) async fn thread_open(
        &self,
        request: ProviderRequest,
    ) -> Result<Option<forge_provider_api::ProviderSessionId>, ProviderError> {
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        // An open holds the provider gate through native initialization; shutdown cancels the
        // pending open before it waits for the gate.
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        self.admit_binding_open(&identity)?;
        let thread = self.thread(identity.clone()).await;
        let bound = self
            .open_binding(&identity, &thread, &request, &request.access)
            .await?;
        Ok(bound.binding.provider_session_id.clone())
    }

    /// Report a conversation-owned open that has entered the adapter.
    pub(crate) async fn opening_pending(&self, identity: &ThreadIdentity) -> bool {
        self.threads
            .lock()
            .await
            .get(identity)
            .is_some_and(|thread| thread.open_operation.pending_id().is_some())
    }

    /// Forward a title while this binding still matches the requested thread.
    pub(crate) fn thread_rename(&self, identity: &ThreadIdentity, binding: &BindingId, name: &str) {
        if matches!(
            self.binding_source_status(binding, identity, None),
            Ok(NativeBindingStatus::Active)
        ) {
            tracing::trace!(
                event_name = "adapter.notification",
                direction = "outgoing",
                provider = self.descriptor().kind.as_str(),
                session_id = identity.session_id().as_str(),
                binding_id = binding.as_str(),
                method = "thread_rename",
            );
            self.binding_collection.session(binding).thread_rename(name);
        }
    }

    /// Run bounded isolated generation through the shared retained utility lifecycle.
    pub(crate) async fn generate_text(
        &self,
        workspace: String,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
        history: &str,
    ) -> Result<String, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        let manifest = forge_provider_api::capability::CapabilityManifest::from_descriptor(
            self.descriptor().clone(),
        );
        let request = Self::generation_request(
            &manifest,
            workspace,
            purpose,
            selection,
            purpose.input(history),
        )?;
        self.utility
            .generate(
                self.binding_collection.lease().clone(),
                self.generation_access(),
                request,
                None,
            )
            .await
    }

    /// Prepare a temporary conversation owned by the repository generation runtime.
    pub(crate) fn prepare_text_generation(
        &self,
        workspace: String,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
    ) -> Result<super::text_generation::PreparedGeneration, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        let manifest = forge_provider_api::capability::CapabilityManifest::from_descriptor(
            self.descriptor().clone(),
        );
        let request =
            Self::generation_request(&manifest, workspace, purpose, selection, String::new())?;
        self.utility.prepare(
            self.binding_collection.lease().clone(),
            self.generation_access(),
            request,
            true,
        )
    }

    /// Check whether the registry has revoked native admission.
    pub(crate) fn session_lost(&self) -> bool {
        self.binding_collection.lease().invalidated()
    }

    /// Join disposal of the pinned generation without initiating another shutdown.
    pub(crate) async fn await_disposal(&self) -> Result<(), ProviderError> {
        self.binding_collection.lease().confirm_recovery().await?;
        self.binding_collection.confirm_collection();
        Ok(())
    }

    /// Keep existing bindings while excluding new opens on an unhealthy instance.
    pub(crate) fn accepts_new_bindings(&self) -> bool {
        self.binding_collection.lease().healthy()
    }

    /// Join the retiring binding's relay after the registry stops native events.
    /// The session must keep reading events while the relay drains.
    pub(super) async fn join_lost_event_reader(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<(), ProviderError> {
        let thread = self.threads.lock().await.get(identity).cloned();
        self.await_disposal().await?;
        let Some(bound) = thread.as_ref().and_then(|thread| thread.open_binding.get()) else {
            return Ok(());
        };
        bound.collect_lost_relay().await
    }

    /// Validate exact original provenance before applying mutable native session metadata.
    pub(crate) fn binding_source_status(
        &self,
        binding: &BindingId,
        identity: &ThreadIdentity,
        thread: Option<&forge_provider_api::ThreadId>,
    ) -> Result<NativeBindingStatus, ProviderError> {
        self.binding_collection
            .binding_source_status(binding, identity, thread)
    }

    /// Resolve events only to an exact previously registered native child scope.
    pub(crate) fn child_scope(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<super::ChildAgentBinding, ProviderError> {
        self.binding_collection.child_scope(scope)
    }

    #[cfg(test)]
    pub(super) fn new(
        registration: forge_provider_api::registry::RegisteredProvider,
        root: std::path::PathBuf,
    ) -> Self {
        Self::from_lease(
            forge_provider_api::registry::ProviderLease::dedicated(registration),
            root,
        )
    }

    /// Verify that the initial native open and session admission share the captured settings.
    pub(crate) fn check_startup_resources(
        &self,
        identity: &ThreadIdentity,
    ) -> crate::error::Result<()> {
        self.startup_resources.check(identity, self.descriptor())
    }

    /// Keep opening selections when the native binding has no live resource mutation.
    pub(super) fn retains_resource_snapshot(&self) -> bool {
        use forge_provider_api::capability::CapabilityId;
        let manifest =
            forge_provider_api::CapabilityManifest::from_descriptor(self.descriptor().clone());
        self.descriptor().capability.integration.native_resources
            && [CapabilityId::SkillMutation, CapabilityId::McpMutation]
                .into_iter()
                .all(|id| !manifest.supports(id))
    }

    /// Close the requested thread and collect its outstanding native work.
    pub(crate) async fn close_thread(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<Option<BindingId>, ProviderError> {
        if let Some(thread) = self.threads.lock().await.get(identity).cloned() {
            thread
                .event_progress
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clear_configuration();
            thread
                .closing
                .store(true, std::sync::atomic::Ordering::Release);
            if let Some(registry) = thread
                .event_progress
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .ownership()
            {
                registry
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .retire();
            }
            thread.event_progress.changed.notify_waiters();
            thread.open_operation.cancel();
            if let Some(bound) = thread.open_binding.get() {
                bound.mark_retiring();
            }
            for callbacks in thread.turn_callbacks.lock().await.values() {
                callbacks.cancel();
            }
        }
        // Close locks only this thread. Other threads keep running.
        let _admission = self.provider_shared().await;
        let _thread_lock = self
            .lock_thread_exclusive(ProviderOperation::ThreadClose, identity, None)
            .await?;
        recovery::retire_thread(self, identity).await
    }

    /// Collect all bindings and preserve every distinct cleanup failure.
    pub(crate) async fn shutdown(&self) -> Result<(), ProviderError> {
        self.closed
            .store(true, std::sync::atomic::Ordering::Release);
        self.history_operations.close();
        recovery::collect_bindings(self).await
    }

    /// Close the thread first. Escalate failed collection to its provider instance.
    pub(crate) async fn retire_interrupted_binding(
        &self,
        identity: &ThreadIdentity,
        engine: &ThreadHandle,
    ) -> Result<(), ProviderError> {
        // The unanswered interrupt can still hold the execution driver. Revoke its
        // dispatch before closing the binding, independently of native escalation.
        engine.begin_forced_stop();
        let primary = match self.close_binding_before_shutdown(identity).await {
            Ok(_) => return Ok(()),
            Err(error) => error,
        };
        match self.recover_retained_binding(identity, &primary).await {
            Ok(true) => Ok(()),
            Ok(false) => Err(primary),
            Err(secondary) => Err(primary.with_secondary(secondary)),
        }
    }

    /// Give the affected session a bounded opportunity to close before shutting down its instance.
    pub(in crate::session::provider) async fn close_binding_before_shutdown(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<Option<BindingId>, ProviderError> {
        if self.session_lost() {
            self.await_disposal().await?;
        }
        tokio::time::timeout(recovery::SESSION_CLOSE_DEADLINE, self.close_thread(identity))
            .await
            .map_err(|_| {
                ProviderError::failure(ProviderOperation::ThreadClose, ProviderErrorKind::Timeout)
            })?
    }

    /// Escalate only if graceful retirement left native work uncollected.
    pub(crate) async fn recover_retained_binding(
        &self,
        identity: &ThreadIdentity,
        primary: &ProviderError,
    ) -> Result<bool, ProviderError> {
        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return Ok(false);
        };
        if !thread.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Ok(false);
        }
        let native_retained = match thread.open_binding.get() {
            Some(bound) => !bound.has_retired(),
            None => thread.open_operation.pending_id().is_some(),
        };
        if !native_retained
            && thread
                .processes
                .as_ref()
                .is_none_or(|processes| processes.finish().is_ok())
        {
            return Ok(false);
        }
        recovery::shutdown_retained_instance(self, identity, primary).await?;
        Ok(true)
    }

    /// Remove the thread after failed collection and confirmed instance shutdown.
    pub(crate) async fn recover_uncollected_binding(
        &self,
        identity: &ThreadIdentity,
        engine: Option<&ThreadHandle>,
        primary: &ProviderError,
    ) -> Result<(), ProviderError> {
        if let Some(engine) = engine {
            engine.begin_forced_stop();
        }
        if !self.recover_retained_binding(identity, primary).await? {
            self.close_binding_before_shutdown(identity).await?;
            return Ok(());
        }
        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return Ok(());
        };
        let Some(bound) = thread.open_binding.get() else {
            self.close_binding_before_shutdown(identity).await?;
            return Ok(());
        };
        if let Some(processes) = &thread.processes {
            processes.finish().map_err(process_cleanup_failure)?;
        }
        self.threads.lock().await.remove(identity);
        bound
            .relay_stop
            .send_replace(Some(bound.registrations.watermark()));
        if let Ok(mut relay) = bound.relay.try_lock()
            && let Some(task) = relay.take()
        {
            task.abort();
        }
        self.binding_collection
            .record_retired(identity, bound.binding.id.clone());
        Ok(())
    }

    /// Read the adapter's report for this thread without opening or replacing its binding.
    pub(crate) async fn capability_report(
        &self,
        identity: &ThreadIdentity,
    ) -> Result<forge_provider_api::CapabilityManifest, ProviderError> {
        use forge_provider_api::capability::CapabilitySource;

        self.ensure_admission(ProviderOperation::Inspect)?;
        let closed = || failure(ProviderOperation::Inspect, ProviderErrorKind::BindingClosed);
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
        let span = native_read::operation_span(self, None, Some(identity), binding_id, "capabilities");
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
        match (
            binding,
            current.and_then(|thread| thread.open_binding.get()),
        ) {
            (None, None) if report.source == CapabilitySource::Registration => Ok(report),
            (Some(original), Some(active))
                if std::ptr::eq(original, active)
                    && !active.is_retiring()
                    && report.source == CapabilitySource::Binding =>
            {
                // Show only metadata the session has consumed during admission.
                let events = current
                    .ok_or_else(closed)?
                    .event_progress
                    .state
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

    /// Select discovery context without opening or reconfiguring a session.
    pub(crate) async fn query_context(
        &self,
        request: &super::ProviderSessionSettings,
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
            match threads
                .get(&identity)
                .and_then(|thread| thread.open_binding.get())
            {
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
        let span = native_read::query_operation_span(self, &context, &query).await?;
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
    pub(crate) async fn model_list(
        &self,
        context: forge_provider_api::QueryContext,
    ) -> Result<Vec<super::ProviderModel>, ProviderError> {
        self.model_list_before(context, None).await
    }

    /// Preserve an enclosing configuration deadline while ordinary discovery receives its own budget.
    pub(crate) async fn model_list_before(
        &self,
        query: forge_provider_api::QueryContext,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<Vec<super::ProviderModel>, ProviderError> {
        self.ensure_admission(ProviderOperation::ModelList)?;
        let operation = OperationControl::fresh(ProviderOperation::ModelList)?;
        let context = match deadline {
            Some(deadline) => operation.context().bounded_by(deadline),
            None => operation.context(),
        };
        context.check_admission(ProviderOperation::ModelList)?;
        let span = native_read::query_operation_span(self, &context, &query).await?;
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
    pub(crate) async fn skill_list(
        &self,
        context: forge_provider_api::QueryContext,
    ) -> Result<Vec<super::SkillDefinition>, ProviderError> {
        self.ensure_admission(ProviderOperation::SkillList)?;
        let operation = OperationControl::fresh(ProviderOperation::SkillList)?.context();
        let span = native_read::query_operation_span(self, &operation, &context).await?;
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
    ) -> crate::error::Result<Vec<super::SkillDefinition>> {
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
    pub(crate) async fn mcp_list(
        &self,
        query: forge_provider_api::McpQuery,
    ) -> Result<Vec<super::McpDefinition>, ProviderError> {
        self.ensure_admission(ProviderOperation::McpList)?;
        let context = OperationControl::fresh(ProviderOperation::McpList)?.context();
        let span = native_read::query_operation_span(self, &context, query.context()).await?;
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
        request: &super::ProviderSessionSettings,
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
        let span = native_read::query_operation_span(self, &context, &query).await?;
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
        request: &super::ProviderSessionSettings,
    ) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
        native_read::read_bound_usage(self, request, |native, context| async move {
            native.usage_read(context).await
        })
        .await
    }

    /// Read billing for the main binding or a history-owned Copilot session.
    pub(crate) async fn usage_breakdown(
        &self,
        request: &super::ProviderSessionSettings,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<forge_provider_api::usage::NativeUsageBreakdown>, ProviderError> {
        let target = target.cloned();
        native_read::read_bound_usage(self, request, move |native, context| async move {
            native
                .usage_breakdown(context, target.as_ref(), include_token_credits)
                .await
        })
        .await
    }

    /// Capture one live binding for inspection.
    pub(crate) async fn context_target(
        &self,
        request: &super::ProviderSessionSettings,
    ) -> Result<Option<BindingId>, ProviderError> {
        Ok(match self.query_context(request).await? {
            forge_provider_api::QueryContext::Binding(binding) => Some(binding),
            forge_provider_api::QueryContext::Workspace(_) => None,
        })
    }

    /// Read context accounting under the exact conversation's inspection lifetime.
    pub(crate) async fn context_breakdown(
        &self,
        request: &super::ProviderSessionSettings,
        expected: &BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        let operation = ProviderOperation::Inspect;
        self.ensure_admission(operation)?;
        let identity = request.inspection_thread()?;
        native_read::read_current_binding(
            self,
            operation,
            request,
            &identity,
            expected,
            |native, context| async move { native.context_breakdown(context).await },
        )
        .await
    }

    /// Read live todos only while the requesting turn still owns this binding.
    pub(crate) async fn get_todos(
        &self,
        identity: &ThreadIdentity,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        let operation = ProviderOperation::GetTodos;
        self.ensure_admission(operation)?;
        let (_, _permit) = native_read::reserve_binding_read(self, operation, identity, Some(binding))
            .await?;
        let read = native_read::TodoRead::start(operation)?;
        let context = read.context();
        let span = native_read::bound_operation_span(self, &context, binding, Some(identity))
            .await?;
        let read = self.binding_collection.session(binding).get_todos(context);
        trace(operation, read).instrument(span).await
    }

    /// Read terminals from an existing exact binding without opening a missing session.
    pub(crate) async fn terminal_list(
        &self,
        request: super::ProviderSessionSettings,
    ) -> Result<super::terminal::TerminalInventory, ProviderError> {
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
            return Ok(super::terminal::TerminalInventory::complete(Vec::new()));
        };
        if bound.is_retiring() {
            return Ok(if bound.has_retired() {
                super::terminal::TerminalInventory::complete(Vec::new())
            } else {
                super::terminal::TerminalInventory::opening()
            });
        }
        native_read::retain_binding_operation(
            self,
            ProviderOperation::TerminalList,
            &identity,
            None,
            |native, context| async move { native.terminal_list(context).await },
        )
        .await?
    }

    /// Stop an opaque terminal only in the explicitly selected live binding.
    pub(crate) async fn terminal_terminate(
        &self,
        request: super::ProviderSessionSettings,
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
        native_read::retain_binding_operation(
            self,
            ProviderOperation::TerminalTerminate,
            &identity,
            None,
            move |native, context| async move { native.terminal_terminate(context, &terminal).await },
        )
        .await?
    }

    /// Interrupt an invocation that the provider may have received.
    /// The session waits for native settlement and local callback cleanup.
    pub(crate) async fn interrupt_invocation(
        &self,
        scope: InvocationScope,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<(), ProviderError> {
        let missing = || {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderErrorKind::SessionMissing,
            )
        };
        let thread = self
            .threads
            .lock()
            .await
            .get(&scope.thread())
            .cloned()
            .ok_or_else(missing)?;
        let bound = thread.open_binding.get().ok_or_else(missing)?;
        let callbacks = thread
            .turn_callbacks
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned();
        if let Some(callbacks) = &callbacks {
            callbacks.require_scope(&scope)?;
            if callbacks.call_pending() {
                callbacks.cancel();
            }
        }
        interrupt::request(self, &bound.binding.id, &scope, callbacks, progress, |reply| {
            reply.map(Some)
        })
        .await
    }

    /// Collect the preparation of an input that provably never reached the provider.
    /// An uncertain send needs `interrupt_invocation` instead.
    pub(crate) async fn cancel_unsent_invocation(
        &self,
        scope: &InvocationScope,
        progress: Option<watch::Sender<NativeInterrupt>>,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.threads.lock().await.get(&scope.thread()).cloned() else {
            return Ok(());
        };
        let callbacks = thread
            .turn_callbacks
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned();
        let native_input = match &callbacks {
            Some(callbacks) => {
                callbacks.require_scope(scope)?;
                callbacks.cancel()
            }
            None => NativeInputAdmission::Preparing,
        };
        let (NativeInputAdmission::Requested, Some(bound)) =
            (native_input, thread.open_binding.get())
        else {
            // Cancellation excluded native admission, so only local prompt setup can remain.
            return collect_turn_callbacks(callbacks).await;
        };
        interrupt::request(self, &bound.binding.id, scope, callbacks, progress, |reply| {
            match reply {
                // The input was never sent, so an unknown invocation was never installed either.
                Err(ProviderError::Failure { failure, .. })
                    if failure.operation() == ProviderOperation::TurnInterrupt
                        && failure.kind() == ProviderErrorKind::WrongInvocation =>
                {
                    Ok(None)
                }
                reply => reply.map(Some),
            }
        })
        .await
    }

    /// Join local callbacks after provider settlement.
    pub(crate) async fn collect_callbacks(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let Some(thread) = self.threads.lock().await.get(&scope.thread()).cloned() else {
            return Ok(());
        };
        let callbacks = thread
            .turn_callbacks
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned();
        if let Some(callbacks) = &callbacks {
            callbacks.require_scope(scope)?;
        }
        collect_turn_callbacks(callbacks).await
    }

    /// Prove successful native collection ended before the original invocation ever started.
    pub(crate) async fn not_started_error(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<Option<ProviderError>, ProviderError> {
        let (registrations, turn) = interrupt::invocation_registration(self, scope).await?;
        Ok(registrations.not_started_error(&turn))
    }

    /// Wait for the retained invocation to start or report why it could not start.
    pub(crate) async fn wait_start_result(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let (registrations, turn) = interrupt::invocation_registration(self, scope).await?;
        registrations.start_result(&turn).await
    }

    /// Submit the session's admitted input through the provider interface.
    pub(crate) async fn turn_start(
        &self,
        prompt: ProviderPrompt,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let _send_worker = prompt.request.send_tracker.observe_worker();
        let identity = prompt.request.thread().map_err(|error| {
            ProviderError::InputNotConsumed(Some(Box::new(failure_with_source(
                ProviderOperation::TurnStart,
                ProviderErrorKind::Rejected,
                error,
            ))))
        })?;
        input::start(self, identity, prompt, scope).await
    }

    /// Send a queued steer to its original thread and invocation.
    pub(crate) async fn turn_steer(
        &self,
        identity: &ThreadIdentity,
        scope: forge_provider_api::InvocationScope,
        submission: &Arc<Submission>,
        send_tracker: &SendTracker,
    ) -> Result<(), ProviderError> {
        let admission = self.provider_shared().await;
        let thread_lock = self.lock_thread_shared(identity).await;
        let (binding, request) = input::prepare_steering(self, identity, scope, submission, send_tracker)
            .await
            .map_err(|error| {
                ProviderError::InputNotConsumed(Some(Box::new(
                    error.for_operation(ProviderOperation::TurnSteer),
                )))
            })?;
        let operation = OperationControl::fresh(ProviderOperation::TurnSteer)?;
        let context = operation.context();
        // Release admission before the native steer, as `turn_start` does. Some providers answer
        // a steer only when the whole turn ends, and holding admission that long would queue
        // configuration and close behind it. The steered invocation stays registered, so close and
        // shutdown still cancel it and native close ends the outstanding steer.
        drop(thread_lock);
        drop(admission);
        super::operation::run(
            ProviderOperation::TurnSteer,
            &context,
            request.scope.clone().into(),
            Some(binding.clone()),
            self.binding_collection
                .session(&binding)
                .turn_steer(context.clone(), request),
        )
        .await
        .map_err(|error| input_rejection(ProviderOperation::TurnSteer, error))
    }

    /// Rewind the native thread so it ends at `after`, opening or resuming its binding.
    ///
    /// Each call is a fresh operation: the native rewind is idempotent, so a repeated rollback after
    /// an uncertain failure sends the same request rather than replaying a retained outcome.
    pub(crate) async fn thread_rewind(
        &self,
        request: ProviderRequest,
        after: Option<String>,
    ) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadRewind)?;
        let rejected = || failure(ProviderOperation::ThreadRewind, ProviderErrorKind::Rejected);
        let after = after
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|error| rejected().with_source(error))?;
        let identity = request
            .thread()
            .map_err(|error| rejected().with_source(error))?;
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        self.admit_binding_open(&identity)?;
        let thread = self.thread(identity.clone()).await;
        let bound = self
            .open_binding(&identity, &thread, &request, &request.access)
            .await?;
        history_operation::rewind_at_binding(self, identity, bound.binding.id.clone(), after)
            .await
    }

    /// Compact the thread and read its events through the end of the compaction.
    pub(crate) async fn thread_compact(
        &self,
        request: super::ProviderCompactionRequest,
    ) -> Result<Compaction, ProviderError> {
        let identity = request.request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadCompact,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        self.ensure_admission(ProviderOperation::ThreadCompact)?;
        self.admit_binding_open(&identity)?;
        let control = OperationControl::new(
            ProviderOperation::ThreadCompact,
            OperationId::new(request.id)?,
        )?;
        let thread = self.thread(identity.clone()).await;
        let bound = self
            .open_binding(
                &identity,
                &thread,
                &request.request,
                &request.request.access,
            )
            .await?;
        // Compaction summarizes delivered context, so the next turn sends it again.
        thread.clear_context();
        let context = control.context();
        let compaction = history_operation::compact_at_binding(
            self,
            &context,
            identity,
            &bound.binding.id,
            &thread.event_progress,
        );
        tokio::pin!(compaction);
        tokio::select! {
            result = &mut compaction => result,
            () = self.history_operations.closing.cancelled() => {
                control.cancel();
                compaction.await
            }
        }
    }

    /// Copy the requested native history for a new session to resume.
    pub(crate) async fn thread_fork(
        &self,
        request: super::ProviderForkRequest,
    ) -> Result<ProviderSessionId, ProviderError> {
        let _source_thread = request.source.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadFork,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let _admission = self.provider_shared().await;
        self.ensure_admission(ProviderOperation::ThreadFork)?;
        // The same attempt observes one native copy instead of creating another.
        let id = forge_provider_api::OperationId::new(format!(
            "fork/{}/{}",
            request.target.thread_id(),
            request.attempt_id
        ))?;
        self.history_operations
            .fork(
                &self.binding_collection,
                id,
                fork_open::prepare_fork_request(self, request),
            )
            .await
    }

    /// Check the open conversation without asking the adapter to inspect it again.
    pub(crate) async fn supports_live_fork(&self, identity: &ThreadIdentity) -> bool {
        use forge_provider_api::capability::CapabilityId;

        let Some(thread) = self.threads.lock().await.get(identity).cloned() else {
            return false;
        };
        thread.open_binding.get().is_some()
            && thread
                .event_progress
                .state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .capabilities()
                .is_some_and(|manifest| manifest.supports(CapabilityId::LiveFork))
    }

    /// Take the thread's only consumer before opening the provider or sending input.
    pub(crate) async fn session_events(
        &self,
        identity: ThreadIdentity,
    ) -> Result<ThreadEvents, ProviderError> {
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::Rejected,
            ));
        }
        let thread = self.thread(identity).await;
        let result = thread.receiver.lock().await.take();
        result.ok_or_else(|| {
            ProviderError::from(ProviderOperationError::new(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::Rejected,
            ))
        })
    }

    /// Apply a consumed event's binding metadata and release watermark waiters.
    pub(crate) async fn event_consumed(
        &self,
        source: &NativeEventSource,
    ) -> Result<(), ProviderError> {
        let thread = event_reader::thread_for_binding(self, &source.binding_id).await?;
        let mut state = thread
            .event_progress
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if !state.consume(source.sequence)? {
            return Ok(());
        }
        drop(state);
        thread.event_progress.changed.notify_waiters();
        Ok(())
    }

    /// Discard a refused event's metadata and unblock waiters for that stream position.
    pub(crate) async fn event_rejected(
        &self,
        source: &NativeEventSource,
    ) -> Result<(), ProviderError> {
        let thread = event_reader::thread_for_binding(self, &source.binding_id).await?;
        let mut state = thread
            .event_progress
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if !state.reject(source.sequence)? {
            return Ok(());
        }
        drop(state);
        thread.event_progress.changed.notify_waiters();
        Ok(())
    }

    /// Wait for authoritative event consumption through the operation's last event sequence.
    pub(crate) async fn wait_watermark(
        &self,
        identity: &ThreadIdentity,
        watermark: forge_provider_api::EventSequence,
    ) -> Result<(), ProviderError> {
        let thread = self
            .threads
            .lock()
            .await
            .get(identity)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::SessionMissing,
                )
            })?;
        thread.event_progress.wait_for_watermark(watermark).await
    }

    /// Reuse the configuration already read during session admission on its first binding open.
    pub(crate) fn seed_startup_resources(
        &self,
        session: &crate::session::SessionInfo,
        cache: crate::settings::SettingsCache,
        snapshot: Arc<crate::settings::WorkspaceSettings>,
        selection: crate::settings::PortableSettings,
    ) {
        self.startup_resources
            .seed(session, cache, snapshot, selection);
    }

    /// Remove the captured resource selection when the root thread closes.
    pub(crate) fn clear_startup_resources(&self, identity: &ThreadIdentity) {
        self.startup_resources.clear(identity);
    }

    /// Advance the captured version when the expected default is saved.
    pub(crate) fn seed_startup_preference(
        &self,
        session: &crate::session::SessionInfo,
        choice: &crate::session::HarnessPreference,
    ) -> crate::error::Result<()> {
        self.startup_resources
            .seed_preference(session, choice, &self.root)
    }

    /// Apply settings to the current thread or defer them until it opens.
    pub(crate) async fn thread_configure(
        &self,
        identity: &ThreadIdentity,
        desired: ThreadConfiguration,
        selection: &crate::settings::PortableSettings,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<ThreadSettings, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadConfigure)?;
        // Wait for this thread's operations only until the configuration deadline.
        let _admission = self
            .provider_shared_before(ProviderOperation::ThreadConfigure, deadline)
            .await?;
        let _thread_lock = self
            .lock_thread_exclusive(ProviderOperation::ThreadConfigure, identity, deadline)
            .await?;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Rejected,
            ));
        }
        let thread = self.threads.lock().await.get(identity).cloned();
        let Some(thread) = thread else {
            return Ok(ThreadSettings::OnOpen);
        };
        if thread.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::BindingClosed,
            ));
        }
        // Initialization reads committed settings; no native configuration exists to mutate yet.
        let Some(bound) = thread.open_binding.get() else {
            return Ok(ThreadSettings::OnOpen);
        };
        if bound.is_retiring() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::BindingClosed,
            ));
        }
        SettingsChange::apply(self, identity, &thread, bound, desired, selection, deadline)
            .await
            .map(ThreadSettings::Applied)
    }

    /// Commit a resource setting against the same binding admission that samples it on open.
    pub(crate) async fn commit_resource_settings<T>(
        &self,
        request: super::ProviderSessionSettings,
        changes: &[forge_provider_api::capability::CapabilityId],
        commit: impl FnOnce() -> crate::error::Result<T>,
    ) -> crate::error::Result<T> {
        use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
        let _resource_edit = self.resource_admission.write().await;
        self.ensure_admission(ProviderOperation::Inspect)?;
        let identity = request.thread().map_err(|error| {
            failure_with_source(
                ProviderOperation::Inspect,
                ProviderErrorKind::Rejected,
                error,
            )
        })?;
        let thread = self.threads.lock().await.get(&identity).cloned();
        if let Some(thread) = thread {
            thread.ensure_resource_admission()?;
            let capabilities = if thread.open_binding.get().is_some() {
                thread
                    .event_progress
                    .state
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .capabilities()
                    .cloned()
            } else if thread.open_operation.pending_resources().is_some() {
                // A native open outlives its waiter and retains the original settings.
                Some(forge_provider_api::CapabilityManifest::from_descriptor(
                    self.descriptor().clone(),
                ))
            } else {
                None
            };
            crate::error::ensure!(
                capabilities.is_none_or(|capabilities| {
                    changes
                        .iter()
                        .all(|capability| capabilities.supports(*capability))
                }),
                UnsupportedCapabilityError(ProviderFeature::ResourceSelection)
            );
        }
        commit()
    }

    fn from_lease(
        instance: forge_provider_api::registry::ProviderLease,
        root: std::path::PathBuf,
    ) -> Self {
        let closed = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let binding_collection = Arc::new(BindingCollection::new(instance, closed.clone()));
        Self {
            startup_resources: Default::default(),
            utility: Default::default(),
            history_operations: Default::default(),
            root,
            threads: Mutex::new(HashMap::new()),
            binding_collection,
            admission: tokio::sync::RwLock::new(()),
            resource_admission: tokio::sync::RwLock::new(()),
            closed,
        }
    }

    /// Check whether this thread can open a native binding.
    fn admit_binding_open(&self, identity: &ThreadIdentity) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        if !identity.is_root() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Rejected,
            ));
        }
        self.check_startup_resources(identity).map_err(|error| {
            failure_with_source(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Persistence,
                error,
            )
        })
    }

    /// Initialize while the caller holds shared provider and thread locks.
    async fn open_binding<'binding>(
        &self,
        identity: &ThreadIdentity,
        thread: &'binding Arc<ProviderThread>,
        request: &ProviderRequest,
        access: &crate::session::AccessPolicy,
    ) -> Result<&'binding NativeBinding, ProviderError> {
        if thread.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::BindingClosed,
            ));
        }
        // Keep the selection and its published binding on one side of a settings commit.
        let _resource_open = if thread.open_binding.get().is_none() {
            Some(self.resource_admission.read().await)
        } else {
            None
        };
        let binding = thread
            .open_binding
            .get_or_try_init(|| async {
                if self.closed.load(std::sync::atomic::Ordering::Acquire)
                    || thread.closing.load(std::sync::atomic::Ordering::Acquire)
                {
                    thread.event_progress.changed.notify_waiters();
                    thread.open_operation.cancel();
                }
                let (opening_request, resources) = self
                    .prepare_binding_open(identity, thread, request, access)
                    .await?;
                let (opened, resources) = thread
                    .open_operation
                    .open(opening_request, resources, self.binding_collection.clone())
                    .await?;
                Ok::<_, ProviderError>(NativeBinding::install(
                    self,
                    identity,
                    thread,
                    opened,
                    Some(resources),
                ))
            })
            .await?;
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        if self.binding_collection.ambiguous(&binding.binding.id) {
            return Err(ProviderError::Execution(
                forge_provider_api::ExecutionError::ownership_conflict(),
            ));
        }
        let moved = request.input.turn().notices().iter().any(|notice| {
            matches!(
                notice,
                forge_provider_api::forge::Notice::WorkspaceChanged { .. }
            )
        });
        if binding.binding.thread_id != identity.thread_id()
            || (moved
                && request.provider_session_id.is_some()
                && binding.binding.provider_session_id != request.provider_session_id)
        {
            binding.mark_retiring();
            return Err(ProviderOperationError::new(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::WrongInvocation,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::ReadingResult,
                forge_provider_api::FailureDisposition::Invalidated,
            )
            .into());
        }
        if thread.event_progress.sender.is_closed() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Transport,
            ));
        }
        if binding.is_retiring() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::BindingClosed,
            ));
        }
        Ok(binding)
    }

    /// Prepare the same tools, permissions and process ownership for opened and forked bindings.
    async fn prepare_binding_open(
        &self,
        identity: &ThreadIdentity,
        thread: &Arc<ProviderThread>,
        request: &ProviderRequest,
        access: &crate::session::AccessPolicy,
    ) -> Result<(SessionRequest, Arc<ResourceOverrides>), ProviderError> {
        let descriptor = self.descriptor();
        let scope: super::ResourceCatalogScope<'_> = request.into();
        let resources = match thread.open_operation.pending_resources() {
            Some(resources) => resources,
            None => self
                .startup_resources
                .initial(self, scope)
                .map_err(|_| failure(ProviderOperation::ThreadOpen, ProviderErrorKind::Rejected))?
                .unwrap_or_default(),
        };
        let tools = forge_tools::Catalog.registration_definitions(identity.is_root());
        let tool_endpoint = if descriptor.capability.integration.host_tool_endpoint {
            let endpoint = thread
                .endpoint
                .get_or_try_init(|| async {
                    let tools = Arc::new(BindingTools::new(
                        tools.clone(),
                        descriptor.capability.integration.compact_tool_definitions,
                    ));
                    let server = McpServer::start(tools.clone()).await.map_err(|error| {
                        ProviderError::from_failure(
                            ProviderOperationError::new(
                                ProviderOperation::ThreadOpen,
                                ProviderErrorKind::Runtime,
                            ),
                            Some(format!(
                                "Could not open the local Forge tool endpoint. {error}"
                            )),
                        )
                    })?;
                    Ok::<_, ProviderError>(BindingEndpoint { server, tools })
                })
                .await?;
            Some(HostToolEndpoint {
                url: endpoint.server.url.clone(),
                headers: Default::default(),
            })
        } else {
            None
        };
        // Adapters retain open-time instructions for every later turn, so they hold only
        // static text. Each turn's purpose, task contract, and settings travel as tracked
        // context sections that the binding selects for each prompt.
        let system_instructions =
            request.open_instructions(descriptor.capability.integration.context_channel);
        let opening_request = SessionRequest {
            thread_id: identity.thread_id(),
            mode: SessionMode::Interactive,
            workspace: request.workspace.clone(),
            history: forge_provider_api::SessionHistory::Durable {
                resume: request.provider_session_id.clone(),
            },
            configuration: forge_provider_api::SessionConfiguration {
                model: request.model_selection(),
                access: access.clone(),
                approval: request.approval_mode,
                resources: resources.as_ref().clone(),
            },
            resource_lease: thread
                .processes
                .as_ref()
                .map(|scope| scope.clone() as Arc<dyn forge_process::process::ProcessOwner>)
                .map(|process_owner| {
                    Arc::new(NativeProcessLease(process_owner)) as Arc<dyn ResourceLease>
                }),
            tools,
            tool_endpoint,
            system_instructions,
        };
        Ok((opening_request, resources))
    }

    /// Open the event queue before the provider starts sending native events.
    async fn thread(&self, identity: ThreadIdentity) -> Arc<ProviderThread> {
        self.threads
            .lock()
            .await
            .entry(identity.clone())
            .or_insert_with(|| {
                self.binding_collection.begin_owner(&identity);
                let (sender, stream) = super::events::event_stream();
                let reader_stopped = Arc::new(std::sync::atomic::AtomicBool::new(false));
                Arc::new(ProviderThread {
                    processes: identity.is_root().then(|| {
                        let processes =
                            Arc::new(super::processes::ProviderProcesses::new(&self.root));
                        self.binding_collection
                            .lease()
                            .register_processes(processes.clone());
                        processes
                    }),
                    open_binding: OnceCell::new(),
                    endpoint: OnceCell::new(),
                    open_operation: Default::default(),
                    event_progress: Arc::new(BindingProgress::new(sender)),
                    reader_stopped: reader_stopped.clone(),
                    send_lock: Mutex::new(()),
                    closing: std::sync::atomic::AtomicBool::new(false),
                    receiver: Mutex::new(Some(ThreadEvents {
                        binding_loss: self.binding_collection.lease().invalidation(),
                        stream,
                        stop: StopReading(reader_stopped),
                    })),
                    turn_callbacks: Mutex::new(HashMap::new()),
                    accepted_context: std::sync::Mutex::new(
                        super::accepted_context::AcceptedContext::new(),
                    ),
                    readers: Default::default(),
                })
            })
            .clone()
    }

    /// Reject new work once provider shutdown begins.
    fn ensure_admission(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if self.binding_collection.lease().invalidated()
            || self.closed.load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(
                ProviderOperationError::new(operation, ProviderErrorKind::BindingClosed)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Admission,
                        forge_provider_api::FailureDisposition::Invalidated,
                    )
                    .into(),
            );
        }
        Ok(())
    }

    /// Enter the provider gate shared, which only shutdown excludes.
    async fn provider_shared(&self) -> tokio::sync::RwLockReadGuard<'_, ()> {
        self.admission.read().await
    }

    /// Enter the provider gate shared unless `deadline` passes first.
    ///
    /// Expiry drops the queued request, so a caller that has already timed out never keeps
    /// waiting in the lock's queue.
    async fn provider_shared_before(
        &self,
        operation: ProviderOperation,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<tokio::sync::RwLockReadGuard<'_, ()>, ProviderError> {
        self.admit_before(operation, deadline, self.admission.read())
            .await
    }

    /// Lock the thread for shared access after acquiring the provider gate.
    async fn lock_thread_shared(
        &self,
        identity: &ThreadIdentity,
    ) -> tokio::sync::OwnedRwLockReadGuard<()> {
        self.binding_collection
            .owner_lock(identity)
            .read_owned()
            .await
    }

    /// Lock the thread for exclusive access before `deadline`.
    ///
    /// The caller must already hold the provider gate shared. Expiry drops the queued request.
    async fn lock_thread_exclusive(
        &self,
        operation: ProviderOperation,
        identity: &ThreadIdentity,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<tokio::sync::OwnedRwLockWriteGuard<()>, ProviderError> {
        self.admit_before(
            operation,
            deadline,
            self.binding_collection.owner_lock(identity).write_owned(),
        )
        .await
    }

    /// Await one admission lock, bounded by `deadline`, and report a long or expired wait.
    async fn admit_before<G>(
        &self,
        operation: ProviderOperation,
        deadline: Option<tokio::time::Instant>,
        acquire: impl std::future::Future<Output = G>,
    ) -> Result<G, ProviderError> {
        let acquired = match deadline {
            Some(deadline) => tokio::time::timeout_at(deadline, acquire).await.ok(),
            None => Some(acquire.await),
        };
        acquired.ok_or_else(|| {
            forge_provider_api::OperationInterruption::DeadlineElapsed.failure(
                operation,
                forge_provider_api::ProviderPhase::Admission,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        })
    }

    fn generation_access(&self) -> forge_provider_api::access::AccessPolicy {
        self.descriptor()
            .capability
            .resolve_access(forge_provider_api::access::AccessPolicy {
                write_access: forge_provider_api::access::WriteScope::Off,
                ..Default::default()
            })
    }

    fn generation_request(
        manifest: &forge_provider_api::capability::CapabilityManifest,
        workspace: String,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
        input: String,
    ) -> Result<forge_provider_api::TextGenerationRequest, ProviderError> {
        if !manifest.supports(forge_provider_api::capability::CapabilityId::IsolatedGeneration) {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::TextGeneration,
            )
            .into());
        }
        let tier_supported = match selection.service_tier {
            forge_provider_api::ServiceTier::Standard => true,
            forge_provider_api::ServiceTier::Fast => {
                manifest.supports(forge_provider_api::capability::CapabilityId::FastMode)
            }
            forge_provider_api::ServiceTier::Ultrafast => {
                manifest.supports(forge_provider_api::capability::CapabilityId::UltrafastMode)
            }
        };
        if !tier_supported {
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::ServiceTier,
            )
            .into());
        }
        Ok(forge_provider_api::TextGenerationRequest {
            workspace,
            model: selection.model.unwrap_or_else(|| "default".to_owned()),
            reasoning: selection.reasoning,
            service_tier: selection.service_tier,
            instructions: purpose.instructions().to_owned(),
            input,
            validator: Arc::new(purpose),
        })
    }
}

struct ProviderThread {
    processes: Option<Arc<super::processes::ProviderProcesses>>,
    open_binding: OnceCell<NativeBinding>,
    endpoint: OnceCell<BindingEndpoint>,
    open_operation: super::session_opening::NativeSessionOpening,
    /// Serialize turn submission and fork adoption for this thread.
    send_lock: Mutex<()>,
    closing: std::sync::atomic::AtomicBool,
    event_progress: Arc<BindingProgress>,
    /// Whether the session deliberately stopped reading from this thread.
    reader_stopped: Arc<std::sync::atomic::AtomicBool>,
    readers: std::sync::Mutex<usize>,
    receiver: Mutex<Option<ThreadEvents>>,
    turn_callbacks:
        Mutex<HashMap<forge_provider_api::TurnId, Arc<super::turn_callbacks::TurnCallbacks>>>,
    /// Context sections already accepted by the native thread.
    accepted_context: std::sync::Mutex<super::accepted_context::AcceptedContext>,
}

impl ProviderThread {
    /// Reject a settings operation while the thread's binding is closing.
    fn ensure_resource_admission(&self) -> Result<(), ProviderError> {
        use std::sync::atomic::Ordering;
        if self.closing.load(Ordering::Acquire)
            || self
                .open_binding
                .get()
                .is_some_and(NativeBinding::is_retiring)
        {
            return Err(failure(
                ProviderOperation::Inspect,
                ProviderErrorKind::BindingClosed,
            ));
        }
        Ok(())
    }

    /// Forget delivered context after a history change that may have removed it.
    fn clear_context(&self) {
        self.accepted_context
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
    }
}

struct BindingEndpoint {
    server: McpServer,
    tools: Arc<BindingTools>,
}

struct NativeProcessLease(Arc<dyn forge_process::process::ProcessOwner>);

impl ResourceLease for NativeProcessLease {
    /// Attach native processes to the session's process scope.
    fn process_owner(&self) -> Option<Arc<dyn forge_process::process::ProcessOwner>> {
        Some(self.0.clone())
    }
}

fn process_cleanup_failure(error: std::io::Error) -> ProviderError {
    super::lifecycle_error::classify(ProviderOperation::ThreadClose, error.into())
}

fn failure(operation: ProviderOperation, kind: ProviderErrorKind) -> ProviderError {
    ProviderError::from(ProviderOperationError::new(operation, kind))
}

fn failure_with_source<E>(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    source: E,
) -> ProviderError
where
    E: std::error::Error + Send + Sync + 'static,
{
    failure(operation, kind).with_source(source)
}

fn failure_with_source_at_phase<E>(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    phase: forge_provider_api::ProviderPhase,
    disposition: forge_provider_api::FailureDisposition,
    source: E,
) -> ProviderError
where
    E: std::error::Error + Send + Sync + 'static,
{
    ProviderError::from(ProviderOperationError::new(operation, kind).at_phase(phase, disposition))
        .with_source(source)
}

async fn collect_thread_callbacks(thread: &ProviderThread) -> Result<(), ProviderError> {
    let callbacks = thread
        .turn_callbacks
        .lock()
        .await
        .values()
        .cloned()
        .collect::<Vec<_>>();
    collect_turn_callbacks(callbacks).await
}

/// Wait for these turns' callbacks and report every failure.
async fn collect_turn_callbacks(
    turns: impl IntoIterator<Item = Arc<super::turn_callbacks::TurnCallbacks>>,
) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    for callbacks in turns {
        if let Err(error) = callbacks.collect().await {
            errors.push(
                ProviderError::from_failure(
                    ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Unknown,
                    ),
                    Some(error.to_string()),
                )
                .with_source(error),
            );
        }
    }
    combine_errors(errors)
}
