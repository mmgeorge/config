use crate::provider::ScopeOwner;
use anyhow::Context;
use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, Weak};

use crate::provider::ThreadOwner;
use forge_provider_api::{
    BindingId, ProviderError, ProviderEvent,
    error::{ProviderFailure, ProviderFailureKind, ProviderOperation},
    events::{EventDeliveryError, ProviderEventStream},
    provider::Provider as NativeProvider,
    session::{HostToolEndpoint, ResourceLease, SessionBinding, SessionMode, SessionRequest},
};
use tokio::sync::{Mutex, OnceCell, mpsc};

use crate::tools::control_server::ControlServer;
use crate::tools::control_session::{BindingControl, ControlSession};

use super::{
    ProviderInput, ProviderRequest, approval::PermissionCoordinator, operation::OperationControl,
};

mod history_operation;

#[cfg(test)]
mod tests;

/// Distinguish retained provenance from a generation still authorized to mutate session metadata.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum NativeBindingStatus {
    Active,
    RetiredKnown,
}

/// Prepare host resources and consume normalized provider observations for each owner.
pub struct ProviderBridge {
    native: Arc<dyn NativeProvider>,
    descriptor: forge_provider_api::ProviderDescriptor,
    test_control: Option<Arc<dyn forge_provider_api::testing::ProviderTestControl>>,
    utility: super::text_generation::TextGenerationJobs,
    history_operations: history_operation::HistoryOperations,
    permissions: Arc<PermissionCoordinator>,
    trace: Arc<crate::trace::TraceStore>,
    core_events: crate::exchange::core_log::CoreEventLog,
    root: std::path::PathBuf,
    sessions: Mutex<HashMap<ThreadOwner, Arc<HostSession>>>,
    retired_bindings: std::sync::Mutex<HashMap<ThreadOwner, Option<BindingId>>>,
    ownership: std::sync::Mutex<
        HashMap<BindingId, Arc<std::sync::Mutex<super::ownership::OwnershipRegistry>>>,
    >,
    binding_collection: Arc<BindingCollection>,
    /// Provider-wide gate. Every operation holds it shared while it prepares host state, and only
    /// `shutdown` takes it exclusively. Nothing holds it across a native wait that shutdown does
    /// not interrupt first, so one session's slow provider call never queues another session.
    admission: tokio::sync::RwLock<()>,
    /// Per-owner admission, always taken after `admission`. Configuration, close, and opening
    /// collection hold it exclusively; operations on the owner's binding hold it shared.
    owner_admission: std::sync::Mutex<HashMap<ThreadOwner, Arc<tokio::sync::RwLock<()>>>>,
    resource_admission: tokio::sync::RwLock<()>,
    closed: Arc<std::sync::atomic::AtomicBool>,
}

/// Report an admission wait in the session log once it lasts this long.
const ADMISSION_WAIT_REPORT: std::time::Duration = std::time::Duration::from_secs(1);

/// Name the admission lock an operation waited on.
#[derive(Clone, Copy)]
enum AdmissionLock {
    ProviderShared,
    ProviderExclusive,
    OwnerShared,
    OwnerExclusive,
}

impl AdmissionLock {
    /// Get the lock's scope and mode for the wait report.
    fn describe(self) -> (&'static str, &'static str) {
        match self {
            Self::ProviderShared => ("provider", "shared"),
            Self::ProviderExclusive => ("provider", "exclusive"),
            Self::OwnerShared => ("owner", "shared"),
            Self::OwnerExclusive => ("owner", "exclusive"),
        }
    }
}

/// Retain ambiguous native generations until provider-wide collection proves all resources closed.
#[derive(Default)]
pub(super) struct BindingCollection {
    returned: std::sync::Mutex<std::collections::HashSet<BindingId>>,
    fence: Arc<std::sync::atomic::AtomicBool>,
    ambiguous: std::sync::Mutex<std::collections::HashSet<BindingId>>,
    collected: std::sync::atomic::AtomicBool,
    changed: tokio::sync::Notify,
}
impl BindingCollection {
    /// Reserve one returned native generation before completion bookkeeping may attempt cleanup.
    pub(super) fn observe_returned(&self, binding: &BindingId) -> bool {
        if self
            .returned
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(binding.clone())
        {
            return true;
        }
        self.reject(binding);
        false
    }
    /// Fence all per-binding authority once an identifier no longer selects one native resource.
    fn reject(&self, binding: &BindingId) {
        self.ambiguous
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(binding.clone());
        self.fence.store(true, std::sync::atomic::Ordering::Release);
        self.changed.notify_waiters();
    }
    /// Get whether provider-wide shutdown has confirmed all native resources collected.
    pub(super) fn collected(&self) -> bool {
        self.collected.load(std::sync::atomic::Ordering::Acquire)
    }
    /// Get whether this identifier no longer uniquely identifies native cleanup authority.
    pub(super) fn ambiguous(&self, binding: &BindingId) -> bool {
        self.ambiguous
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .contains(binding)
    }
    /// Wait for confirmed provider-wide collection while retaining the sole stream.
    async fn wait(&self) {
        loop {
            let changed = self.changed.notified();
            tokio::pin!(changed);
            changed.as_mut().enable();
            if self.collected.load(std::sync::atomic::Ordering::Acquire) {
                return;
            }
            changed.await;
        }
    }
}

struct HostSession {
    process_scope: Option<Arc<super::process_scope::ProcessScope>>,
    forced_termination: OnceCell<Option<BindingId>>,
    initialized: OnceCell<BoundSession>,
    endpoint: OnceCell<BindingEndpoint>,
    open_operation: super::session_opening::SessionOpening,
    preparation: Mutex<()>,
    closing: std::sync::atomic::AtomicBool,
    sender: mpsc::UnboundedSender<Result<ProviderObservation, EventDeliveryError>>,
    /// Set once the owner stopped reading `sender`'s stream on purpose; see [`OwnerStop`].
    owner_stopped: Arc<std::sync::atomic::AtomicBool>,
    observation: std::sync::Mutex<ObservationState>,
    changed: tokio::sync::Notify,
    observers: std::sync::Mutex<usize>,
    receiver: Mutex<Option<HostEventStream>>,
    invocations:
        Mutex<HashMap<forge_provider_api::TurnId, Arc<super::host_invocation::HostInvocation>>>,
    request: Mutex<Option<ProviderRequest>>,
    /// Context sections this binding's native conversation already sees.
    context_delivery: std::sync::Mutex<super::context_delivery::ContextDelivery>,
}

impl HostSession {
    /// Reject a settings operation when the owner has started retiring its current binding.
    fn ensure_resource_admission(&self) -> Result<(), ProviderError> {
        use std::sync::atomic::Ordering;
        if self.closing.load(Ordering::Acquire)
            || self
                .initialized
                .get()
                .is_some_and(|bound| bound.retiring.load(Ordering::Acquire))
        {
            return Err(failure(
                ProviderOperation::Inspect,
                ProviderFailureKind::BindingClosed,
            ));
        }
        Ok(())
    }

    /// Forget delivered context after a history change that may have removed it.
    fn clear_context(&self) {
        self.context_delivery
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
    }
}

struct BoundSession {
    binding: SessionBinding,
    resources: Option<Arc<crate::settings::SessionResources>>,
    rejected_events: Option<Mutex<Option<ProviderEventStream>>>,
    registrations: forge_provider_api::TurnRegistrationReader,
    relay: Mutex<Option<tokio::task::JoinHandle<Result<(), ProviderError>>>>,
    relay_stop: tokio::sync::watch::Sender<Option<forge_provider_api::EventSequence>>,
    retiring: Arc<std::sync::atomic::AtomicBool>,
    retired: Arc<Mutex<bool>>,
}

/// Retain retirement and quarantine authority for exactly one native generation.
struct NativeBindingLifetime {
    binding: BindingId,
    retiring: Arc<std::sync::atomic::AtomicBool>,
    retired: Arc<Mutex<bool>>,
    collection: Arc<BindingCollection>,
}

/// Retain an admitted host query across a dropped caller while allowing close to revoke native work.
struct HostObservation {
    host: Arc<HostSession>,
}

impl Drop for HostObservation {
    /// Release only this query's collection obligation and wake retained closure.
    fn drop(&mut self) {
        let mut pending = self
            .host
            .observers
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *pending = pending
            .checked_sub(1)
            .expect("each admitted observation releases exactly one lease");
        drop(pending);
        self.host.changed.notify_waiters();
    }
}

/// A retired status refresh requests interruption of its own read only.
struct TodoRead(OperationControl);

impl Drop for TodoRead {
    /// Signal cancellation when the live turn discards its outstanding read.
    fn drop(&mut self) {
        self.0.cancel();
    }
}

struct BindingEndpoint {
    server: ControlServer,
    control: Arc<BindingControl>,
}

struct PreparedOperation {
    binding: BindingId,
    request: Box<forge_provider_api::PromptRequest>,
    effects: Arc<super::host_invocation::HostInvocation>,
}

impl PreparedOperation {
    /// Admit the original journal attempt before handing any request to the native adapter.
    fn admit(
        self,
        submission: Arc<super::submission::Submission>,
    ) -> Result<NativeOperation, ProviderError> {
        let prepare = |error| ProviderError::PreparationFailed(Box::new(error));
        if self.request.submission_id != *submission.receipt_id() {
            return Err(prepare(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::WrongInvocation,
            )));
        }
        let flight = submission.begin_prompt().map_err(|error| {
            prepare(super::lifecycle_error::classify(
                ProviderOperation::TurnStart,
                error,
            ))
        })?;
        let operation = OperationControl::fresh(ProviderOperation::TurnStart).map_err(prepare)?;
        self.effects.request_native_input()?;
        self.effects.bind_control_endpoint();
        Ok(NativeOperation {
            binding: self.binding,
            request: self.request,
            context: operation.context(),
            flight,
        })
    }
}

/// Own a successfully admitted journal flight and its immutable native operation context.
struct NativeOperation {
    binding: BindingId,
    request: Box<forge_provider_api::PromptRequest>,
    context: forge_provider_api::OperationContext,
    flight: super::submission::SubmissionFlight,
}

/// Distinguish unopened policy from a configuration applied to one retained binding generation.
#[derive(Clone, Debug)]
pub(crate) enum ConfigureReceipt {
    /// Native initialization will read the owner's committed policy later.
    Deferred,
    /// Native configuration and its ordered identity observation completed for this exact binding.
    Applied(ConfiguredBindingReceipt),
}

/// Identify which resource selection belongs to a settings application.
pub(crate) enum ConfigurationResources {
    /// The native open retained this exact selection and cannot change it.
    Immutable(Arc<crate::settings::SessionResources>),
    /// A mutable or unopened provider uses the requested configuration.
    Desired(Option<Arc<crate::settings::SessionResources>>),
}

/// Prove ordered configuration without retaining native resources or extending a binding's lifetime.
#[derive(Clone, Debug)]
pub(crate) struct ConfiguredBindingReceipt {
    operation: forge_provider_api::OperationId,
    owner: ThreadOwner,
    binding: BindingId,
    before_history: Option<forge_provider_api::ProviderSessionId>,
    after_history: Option<forge_provider_api::ProviderSessionId>,
    watermark: forge_provider_api::EventSequence,
    host: Weak<HostSession>,
    provider_closed: Weak<std::sync::atomic::AtomicBool>,
}

impl ConfiguredBindingReceipt {
    /// Get owner-consumed native history before this configuration operation.
    pub(crate) fn before_history(&self) -> Option<&forge_provider_api::ProviderSessionId> {
        self.before_history.as_ref()
    }

    /// Get native history consumed through this operation's configuration watermark.
    pub(crate) fn after_history(&self) -> Option<&forge_provider_api::ProviderSessionId> {
        self.after_history.as_ref()
    }

    /// Get the latest consumed history of this live binding without granting configuration commit authority.
    pub(crate) fn observed_history(
        &self,
        owner: &ThreadOwner,
    ) -> Result<Option<forge_provider_api::ProviderSessionId>, ProviderError> {
        let host = self.live_host(owner)?;
        let bound = host
            .initialized
            .get()
            .expect("validated binding initialization cannot be removed");
        let state = host.observation.lock().map_err(|_| {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Runtime,
            )
        })?;
        if state.closed {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            ));
        }
        Ok(state
            .identity
            .clone()
            .or_else(|| bound.binding.provider_session_id.clone()))
    }

    /// Reject changed owners, retired generations, newer configuration, or superseding native identity.
    pub(crate) fn validate(&self, owner: &ThreadOwner) -> Result<(), ProviderError> {
        let host = self.live_host(owner)?;
        let bound = host
            .initialized
            .get()
            .expect("validated binding initialization cannot be removed");
        let state = host.observation.lock().map_err(|_| {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Runtime,
            )
        })?;
        if state.closed {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if state.last_configuration.as_ref() != Some(&self.operation)
            || state.consumed < self.watermark
            || state
                .identity
                .as_ref()
                .or(bound.binding.provider_session_id.as_ref())
                != self.after_history.as_ref()
        {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::HistoryConflict,
            ));
        }
        Ok(())
    }

    /// Resolve only the original live owner and public binding generation through weak metadata.
    fn live_host(&self, owner: &ThreadOwner) -> Result<Arc<HostSession>, ProviderError> {
        if owner != &self.owner {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        let closed = || {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            )
        };
        let provider_closed = self.provider_closed.upgrade().ok_or_else(closed)?;
        let host = self.host.upgrade().ok_or_else(closed)?;
        let bound = host.initialized.get().ok_or_else(closed)?;
        if provider_closed.load(std::sync::atomic::Ordering::Acquire)
            || host.closing.load(std::sync::atomic::Ordering::Acquire)
            || bound.retiring.load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(closed());
        }
        if bound.binding.id != self.binding {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        Ok(host)
    }
}

/// Carry native sequence evidence separately from host-generated publications.
#[derive(Debug)]
pub(crate) struct ProviderObservation {
    pub(crate) event: super::session_execution::OwnerObservation,
    pub(crate) native: Option<(BindingId, forge_provider_api::EventSequence)>,
}

impl ProviderObservation {
    /// Wrap a host publication without assigning a native stream position.
    pub(crate) fn host(event: super::events::HarnessEvent) -> Self {
        Self {
            event: super::session_execution::OwnerObservation::Event(event),
            native: None,
        }
    }
}

#[derive(Default)]
struct ObservationState {
    consumed: forge_provider_api::EventSequence,
    /// Highest native position handed to the owner channel; it advances only together with the
    /// send, so a relay failure between validation and forwarding cannot publish a position
    /// that no consumer will ever see.
    published: forge_provider_api::EventSequence,
    forwarded: forge_provider_api::EventSequence,
    /// End of a discarded child-event range and the last published position before it.
    discarded_children: std::collections::BTreeMap<
        forge_provider_api::EventSequence,
        forge_provider_api::EventSequence,
    >,
    /// Highest native position the owner refused without consuming, such as an event that
    /// arrived after its execution was fenced. A refused position applies no metadata and ends
    /// every watermark wait through it as abandoned rather than leaving it unsatisfiable.
    rejected: forge_provider_api::EventSequence,
    closed: bool,
    capabilities: Option<forge_provider_api::CapabilityManifest>,
    identity: Option<forge_provider_api::ProviderSessionId>,
    last_configuration: Option<forge_provider_api::OperationId>,
    pending: std::collections::BTreeMap<forge_provider_api::EventSequence, BindingMetadata>,
    ownership: Option<Arc<std::sync::Mutex<super::ownership::OwnershipRegistry>>>,
}

enum BindingMetadata {
    Capabilities(forge_provider_api::CapabilityManifest),
    Identity(forge_provider_api::ProviderSessionId),
}

struct NativeProcessLease(Arc<dyn forge_shell::process::ProcessOwner>);

impl ResourceLease for NativeProcessLease {
    /// Keep native process launch tied to its host-admitted owner.
    fn process_owner(&self) -> Option<Arc<dyn forge_shell::process::ProcessOwner>> {
        Some(self.0.clone())
    }
}

/// Keep host observation available before native initialization without inventing events.
pub(crate) struct HostEventStream {
    receiver: mpsc::UnboundedReceiver<Result<ProviderObservation, EventDeliveryError>>,
    owner_stopped: Arc<std::sync::atomic::AtomicBool>,
}

/// Announce that the owner stopped reading its event stream on purpose.
///
/// A hard stop revokes the owner's execution actor first and terminates the native binding
/// afterwards, from another task. Until that termination stops the relay, the relay can find the
/// stream's receiver gone while the binding still looks live. Without the announcement it treated
/// the closed receiver as a lost observer and closed the binding itself, racing the termination:
/// the close failed on the process being killed, the relay kept that failure, and the provider
/// restart that follows every hard stop then failed for the session's lifetime. An announced stop
/// ends the relay cleanly instead. The termination that follows owns native collection, and a
/// termination that fails leaves the binding unretired, so the restart's own close reports it.
#[derive(Clone)]
pub(crate) struct OwnerStop(Arc<std::sync::atomic::AtomicBool>);

impl OwnerStop {
    /// Record the stop before the owner releases its stream, so the relay cannot miss it.
    pub(crate) fn announce(&self) {
        self.0.store(true, std::sync::atomic::Ordering::Release);
    }
}

impl HostEventStream {
    /// Get the handle through which this stream's owner announces a deliberate stop.
    pub(crate) fn owner_stop(&self) -> OwnerStop {
        OwnerStop(self.owner_stopped.clone())
    }

    /// Receive the next already-normalized event or its typed delivery failure.
    pub(crate) async fn recv(&mut self) -> Result<Option<ProviderObservation>, EventDeliveryError> {
        self.receiver.recv().await.transpose()
    }

    /// Drain one pending event without waiting for native work.
    pub(crate) fn try_recv(&mut self) -> Result<ProviderObservation, EventDeliveryError> {
        match self.receiver.try_recv() {
            Ok(event) => event,
            Err(mpsc::error::TryRecvError::Empty) => Err(EventDeliveryError::Empty),
            Err(mpsc::error::TryRecvError::Disconnected) => Err(EventDeliveryError::Closed),
        }
    }
}

impl ProviderBridge {
    /// Retain host policy independently of native construction and session lifetime.
    pub fn new(
        registration: forge_providers::registry::RegisteredProvider,
        permissions: Arc<PermissionCoordinator>,
        trace: Arc<crate::trace::TraceStore>,
        root: std::path::PathBuf,
    ) -> Self {
        let closed = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let binding_collection = Arc::new(BindingCollection {
            fence: closed.clone(),
            ..Default::default()
        });
        Self {
            native: registration.adapter().clone(),
            descriptor: registration.descriptor().clone(),
            test_control: registration.test_control().cloned(),
            utility: Default::default(),
            history_operations: Default::default(),
            permissions,
            trace,
            core_events: crate::exchange::core_log::CoreEventLog::new(),
            root,
            sessions: Mutex::new(HashMap::new()),
            binding_collection,
            ownership: Default::default(),
            retired_bindings: Default::default(),
            admission: tokio::sync::RwLock::new(()),
            owner_admission: Default::default(),
            resource_admission: tokio::sync::RwLock::new(()),
            closed,
        }
    }

    /// Get the owner's admission lock, forgetting locks that nobody holds or awaits.
    fn owner_lock(&self, owner: &ThreadOwner) -> Arc<tokio::sync::RwLock<()>> {
        let mut locks = self
            .owner_admission
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        // Only the map retains an idle lock, so a later operation can safely start a fresh one.
        locks.retain(|_, lock| Arc::strong_count(lock) > 1);
        locks.entry(owner.clone()).or_default().clone()
    }

    /// Enter the provider gate shared, which only shutdown excludes.
    async fn provider_shared(
        &self,
        operation: ProviderOperation,
        owner: Option<&ThreadOwner>,
    ) -> tokio::sync::RwLockReadGuard<'_, ()> {
        let started = tokio::time::Instant::now();
        let guard = self.admission.read().await;
        self.report_admission_wait(
            operation,
            owner,
            AdmissionLock::ProviderShared,
            started,
            true,
        );
        guard
    }

    /// Enter the provider gate shared unless `deadline` passes first.
    ///
    /// Expiry drops the queued request, so a caller that has already timed out never keeps
    /// waiting in the lock's queue.
    async fn provider_shared_before(
        &self,
        operation: ProviderOperation,
        owner: &ThreadOwner,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<tokio::sync::RwLockReadGuard<'_, ()>, ProviderError> {
        self.admit_before(
            operation,
            owner,
            AdmissionLock::ProviderShared,
            deadline,
            self.admission.read(),
        )
        .await
    }

    /// Enter the owner's admission shared, after the caller entered the provider gate.
    async fn owner_shared(
        &self,
        operation: ProviderOperation,
        owner: &ThreadOwner,
    ) -> tokio::sync::OwnedRwLockReadGuard<()> {
        let started = tokio::time::Instant::now();
        let guard = self.owner_lock(owner).read_owned().await;
        self.report_admission_wait(
            operation,
            Some(owner),
            AdmissionLock::OwnerShared,
            started,
            true,
        );
        guard
    }

    /// Enter the owner's admission exclusively unless `deadline` passes first.
    ///
    /// The caller must already hold the provider gate shared. Expiry drops the queued request.
    async fn owner_exclusive(
        &self,
        operation: ProviderOperation,
        owner: &ThreadOwner,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<tokio::sync::OwnedRwLockWriteGuard<()>, ProviderError> {
        self.admit_before(
            operation,
            owner,
            AdmissionLock::OwnerExclusive,
            deadline,
            self.owner_lock(owner).write_owned(),
        )
        .await
    }

    /// Await one admission lock, bounded by `deadline`, and report a long or expired wait.
    async fn admit_before<G>(
        &self,
        operation: ProviderOperation,
        owner: &ThreadOwner,
        lock: AdmissionLock,
        deadline: Option<tokio::time::Instant>,
        acquire: impl std::future::Future<Output = G>,
    ) -> Result<G, ProviderError> {
        let started = tokio::time::Instant::now();
        let acquired = match deadline {
            Some(deadline) => tokio::time::timeout_at(deadline, acquire).await.ok(),
            None => Some(acquire.await),
        };
        self.report_admission_wait(operation, Some(owner), lock, started, acquired.is_some());
        acquired.ok_or_else(|| {
            forge_provider_api::OperationInterruption::DeadlineElapsed.failure(
                operation,
                forge_provider_api::ProviderPhase::Admission,
                forge_provider_api::FailureDisposition::Unchanged,
            )
        })
    }

    /// Record an admission wait that lasted long enough to explain a stall, or that expired.
    fn report_admission_wait(
        &self,
        operation: ProviderOperation,
        owner: Option<&ThreadOwner>,
        lock: AdmissionLock,
        started: tokio::time::Instant,
        acquired: bool,
    ) {
        let waited = started.elapsed();
        if acquired && waited < ADMISSION_WAIT_REPORT {
            return;
        }
        let (kind, phase) = lock.describe();
        let session_id = owner.map_or("", |owner| owner.session_id().as_str());
        self.trace.record_info(
            session_id,
            "provider.admission.wait",
            &serde_json::json!({
                "operation": operation,
                "agent_id": owner.map(|owner| owner.agent_id().as_str()),
                "kind": kind,
                "phase": phase,
                "elapsed_ms": u64::try_from(waited.as_millis()).unwrap_or(u64::MAX),
                "succeeded": acquired,
            }),
        );
    }

    /// Take the one host consumer before native setup or input dispatch begins.
    pub(crate) async fn session_events(
        &self,
        owner: ThreadOwner,
    ) -> Result<HostEventStream, ProviderError> {
        let _admission = self
            .provider_shared(ProviderOperation::ThreadOpen, Some(&owner))
            .await;
        let _owner = self.owner_shared(ProviderOperation::ThreadOpen, &owner).await;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Rejected,
            ));
        }
        let session = self.session(owner).await;
        let result = session.receiver.lock().await.take();
        result.ok_or_else(|| {
            ProviderError::from(ProviderFailure::new(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Rejected,
            ))
        })
    }

    /// Initialize native history using admitted host resources and a normalized callback endpoint.
    async fn binding_for(
        &self,
        request: &ProviderRequest,
    ) -> Result<SessionBinding, ProviderError> {
        let owner = request.owner().map_err(|_| {
            failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Rejected)
        })?;
        // An open holds the provider gate through native initialization; shutdown cancels the
        // pending open before it waits for the gate.
        let _admission = self
            .provider_shared(ProviderOperation::ThreadOpen, Some(&owner))
            .await;
        let _owner = self.owner_shared(ProviderOperation::ThreadOpen, &owner).await;
        self.binding_under_admission(request).await
    }

    /// Initialize while the caller retains the provider gate and the owner's shared admission
    /// against closure and shutdown.
    async fn binding_under_admission(
        &self,
        request: &ProviderRequest,
    ) -> Result<SessionBinding, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        let owner = request.owner().map_err(|_| {
            ProviderError::from(ProviderFailure::new(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Rejected,
            ))
        })?;
        let session = self.session(owner.clone()).await;
        if session.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        // Keep the selection and its published binding on one side of a settings commit.
        let _resource_open = if session.initialized.get().is_none() {
            Some(self.resource_admission.read().await)
        } else {
            None
        };
        let initialized = session
            .initialized
            .get_or_try_init(|| async {
                if self.closed.load(std::sync::atomic::Ordering::Acquire)
                    || session.closing.load(std::sync::atomic::Ordering::Acquire)
                {
                    session.changed.notify_waiters();
                    session.open_operation.cancel();
                }
                let descriptor = self.descriptor();
                // Background generation is tool-free, so it selects no skills or MCP servers; an
                // empty selection excludes inherited resources rather than restoring defaults.
                let resources = match session.open_operation.pending_resources() {
                    Some(resources) => resources,
                    None if request.mode == super::PromptMode::Background => Arc::default(),
                    None => self
                        .desired_resources(request.into())
                        .map_err(|error| {
                            error.downcast::<ProviderError>().unwrap_or_else(|_| {
                                failure(ProviderOperation::ThreadOpen, ProviderFailureKind::Rejected)
                            })
                        })?
                        .unwrap_or_default(),
                };
                let tools = crate::tools::ControlToolRegistry
                    .registration_definitions(&owner, request.mode);
                let tool_endpoint = if descriptor.capability.integration.host_tool_endpoint
                    && request.mode != super::PromptMode::Background
                {
                    let endpoint = session.endpoint.get_or_try_init(|| async {
                        let control = Arc::new(BindingControl::new(
                            tools.clone(),
                            descriptor.capability.integration.compact_tool_definitions,
                        ));
                        let server = ControlServer::start(control.clone()).await.map_err(|error| {
                            ProviderError::from_failure(
                                ProviderFailure::new(ProviderOperation::ThreadOpen, ProviderFailureKind::Runtime),
                                Some(format!("Could not open the local Forge tool endpoint. {error}")),
                            )
                        })?;
                        Ok::<_, ProviderError>(BindingEndpoint { server, control })
                    }).await?;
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
                    thread_id: (owner.clone()).thread_id(),
                    mode: if request.mode == super::PromptMode::Background {
                        SessionMode::Background
                    } else if request.child_agent.is_some() || !owner.is_root() {
                        SessionMode::Child
                    } else {
                        SessionMode::Interactive
                    },
                    workspace: request.workspace.clone(),
                    history: forge_provider_api::SessionHistory::Durable {
                        resume: request.provider_session_id.clone(),
                    },
                    configuration: forge_provider_api::SessionConfiguration {
                        model: model_selection(request),
                        access: request.provider_access(),
                        approval: request.approval_mode,
                        resources: resources.selection(),
                    },
                    resource_lease: request
                        .control_context
                        .as_ref()
                        .and_then(|context| context.repository_process.clone())
                        .or_else(|| {
                            session.process_scope.as_ref().map(|scope| {
                                scope.clone() as Arc<dyn forge_shell::process::ProcessOwner>
                            })
                        })
                        .map(|owner| Arc::new(NativeProcessLease(owner)) as Arc<dyn ResourceLease>),
                    tools,
                    tool_endpoint,
                    system_instructions,
                    trace: self.trace.clone(),
                };
                let (opened, resources) = session
                    .open_operation
                    .open(
                        self.native.as_ref(),
                        self.trace.clone(),
                        &self.core_events,
                        opening_request,
                        resources,
                        self.binding_collection.clone(),
                    )
                    .await?;
                let resources = self.retains_resource_snapshot().then_some(resources);
                Ok::<_, ProviderError>(self.install_session(&owner, &session, opened, resources))
            })
            .await?;
        if self.binding_collection.ambiguous(&initialized.binding.id) {
            return Err(ProviderError::Observation(
                forge_provider_api::ObservationFailure::ownership_conflict(),
            ));
        }
        if initialized.binding.thread_id != owner.thread_id() {
            initialized
                .retiring
                .store(true, std::sync::atomic::Ordering::Release);
            return Err(ProviderFailure::new(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::WrongInvocation,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Invalidated,
            )
            .into());
        }
        if session.sender.is_closed() {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Transport,
            ));
        }
        if initialized
            .retiring
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::BindingClosed,
            ));
        }
        Ok(initialized.binding.clone())
    }

    /// Install the sole stream and binding from either ordinary opening or late opening collection.
    fn install_session(
        &self,
        owner: &ThreadOwner,
        session: &Arc<HostSession>,
        opened: forge_provider_api::OpenedSession,
        resources: Option<Arc<crate::settings::SessionResources>>,
    ) -> BoundSession {
        let forge_provider_api::OpenedSession {
            binding,
            capabilities,
            events,
        } = opened;
        let registrations = events.registrations();
        let (relay_stop, stopping) = tokio::sync::watch::channel(None);
        let ownership = Arc::new(std::sync::Mutex::new(
            super::ownership::OwnershipRegistry::new(
                binding.id.clone(),
                owner.clone(),
                self.core_events.operations(),
            ),
        ));
        let admitted = {
            let mut registrations = self
                .ownership
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            match registrations.entry(binding.id.clone()) {
                std::collections::hash_map::Entry::Vacant(entry)
                    if !self.binding_collection.ambiguous(&binding.id) =>
                {
                    entry.insert(ownership.clone());
                    true
                }
                std::collections::hash_map::Entry::Vacant(_) => false,
                std::collections::hash_map::Entry::Occupied(_) => false,
            }
        };
        if !admitted {
            self.binding_collection.reject(&binding.id);
            let _ = session.sender.send(Err(EventDeliveryError::Observation(
                forge_provider_api::ObservationFailure::ownership_conflict(),
            )));
            return BoundSession {
                binding,
                resources: None,
                registrations,
                rejected_events: Some(Mutex::new(Some(events))),
                relay: Mutex::new(None),
                relay_stop,
                retiring: Arc::new(std::sync::atomic::AtomicBool::new(true)),
                retired: Arc::new(Mutex::new(false)),
            };
        }
        {
            let mut observed = session
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            observed.capabilities = Some(capabilities.clone());
            observed.identity = binding.provider_session_id.clone();
            observed.ownership = Some(ownership);
        }
        // Keep the binding even if its receiver closed; the relay reports that failure.
        let _ = session
            .sender
            .send(Ok(ProviderObservation::host(super::HarnessEvent::Host {
                scope: forge_provider_api::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(owner.clone()),
                },
                event: super::HostEvent::CapabilitiesNegotiated {
                    binding_id: binding.id.clone(),
                    manifest: capabilities,
                    history: binding.provider_session_id.clone(),
                },
            })));
        let registrations = events.registrations();
        let retiring = Arc::new(std::sync::atomic::AtomicBool::new(
            session.closing.load(std::sync::atomic::Ordering::Acquire),
        ));
        let retired = Arc::new(Mutex::new(false));
        let lifetime = NativeBindingLifetime {
            binding: binding.id.clone(),
            retiring: retiring.clone(),
            retired: retired.clone(),
            collection: self.binding_collection.clone(),
        };
        let relay = tokio::spawn(relay_events(
            self.native.clone(),
            owner.clone(),
            events,
            session.clone(),
            lifetime,
            stopping,
        ));
        BoundSession {
            binding,
            resources,
            rejected_events: None,
            registrations,
            relay: Mutex::new(Some(relay)),
            relay_stop,
            retiring,
            retired,
        }
    }

    /// Submit the host's admitted input through the normalized provider interface.
    pub(crate) async fn turn_start(
        &self,
        request: ProviderRequest,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let _dispatch_observation = request.dispatch.observe_worker();
        let owner = request.owner().map_err(|_| {
            ProviderError::PreparationFailed(Box::new(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            )))
        })?;
        let _admission = self
            .provider_shared(ProviderOperation::TurnStart, Some(&owner))
            .await;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(ProviderError::PreparationFailed(Box::new(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ))));
        }
        let _owner = self.owner_shared(ProviderOperation::TurnStart, &owner).await;
        let host = self.session(owner).await;
        let _preparation = host.preparation.lock().await;
        let submission = request.submission.clone();
        let prepared = self
            .prepare_dispatch(request, scope)
            .await
            .map_err(|error| ProviderError::PreparationFailed(Box::new(error)))?;
        let submission = submission.ok_or_else(|| {
            ProviderError::PreparationFailed(Box::new(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            )))
        })?;
        let NativeOperation {
            binding,
            request,
            context,
            flight: _flight,
        } = prepared.admit(submission.clone())?;
        let expected = request.submission_id.clone();
        let delivered_context = request.context.clone();
        drop(_preparation);
        // The journal flight and the invocation's cancellation now guard the native send, so
        // configuration, close, and shutdown need not wait for the provider's reply.
        drop(_owner);
        drop(_admission);
        let native_scope = request.scope.clone();
        let result = super::operation::observe(
            self.trace.clone(),
            &self.core_events,
            ProviderOperation::TurnStart,
            &context,
            native_scope.clone().into(),
            Some(binding.clone()),
            self.native.turn_start(context.clone(), &binding, *request),
        )
        .await
        .map_err(|error| input_rejection(ProviderOperation::TurnStart, error));
        let accepted = match result {
            Ok(accepted) => accepted,
            Err(primary @ (ProviderError::NotConsumed | ProviderError::PreparationFailed(_))) => {
                drop(_flight);
                // Negative delivery evidence does not prove an allocated native scope has collected.
                let collected = self
                    .collect_unconsumed_invocation(
                        &native_scope,
                        OperationControl::cancellation_collection()?,
                    )
                    .await;
                let collected = match collected {
                    Ok(()) => {
                        let rejected = ProviderFailure::new(
                            ProviderOperation::TurnStart,
                            ProviderFailureKind::Rejected,
                        );
                        let failure = match &primary {
                            ProviderError::PreparationFailed(cause) => match cause.as_ref() {
                                ProviderError::Failure { failure, .. } => *failure,
                                _ => rejected,
                            },
                            _ => rejected.at_phase(
                                forge_provider_api::ProviderPhase::Observation,
                                forge_provider_api::FailureDisposition::Unchanged,
                            ),
                        };
                        crate::storage::SqliteStore::persist_unconsumed_turn(
                            &self.root,
                            native_scope,
                            failure,
                            super::retry::now_ms(),
                        )
                        .await
                        .map_err(super::submission::journal_failure)
                    }
                    Err(error) => Err(error),
                };
                return match collected {
                    Ok(()) => Err(primary),
                    Err(cleanup) => Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: vec![cleanup],
                    }),
                };
            }
            Err(error) => return Err(error),
        };
        if accepted.submission_id != expected {
            return self.invalid_acceptance(&binding).await;
        }
        // Only an accepted submission proves the conversation received its context sections.
        host.context_delivery
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .commit(&delivered_context);
        Ok(())
    }

    /// Complete all host preparation before a native operation can consume input.
    async fn prepare_dispatch(
        &self,
        request: ProviderRequest,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<PreparedOperation, ProviderError> {
        let owner = request.owner().map_err(|_| {
            ProviderError::from(ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ))
        })?;
        if owner != scope.owner() {
            return Err(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch.into());
        }
        let submission = request
            .submission
            .as_ref()
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
        let invocation = request.submission_invocation();
        submission
            .persist(move |receipt| receipt.seal_request(invocation).map_err(Into::into))
            .await
            .map_err(super::submission::journal_failure)?;
        let prepared_attachments = prepare_attachments(
            request.input.clone(),
            self.native.image_attachment_delivery(),
            ProviderOperation::TurnStart,
        )
        .await?;
        let input = neutralized_input(request.input.normalized());
        let included_inputs = submission.included_inputs()?;
        if included_inputs.len() != request.recovered_input.len() {
            return Err(ProviderError::Observation(
                forge_provider_api::ObservationFailure::ownership_conflict(),
            ));
        }
        let mut recovered_inputs =
            Vec::with_capacity(request.recovered_input.len() + request.pending_inputs.len());
        let recovered_image_delivery = self.native.recovered_image_attachment_delivery();
        let prior_attempts = request
            .recovered_input
            .iter()
            .zip(included_inputs.into_iter().map(Some));
        let owed_inputs = request.pending_inputs.iter().map(|input| (input, None));
        for (recovered, covered_input) in prior_attempts.chain(owed_inputs) {
            recovered_inputs.push(forge_provider_api::RecoveredInput {
                covered_input,
                input: neutralized_input(recovered.normalized()),
                attachments: prepare_attachments(
                    recovered.clone(),
                    recovered_image_delivery,
                    ProviderOperation::TurnStart,
                )
                .await?,
            });
        }
        let binding = self.binding_under_admission(&request).await?;
        let host = self.session(owner.clone()).await;
        let bound = host.initialized.get().ok_or_else(|| {
            ProviderError::from(ProviderFailure::new(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::SessionMissing,
            ))
        })?;

        let previous = host.invocations.lock().await.get(&scope.turn_id).cloned();
        if let Some(previous) = previous {
            if previous.foreground_pending() {
                return Err(failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ));
            }
            // A settled attempt cannot authorize callbacks against its replacement's policy.
            previous.cancel();
        }
        host.observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .ownership
            .as_mut()
            .ok_or_else(|| {
                ProviderError::Observation(
                    forge_provider_api::ObservationFailure::ownership_conflict(),
                )
            })?
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .prepare(scope.clone())?;
        let (sink, events) = super::events::channel(scope.clone());
        let skills = match self
            .descriptor
            .capability
            .integration
            .resource_target
            .as_deref()
        {
            Some(target) => {
                let resource_error =
                    |_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected);
                let resources = if let Some(resources) = &bound.resources {
                    resources.clone()
                } else if request.mode == super::PromptMode::Background {
                    Arc::new(crate::settings::SessionResources::default())
                } else {
                    Arc::new(
                        crate::settings::SessionResources::load(
                            &self.root,
                            (&request).into(),
                            self.descriptor.kind.as_str(),
                            target,
                        )
                        .map_err(resource_error)?,
                    )
                };
                Some(
                    self.permissions
                        .skills(&request, &resources.selected_skill)
                        .map_err(resource_error)?,
                )
            }
            None => None,
        };
        let mut context = request
            .control_context
            .clone()
            .unwrap_or_else(|| crate::tools::ControlTurnContext::inactive(request.mode));
        context.question_invocation = Some(scope.clone());
        if let Some(checks) = &context.checks {
            context.checks = Some(
                checks
                    .bind_invocation(scope.clone(), sink.clone())
                    .map_err(|error| {
                        super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
                    })?,
            );
        }
        context.bind_task_authority_progress();
        let directories = self
            .permissions
            .directories(Some(&self.root), &request, &scope)
            .map_err(|error| {
                super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
            })?;
        if let Some(lsp) = &context.lsp {
            let protected_path = self
                .permissions
                .store()
                .read()
                .map_err(|_| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?
                .open()
                .0
                .into();
            lsp.bind_mutation_policy(directories.policy(), protected_path)
                .map_err(|error| {
                    super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
                })?;
        }
        let tools = crate::tools::ControlToolRegistry
            .definition_list_for_context(Some(&context), scope.owner().is_root());
        let turn_context = {
            let sections = request.standing_sections(&tools);
            let delivery = host
                .context_delivery
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            // Bundled Antigravity can compact without notifying the client.
            if self.descriptor.kind.as_str() == "antigravity" {
                delivery.all(sections)
            } else {
                delivery.pending(sections)
            }
        };
        let permissions = Arc::new(
            crate::permissions::provider::ProviderPermissionContext::new(self.permissions.clone())
                .with_host_tools(&tools)
                .track_tool_work(context.tool_watchdog.clone()),
        );
        permissions
            .bind_provider_fence(self.closed.clone())
            .map_err(|error| {
                super::lifecycle_error::classify(ProviderOperation::TurnStart, error)
            })?;
        permissions
            .configure(
                owner,
                request.approval_mode,
                request.workspace.clone(),
                Some(sink.clone()),
            )
            .map_err(|_| {
                ProviderError::from(ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Rejected,
                ))
            })?;
        // Background generation returns text only, so every native tool request is rejected.
        if request.mode == super::PromptMode::Background {
            permissions.deny_all_tools().map_err(|_| {
                failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected)
            })?;
        }
        permissions.bind_context(Some(&context)).map_err(|_| {
            ProviderError::from(ProviderFailure::new(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Rejected,
            ))
        })?;
        context.file_permissions = Some(permissions.clone());
        let endpoint = Arc::new(ControlSession::new(tools.clone()));
        endpoint.begin(context.clone(), sink).await;
        let binding_control = host.endpoint.get().map(|binding| binding.control.clone());
        let relay = super::host_invocation::HostEventRelay::start(
            binding.id.clone(),
            events,
            host.sender.clone(),
        );
        let effects = Arc::new(super::host_invocation::HostInvocation::new(
            binding.id.clone(),
            scope.clone(),
            &request,
            context.clone(),
            &tools,
            super::host_invocation::HostInvocationResources {
                provider_closed: self.closed.clone(),
                provider_id: self.descriptor.kind.clone(),
                permissions: permissions.clone(),
                directories: Some(directories),
                endpoint: endpoint.clone(),
                binding_control,
                relay,
                skills,
            },
        ));
        let delegated: Arc<dyn forge_provider_api::control::ProviderTools> = effects.clone();
        endpoint.bind_host(scope.clone(), Arc::downgrade(&delegated));
        *host.request.lock().await = Some(request.clone());
        host.invocations
            .lock()
            .await
            .insert(scope.turn_id.clone(), effects.clone());
        let configuration = forge_provider_api::InvocationConfiguration {
            model: model_selection(&request),
            access: request.provider_access(),
            approval: request.approval_mode,
        };
        let receipt = request
            .submission
            .ok_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Rejected))?;
        let native_receipt = receipt.receipt_for_attempt()?;
        let submission_id = native_receipt.id().clone();
        let attempt_id = native_receipt.attempt_id()?;
        let dispatch =
            receipt.prepare_dispatch(&request.dispatch, binding.id.clone(), scope.clone())?;
        Ok(PreparedOperation {
            binding: binding.id,
            effects: effects.clone(),
            request: Box::new(forge_provider_api::PromptRequest {
                configuration,
                tools,
                tool_endpoint: None,
                resource_lease: None,
                thread_id: (scope).owner().thread_id(),
                turn_id: (scope)
                    .turn_id()
                    .expect("admitted scope has a nonempty host turn identity"),

                scope,
                execution: request.mode.execution(),
                attempt_id,
                submission_id,
                dispatch,
                input: {
                    let mut input = input;
                    crate::exchange::TaskStart::announce(context.task_start.as_ref(), &mut input);
                    input
                },
                recovered_inputs,
                context: turn_context,
                attachments: prepared_attachments,
                receipt: native_receipt,
                permissions,
                provider_tools: effects.clone(),
                turn_control: effects.clone(),
                host_effects: effects,
            }),
        })
    }

    /// Borrow the selected provider's baseline identity and registry capabilities.
    pub fn descriptor(&self) -> &forge_provider_api::ProviderDescriptor {
        &self.descriptor
    }

    /// Adapt deterministic provider controls without exposing any native protocol.
    pub(crate) fn mock_response_control(
        &self,
    ) -> Option<super::mock_response::MockResponseControl> {
        self.test_control
            .clone()
            .map(super::mock_response::MockResponseControl::new)
    }

    /// Deliver independently journaled input to its original owner and invocation.
    pub(crate) async fn turn_steer(
        &self,
        owner: &ThreadOwner,
        scope: forge_provider_api::InvocationScope,
        input: super::SteeringInput,
        publication: Option<Arc<tokio::sync::Notify>>,
    ) -> Result<(), ProviderError> {
        let admission = self
            .provider_shared(ProviderOperation::TurnSteer, Some(owner))
            .await;
        let owner_admission = self.owner_shared(ProviderOperation::TurnSteer, owner).await;
        let (binding, mut request) =
            self.prepare_steering(owner, scope, input)
                .await
                .map_err(|error| {
                    ProviderError::PreparationFailed(Box::new(
                        error.for_operation(ProviderOperation::TurnSteer),
                    ))
                })?;
        let dispatch = if let (Some(publication), Some(receipt)) =
            (publication, request.delivery.receipt())
        {
            let (reporter, observer) = forge_provider_api::submission::DispatchReporter::channel(
                binding.clone(),
                request.scope.clone(),
                receipt.id().clone(),
                receipt.attempt_id()?,
            );
            request.dispatch = Some(reporter);
            Some((publication, observer))
        } else {
            None
        };
        let expected = request.delivery.submission_id().cloned();
        let operation = OperationControl::fresh(ProviderOperation::TurnSteer)?;
        let context = operation.context();
        // Release admission before the native steer, as `turn_start` does. Some providers answer
        // a steer only when the whole turn ends, and holding admission that long would queue
        // configuration and close behind it. The steered invocation stays registered, so close and
        // shutdown still cancel it and native close ends the outstanding steer.
        drop(owner_admission);
        drop(admission);
        let work = super::operation::observe(
            self.trace.clone(),
            &self.core_events,
            ProviderOperation::TurnSteer,
            &context,
            request.scope.clone().into(),
            Some(binding.clone()),
            self.native.turn_steer(context.clone(), &binding, request),
        );
        let accepted = if let Some((publication, mut observer)) = dispatch {
            tokio::pin!(work);
            tokio::select! {
                biased;
                handoff = observer.wait() => {
                    if handoff.is_ok() {
                        publication.notify_one();
                    }
                    work.await
                }
                accepted = &mut work => accepted,
            }
        } else {
            work.await
        }
        .map_err(|error| input_rejection(ProviderOperation::TurnSteer, error))?;
        let actual = match accepted {
            forge_provider_api::SteeringAcceptance::Tracked { submission_id } => {
                Some(submission_id)
            }
            forge_provider_api::SteeringAcceptance::Context => None,
        };
        if actual != expected {
            return self.invalid_acceptance(&binding).await;
        }
        Ok(())
    }

    /// Prepare steering without changing the original invocation or inventing receipt identities.
    async fn prepare_steering(
        &self,
        owner: &ThreadOwner,
        scope: forge_provider_api::InvocationScope,
        input: super::SteeringInput,
    ) -> Result<(BindingId, forge_provider_api::SteeringRequest), ProviderError> {
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::Rejected,
            ));
        }
        if owner != &scope.owner() {
            return Err(forge_provider_api::lifecycle::LifecycleError::OwnershipMismatch.into());
        }
        let session = self
            .sessions
            .lock()
            .await
            .get(owner)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnSteer,
                    ProviderFailureKind::SessionMissing,
                )
            })?;
        let native = session.initialized.get().ok_or_else(|| {
            failure(
                ProviderOperation::TurnSteer,
                ProviderFailureKind::SessionMissing,
            )
        })?;
        let invocation = session
            .invocations
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned()
            .ok_or_else(|| failure(ProviderOperation::TurnSteer, ProviderFailureKind::Rejected))?;
        let invocation = invocation.submission_invocation(&scope)?;
        let (delivery, normalized, attachments) = match input.submission() {
            Some(receipt) => {
                let invocation = invocation.clone();
                receipt
                    .persist(move |receipt| receipt.seal_request(invocation).map_err(Into::into))
                    .await
                    .map_err(super::submission::journal_failure)?;
                let record = receipt.record().map_err(|_| {
                    failure(
                        ProviderOperation::TurnSteer,
                        ProviderFailureKind::Persistence,
                    )
                })?;
                let normalized = record.request.input.normalized();
                let attachments = prepare_attachments(
                    record.request.input.clone(),
                    self.native.image_attachment_delivery(),
                    ProviderOperation::TurnSteer,
                )
                .await?;
                let delivery_receipt = receipt.receipt_for_attempt()?;
                crate::storage::SqliteStore::persist_provider_steering_claim(
                    &self.root,
                    scope.clone(),
                    receipt,
                    delivery_receipt.attempt_id()?,
                )
                .await
                .map_err(super::submission::journal_failure)?;
                (
                    forge_provider_api::SteeringDelivery::Tracked {
                        receipt: delivery_receipt,
                    },
                    normalized,
                    attachments,
                )
            }
            None => match input.agent_result() {
                Some(result) => (
                    forge_provider_api::SteeringDelivery::Context,
                    forge_provider_api::forge::TurnInput::child_continuation(vec![result.clone()])
                        .expect("one child result is not empty"),
                    Arc::from([]),
                ),
                None => {
                    return Err(failure(
                        ProviderOperation::TurnSteer,
                        ProviderFailureKind::Rejected,
                    ));
                }
            },
        };
        Ok((
            native.binding.id.clone(),
            forge_provider_api::SteeringRequest {
                scope,
                delivery,
                dispatch: None,
                input: {
                    let mut normalized = neutralized_input(normalized);
                    crate::exchange::TaskStart::announce(input.task_start(), &mut normalized);
                    normalized
                },
                attachments,
            },
        ))
    }

    /// Fence a provider that acknowledges a different normalized input than was admitted.
    async fn invalid_acceptance(&self, binding: &BindingId) -> Result<(), ProviderError> {
        let primary = ProviderError::Observation(
            forge_provider_api::lifecycle::ObservationFailure::ownership_conflict(),
        );
        let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
        self.register_binding_operation(&context, binding).await?;
        match self.native.thread_close(context, binding).await {
            Ok(()) => Err(primary),
            Err(cleanup) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cleanup],
            }),
        }
    }

    /// Forward a title only while the original owner still controls this binding.
    pub(crate) fn thread_rename(&self, owner: &ThreadOwner, binding: &BindingId, name: &str) {
        if matches!(
            self.binding_source_status(binding, owner, None),
            Ok(NativeBindingStatus::Active)
        ) {
            self.native.thread_rename(binding, name);
        }
    }

    /// Inspect an already open binding without waiting for an opening or retiring owner.
    pub(crate) fn ready_binding(&self, owner: &ThreadOwner) -> Option<BindingId> {
        let sessions = self.sessions.try_lock().ok()?;
        let session = sessions.get(owner)?;
        session.ensure_resource_admission().ok()?;
        let bound = session.initialized.get()?;
        (self
            .binding_source_status(&bound.binding.id, owner, None)
            .ok()?
            == NativeBindingStatus::Active)
            .then(|| bound.binding.id.clone())
    }

    /// Report a conversation-owned open that has entered the adapter.
    pub(crate) async fn opening_pending(&self, owner: &ThreadOwner) -> bool {
        self.sessions
            .lock()
            .await
            .get(owner)
            .is_some_and(|session| session.open_operation.pending_id().is_some())
    }

    /// Open or resume native history without creating an exchange.
    pub async fn thread_open(
        &self,
        request: ProviderRequest,
    ) -> Result<Option<forge_provider_api::ProviderSessionId>, ProviderError> {
        Ok(self.binding_for(&request).await?.provider_session_id)
    }

    /// Read negotiated owner state, using registry baseline before a binding exists.
    pub async fn capabilities(
        &self,
        owner: &ThreadOwner,
    ) -> forge_provider_api::CapabilityManifest {
        let session = self.sessions.lock().await.get(owner).cloned();
        session
            .and_then(|host| {
                host.observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .capabilities
                    .clone()
            })
            .unwrap_or_else(|| {
                forge_provider_api::CapabilityManifest::from_descriptor(self.descriptor().clone())
            })
    }

    /// Select discovery context without opening or reconfiguring a session.
    pub async fn query_context(
        &self,
        request: &super::ProviderCatalogRequest,
    ) -> Result<forge_provider_api::QueryContext, ProviderError> {
        Ok(self.catalog_binding(request).await?.0)
    }

    /// Sample the binding identity and its resource snapshot at the same boundary.
    async fn catalog_binding(
        &self,
        request: &super::ProviderCatalogRequest,
    ) -> Result<
        (
            forge_provider_api::QueryContext,
            Option<Arc<crate::settings::SessionResources>>,
        ),
        ProviderError,
    > {
        self.ensure_admission(ProviderOperation::Inspect)?;
        let owner = request
            .owner()
            .map_err(|_| failure(ProviderOperation::Inspect, ProviderFailureKind::Rejected))?;
        let sessions = self.sessions.lock().await;
        Ok(
            match sessions.get(&owner).and_then(|host| host.initialized.get()) {
                Some(bound) if !bound.retiring.load(std::sync::atomic::Ordering::Acquire) => (
                    forge_provider_api::QueryContext::Binding(bound.binding.id.clone()),
                    bound.resources.clone(),
                ),
                Some(_) => {
                    return Err(failure(
                        ProviderOperation::Inspect,
                        ProviderFailureKind::BindingClosed,
                    ));
                }
                None => (
                    forge_provider_api::QueryContext::Workspace(
                        forge_provider_api::WorkspaceContext {
                            workspace: request.workspace.clone(),
                        },
                    ),
                    None,
                ),
            },
        )
    }

    /// Get the resource catalog applied to this binding or the selection for its next open.
    pub(crate) async fn configured_resources(
        &self,
        request: &super::ProviderCatalogRequest,
    ) -> anyhow::Result<(
        forge_provider_api::QueryContext,
        Option<Arc<crate::settings::SessionResources>>,
    )> {
        let (context, bound_resources) = self.catalog_binding(request).await?;
        let resources = match bound_resources {
            Some(resources) => Some(resources),
            None => self.desired_resources(request.into())?,
        };
        Ok((context, resources))
    }

    /// Capture applied resources for settings confirmation and notice publication.
    pub(crate) async fn configuration_resources(
        &self,
        request: &super::ProviderCatalogRequest,
    ) -> anyhow::Result<ConfigurationResources> {
        // Exclude publication while a retained open transfers its resource snapshot.
        let immutable_admission = if self.retains_resource_snapshot() {
            Some(self.resource_admission.write().await)
        } else {
            None
        };
        self.ensure_admission(ProviderOperation::Inspect)?;
        let owner = request
            .owner()
            .map_err(|_| failure(ProviderOperation::Inspect, ProviderFailureKind::Rejected))?;
        if immutable_admission.is_some()
            && let Some(host) = self.sessions.lock().await.get(&owner)
        {
            host.ensure_resource_admission()?;
            let resources = host
                .initialized
                .get()
                .and_then(|bound| bound.resources.clone())
                .or_else(|| host.open_operation.pending_resources());
            if let Some(resources) = resources {
                return Ok(ConfigurationResources::Immutable(resources));
            }
        }
        Ok(ConfigurationResources::Desired(
            self.desired_resources(request.into())?,
        ))
    }

    /// Resolve a provider's requested resources without starting native work.
    fn desired_resources(
        &self,
        scope: super::ResourceCatalogScope<'_>,
    ) -> anyhow::Result<Option<Arc<crate::settings::SessionResources>>> {
        self.descriptor
            .capability
            .integration
            .resource_target
            .as_deref()
            .map(|target| {
                crate::settings::SessionResources::load(
                    &self.root,
                    scope,
                    self.descriptor.kind.as_str(),
                    target,
                )
                .map(Arc::new)
            })
            .transpose()
    }

    /// Commit a resource setting against the same binding admission that samples it on open.
    pub(crate) async fn commit_resource_settings<T>(
        &self,
        request: super::ProviderCatalogRequest,
        changes: &[forge_provider_api::capability::CapabilityId],
        commit: impl FnOnce() -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        use forge_provider_api::capability::{ProviderFeature, UnsupportedCapability};
        let _resource_edit = self.resource_admission.write().await;
        self.ensure_admission(ProviderOperation::Inspect)?;
        let owner = request
            .owner()
            .map_err(|_| failure(ProviderOperation::Inspect, ProviderFailureKind::Rejected))?;
        let host = self.sessions.lock().await.get(&owner).cloned();
        if let Some(host) = host {
            host.ensure_resource_admission()?;
            let capabilities = if host.initialized.get().is_some() {
                host.observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .capabilities
                    .clone()
            } else if host.open_operation.pending_resources().is_some() {
                // A native open outlives its waiter and retains the original settings.
                Some(forge_provider_api::CapabilityManifest::from_descriptor(
                    self.descriptor().clone(),
                ))
            } else {
                None
            };
            anyhow::ensure!(
                capabilities.is_none_or(|capabilities| {
                    changes
                        .iter()
                        .all(|capability| capabilities.supports(*capability))
                }),
                UnsupportedCapability(ProviderFeature::ResourceSelection)
            );
        }
        commit()
    }

    /// Keep opening selections when the native binding has no live resource mutation.
    fn retains_resource_snapshot(&self) -> bool {
        use forge_provider_api::capability::CapabilityId;
        let manifest =
            forge_provider_api::CapabilityManifest::from_descriptor(self.descriptor().clone());
        self.descriptor
            .capability
            .integration
            .resource_target
            .is_some()
            && [CapabilityId::SkillMutation, CapabilityId::McpMutation]
                .into_iter()
                .all(|id| !manifest.supports(id))
    }

    /// Apply host-selected resources through the normalized configuration boundary.
    pub(crate) async fn thread_configure(
        &self,
        desired: ProviderRequest,
        selection: &crate::settings::PortableSettings,
        deadline: Option<tokio::time::Instant>,
    ) -> Result<ConfigureReceipt, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadConfigure)?;
        let owner = desired.owner().map_err(|_| {
            failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Rejected,
            )
        })?;
        // Configuration excludes only this owner's operations, and it waits for them no longer
        // than its own deadline: a configure the user already gave up on must not stay queued.
        let _admission = self
            .provider_shared_before(ProviderOperation::ThreadConfigure, &owner, deadline)
            .await?;
        let _owner = self
            .owner_exclusive(ProviderOperation::ThreadConfigure, &owner, deadline)
            .await?;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Rejected,
            ));
        }
        let host = self.sessions.lock().await.get(&owner).cloned();
        let Some(host) = host else {
            return Ok(ConfigureReceipt::Deferred);
        };
        if host.closing.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            ));
        }
        // Initialization reads committed settings; no native configuration exists to mutate yet.
        let Some(bound) = host.initialized.get() else {
            return Ok(ConfigureReceipt::Deferred);
        };
        if bound.retiring.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let operation = OperationControl::fresh(ProviderOperation::ThreadConfigure)?;
        let context = match deadline {
            Some(deadline) => operation.context().bounded_by(deadline),
            None => operation.context(),
        };
        context.check_admission(ProviderOperation::ThreadConfigure)?;
        let before_history = {
            let mut state = host.observation.lock().map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Runtime,
                )
            })?;
            if state.closed {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::BindingClosed,
                ));
            }
            state.last_configuration = Some(context.id().clone());
            state
                .identity
                .clone()
                .or_else(|| bound.binding.provider_session_id.clone())
        };
        let descriptor = self.descriptor();
        let resources = match (
            bound.resources.as_ref(),
            descriptor.capability.integration.resource_target.as_deref(),
        ) {
            (Some(resources), _) => resources.selection(),
            (None, Some(target)) => crate::settings::SessionResources::load_with_selection(
                &self.root,
                (&desired).into(),
                descriptor.kind.as_str(),
                target,
                Some(selection),
            )
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Rejected,
                )
            })?
            .selection(),
            (None, None) => Default::default(),
        };
        let configuration = forge_provider_api::SessionConfiguration {
            model: model_selection(&desired),
            access: desired.access.clone(),
            approval: desired.approval_mode,
            resources,
        };
        let configured = super::operation::observe(
            self.trace.clone(),
            &self.core_events,
            ProviderOperation::ThreadConfigure,
            &context,
            forge_provider_api::EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(owner.clone()),
            },
            Some(bound.binding.id.clone()),
            self.native
                .thread_configure(context.clone(), &bound.binding.id, configuration),
        )
        .await;
        let configured = match configured {
            Ok(configured) => configured,
            Err(error) => {
                if error.primary_failure().is_some_and(|failure| {
                    failure.kind() == ProviderFailureKind::Persistence
                        && failure.disposition()
                            == forge_provider_api::FailureDisposition::Invalidated
                }) {
                    host.closing
                        .store(true, std::sync::atomic::Ordering::Release);
                    bound
                        .retiring
                        .store(true, std::sync::atomic::Ordering::Release);
                    for invocation in host.invocations.lock().await.values() {
                        invocation.cancel();
                    }
                }
                return Err(error);
            }
        };
        self.wait_watermark(&owner, configured.watermark).await?;
        let after_history = {
            let mut state = host
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if state.capabilities.as_ref().is_none_or(|current| {
                current.effective_revision <= configured.capabilities.effective_revision
            }) {
                state.capabilities = Some(configured.capabilities.clone());
            }
            state
                .identity
                .clone()
                .or_else(|| bound.binding.provider_session_id.clone())
        };
        host.sender
            .send(Ok(ProviderObservation::host(super::HarnessEvent::Host {
                scope: forge_provider_api::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(owner.clone()),
                },
                event: super::HostEvent::CapabilitiesNegotiated {
                    binding_id: bound.binding.id.clone(),
                    manifest: configured.capabilities.clone(),
                    history: None,
                },
            })))
            .map_err(|_| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Transport,
                )
            })?;
        *host.request.lock().await = Some(desired);
        let receipt = ConfiguredBindingReceipt {
            operation: context.id().clone(),
            owner: owner.clone(),
            binding: bound.binding.id.clone(),
            before_history,
            after_history,
            watermark: configured.watermark,
            host: Arc::downgrade(&host),
            provider_closed: Arc::downgrade(&self.closed),
        };
        receipt.validate(&owner)?;
        Ok(ConfigureReceipt::Applied(receipt))
    }

    /// Read model choices through a read-only workspace or exact-binding context.
    pub async fn model_list(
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
        self.register_query_operation(&context, &query).await?;
        let span = tracing::info_span!(
            "provider.catalog",
            operation_id = context.id().as_str(),
            operation = ?ProviderOperation::ModelList,
        );
        tracing::Instrument::instrument(self.native.model_list(context, query), span).await
    }

    /// Read account and session usage only from the current native binding.
    pub(crate) async fn usage_read(
        &self,
        request: &super::ProviderCatalogRequest,
    ) -> Result<Option<forge_provider_api::usage::ProviderUsage>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        self.ensure_admission(operation)?;
        let forge_provider_api::QueryContext::Binding(expected) =
            self.query_context(request).await?
        else {
            return Ok(None);
        };
        let owner = request
            .owner()
            .map_err(|_| failure(operation, ProviderFailureKind::Rejected))?;
        let (binding, observation) = self.observe_binding(operation, &owner).await?;
        if binding != expected {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        let context = OperationControl::fresh(operation)?.context();
        self.register_binding_operation(&context, &binding).await?;
        let native = self.native.clone();
        let reading = tokio::spawn(async move {
            let _observation = observation;
            native.usage_read(context, &binding).await
        })
        .await
        .map_err(|_| failure(operation, ProviderFailureKind::Runtime))?;
        if self.query_context(request).await? != forge_provider_api::QueryContext::Binding(expected)
        {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        reading
    }

    /// Read billing for the main binding or a history-owned Copilot session.
    pub(crate) async fn usage_breakdown(
        &self,
        request: &super::ProviderCatalogRequest,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<forge_provider_api::usage::NativeUsageBreakdown>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        self.ensure_admission(operation)?;
        let forge_provider_api::QueryContext::Binding(expected) =
            self.query_context(request).await?
        else {
            return Ok(None);
        };
        let owner = request
            .owner()
            .map_err(|_| failure(operation, ProviderFailureKind::Rejected))?;
        let (binding, observation) = self.observe_binding(operation, &owner).await?;
        if binding != expected {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        let context = OperationControl::fresh(operation)?.context();
        self.register_binding_operation(&context, &binding).await?;
        let native = self.native.clone();
        let target = target.cloned();
        let reading = tokio::spawn(async move {
            let _observation = observation;
            native
                .usage_breakdown(context, &binding, target.as_ref(), include_token_credits)
                .await
        })
        .await
        .map_err(|_| failure(operation, ProviderFailureKind::Runtime))?;
        if self.query_context(request).await? != forge_provider_api::QueryContext::Binding(expected)
        {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        reading
    }

    /// Read skill choices without changing enablement.
    pub async fn skill_list(
        &self,
        context: forge_provider_api::QueryContext,
    ) -> Result<Vec<super::SkillDefinition>, ProviderError> {
        self.ensure_admission(ProviderOperation::SkillList)?;
        let operation = OperationControl::fresh(ProviderOperation::SkillList)?.context();
        self.register_query_operation(&operation, &context).await?;
        let span = tracing::info_span!(
            "provider.catalog",
            operation_id = operation.id().as_str(),
            operation = ?ProviderOperation::SkillList,
        );
        tracing::Instrument::instrument(self.native.skill_list(operation, context), span).await
    }

    /// Inspect or save a future instruction exclusion for the current Copilot binding.
    pub(crate) async fn instruction_catalog(
        &self,
        request: &super::ProviderCatalogRequest,
        selection: Option<forge_provider_api::catalog::InstructionSelection>,
    ) -> anyhow::Result<Vec<forge_provider_api::catalog::InstructionSource>> {
        anyhow::ensure!(
            self.descriptor().kind.as_str() == "copilot",
            "/instructions is not supported for {}.",
            self.descriptor().label
        );
        let query = self.query_context(request).await?;
        let forge_provider_api::QueryContext::Binding(binding) = &query else {
            anyhow::bail!(
                "Copilot is not connected yet. Open /instructions once the session connects."
            );
        };
        let context = OperationControl::fresh(ProviderOperation::Inspect)?.context();
        self.register_query_operation(&context, &query).await?;
        let mut sources = self.native.instruction_list(context, binding).await?;
        let workspace = Path::new(&request.workspace);
        let preference = crate::storage::preferences::WorkspaceExclusion::CopilotInstruction;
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

    /// Capture one live binding and its applied resource catalog for inspection.
    pub(crate) async fn context_target(
        &self,
        request: &super::ProviderCatalogRequest,
    ) -> Result<Option<(BindingId, Option<Arc<crate::settings::SessionResources>>)>, ProviderError>
    {
        let (query, resources) = self.catalog_binding(request).await?;
        Ok(match query {
            forge_provider_api::QueryContext::Binding(binding) => Some((binding, resources)),
            forge_provider_api::QueryContext::Workspace(_) => None,
        })
    }

    /// Read context accounting under the exact conversation's inspection lifetime.
    pub(crate) async fn context_breakdown(
        &self,
        request: &super::ProviderCatalogRequest,
        expected: &BindingId,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        let operation = ProviderOperation::Inspect;
        self.ensure_admission(operation)?;
        let owner = request.inspection_owner()?;
        let (binding, observation) = self.observe_binding(operation, &owner).await?;
        if &binding != expected {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        let context = OperationControl::fresh(operation)?.context();
        self.register_binding_operation(&context, &binding).await?;
        let native = self.native.clone();
        let reading = tokio::spawn(async move {
            let _observation = observation;
            native.context_breakdown(context, &binding).await
        })
        .await
        .map_err(|_| failure(operation, ProviderFailureKind::Runtime))?;
        if self.query_context(request).await?
            != forge_provider_api::QueryContext::Binding(expected.clone())
        {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        reading
    }

    /// Read configured definitions or observed readiness without hidden configuration writes.
    pub async fn mcp_list(
        &self,
        query: forge_provider_api::McpQuery,
    ) -> Result<Vec<super::McpDefinition>, ProviderError> {
        self.ensure_admission(ProviderOperation::McpList)?;
        let context = OperationControl::fresh(ProviderOperation::McpList)?.context();
        self.register_query_operation(&context, query.context())
            .await?;
        let span = tracing::info_span!(
            "provider.catalog",
            operation_id = context.id().as_str(),
            operation = ?ProviderOperation::McpList,
        );
        tracing::Instrument::instrument(self.native.mcp_list(context, query), span).await
    }

    /// Register an operation against the exact retained generation before native request dispatch.
    async fn register_binding_operation(
        &self,
        context: &forge_provider_api::OperationContext,
        binding: &BindingId,
    ) -> Result<(), ProviderError> {
        let sessions = self.sessions.lock().await;
        let owner = sessions
            .iter()
            .find_map(|(owner, host)| {
                host.initialized
                    .get()
                    .filter(|bound| &bound.binding.id == binding)
                    .map(|_| owner.clone())
            })
            .ok_or_else(|| {
                ProviderError::Observation(
                    forge_provider_api::ObservationFailure::ownership_conflict(),
                )
            })?;
        self.core_events.operations().register(
            context.id().clone(),
            forge_provider_api::EventScope::Binding {
                thread_id: owner.thread_id(),
            },
            Some(binding.clone()),
        )
    }

    /// Register discovery only when its explicit query targets an existing binding.
    async fn register_query_operation(
        &self,
        context: &forge_provider_api::OperationContext,
        query: &forge_provider_api::QueryContext,
    ) -> Result<(), ProviderError> {
        match query {
            forge_provider_api::QueryContext::Binding(binding) => {
                self.register_binding_operation(context, binding).await
            }
            forge_provider_api::QueryContext::Workspace(_) => Ok(()),
        }
    }

    /// Retain a read operation without delaying immediate native admission revocation.
    async fn observe_binding(
        &self,
        operation: ProviderOperation,
        owner: &ThreadOwner,
    ) -> Result<(BindingId, HostObservation), ProviderError> {
        let host = self
            .sessions
            .lock()
            .await
            .get(owner)
            .cloned()
            .ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))?;
        let bound = host
            .initialized
            .get()
            .ok_or_else(|| failure(operation, ProviderFailureKind::SessionMissing))?;
        let binding = bound.binding.id.clone();
        {
            let mut pending = host
                .observers
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if host.closing.load(std::sync::atomic::Ordering::Acquire)
                || bound.retiring.load(std::sync::atomic::Ordering::Acquire)
            {
                return Err(failure(operation, ProviderFailureKind::BindingClosed));
            }
            *pending = pending
                .checked_add(1)
                .ok_or_else(|| failure(operation, ProviderFailureKind::Runtime))?;
        }
        Ok((binding, HostObservation { host }))
    }

    /// Read live todos only while the requesting turn still owns this binding.
    pub async fn get_todos(
        &self,
        owner: &ThreadOwner,
        binding: &BindingId,
    ) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        let operation = ProviderOperation::GetTodos;
        self.ensure_admission(operation)?;
        let (current, _permit) = self.observe_binding(operation, owner).await?;
        if &current != binding {
            return Err(failure(operation, ProviderFailureKind::BindingClosed));
        }
        let read = TodoRead(OperationControl::fresh(operation)?);
        let context = read.0.context();
        self.register_binding_operation(&context, binding).await?;
        self.native.get_todos(context, binding).await
    }

    /// Read terminals from an existing exact binding without opening a missing session.
    pub async fn terminal_list(
        &self,
        request: super::ProviderCatalogRequest,
    ) -> Result<super::terminal::TerminalInventory, ProviderError> {
        self.ensure_admission(ProviderOperation::TerminalList)?;
        let owner = request.owner().map_err(|_| {
            failure(
                ProviderOperation::TerminalList,
                ProviderFailureKind::Rejected,
            )
        })?;
        // A registered owner opens its native conversation on first input, so an
        // unopened owner has no provider-owned shells to report.
        let host = self.sessions.lock().await.get(&owner).cloned();
        let Some(bound) = host.as_ref().and_then(|host| host.initialized.get()) else {
            return Ok(super::terminal::TerminalInventory::observed(Vec::new()));
        };
        if bound.retiring.load(std::sync::atomic::Ordering::Acquire) {
            return Ok(if bound.retired.try_lock().is_ok_and(|retired| *retired) {
                super::terminal::TerminalInventory::observed(Vec::new())
            } else {
                super::terminal::TerminalInventory::opening()
            });
        }
        let (binding, permit) = self
            .observe_binding(ProviderOperation::TerminalList, &owner)
            .await?;
        let context = OperationControl::fresh(ProviderOperation::TerminalList)?.context();
        self.register_binding_operation(&context, &binding).await?;
        let native = self.native.clone();
        tokio::spawn(async move {
            let _permit = permit;
            native.terminal_list(context, &binding).await
        })
        .await
        .map_err(|_| {
            failure(
                ProviderOperation::TerminalList,
                ProviderFailureKind::Runtime,
            )
        })?
    }

    /// Stop an opaque terminal only in the explicitly selected live binding.
    pub async fn terminal_terminate(
        &self,
        request: super::ProviderCatalogRequest,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::TerminalTerminate)?;
        let owner = request.owner().map_err(|_| {
            failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            )
        })?;
        let (binding, permit) = self
            .observe_binding(ProviderOperation::TerminalTerminate, &owner)
            .await?;
        let context = OperationControl::fresh(ProviderOperation::TerminalTerminate)?.context();
        self.register_binding_operation(&context, &binding).await?;
        let native = self.native.clone();
        let terminal = terminal.clone();
        tokio::spawn(async move {
            let _permit = permit;
            native
                .terminal_terminate(context, &binding, &terminal)
                .await
        })
        .await
        .map_err(|_| {
            failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Runtime,
            )
        })?
    }

    /// Fork native history using the first complete request retained for this attempt.
    pub async fn thread_fork(
        &self,
        request: super::ProviderForkRequest,
    ) -> Result<super::ProviderForkResult, ProviderError> {
        self.thread_fork_with_cancellation(request, None).await
    }

    /// Cancel the fork's native operation when its target session closes.
    pub(crate) async fn thread_fork_with_cancellation(
        &self,
        request: super::ProviderForkRequest,
        cancellation: Option<&tokio_util::sync::CancellationToken>,
    ) -> Result<super::ProviderForkResult, ProviderError> {
        let source = request.source.owner().ok();
        let _admission = self
            .provider_shared(ProviderOperation::ThreadFork, source.as_ref())
            .await;
        self.ensure_admission(ProviderOperation::ThreadFork)?;
        let id = forge_provider_api::OperationId::new(format!(
            "fork/{}/{}",
            request.target.thread_id(),
            request.attempt_id
        ))?;
        self.history_operations
            .fork(
                self.native.as_ref(),
                self.trace.clone(),
                &self.core_events,
                id,
                self.prepare_fork_request(request),
                cancellation,
            )
            .await
    }

    /// Run bounded isolated generation through the shared retained utility lifecycle.
    pub async fn generate_text(
        &self,
        request: super::ProviderCatalogRequest,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
        history: &str,
    ) -> Result<String, ProviderError> {
        self.generate_text_with_cancellation(request, purpose, selection, history, None)
            .await
    }

    /// Publish a repository draft before collection and scope cancellation to its utility job.
    pub(crate) async fn generate_text_with_cancellation(
        &self,
        request: super::ProviderCatalogRequest,
        purpose: super::TextGeneration,
        selection: forge_provider_api::ModelSelection,
        history: &str,
        cancellation: Option<tokio_util::sync::CancellationToken>,
    ) -> Result<String, ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadOpen)?;
        let manifest = self.capabilities(&request.inspection_owner()?).await;
        let request = Self::generation_request(
            &manifest,
            request.workspace,
            purpose,
            selection,
            purpose.input(history),
        )?;
        self.utility
            .generate(
                self.native.clone(),
                self.trace.clone(),
                self.generation_access(),
                request,
                cancellation,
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
            self.native.clone(),
            self.trace.clone(),
            self.generation_access(),
            request,
            true,
        )
    }

    fn generation_access(&self) -> forge_provider_api::access::AccessPolicy {
        self.descriptor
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
            return Err(forge_provider_api::capability::UnsupportedCapability(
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
            return Err(forge_provider_api::capability::UnsupportedCapability(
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

    /// Read durable identity already published by open or an ordered binding observation.
    pub async fn retained_session_id(
        &self,
        owner: &ThreadOwner,
    ) -> Option<forge_provider_api::ProviderSessionId> {
        self.sessions.lock().await.get(owner).and_then(|host| {
            host.observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .identity
                .clone()
        })
    }

    /// Retract the exact checked cancelled submission without selecting current history.
    pub async fn input_retract(
        &self,
        context: forge_provider_api::OperationContext,
        owner: &ThreadOwner,
        request: forge_provider_api::InputRetractRequest,
    ) -> Result<forge_provider_api::InputRetractOutcome, ProviderError> {
        let host = self
            .sessions
            .lock()
            .await
            .get(owner)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::InputRetract,
                    ProviderFailureKind::SessionMissing,
                )
            })?;
        let bound = host.initialized.get().ok_or_else(|| {
            failure(
                ProviderOperation::InputRetract,
                ProviderFailureKind::SessionMissing,
            )
        })?;
        // Retracting a turn can also remove the context delivered with it.
        host.clear_context();
        super::operation::observe(
            self.trace.clone(),
            &self.core_events,
            ProviderOperation::InputRetract,
            &context,
            request.scope.clone().into(),
            Some(bound.binding.id.clone()),
            self.native
                .input_retract(context.clone(), &bound.binding.id, request),
        )
        .await
    }

    /// Rewind the owner's native conversation so it ends at `after`, opening or resuming its binding.
    ///
    /// Each call is a fresh operation: the native rewind is idempotent, so a repeated rollback after
    /// an uncertain failure sends the same request rather than replaying a retained outcome.
    pub async fn thread_rewind(
        &self,
        request: ProviderRequest,
        after: Option<String>,
    ) -> Result<(), ProviderError> {
        self.ensure_admission(ProviderOperation::ThreadRewind)?;
        let rejected = || {
            failure(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::Rejected,
            )
        };
        let after = after
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|_| rejected())?;
        let owner = request.owner().map_err(|_| rejected())?;
        let _admission = self
            .provider_shared(ProviderOperation::ThreadRewind, Some(&owner))
            .await;
        let _owner = self
            .owner_shared(ProviderOperation::ThreadRewind, &owner)
            .await;
        let binding = self.binding_under_admission(&request).await?;
        self.rewind_at_binding(owner, binding.id, after).await
    }

    async fn rewind_at_binding(
        &self,
        owner: ThreadOwner,
        binding: BindingId,
        after: Option<forge_provider_api::CheckpointId>,
    ) -> Result<(), ProviderError> {
        // A rewind, even an uncertain one, may remove context delivered after its boundary.
        if let Some(host) = self.sessions.lock().await.get(&owner) {
            host.clear_context();
        }
        let control = OperationControl::fresh(ProviderOperation::ThreadRewind)?;
        let context = control.context();
        super::operation::observe(
            self.trace.clone(),
            &self.core_events,
            ProviderOperation::ThreadRewind,
            &context,
            forge_provider_api::EventScope::Binding {
                thread_id: forge_provider_api::ThreadId::from(owner),
            },
            Some(binding.clone()),
            self.native.thread_rewind(
                context.clone(),
                &binding,
                forge_provider_api::ThreadRewindRequest { after },
            ),
        )
        .await
    }

    /// Compact the retained target without resolving a different binding on retry.
    pub async fn thread_compact(
        &self,
        request: super::ProviderCompactionRequest,
    ) -> Result<forge_provider_api::Compaction, ProviderError> {
        let owner = request.request.owner().map_err(|_| {
            failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::Rejected,
            )
        })?;
        let _admission = self
            .provider_shared(ProviderOperation::ThreadCompact, Some(&owner))
            .await;
        let _owner = self
            .owner_shared(ProviderOperation::ThreadCompact, &owner)
            .await;
        self.ensure_admission(ProviderOperation::ThreadCompact)?;
        let id = forge_provider_api::OperationId::new(request.id)?;
        self.history_operations
            .compact(
                self.native.as_ref(),
                self.trace.clone(),
                &self.core_events,
                id,
                async {
                    let binding = self.binding_under_admission(&request.request).await?;
                    let owner = request.request.owner().map_err(|_| {
                        failure(
                            ProviderOperation::ThreadCompact,
                            ProviderFailureKind::Rejected,
                        )
                    })?;
                    let host =
                        self.sessions
                            .lock()
                            .await
                            .get(&owner)
                            .cloned()
                            .ok_or_else(|| {
                                failure(
                                    ProviderOperation::ThreadCompact,
                                    ProviderFailureKind::SessionMissing,
                                )
                            })?;
                    // Compaction summarizes delivered context, so the next turn sends it again.
                    host.clear_context();
                    Ok(history_operation::CompactionTarget::new(
                        host, owner, binding.id,
                    ))
                },
            )
            .await
    }

    /// Cancel only the identified invocation and collect its host-owned effects separately.
    pub async fn cancel_invocation(
        &self,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.cancel_in_context(
            scope,
            forge_provider_api::operations::InterruptInput::Retain,
            OperationControl::fresh(ProviderOperation::TurnInterrupt)?,
        )
        .await
    }

    /// Collect an exact invocation from a retained host worker without a second response deadline.
    /// The exchange owner or tool watchdog retains this future through native and host settlement.
    pub(crate) async fn collect_invocation(
        &self,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.cancel_in_context(
            scope,
            forge_provider_api::operations::InterruptInput::Retain,
            OperationControl::cancellation_collection()?,
        )
        .await
    }

    /// Collect an exact cancellation with the foreground owner's native input policy.
    pub(crate) async fn collect_invocation_with_input(
        &self,
        scope: forge_provider_api::InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        self.cancel_in_context(scope, input, OperationControl::cancellation_collection()?)
            .await
    }

    /// Preserve one cancellation identity and its caller-selected observation policy until collection.
    async fn cancel_in_context(
        &self,
        scope: forge_provider_api::InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        operation: OperationControl,
    ) -> Result<forge_provider_api::TurnInterruptResult, ProviderError> {
        let host = self
            .sessions
            .lock()
            .await
            .get(&scope.owner())
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::SessionMissing,
                )
            })?;
        let bound = host.initialized.get().ok_or_else(|| {
            failure(
                ProviderOperation::TurnInterrupt,
                ProviderFailureKind::SessionMissing,
            )
        })?;
        let invocation = host.invocations.lock().await.get(&scope.turn_id).cloned();
        if let Some(invocation) = &invocation {
            invocation.submission_invocation(&scope)?;
            if invocation.foreground_pending() {
                invocation.cancel();
            }
        }
        let context = operation.context();
        let native = super::operation::observe(
            self.trace.clone(),
            &self.core_events,
            ProviderOperation::TurnInterrupt,
            &context,
            scope.clone().into(),
            Some(bound.binding.id.clone()),
            self.native.turn_interrupt(
                context.clone(),
                &bound.binding.id,
                forge_provider_api::CancelRequest {
                    scope: scope.clone(),
                    input,
                },
            ),
        )
        .await;
        let host_collection = collect_selected_invocations(invocation.into_iter().collect()).await;
        match (native, host_collection) {
            (Ok(settlement), Ok(())) => {
                if settlement.operation_id != *context.id()
                    || settlement.thread_id != scope.owner().thread_id()
                    || settlement.turn_id
                        != scope.turn_id().map_err(|_| {
                            ProviderError::Observation(
                                forge_provider_api::ObservationFailure::ownership_conflict(),
                            )
                        })?
                {
                    return Err(ProviderError::Observation(
                        forge_provider_api::lifecycle::ObservationFailure::ownership_conflict(),
                    ));
                }
                self.wait_watermark(&scope.owner(), settlement.watermark)
                    .await?;
                Ok(settlement)
            }
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
            (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
        }
    }

    /// Collect adapter preparation after the journal positively prevented this exact input's send.
    /// Ignore only an exact WrongInvocation rejection: it proves no retained native invocation
    /// was installed. Other failures retain uncertainty and cannot authorize a replacement.
    pub(crate) async fn cancel_prepared_invocation(
        &self,
        scope: &forge_provider_api::InvocationScope,
        retirement: super::submission::SubmissionRetirement,
    ) -> Result<(), ProviderError> {
        match retirement {
            super::submission::SubmissionRetirement::Cancelled => {}
            super::submission::SubmissionRetirement::Sending
            | super::submission::SubmissionRetirement::Accepted => {
                return Err(ProviderError::MutationUnconfirmed);
            }
        }
        self.collect_unconsumed_invocation(scope, OperationControl::cancellation_collection()?)
            .await
    }

    /// Join an exact native rejection or positively prevented input before releasing its host scope.
    /// Call only after positive non-consumption proof; an uncertain send requires reconciliation.
    async fn collect_unconsumed_invocation(
        &self,
        scope: &forge_provider_api::InvocationScope,
        collection: OperationControl,
    ) -> Result<(), ProviderError> {
        let host = self.sessions.lock().await.get(&scope.owner()).cloned();
        let Some(host) = host else {
            return Ok(());
        };
        let invocation = host.invocations.lock().await.get(&scope.turn_id).cloned();
        let native_input = if let Some(invocation) = invocation {
            invocation.submission_invocation(scope)?;
            invocation.cancel()
        } else {
            super::host_invocation::NativeInputAdmission::Preparing
        };
        let result = if let (super::host_invocation::NativeInputAdmission::Requested, Some(bound)) =
            (native_input, host.initialized.get())
        {
            self.register_binding_operation(&collection.context(), &bound.binding.id)
                .await?;
            match self
                .native
                .turn_interrupt(
                    collection.context(),
                    &bound.binding.id,
                    forge_provider_api::CancelRequest {
                        scope: scope.clone(),
                        input: forge_provider_api::operations::InterruptInput::Retain,
                    },
                )
                .await
            {
                Ok(settlement)
                    if settlement.operation_id == *collection.context().id()
                        && settlement.thread_id == scope.owner().thread_id()
                        && scope.turn_id().is_ok_and(|turn| settlement.turn_id == turn) =>
                {
                    self.wait_watermark(&scope.owner(), settlement.watermark)
                        .await
                }
                Ok(_) => Err(ProviderError::Observation(
                    forge_provider_api::lifecycle::ObservationFailure::ownership_conflict(),
                )),
                Err(ProviderError::Failure { failure, .. })
                    if failure.operation() == ProviderOperation::TurnInterrupt
                        && failure.kind() == ProviderFailureKind::WrongInvocation =>
                {
                    Ok(())
                }
                Err(error) => Err(error),
            }
        } else {
            // Cancellation atomically excluded native admission; only host preparation can remain.
            Ok(())
        };
        let collection = self.collect_host_effects(scope).await;
        self.trace.record(scope.owner().session_id().as_str(), "provider.preparation.collected", serde_json::json!({
            "scope":scope,
            "native_requested":matches!(native_input, super::host_invocation::NativeInputAdmission::Requested),
            "native_collected":result.is_ok(), "host_collected":collection.is_ok(),
        }));
        match (result, collection) {
            (Ok(()), Ok(())) => Ok(()),
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
            (Err(error), Ok(())) | (Ok(()), Err(error)) => Err(error),
        }
    }

    /// Collect only host-owned jobs after provider settlement; never issue a native cleanup request.
    pub async fn collect_host_effects(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let Some(host) = self.sessions.lock().await.get(&scope.owner()).cloned() else {
            return Ok(());
        };
        let invocation = host.invocations.lock().await.get(&scope.turn_id).cloned();
        if let Some(invocation) = &invocation {
            invocation.submission_invocation(scope)?;
        }
        collect_selected_invocations(invocation.into_iter().collect()).await
    }

    /// Close the exact retained owner without exposing a separate fence operation.
    pub async fn session_close_owner(
        &self,
        owner: &ThreadOwner,
    ) -> Result<Option<BindingId>, ProviderError> {
        if let Some(host) = self.sessions.lock().await.get(owner).cloned() {
            host.observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .last_configuration = None;
            host.closing
                .store(true, std::sync::atomic::Ordering::Release);
            if let Some(registry) = host
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .ownership
                .as_ref()
            {
                registry
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .retire();
            }
            host.changed.notify_waiters();
            host.open_operation.cancel();
            if let Some(bound) = host.initialized.get() {
                bound
                    .retiring
                    .store(true, std::sync::atomic::Ordering::Release);
            }
            for invocation in host.invocations.lock().await.values() {
                invocation.cancel();
            }
        }
        // Close excludes only this owner's operations; other sessions keep running.
        let _admission = self
            .provider_shared(ProviderOperation::ThreadClose, Some(owner))
            .await;
        let _owner = self
            .owner_exclusive(ProviderOperation::ThreadClose, owner, None)
            .await?;
        self.retire_owner(owner).await
    }

    /// Collect the exact opening of a fenced owner whose orderly retirement failed.
    pub(crate) async fn collect_retired_opening(
        &self,
        owner: &ThreadOwner,
    ) -> Result<bool, ProviderError> {
        let _admission = self
            .provider_shared(ProviderOperation::ThreadClose, Some(owner))
            .await;
        let _owner = self
            .owner_exclusive(ProviderOperation::ThreadClose, owner, None)
            .await?;
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(false);
        };
        if !host.closing.load(std::sync::atomic::Ordering::Acquire)
            || host.initialized.get().is_some()
            || host.open_operation.pending_id().is_none()
        {
            return Ok(false);
        }
        self.terminate_opening(owner, &host).await
    }

    async fn terminate_opening(
        &self,
        owner: &ThreadOwner,
        host: &HostSession,
    ) -> Result<bool, ProviderError> {
        let processes = host.process_scope.as_ref().map(|scope| scope.stop());
        let native = async {
            let Some(opening) = host.open_operation.pending_id() else {
                return Ok(false);
            };
            let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
            if self
                .native
                .thread_terminate_opening(context, &owner.thread_id(), &opening)
                .await?
            {
                host.open_operation.release_stopped(&opening);
                return Ok(true);
            }
            Ok::<_, ProviderError>(false)
        }
        .await;
        let (collected, failure) = match native {
            Ok(collected) => (collected, None),
            Err(error) => (false, Some(error)),
        };
        combined(
            failure
                .into_iter()
                .chain(processes.and_then(Result::err).map(process_scope_failure))
                .collect(),
        )?;
        Ok(collected)
    }

    /// End the owner's native process or connection while keeping its host session routable.
    ///
    /// A stop whose native collection never returned calls this, and the provider restart that
    /// follows retires the host session as usual: the binding is marked retired, so that close
    /// skips the native close that could not finish. This takes no admission, retirement, or
    /// invocation lock, because the stuck operation may hold any of them.
    pub async fn session_terminate_native(
        &self,
        owner: &ThreadOwner,
    ) -> Result<Option<BindingId>, ProviderError> {
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(None);
        };
        host.forced_termination
            .get_or_try_init(|| self.terminate_native(owner, &host))
            .await
            .cloned()
    }

    async fn terminate_native(
        &self,
        owner: &ThreadOwner,
        host: &HostSession,
    ) -> Result<Option<BindingId>, ProviderError> {
        host.closing
            .store(true, std::sync::atomic::Ordering::Release);
        host.open_operation.cancel();
        let Some(bound) = host.initialized.get() else {
            host.changed.notify_waiters();
            self.terminate_opening(owner, host).await?;
            return Ok(None);
        };
        bound
            .retiring
            .store(true, std::sync::atomic::Ordering::Release);
        // The owner has committed Stop. Keep events already forwarded for ordered settlement.
        let forwarded = host
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .forwarded;
        bound.relay_stop.send_replace(Some(forwarded));
        // Revoke in-flight dispatch before waiting on adapter teardown. A request still
        // preparing its send must be cancelled even if the adapter cannot terminate.
        if let Ok(invocations) = host.invocations.try_lock() {
            for invocation in invocations.values() {
                invocation.cancel();
            }
        }
        host.changed.notify_waiters();
        let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
        if let Some(scope) = &host.process_scope {
            scope.close_admission();
        }
        let (native, processes) = tokio::join!(
            biased;
            self.native.thread_terminate(context, &bound.binding.id),
            async { host.process_scope.as_ref().map(|scope| scope.stop()) },
        );
        combined(
            native
                .err()
                .into_iter()
                .chain(processes.and_then(Result::err).map(process_scope_failure))
                .collect(),
        )?;
        if let Ok(mut retired) = bound.retired.try_lock() {
            *retired = true;
        }
        Ok(Some(bound.binding.id.clone()))
    }

    /// Force-end the owner's native binding after its bounded close attempts failed.
    ///
    /// Terminates the native side as `session_terminate_native` does, then stops the relay and
    /// forgets the owner without the collection a normal close awaits. The caller must hold the
    /// owner's session exclusively, so no replacement binding exists yet.
    pub async fn session_terminate_owner(&self, owner: &ThreadOwner) -> Result<(), ProviderError> {
        let retired_binding = self.session_terminate_native(owner).await?;
        let Some(host) = self.sessions.lock().await.get(owner).cloned() else {
            return Ok(());
        };
        if host.initialized.get().is_none() {
            self.session_close_owner(owner).await?;
            return Ok(());
        }
        if let Some(scope) = &host.process_scope {
            scope.finish().map_err(process_scope_failure)?;
        }
        self.sessions.lock().await.remove(owner);
        if let Some(bound) = host.initialized.get() {
            bound
                .relay_stop
                .send_replace(Some(bound.registrations.watermark()));
            if let Ok(mut relay) = bound.relay.try_lock()
                && let Some(task) = relay.take()
            {
                task.abort();
            }
        }
        self.retired_bindings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(owner.clone(), retired_binding);
        Ok(())
    }

    /// Collect all bindings and preserve every distinct cleanup failure.
    pub async fn shutdown(&self) -> Result<(), ProviderError> {
        self.closed
            .store(true, std::sync::atomic::Ordering::Release);
        self.history_operations.close();
        let mut errors = Vec::new();
        // Revoke pending opens before waiting for their shared admission guards.
        let pending = self
            .sessions
            .lock()
            .await
            .values()
            .cloned()
            .collect::<Vec<_>>();
        for session in pending {
            session
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .last_configuration = None;
            session
                .closing
                .store(true, std::sync::atomic::Ordering::Release);
            session.open_operation.cancel();
            session.changed.notify_waiters();
            for invocation in session.invocations.lock().await.values() {
                invocation.cancel();
            }
            if let Some(bound) = session.initialized.get() {
                bound
                    .retiring
                    .store(true, std::sync::atomic::Ordering::Release);
            }
        }
        let started = tokio::time::Instant::now();
        let _admission = self.admission.write().await;
        self.report_admission_wait(
            ProviderOperation::Shutdown,
            None,
            AdmissionLock::ProviderExclusive,
            started,
            true,
        );
        let owners = self
            .sessions
            .lock()
            .await
            .keys()
            .cloned()
            .collect::<Vec<_>>();
        // A retirement that fails before native shutdown may only have observed work that native
        // shutdown has yet to join, such as an interrupted open whose retained operation still
        // reports its provisional interruption. Its failure stands only if the owner also fails
        // to retire after native shutdown, or native shutdown itself fails. After native
        // shutdown, an open that stays uncertain settles too: no native process remains that
        // could hold what it may have created.
        let mut provisional = Vec::new();
        for owner in owners {
            let ambiguous = self
                .sessions
                .lock()
                .await
                .get(&owner)
                .and_then(|host| host.initialized.get())
                .is_some_and(|bound| self.binding_collection.ambiguous(&bound.binding.id));
            if ambiguous {
                continue;
            }
            if let Err(error) = self.retire_owner(&owner).await {
                let ambiguous = self
                    .sessions
                    .lock()
                    .await
                    .get(&owner)
                    .and_then(|host| host.initialized.get())
                    .is_some_and(|bound| self.binding_collection.ambiguous(&bound.binding.id));
                if !ambiguous {
                    provisional.push((owner, error));
                }
            }
        }
        if let Err(error) = self.utility.shutdown().await {
            errors.push(error);
        }
        match self
            .native
            .shutdown(OperationControl::fresh(ProviderOperation::Shutdown)?.context())
            .await
        {
            Ok(()) => {
                self.binding_collection
                    .collected
                    .store(true, std::sync::atomic::Ordering::Release);
                self.binding_collection.changed.notify_waiters();
                let remaining = self
                    .sessions
                    .lock()
                    .await
                    .keys()
                    .cloned()
                    .collect::<Vec<_>>();
                let mut retired = std::collections::HashSet::new();
                for owner in remaining {
                    match self.retire_owner(&owner).await {
                        Ok(_) => {
                            retired.insert(owner);
                        }
                        Err(error) => errors.push(error),
                    }
                }
                errors.extend(
                    provisional
                        .into_iter()
                        .filter(|(owner, _)| !retired.contains(owner))
                        .map(|(_, error)| error),
                );
            }
            Err(error) => {
                errors.extend(provisional.into_iter().map(|(_, error)| error));
                errors.push(error);
            }
        }
        combined(errors)
    }

    /// Collect the exact retained reader before allowing another channel for this owner.
    async fn retire_owner(&self, owner: &ThreadOwner) -> Result<Option<BindingId>, ProviderError> {
        let session = self.sessions.lock().await.get(owner).cloned();
        let Some(session) = session else {
            return Ok(self
                .retired_bindings
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .get(owner)
                .cloned()
                .flatten());
        };
        session
            .closing
            .store(true, std::sync::atomic::Ordering::Release);
        session
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .last_configuration = None;
        session.changed.notify_waiters();
        let mut errors = Vec::new();
        for invocation in session.invocations.lock().await.values() {
            invocation.cancel();
        }
        if session.initialized.get().is_none()
            && let Some(opened) = session
                .open_operation
                .collect(
                    self.native.as_ref(),
                    self.trace.clone(),
                    &self.core_events,
                    self.binding_collection.clone(),
                )
                .await?
        {
            let bound = self.install_session(owner, &session, opened, None);
            session.initialized.set(bound).map_err(|_| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::OperationConflict,
                )
            })?;
        }
        let retired_binding = session
            .initialized
            .get()
            .map(|bound| bound.binding.id.clone());
        if let Some(native) = session.initialized.get() {
            let ambiguous = self.binding_collection.ambiguous(&native.binding.id);
            if ambiguous
                && !self
                    .binding_collection
                    .collected
                    .load(std::sync::atomic::Ordering::Acquire)
            {
                return Err(ProviderError::Observation(
                    forge_provider_api::ObservationFailure::ownership_conflict(),
                ));
            }
            if self.binding_collection.collected() {
                *native.retired.lock().await = true;
                if let Some(events) = &native.rejected_events {
                    events.lock().await.take();
                }
            }
            native
                .retiring
                .store(true, std::sync::atomic::Ordering::Release);
            {
                let mut retired = native.retired.lock().await;
                if !*retired {
                    let context =
                        OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
                    match super::operation::observe(
                        self.trace.clone(),
                        &self.core_events,
                        ProviderOperation::ThreadClose,
                        &context,
                        forge_provider_api::EventScope::Binding {
                            thread_id: forge_provider_api::ThreadId::from(owner.clone()),
                        },
                        Some(native.binding.id.clone()),
                        self.native
                            .thread_close(context.clone(), &native.binding.id),
                    )
                    .await
                    {
                        Ok(()) => *retired = true,
                        Err(error) => errors.push(error),
                    }
                }
            }
            let native_collected = *native.retired.lock().await;
            if native_collected {
                native
                    .relay_stop
                    .send_replace(Some(native.registrations.watermark()));
            }
            if let Err(error) = collect_invocations(&session).await {
                errors.push(error);
            }
            if native_collected {
                loop {
                    let changed = session.changed.notified();
                    tokio::pin!(changed);
                    changed.as_mut().enable();
                    if *session
                        .observers
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        == 0
                    {
                        break;
                    }
                    changed.await;
                }
            }
            let mut relay = native.relay.lock().await;
            if let Some(task) = relay.as_mut()
                && (native_collected || task.is_finished())
            {
                match task.await {
                    Ok(Ok(())) => {}
                    Ok(Err(error)) => errors.push(error),
                    Err(_) => errors.push(
                        ProviderFailure::new(
                            ProviderOperation::ThreadClose,
                            ProviderFailureKind::Runtime,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Collection,
                            forge_provider_api::FailureDisposition::Invalidated,
                        )
                        .into(),
                    ),
                }
                relay.take();
            }
        }
        // Failed native collection still owns its producer and reader for the next close attempt.
        combined(errors)?;
        if let Some(endpoint) = session.endpoint.get() {
            endpoint.server.close().await.map_err(|_| {
                failure(ProviderOperation::ThreadClose, ProviderFailureKind::Runtime)
            })?;
        }
        // An owner takes the host stream under shared admission, which every caller of this close
        // holds exclusively. A stream still parked here, as when the binding was opened only as a
        // fork source, can therefore never be consumed. Dropping it ends the wait below as
        // abandoned instead of blocking this close and every close queued behind it.
        session.receiver.lock().await.take();
        // Closing the native reader may leave a valid published prefix queued for the owner.
        // Keep the binding routable until that exact prefix has been consumed, or until the
        // owner refuses it or exits, since neither can consume it and close holds admission.
        let watermark = session
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .published;
        wait_for_consumption(&session, watermark).await?;
        session.invocations.lock().await.clear();
        if let Some(scope) = &session.process_scope {
            scope.finish().map_err(process_scope_failure)?;
        }
        let mut sessions = self.sessions.lock().await;
        sessions.remove(owner);
        if let Some(binding) = &retired_binding
            && let Some(registry) = self
                .ownership
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .get(binding)
        {
            registry
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .retire();
        }
        self.retired_bindings
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(owner.clone(), retired_binding.clone());
        Ok(retired_binding)
    }

    /// Prove successful native collection ended before the original invocation ever started.
    pub(crate) async fn not_started_error(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<Option<ProviderError>, ProviderError> {
        let (registrations, turn) = self.invocation_registration(scope).await?;
        Ok(registrations.not_started_error(&turn))
    }

    /// Await definitive start or collected no-start evidence from the same retained native owner.
    pub(crate) async fn wait_start_result(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        let (registrations, turn) = self.invocation_registration(scope).await?;
        registrations.start_result(&turn).await
    }

    /// Validate exact original provenance before applying mutable native session metadata.
    pub(crate) fn binding_source_status(
        &self,
        binding: &BindingId,
        owner: &ThreadOwner,
        thread: Option<&forge_provider_api::ThreadId>,
    ) -> Result<NativeBindingStatus, ProviderError> {
        let ownership = self
            .ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(binding)
            .cloned()
            .ok_or_else(|| {
                ProviderError::Observation(
                    forge_provider_api::ObservationFailure::ownership_conflict(),
                )
            })?;
        let status = ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .source_status(owner, thread)?;
        Ok(
            if self.closed.load(std::sync::atomic::Ordering::Acquire)
                || self.binding_collection.ambiguous(binding)
            {
                NativeBindingStatus::RetiredKnown
            } else {
                status
            },
        )
    }
    /// Resolve host publications only to an exact previously registered native child scope.
    pub(crate) fn observed_scope(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<super::ObservedAgentAssociation, ProviderError> {
        let rejected = || {
            ProviderError::Observation(forge_provider_api::ObservationFailure::ownership_conflict())
        };
        let turn = scope.turn_id().map_err(|_| rejected())?;
        let registrations = self
            .ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .values()
            .cloned()
            .collect::<Vec<_>>();
        let mut matched = None;
        for registration in registrations {
            let proof = registration
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .observed_child(&scope.owner().thread_id(), &turn);
            if let Ok(proof) = proof
                && proof.turn() == scope
            {
                if matched.is_some() {
                    return Err(rejected());
                }
                matched = Some(proof);
            }
        }
        matched.ok_or_else(rejected)
    }

    /// Persist consumption metadata before publishing the native consumer's watermark.
    /// Callers skip output deltas, whose only durable form is the exchange text.
    pub(crate) fn record_core_event(
        &self,
        owner: &ThreadOwner,
        record: crate::exchange::core_log::CoreRecord,
    ) -> Result<(), ProviderError> {
        self.core_events
            .append(owner.session_id().as_str(), record)
            .map(|_| ())
            .map_err(|_| {
                forge_provider_api::ProviderFailure::new(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Persistence,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Persistence,
                    forge_provider_api::FailureDisposition::Invalidated,
                )
                .into()
            })
    }

    /// Commit owner-consumed stream progress and apply ordered binding metadata.
    pub(crate) async fn event_consumed(
        &self,
        binding: &BindingId,
        sequence: forge_provider_api::EventSequence,
    ) -> Result<(), ProviderError> {
        let host = self.consuming_host(binding).await?;
        let mut state = host
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if sequence > state.published {
            return Err(ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::Protocol,
            ));
        }
        if sequence <= state.consumed {
            return Ok(());
        }
        while state
            .pending
            .first_key_value()
            .is_some_and(|(position, _)| *position <= sequence)
        {
            let (_, event) = state
                .pending
                .pop_first()
                .expect("the checked pending prefix contains an event");
            match event {
                BindingMetadata::Capabilities(capabilities) => {
                    if state.capabilities.as_ref().is_none_or(|current| {
                        current.effective_revision <= capabilities.effective_revision
                    }) {
                        state.capabilities = Some(capabilities);
                    }
                }
                BindingMetadata::Identity(identity) => state.identity = Some(identity),
            }
        }
        state.consumed = sequence;
        while state
            .discarded_children
            .first_key_value()
            .is_some_and(|(end, _)| *end <= sequence)
        {
            state.discarded_children.pop_first();
        }
        drop(state);
        host.changed.notify_waiters();
        Ok(())
    }

    /// Record that the owner refused a published position and will never consume it.
    ///
    /// The refused event's binding metadata is discarded rather than applied, so identity and
    /// capabilities still advance only through consumed events. Waits through the position end
    /// as abandoned instead of waiting for a consumption that cannot happen.
    pub(crate) async fn event_rejected(
        &self,
        binding: &BindingId,
        sequence: forge_provider_api::EventSequence,
    ) -> Result<(), ProviderError> {
        let host = self.consuming_host(binding).await?;
        let mut state = host
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if sequence > state.published {
            return Err(ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::Protocol,
            ));
        }
        if sequence <= state.consumed || sequence <= state.rejected {
            return Ok(());
        }
        state.pending.remove(&sequence);
        state.rejected = sequence;
        drop(state);
        host.changed.notify_waiters();
        Ok(())
    }

    /// Find the live host whose current ownership registry still matches `binding`'s original.
    async fn consuming_host(&self, binding: &BindingId) -> Result<Arc<HostSession>, ProviderError> {
        let original = self
            .ownership
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .get(binding)
            .cloned()
            .ok_or_else(|| {
                ProviderError::Observation(
                    forge_provider_api::ObservationFailure::ownership_conflict(),
                )
            })?;
        let sessions = self.sessions.lock().await;
        sessions
            .values()
            .find(|host| {
                host.initialized
                    .get()
                    .is_some_and(|bound| &bound.binding.id == binding)
                    && host
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .ownership
                        .as_ref()
                        .is_some_and(|ownership| Arc::ptr_eq(ownership, &original))
            })
            .cloned()
            .ok_or_else(|| {
                ProviderError::Observation(
                    forge_provider_api::lifecycle::ObservationFailure::ownership_conflict(),
                )
            })
    }

    /// Wait for authoritative event consumption through an operation's publication boundary.
    pub(crate) async fn wait_watermark(
        &self,
        owner: &ThreadOwner,
        watermark: forge_provider_api::EventSequence,
    ) -> Result<(), ProviderError> {
        let host = self
            .sessions
            .lock()
            .await
            .get(owner)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::SessionMissing,
                )
            })?;
        wait_for_watermark(&host, watermark).await
    }

    /// Resolve only the original invocation's immutable binding and native registration capability.
    async fn invocation_registration(
        &self,
        scope: &forge_provider_api::InvocationScope,
    ) -> Result<
        (
            forge_provider_api::TurnRegistrationReader,
            forge_provider_api::TurnId,
        ),
        ProviderError,
    > {
        let rejected = || {
            ProviderError::Observation(forge_provider_api::ObservationFailure::ownership_conflict())
        };
        let host = self
            .sessions
            .lock()
            .await
            .get(&scope.owner())
            .cloned()
            .ok_or_else(rejected)?;
        let invocation = host
            .invocations
            .lock()
            .await
            .get(&scope.turn_id)
            .cloned()
            .ok_or_else(rejected)?;
        let binding = invocation.binding_for(scope)?;
        let bound = host
            .initialized
            .get()
            .filter(|bound| &bound.binding.id == binding)
            .ok_or_else(rejected)?;
        let turn = scope.turn_id().map_err(|_| rejected())?;
        let address = bound
            .registrations
            .registered_turn(&turn)
            .ok_or_else(rejected)?;
        if address.scope != *scope
            || address.thread_id != scope.owner().thread_id()
            || address.turn_id != turn
        {
            return Err(rejected());
        }
        Ok((bound.registrations.clone(), turn))
    }

    /// Reject new native work as soon as host shutdown closes its global admission gate.
    fn ensure_admission(&self, operation: ProviderOperation) -> Result<(), ProviderError> {
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(
                ProviderFailure::new(operation, ProviderFailureKind::BindingClosed)
                    .at_phase(
                        forge_provider_api::ProviderPhase::Admission,
                        forge_provider_api::FailureDisposition::Invalidated,
                    )
                    .into(),
            );
        }
        Ok(())
    }

    /// Capture the exact source generation and target resources before native fork admission.
    async fn prepare_fork_request(
        &self,
        request: super::ProviderForkRequest,
    ) -> Result<forge_provider_api::SessionForkRequest, ProviderError> {
        let owner = request.target;
        let scope = super::ResourceCatalogScope {
            workspace: &request.source.workspace,
            session_id: owner.session_id().as_str(),
        };
        let descriptor = self.descriptor();
        let resources = match descriptor.capability.integration.resource_target.as_deref() {
            Some(target) => crate::settings::SessionResources::load(
                &self.root,
                scope,
                descriptor.kind.as_str(),
                target,
            )
            .map_err(|_| failure(ProviderOperation::ThreadFork, ProviderFailureKind::Rejected))?
            .selection(),
            None => Default::default(),
        };
        let model = model_selection(&request.source);
        // The forked target opens with its own binding and delivery record.
        let system_instructions = request
            .source
            .open_instructions(descriptor.capability.integration.context_channel);
        let checkpoint = request
            .checkpoint_id
            .map(forge_provider_api::CheckpointId::new)
            .transpose()
            .map_err(|_| {
                ProviderError::from(ProviderFailure::new(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::Rejected,
                ))
            })?;
        let source = match checkpoint {
            Some(checkpoint) => {
                let provider_session_id = request.source.provider_session_id.ok_or_else(|| {
                    failure(
                        ProviderOperation::ThreadFork,
                        ProviderFailureKind::SessionMissing,
                    )
                })?;
                forge_provider_api::ForkSource::Checkpoint {
                    provider_session_id,
                    checkpoint,
                }
            }
            None => {
                // Session forks also support stored source conversations whose binding is not open yet.
                // The caller already holds bridge admission; do not recursively acquire its read lock.
                let binding = self.binding_under_admission(&request.source).await?;
                forge_provider_api::ForkSource::Binding(binding.id)
            }
        };
        let target = forge_provider_api::ForkTarget {
            thread_id: owner.thread_id(),
            workspace: request.source.workspace,
            configuration: forge_provider_api::SessionConfiguration {
                model,
                access: request.source.access,
                approval: request.source.approval_mode,
                resources,
            },
            system_instructions,
        };
        Ok(forge_provider_api::SessionForkRequest { source, target })
    }

    /// Allocate only host delivery state; native initialization remains explicit.
    async fn session(&self, owner: ThreadOwner) -> Arc<HostSession> {
        self.sessions
            .lock()
            .await
            .entry(owner.clone())
            .or_insert_with(|| {
                self.retired_bindings
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .remove(&owner);
                let (sender, receiver) = mpsc::unbounded_channel();
                let owner_stopped = Arc::new(std::sync::atomic::AtomicBool::new(false));
                Arc::new(HostSession {
                    forced_termination: OnceCell::new(),
                    process_scope: owner
                        .is_root()
                        .then(|| Arc::new(super::process_scope::ProcessScope::new(&self.root))),
                    initialized: OnceCell::new(),
                    endpoint: OnceCell::new(),
                    open_operation: Default::default(),
                    sender,
                    owner_stopped: owner_stopped.clone(),
                    preparation: Mutex::new(()),
                    closing: std::sync::atomic::AtomicBool::new(false),
                    receiver: Mutex::new(Some(HostEventStream {
                        receiver,
                        owner_stopped,
                    })),
                    invocations: Mutex::new(HashMap::new()),
                    request: Mutex::new(None),
                    context_delivery: std::sync::Mutex::new(
                        super::context_delivery::ContextDelivery::new(),
                    ),
                    observation: Default::default(),
                    changed: Default::default(),
                    observers: Default::default(),
                })
            })
            .clone()
    }
}

fn process_scope_failure(error: std::io::Error) -> ProviderError {
    super::lifecycle_error::classify(ProviderOperation::ThreadClose, error.into())
}

/// Keep open catalog identifiers together with typed reasoning and service choices.
fn model_selection(request: &ProviderRequest) -> forge_provider_api::ModelSelection {
    forge_provider_api::ModelSelection {
        model: (request.model != "default").then(|| request.model.clone()),
        reasoning: if request.effort == "default" {
            forge_provider_api::ReasoningSelection::Default
        } else {
            forge_provider_api::ReasoningSelection::Level(request.effort.clone())
        },
        context_window: request.context_window.clone(),
        service_tier: request.service_tier,
    }
}

/// Retain only binding metadata until its source observation is durably consumed.
fn binding_metadata(event: &ProviderEvent, owner: &ThreadOwner) -> Option<BindingMetadata> {
    match event {
        ProviderEvent::Provider { event } => match event {
            forge_provider_api::ProviderConnectionEvent::CapabilitiesChanged(capabilities) => {
                Some(BindingMetadata::Capabilities(capabilities.clone()))
            }
            forge_provider_api::ProviderConnectionEvent::Warning(_)
            | forge_provider_api::ProviderConnectionEvent::Unavailable(_) => None,
        },
        ProviderEvent::Thread { thread_id, event } => match event {
            forge_provider_api::ThreadEvent::IdentityResolved(identity) => (thread_id
                == &owner.thread_id())
                .then(|| BindingMetadata::Identity(identity.clone())),
            forge_provider_api::ThreadEvent::Error { .. }
            | forge_provider_api::ThreadEvent::ContextUsage(_)
            | forge_provider_api::ThreadEvent::TerminalsUpdated(_)
            | forge_provider_api::ThreadEvent::CompactionUpdated { .. } => None,
        },
        ProviderEvent::Turn { .. } | ProviderEvent::Item { .. } | ProviderEvent::Agent { .. } => {
            None
        }
    }
}

/// Disarm `<forge>` markers in the user's own words before they reach a provider.
///
/// The open-time instructions tell the model that every `<forge>` block in a user message comes
/// from Harness, so user text must not be able to open or close one. Text inside `<forge>`
/// elements is escaped where those elements are rendered.
fn neutralized_input(
    mut input: forge_provider_api::forge::TurnInput,
) -> forge_provider_api::forge::TurnInput {
    use forge_provider_api::PromptInput;
    use forge_provider_api::forge::neutralize;
    input.map_user_input(|user| match user {
        PromptInput::Text(text) => PromptInput::Text(neutralize(&text).into_owned()),
        PromptInput::Skill { name, arguments } => PromptInput::Skill {
            name,
            arguments: neutralize(&arguments).into_owned(),
        },
    });
    input
}

/// Resolve admitted attachments on the blocking pool before any native dispatch.
async fn prepare_attachments(
    input: ProviderInput,
    image_delivery: forge_provider_api::input::ImageAttachmentDelivery,
    operation: ProviderOperation,
) -> Result<Arc<[forge_provider_api::FileAttachment]>, ProviderError> {
    tokio::task::spawn_blocking(move || {
        input
            .attachments()
            .iter()
            .map(|attachment| {
                attachment.prepare(image_delivery).map_err(|error| {
                    ProviderError::PreparationFailed(Box::new(ProviderError::from_failure(
                        ProviderFailure::new(operation, ProviderFailureKind::Rejected).at_phase(
                            forge_provider_api::ProviderPhase::Preparation,
                            forge_provider_api::FailureDisposition::Unchanged,
                        ),
                        Some(format!("{error:#}")),
                    )))
                })
            })
            .collect::<Result<Arc<[_]>, ProviderError>>()
    })
    .await
    .map_err(|_| failure(operation, ProviderFailureKind::Runtime))?
}

/// Keep host failures typed and independent of native diagnostics.
fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    ProviderError::from(ProviderFailure::new(operation, kind))
}

/// Preserve positive native admission evidence in the owner's input-delivery result vocabulary.
fn input_rejection(operation: ProviderOperation, error: ProviderError) -> ProviderError {
    if matches!(&error, ProviderError::Failure { failure, .. }
        if failure.operation() == operation
            && matches!(failure.phase(), forge_provider_api::ProviderPhase::Admission | forge_provider_api::ProviderPhase::Preparation)
            && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
    {
        return ProviderError::PreparationFailed(Box::new(error));
    }
    error
}

/// Record which ownership check refused a native observation, naming identifiers and kinds only.
///
/// Every ownership check reports the same `OwnershipConflict`, so without this record the host
/// log can say that an event was refused but not which check refused it or which event it was.
fn record_ownership_conflict(
    owner: &ThreadOwner,
    binding: &forge_provider_api::BindingId,
    stage: &'static str,
    observation: Option<&forge_provider_api::BoundProviderEvent>,
    scope: Option<&super::EventScope>,
    conflict: bool,
) {
    if !conflict {
        return;
    }
    let site = forge_provider_api::lifecycle::take_ownership_conflict_site();
    let event = observation.map(|observation| ownership_identity(&observation.event));
    tracing::warn!(
        target: "forge::provider",
        event_name = "provider.ownership_conflict",
        session_id = owner.session_id().as_str(),
        stage,
        site = site.as_deref().unwrap_or("unknown"),
        admitted_owner = %owner.thread_id(),
        binding_id = binding.as_str(),
        observation_binding_id = observation.map(|observation| observation.binding_id.as_str().to_owned()),
        sequence = observation.map(|observation| observation.sequence.get()),
        event = event.map(|event| event.to_string()),
        resolved_scope = scope.map(|scope| format!("{scope:?}")),
        "provider observation refused for ownership"
    );
}

/// Report whether an observation delivery failure is an ownership refusal.
fn delivery_conflict(error: &EventDeliveryError) -> bool {
    matches!(
        error,
        EventDeliveryError::Observation(forge_provider_api::ObservationFailure::OwnershipConflict)
            | EventDeliveryError::OwnershipMismatch { .. }
    )
}

/// Keep only the identity and kind fields of a native event, never its content.
fn ownership_identity(event: &ProviderEvent) -> serde_json::Value {
    let encoded = serde_json::to_value(event).unwrap_or_default();
    let mut identity = serde_json::Map::new();
    const IDENTITIES: [&str; 6] = [
        "kind",
        "thread_id",
        "turn_id",
        "item_id",
        "agent_id",
        "parent_turn_id",
    ];
    let mut kinds = Vec::new();
    let mut nested = Some(&encoded);
    while let Some(level) = nested {
        for key in IDENTITIES {
            if key != "kind"
                && let Some(value) = level.get(key)
            {
                identity.entry(key).or_insert_with(|| value.clone());
            }
        }
        if let Some(kind) = level.get("kind") {
            kinds.push(kind.clone());
        }
        if let Some(agent) = level.get("agent") {
            if let Some(value) = agent.get("thread_id") {
                identity.insert("agent_thread_id".into(), value.clone());
            }
            if let Some(delegation) = agent.get("delegation") {
                for key in ["parent_thread_id", "parent_turn_id", "parent_item_id"] {
                    if let Some(value) = delegation.get(key) {
                        identity.insert(key.into(), value.clone());
                    }
                }
            }
        }
        nested = level.get("event").filter(|inner| inner.is_object());
    }
    identity.insert("kinds".into(), kinds.into());
    identity.into()
}

/// Identify child traffic outside this binding's independent invocation authority.
fn is_native_child_observation(owner: &ThreadOwner, event: &ProviderEvent) -> bool {
    let thread = match event {
        ProviderEvent::Agent { .. } => return true,
        ProviderEvent::Thread { thread_id, .. }
        | ProviderEvent::Turn { thread_id, .. }
        | ProviderEvent::Item { thread_id, .. } => thread_id,
        ProviderEvent::Provider {
            event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
        } => match &warning.scope {
            forge_provider_api::WarningScope::Agent { .. } => return true,
            forge_provider_api::WarningScope::Thread { thread_id }
            | forge_provider_api::WarningScope::Turn { thread_id, .. }
            | forge_provider_api::WarningScope::Item { thread_id, .. } => thread_id,
            forge_provider_api::WarningScope::Provider
            | forge_provider_api::WarningScope::Operation { .. } => return false,
        },
        ProviderEvent::Provider { .. } => return false,
    };
    ThreadOwner::from_thread_id(thread)
        .is_ok_and(|candidate| candidate.session_id() == owner.session_id() && candidate != *owner)
}

/// Check binding identity before forwarding an event without reinterpreting its lifecycle.
async fn relay_events(
    native: Arc<dyn NativeProvider>,
    owner: ThreadOwner,
    mut events: ProviderEventStream,
    host: Arc<HostSession>,
    lifetime: NativeBindingLifetime,
    mut stopping: tokio::sync::watch::Receiver<Option<forge_provider_api::EventSequence>>,
) -> Result<(), ProviderError> {
    let NativeBindingLifetime {
        binding,
        retiring,
        retired,
        collection,
    } = lifetime;
    struct ClosedObservation(Arc<HostSession>);
    impl Drop for ClosedObservation {
        fn drop(&mut self) {
            let mut state = self
                .0
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            state.closed = true;
            state.last_configuration = None;
            drop(state);
            self.0.changed.notify_waiters();
        }
    }
    let _closed = ClosedObservation(host.clone());
    let sender = &host.sender;
    loop {
        if let Some(boundary) = *stopping.borrow_and_update()
            && host
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .forwarded
                >= boundary
        {
            return Ok(());
        }
        let changed = collection.changed.notified();
        tokio::pin!(changed);
        changed.as_mut().enable();
        let received = tokio::select! {
            biased;
            _ = stopping.changed() => None,
            received = events.recv() => Some(received),
            _ = &mut changed => None,
        };
        let Some(received) = received else {
            continue;
        };
        match received {
            Ok(Some(observation))
                if stopping
                    .borrow()
                    .is_some_and(|boundary| observation.sequence > boundary) =>
            {
                return Ok(());
            }
            Ok(Some(observation)) if observation.binding_id == binding => {
                if is_native_child_observation(&owner, &observation.event) {
                    let mut state = host
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    let predecessor = state.published;
                    if state
                        .discarded_children
                        .last_key_value()
                        .is_some_and(|(_, previous)| *previous == predecessor)
                    {
                        state.discarded_children.pop_last();
                    }
                    state
                        .discarded_children
                        .insert(observation.sequence, predecessor);
                    state.forwarded = observation.sequence;
                    drop(state);
                    host.changed.notify_waiters();
                    continue;
                }
                let registration = match &observation.event {
                    ProviderEvent::Turn { turn_id, .. }
                    | ProviderEvent::Item { turn_id, .. }
                    | ProviderEvent::Thread {
                        event:
                            forge_provider_api::ThreadEvent::CompactionUpdated {
                                turn_id: Some(turn_id),
                                ..
                            },
                        ..
                    } => events.registrations().registered_turn(turn_id),
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
                    } => match &warning.scope {
                        forge_provider_api::WarningScope::Turn { turn_id, .. }
                        | forge_provider_api::WarningScope::Item { turn_id, .. } => {
                            events.registrations().registered_turn(turn_id)
                        }
                        forge_provider_api::WarningScope::Provider
                        | forge_provider_api::WarningScope::Thread { .. }
                        | forge_provider_api::WarningScope::Agent { .. }
                        | forge_provider_api::WarningScope::Operation { .. } => None,
                    },
                    ProviderEvent::Provider { .. }
                    | ProviderEvent::Thread { .. }
                    | ProviderEvent::Agent { .. } => None,
                };
                match &observation.event {
                    // Completed or unconfirmed compaction may have summarized away earlier context.
                    ProviderEvent::Thread {
                        thread_id,
                        event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
                    } if thread_id == &owner.thread_id()
                        && matches!(
                            compaction.state,
                            forge_provider_api::CompactionState::Completed
                                | forge_provider_api::CompactionState::Unconfirmed
                        ) =>
                    {
                        host.clear_context();
                    }
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
                    } => tracing::warn!(target: "forge::provider", event_name = "provider.warning",
                        session_id = owner.session_id().as_str(), message = %warning.message),
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Unavailable(unavailable),
                    } => {
                        tracing::error!(target: "forge::provider", event_name = "provider.unavailable",
                        kind = ?unavailable.failure.kind(), phase = ?unavailable.failure.phase(),
                        disposition = ?unavailable.failure.disposition(),
                        session_id = owner.session_id().as_str(), error = %unavailable.failure,
                        message = %unavailable.message)
                    }
                    _ => {}
                }
                let thread_owner = match &observation.event {
                    ProviderEvent::Thread { thread_id, .. } => events
                        .registrations()
                        .thread_registered(thread_id)
                        .then(|| ThreadOwner::from_thread_id(thread_id).ok())
                        .flatten()
                        .map(|owner| (thread_id.clone(), owner)),
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
                    } => match &warning.scope {
                        forge_provider_api::WarningScope::Thread { thread_id } => events
                            .registrations()
                            .thread_registered(thread_id)
                            .then(|| ThreadOwner::from_thread_id(thread_id).ok())
                            .flatten()
                            .map(|owner| (thread_id.clone(), owner)),
                        forge_provider_api::WarningScope::Provider
                        | forge_provider_api::WarningScope::Turn { .. }
                        | forge_provider_api::WarningScope::Item { .. }
                        | forge_provider_api::WarningScope::Agent { .. }
                        | forge_provider_api::WarningScope::Operation { .. } => None,
                    },
                    ProviderEvent::Provider { .. }
                    | ProviderEvent::Turn { .. }
                    | ProviderEvent::Item { .. }
                    | ProviderEvent::Agent { .. } => None,
                };
                if matches!(
                    &observation.event,
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Unavailable(_)
                    }
                ) && let Some(registry) = host
                    .observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .ownership
                    .as_ref()
                {
                    registry
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .retire();
                }
                let resolved = (|| {
                    let mut state = host
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    if observation.sequence <= state.published {
                        return Err(EventDeliveryError::InvalidTransportData);
                    }
                    if let Some((thread, owner)) = thread_owner {
                        state
                            .ownership
                            .as_mut()
                            .ok_or(EventDeliveryError::InvalidTransportData)?
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)
                            .learn_thread_owner(&thread, owner)?;
                    }
                    if let Some(address) = registration {
                        state
                            .ownership
                            .as_mut()
                            .ok_or(EventDeliveryError::InvalidTransportData)?
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner)
                            .admit_observed(address)?;
                    }
                    let scope = state
                        .ownership
                        .as_mut()
                        .ok_or(EventDeliveryError::InvalidTransportData)?
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .resolve(&observation.binding_id, &observation.event)?;
                    Ok::<_, EventDeliveryError>(scope)
                })();
                let scope = match resolved {
                    Ok(scope) => scope,
                    Err(error) => {
                        record_ownership_conflict(
                            &owner,
                            &binding,
                            "resolve",
                            Some(&observation),
                            None,
                            delivery_conflict(&error),
                        );
                        let _ = sender.send(Err(error.clone()));
                        return retire_failed_observer(
                            &native,
                            &binding,
                            &retired,
                            &retiring,
                            &collection,
                            error.into(),
                        )
                        .await;
                    }
                };
                let invocation = if let Some(scope) = scope.invocation() {
                    host.invocations.lock().await.get(&scope.turn_id).cloned()
                } else {
                    None
                };
                let additional = match invocation.map_or_else(
                    || Ok(Vec::new()),
                    |invocation| invocation.observe(&observation.event),
                ) {
                    Ok(events) => events,
                    Err(error) => {
                        record_ownership_conflict(
                            &owner,
                            &binding,
                            "host_events",
                            Some(&observation),
                            Some(&scope),
                            delivery_conflict(&error),
                        );
                        let _ = sender.send(Err(error.clone()));
                        return retire_failed_observer(
                            &native,
                            &binding,
                            &retired,
                            &retiring,
                            &collection,
                            error.into(),
                        )
                        .await;
                    }
                };
                // Publish the position and its metadata only now, after every fallible step, so
                // the close watermark never names a position that was not handed to the owner.
                // Metadata is retained before the send, because the owner may consume at once.
                {
                    let metadata = binding_metadata(&observation.event, &owner);
                    let mut state = host
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    state.published = observation.sequence;
                    if let Some(metadata) = metadata {
                        state.pending.insert(observation.sequence, metadata);
                    }
                }
                if sender
                    .send(Ok(ProviderObservation {
                        event: super::session_execution::OwnerObservation::Event(
                            super::events::HarnessEvent::Native {
                                source: super::events::NativeEventSource {
                                    binding_id: binding.clone(),
                                    sequence: observation.sequence,
                                },
                                scope: scope.clone(),
                                event: Box::new(observation.event),
                            },
                        ),
                        native: Some((binding.clone(), observation.sequence)),
                    }))
                    .is_err()
                {
                    return retire_closed_owner(
                        &host,
                        &native,
                        &binding,
                        &retired,
                        &retiring,
                        &collection,
                    )
                    .await;
                }
                host.observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .forwarded = observation.sequence;
                host.changed.notify_waiters();
                for event in additional {
                    if sender.send(Ok(ProviderObservation::host(event))).is_err() {
                        return retire_closed_owner(
                            &host,
                            &native,
                            &binding,
                            &retired,
                            &retiring,
                            &collection,
                        )
                        .await;
                    }
                }
            }
            Ok(Some(observation)) => {
                let failure =
                    forge_provider_api::lifecycle::ObservationFailure::ownership_conflict();
                let error = EventDeliveryError::Observation(failure);
                record_ownership_conflict(
                    &owner,
                    &binding,
                    "foreign_binding",
                    Some(&observation),
                    None,
                    true,
                );
                let _ = sender.send(Err(error.clone()));
                return retire_failed_observer(
                    &native,
                    &binding,
                    &retired,
                    &retiring,
                    &collection,
                    error.into(),
                )
                .await;
            }
            Ok(None) if retiring.load(std::sync::atomic::Ordering::Acquire) => return Ok(()),
            Ok(None) => {
                let error = EventDeliveryError::Closed;
                let _ = sender.send(Err(error.clone()));
                return retire_failed_observer(
                    &native,
                    &binding,
                    &retired,
                    &retiring,
                    &collection,
                    error.into(),
                )
                .await;
            }
            Err(EventDeliveryError::Closed)
                if retiring.load(std::sync::atomic::Ordering::Acquire) =>
            {
                return Ok(());
            }
            Err(error) => {
                record_ownership_conflict(
                    &owner,
                    &binding,
                    "receive",
                    None,
                    None,
                    delivery_conflict(&error),
                );
                let _ = sender.send(Err(error.clone()));
                return retire_failed_observer(
                    &native,
                    &binding,
                    &retired,
                    &retiring,
                    &collection,
                    error.into(),
                )
                .await;
            }
        }
    }
}

/// End the relay after the owner's receiver closed.
///
/// An owner that announced its stop released the receiver on purpose, and the forced termination
/// that follows collects the binding, so the relay ends without a close of its own; see
/// [`OwnerStop`]. Any other closed receiver is a lost observer, whose binding the relay closes.
async fn retire_closed_owner(
    host: &HostSession,
    native: &Arc<dyn NativeProvider>,
    binding: &BindingId,
    retired: &Mutex<bool>,
    retiring: &std::sync::atomic::AtomicBool,
    collection: &BindingCollection,
) -> Result<(), ProviderError> {
    if host
        .owner_stopped
        .load(std::sync::atomic::Ordering::Acquire)
    {
        return Ok(());
    }
    retire_failed_observer(
        native,
        binding,
        retired,
        retiring,
        collection,
        EventDeliveryError::Closed.into(),
    )
    .await
}

/// Always attempt collection after fencing, retaining the original observation failure.
async fn retire_failed_observer(
    native: &Arc<dyn NativeProvider>,
    binding: &BindingId,
    retired: &Mutex<bool>,
    retiring: &std::sync::atomic::AtomicBool,
    collection: &BindingCollection,
    primary: ProviderError,
) -> Result<(), ProviderError> {
    if collection.collected() {
        return Ok(());
    }
    if collection.ambiguous(binding) {
        collection.wait().await;
        return Ok(());
    }
    retiring.store(true, std::sync::atomic::Ordering::Release);
    let mut errors = Vec::new();
    let mut retired = retired.lock().await;
    if !*retired {
        match native
            .thread_close(
                OperationControl::fresh(ProviderOperation::ThreadClose)?.context(),
                binding,
            )
            .await
        {
            Ok(()) => *retired = true,
            Err(error) => errors.push(error),
        }
    }
    if errors.is_empty() {
        Ok(())
    } else {
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: errors,
        })
    }
}

/// Join retained host event producers before forgetting their invocation authority.
async fn collect_invocations(session: &HostSession) -> Result<(), ProviderError> {
    let invocations = session
        .invocations
        .lock()
        .await
        .values()
        .cloned()
        .collect::<Vec<_>>();
    collect_selected_invocations(invocations).await
}

/// Bound collection to the invocations whose foreground lifetime is being retired.
async fn collect_selected_invocations(
    invocations: Vec<Arc<super::host_invocation::HostInvocation>>,
) -> Result<(), ProviderError> {
    let mut errors = Vec::new();
    for invocation in invocations {
        if let Err(error) = invocation.collect().await {
            tracing::error!(?error, "host invocation collection failed");
            errors.push(failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Unknown,
            ));
        }
    }
    combined(errors)
}

/// Preserve the primary failure and every independent cleanup failure.
/// Consume evidence from the captured reader, never a replacement selected by owner name.
///
/// Configuration, settlement, and compaction need proof of consumption, so an owner that
/// refused the position or exited fails the wait.
async fn wait_for_watermark(
    host: &HostSession,
    watermark: forge_provider_api::EventSequence,
) -> Result<(), ProviderError> {
    match wait_for_consumption(host, watermark).await? {
        WatermarkProgress::Consumed => Ok(()),
        WatermarkProgress::Abandoned => Err(ProviderError::Observation(
            forge_provider_api::lifecycle::ObservationFailure::Disconnected,
        )),
    }
}

/// Wait until the owner consumes through `watermark` or can no longer do so.
///
/// The wait ends as [`WatermarkProgress::Abandoned`] when the owner refused a position at or
/// past the watermark, or its receiver is gone. Without that, a close holding provider
/// admission would wait forever on a fenced or exited owner.
async fn wait_for_consumption(
    host: &HostSession,
    watermark: forge_provider_api::EventSequence,
) -> Result<WatermarkProgress, ProviderError> {
    loop {
        let notified = host.changed.notified();
        tokio::pin!(notified);
        notified.as_mut().enable();
        {
            let state = host
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let discarded = state
                .discarded_children
                .range(watermark..)
                .next()
                .filter(|(_, predecessor)| watermark > **predecessor);
            let required = discarded.map_or(watermark, |(_, predecessor)| *predecessor);
            if state.consumed >= required {
                return Ok(WatermarkProgress::Consumed);
            }
            if state.closed && state.published < required {
                return Err(ProviderError::Observation(
                    forge_provider_api::lifecycle::ObservationFailure::Disconnected,
                ));
            }
            if state.rejected >= required || host.sender.is_closed() {
                return Ok(WatermarkProgress::Abandoned);
            }
        }
        tokio::select! {
            () = &mut notified => {}
            () = host.sender.closed() => {}
        }
    }
}

/// Distinguish owner consumption through a watermark from an owner that will never reach it.
enum WatermarkProgress {
    Consumed,
    Abandoned,
}

fn combined(errors: Vec<ProviderError>) -> Result<(), ProviderError> {
    let mut errors = errors.into_iter();
    match errors.next() {
        None => Ok(()),
        Some(primary) => {
            let secondary = errors.collect::<Vec<_>>();
            if secondary.is_empty() {
                Err(primary)
            } else {
                Err(ProviderError::Combined {
                    primary: Box::new(primary),
                    secondary,
                })
            }
        }
    }
}
