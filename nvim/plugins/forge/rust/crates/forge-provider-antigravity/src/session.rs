use super::AcpKind as ProviderKind;
use super::{AcpConnectionError, AcpHandler};
use crate::events as wire;
use crate::tools::permission::permission_reply;
use crate::tools::{ToolKind, normalize_descriptor};
use async_trait::async_trait;
use forge_provider_api::lifecycle::ExecutionFault;
use forge_provider_api::permissions::{PermissionResponse, ScopedPermissions};
use forge_provider_api::*;
use forge_provider_runtime::agent::ObservedAgent;
use forge_provider_runtime::error::{LockUnpoisoned, now_ms, provider_failure};
use serde::Deserialize;
use serde_json::Value;
use std::collections::{HashMap, HashSet};
use std::sync::{
    Arc, OnceLock,
    atomic::{AtomicBool, Ordering},
};
use tokio::sync::{Mutex, RwLock};

type Result<T, E = ProviderError> = std::result::Result<T, E>;

/// Distinguish ACP's native reasoning stream from progressively classified assistant prose.
#[derive(Clone, Copy, Eq, PartialEq)]
enum AcpMessageRole {
    Reasoning,
    Commentary,
    Response,
}

/// Owns native ACP events and conversation state, delegating policy to the host.
pub struct AcpSessionState {
    kind: ProviderKind,
    /// The binding's workspace, against which tool titles show workspace-relative paths.
    workspace: String,
    admission: AtomicBool,
    admission_revocation: tokio_util::sync::CancellationToken,
    collected: AtomicBool,
    provider_admission: Option<Arc<AtomicBool>>,
    first_failure: Mutex<Option<ProviderError>>,
    permission: Option<Arc<dyn ScopedPermissions>>,
    active: RwLock<Option<ActiveTurn>>,
    retained: RwLock<Option<ActiveTurn>>,
    callback_work: Arc<RwLock<()>>,
    operation: RwLock<Option<ActiveOperation>>,
    output: Mutex<forge_provider_api::completion::ProviderCompletion>,
    catalog: RwLock<crate::events::Catalog>,
    mcp_server_names: OnceLock<Vec<String>>,
    capabilities: RwLock<
        Option<(
            String,
            ProviderEventSink,
            forge_provider_api::capability::CapabilityManifest,
        )>,
    >,
    tool: Mutex<HashMap<(String, String), wire::Tool>>,
    tool_owner: Mutex<HashMap<(String, String), TurnAddress>>,
    /// Retain terminal native identities across turns so a replay cannot start another item.
    finished_tool: Mutex<HashSet<(String, String)>>,
    admitted_tool: Mutex<HashMap<(String, String), AcpToolItem>>,
    started_tool: Mutex<HashSet<(String, String)>>,
    compaction: Mutex<HashMap<String, Compaction>>,
    root_turn: RwLock<Option<RootTurn>>,
    children: OnceLock<Mutex<ChildSessions>>,
    message: Mutex<HashMap<TurnAddress, Vec<AcpMessage>>>,
    usage_owner: Mutex<HashMap<UsageReportId, TurnAddress>>,
    unsupported_updates: Mutex<HashSet<String>>,
    /// Notice text already surfaced on this binding; agents repeat startup notices every turn.
    reported_notices: Mutex<HashSet<String>>,
    /// Whether the agent has reported root-turn activity since the current prompt was published.
    prompt_delivery: tokio::sync::watch::Sender<PromptDelivery>,
    /// Accepted steers whose user message has yet to be placed in the transcript.
    steer_consumption: std::sync::Mutex<SteerConsumption>,
}

/// Place accepted steers where Antigravity starts answering them.
///
/// Antigravity sends no user message for a steer. It reads a steer at its next model reply:
/// a reply already streaming finishes first, ending with `usage_update`, and the steer is answered
/// by the reply after it. Each pending steer is therefore reported as consumed just before the
/// first output that follows the reply in progress when it was accepted.
#[derive(Default)]
struct SteerConsumption {
    /// Whether output arrived since the last `usage_update`, so a reply is still streaming.
    reply_open: bool,
    pending: Vec<PendingSteer>,
}

/// An accepted steer that the agent has not visibly started answering.
struct PendingSteer {
    scope: InvocationScope,
    submission_id: SubmissionId,
    text: String,
    /// The reply streaming at acceptance must end before the agent reads the steer.
    awaits_reply_end: bool,
}

/// Order a root prompt's publication against the agent's first activity for its turn.
///
/// ACP v1 answers `session/prompt` only when the turn ends, so the reply cannot show that a
/// running prompt was delivered. Forge publishes a root prompt only to an idle session, so
/// root-turn activity that follows the publication shows that the agent took that prompt.
/// Activity before the publication proves nothing and is not counted.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum PromptDelivery {
    /// No prompt of the current invocation has reached the native writer.
    Unpublished,
    /// The native writer took the prompt and the agent has reported nothing since.
    Published,
    /// The agent reported root-turn activity after the prompt was published.
    Observed,
}

/// Capture immutable callback routing for the admitted provider turn.
#[derive(Clone)]
struct ActiveTurn {
    generation: Arc<()>,
    revocation: tokio_util::sync::CancellationToken,
    sink: ProviderEventSink,
    permissions: Option<Arc<dyn forge_provider_api::permissions::ProviderPermissions>>,
    execution_started: bool,
    native_start: Option<NativeTurnStart>,
}

/// Retain the last admitted root invocation for native updates after its prompt reply.
struct RootTurn {
    session_id: String,
    address: TurnAddress,
}

/// Keep each child on its originating publisher, even after the next root prompt starts.
struct ChildSessions {
    profile: std::path::PathBuf,
    announced: HashSet<String>,
    active: HashMap<String, ObservedAgent>,
    logs: HashMap<String, std::path::PathBuf>,
}

struct ActiveOperation {
    session_id: String,
    sink: ProviderEventSink,
}

/// Retain the immutable normalized item kind selected at first observation.
struct AcpToolItem {
    item_id: ItemId,
    kind: ToolKind,
    denial: Option<SanitizedMessage>,
    outcome_unconfirmed: bool,
}

/// Describe which visible fields a native tool patch changed.
struct AcpToolPatch {
    descriptor_changed: bool,
    output_changed: bool,
    previous_output: Option<String>,
    changes_changed: bool,
    had_diff: bool,
}

struct AcpMessage {
    address: TurnAddress,
    item_id: ItemId,
    /// The agent's optional ACP `messageId`, which marks where one native message ends.
    native_message_id: Option<String>,
    role: Option<AcpMessageRole>,
    text: String,
    closed: bool,
}

impl AcpMessage {
    fn complete(self, outcome: MessageOutcome) -> AdapterActivity {
        let completion = MessageCompletion {
            text: self.text.into(),
            outcome,
        };
        let completion = if self.role == Some(AcpMessageRole::Reasoning) {
            ItemCompletion::Reasoning(completion)
        } else {
            ItemCompletion::AgentMessage(completion)
        };
        AdapterActivity::Item {
            thread_id: self.address.thread_id,
            turn_id: self.address.turn_id,
            item_id: self.item_id,
            event: ItemEvent::Completed(completion),
        }
    }
}

impl AcpSessionState {
    /// Create session state whose permission authority is installed with each invocation.
    pub fn new_native(kind: ProviderKind, workspace: String) -> Self {
        Self::with_permission(kind, None, workspace)
    }

    /// Create native callback state sharing the provider's immediate shutdown admission gate.
    pub(super) fn new_binding(
        kind: ProviderKind,
        provider_admission: Arc<AtomicBool>,
        workspace: String,
    ) -> Self {
        let mut state = Self::new_native(kind, workspace);
        state.provider_admission = Some(provider_admission);
        state
    }

    fn with_permission(
        kind: ProviderKind,
        permission: Option<Arc<dyn ScopedPermissions>>,
        workspace: String,
    ) -> Self {
        Self {
            kind,
            workspace,
            admission: AtomicBool::new(true),
            admission_revocation: tokio_util::sync::CancellationToken::new(),
            collected: AtomicBool::new(false),
            provider_admission: None,
            first_failure: Mutex::new(None),
            permission,
            active: RwLock::new(None),
            retained: RwLock::new(None),
            callback_work: Arc::new(RwLock::new(())),
            operation: RwLock::new(None),
            output: Mutex::new(forge_provider_api::completion::ProviderCompletion::default()),
            catalog: RwLock::default(),
            mcp_server_names: OnceLock::new(),
            capabilities: RwLock::new(None),
            tool: Mutex::new(HashMap::new()),
            tool_owner: Mutex::new(HashMap::new()),
            finished_tool: Mutex::new(HashSet::new()),
            admitted_tool: Mutex::new(HashMap::new()),
            started_tool: Mutex::new(HashSet::new()),
            compaction: Mutex::new(HashMap::new()),
            root_turn: RwLock::new(None),
            children: OnceLock::new(),
            message: Mutex::new(HashMap::new()),
            usage_owner: Mutex::new(HashMap::new()),
            unsupported_updates: Mutex::new(HashSet::new()),
            reported_notices: Mutex::new(HashSet::new()),
            prompt_delivery: tokio::sync::watch::Sender::new(PromptDelivery::Unpublished),
            steer_consumption: std::sync::Mutex::default(),
        }
    }

    /// Reset only turn-scoped output, retaining discovered session metadata.
    pub async fn begin(
        &self,
        session_id: &str,
        sink: ProviderEventSink,
    ) -> Result<(), ProviderError> {
        if self.operation.read().await.is_some() {
            return Err(provider_failure(ProviderFailureKind::Rejected));
        }
        let scope = sink.invocation_scope()?.clone();
        *self.retained.write().await = None;
        *self.output.lock().await = forge_provider_api::completion::ProviderCompletion::default();
        self.compaction.lock().await.clear();
        self.forget_tools(session_id).await;
        *self.root_turn.write().await = Some(RootTurn {
            session_id: session_id.to_owned(),
            address: TurnAddress {
                thread_id: scope.thread_id.clone(),
                turn_id: scope
                    .turn_id()
                    .expect("an admitted invocation has a nonempty identity"),
                scope,
            },
        });
        let mut active = self.active.write().await;
        self.ensure_admission(ProviderOperation::TurnStart)?;
        self.prompt_delivery
            .send_replace(PromptDelivery::Unpublished);
        *active = Some(ActiveTurn {
            generation: Arc::new(()),
            revocation: tokio_util::sync::CancellationToken::new(),
            sink,
            permissions: None,
            execution_started: false,
            native_start: None,
        });
        Ok(())
    }

    /// Begin an invocation with its normalized host permission callback.
    pub async fn begin_native(
        &self,
        session_id: &str,
        sink: ProviderEventSink,
        permissions: Arc<dyn forge_provider_api::permissions::ProviderPermissions>,
    ) -> Result<(), ProviderError> {
        self.begin(session_id, sink).await?;
        if let Some(active) = self.active.write().await.as_mut() {
            self.ensure_admission(ProviderOperation::TurnStart)?;
            if active.revocation.is_cancelled() {
                return Err(ProviderError::Cancelled);
            }
            active.permissions = Some(permissions);
        }
        Ok(())
    }

    /// Install the shared runner's positive-start authority before prompt dispatch.
    pub(super) async fn install_native_start(&self, start: NativeTurnStart) {
        if let Some(active) = self.active.write().await.as_mut() {
            active.native_start = Some(start);
        }
    }

    /// Record positive processing evidence for the active root turn.
    ///
    /// The evidence starts the turn. When it follows the publication of the turn's prompt, it
    /// also shows that the agent took that prompt, which [`PromptObservation::observed`] reports.
    ///
    /// [`PromptObservation::observed`]: crate::input::PromptObservation::observed
    pub(super) async fn observe_native_start(
        &self,
        observed_at_ms: i64,
    ) -> Result<(), ProviderError> {
        let (start, first) = {
            let mut active = self.active.write().await;
            let active = active
                .as_mut()
                .ok_or_else(|| provider_failure(ProviderFailureKind::WrongInvocation))?;
            let first = !active.execution_started;
            active.execution_started = true;
            (active.native_start.clone(), first)
        };
        self.prompt_delivery.send_if_modified(|delivery| {
            let observed = *delivery == PromptDelivery::Published;
            if observed {
                *delivery = PromptDelivery::Observed;
            }
            observed
        });
        if let Some(start) = start {
            start.observed(observed_at_ms).await?;
        }
        if first {
            self.publish_resolved_model(observed_at_ms).await?;
        }
        Ok(())
    }

    /// Confirm the session's selected native model once the root turn has started.
    ///
    /// ACP reports no per-turn model, so the session's current model selection is the model
    /// that runs the turn. Without this confirmation Harness keeps the model "unconfirmed".
    async fn publish_resolved_model(&self, observed_at_ms: i64) -> Result<(), ProviderError> {
        let Some(root) = self.root_address().await else {
            return Ok(());
        };
        let catalog = self.catalog().await;
        let Some(model_id) = super::conversation::current_model_id(&catalog)
            .and_then(|model| ModelId::new(model.to_owned()).ok())
        else {
            return Ok(());
        };
        // `emit` can observe the native start, which publishes this confirmation.
        Box::pin(self.emit(AdapterActivity::Turn {
            thread_id: root.thread_id,
            turn_id: root.turn_id,
            event: TurnMetadataEvent::ModelResolved(ResolvedModel {
                model_id,
                observed_at_ms,
            }),
        }))
        .await
    }

    /// Publish activity through the callback's original invocation ownership.
    pub async fn emit(&self, event: AdapterActivity) -> Result<(), ProviderError> {
        let root = self.root_address().await;
        let starts_root = match &event {
            AdapterActivity::Item {
                thread_id, turn_id, ..
            }
            | AdapterActivity::Turn {
                thread_id,
                turn_id,
                event: TurnMetadataEvent::TodosChanged | TurnMetadataEvent::Usage(_),
                ..
            } => {
                self.active.read().await.is_some()
                    && root.as_ref().is_some_and(|root| {
                        &root.thread_id == thread_id && &root.turn_id == turn_id
                    })
            }
            AdapterActivity::Thread { .. }
            | AdapterActivity::Turn { .. }
            | AdapterActivity::Agent { .. }
            | AdapterActivity::Warning(_) => false,
        };
        if starts_root {
            self.observe_native_start(now_ms()).await?;
        }
        if let AdapterActivity::Item { thread_id, turn_id, .. } = &event
            && root.as_ref().is_none_or(|root| &root.thread_id != thread_id)
            && let Some(children) = self.children.get()
        {
            let writer = children.lock().await.active.values().find(|child| {
                &child.address().thread_id == thread_id && &child.address().turn_id == turn_id
            }).map(|child| child.writer().clone());
            if let Some(writer) = writer {
                writer.send_wait(event).await?;
                return Ok(());
            }
        }
        let sink = self
            .publication_sink()
            .await
            .ok_or_else(|| provider_failure(ProviderFailureKind::Rejected))?;
        let writer = sink.activity_writer();
        let address = match &event {
            AdapterActivity::Turn {
                event: TurnMetadataEvent::Usage(report),
                ..
            } => self
                .usage_owner
                .lock()
                .await
                .get(report.report_id())
                .cloned(),
            _ => None,
        };
        let writer = match address {
            Some(address) => writer.register_observed_turn(address)?,
            None => writer,
        };
        writer.send_wait(event).await?;
        Ok(())
    }

    /// Report whether native observations established a turn for the active prompt.
    pub async fn execution_started(&self) -> bool {
        self.active
            .read()
            .await
            .as_ref()
            .is_some_and(|active| active.execution_started)
            || self
                .retained
                .read()
                .await
                .as_ref()
                .is_some_and(|retained| retained.execution_started)
    }

    /// Get whether this native binding still permits new operations.
    pub(super) fn is_admitting(&self) -> bool {
        self.admission.load(Ordering::Acquire)
            && self
                .provider_admission
                .as_ref()
                .is_none_or(|admission| admission.load(Ordering::Acquire))
    }

    /// Wait for this binding to revoke new native work.
    pub(super) async fn admission_closed(&self) {
        self.admission_revocation.cancelled().await;
    }

    /// Close native admission before any asynchronous cleanup boundary.
    pub(super) fn close_admission(&self) {
        self.admission.store(false, Ordering::Release);
        self.admission_revocation.cancel();
    }

    /// Get the original failure after admission was revoked by native observation.
    pub(super) async fn binding_failure(&self) -> Option<ProviderError> {
        self.first_failure.lock().await.clone()
    }

    /// Retain the original typed binding failure across cleanup retries.
    pub(super) async fn retain_failure(&self, cause: ProviderError) -> ProviderError {
        self.first_failure.lock().await.get_or_insert(cause).clone()
    }

    /// Record positive full-resource collection separately from admission revocation.
    pub(super) fn mark_collected(&self) {
        self.collected.store(true, Ordering::Release);
    }

    /// Reject revoked work as invalidated until native owners prove full collection.
    pub(super) fn ensure_admission(
        &self,
        operation: ProviderOperation,
    ) -> Result<(), ProviderError> {
        if self.is_admitting() {
            return Ok(());
        }
        let (kind, disposition) = if self.collected.load(Ordering::Acquire) {
            (
                ProviderFailureKind::BindingClosed,
                FailureDisposition::Closed,
            )
        } else {
            (
                ProviderFailureKind::BindingInvalidated,
                FailureDisposition::Invalidated,
            )
        };
        Err(ProviderFailure::new(operation, kind)
            .at_phase(ProviderPhase::Admission, disposition)
            .into())
    }

    /// Revoke a failed native binding without waiting on the callback currently reporting it.
    pub(super) async fn invalidate_binding(&self, cause: ProviderError) {
        self.close_admission();
        self.retain_failure(cause).await;
        self.revoke_authority().await;
    }

    /// Revoke authority locally without waiting for callback collection.
    pub(super) async fn revoke_authority(&self) {
        if let Some(active) = self.active.write().await.as_mut() {
            active.revocation.cancel();
            active.permissions = None;
        }
        if let Some(retained) = self.retained.write().await.as_mut() {
            retained.revocation.cancel();
            retained.permissions = None;
        }
    }

    /// Revoke invocation callback authority before a fenced process is collected.
    pub async fn revoke_callbacks(&self) {
        self.revoke_authority().await;
        let _collected = self.callback_work.write().await;
    }

    /// Revoke only the named invocation when cancellation races with a successor.
    pub(super) async fn revoke_invocation_callbacks(&self, scope: &InvocationScope) {
        let mut revoked = false;
        if let Some(active) = self.active.write().await.as_mut().filter(|active| {
            active
                .sink
                .invocation_scope()
                .is_ok_and(|current| current == scope)
        }) {
            active.revocation.cancel();
            active.permissions = None;
            revoked = true;
        }
        if let Some(retained) = self.retained.write().await.as_mut().filter(|retained| {
            retained
                .sink
                .invocation_scope()
                .is_ok_and(|current| current == scope)
        }) {
            retained.revocation.cancel();
            retained.permissions = None;
            revoked = true;
        }
        if revoked {
            let _collected = self.callback_work.write().await;
        }
    }

    /// Get the active operation's publisher before falling back to a settled invocation.
    async fn publication_sink(&self) -> Option<ProviderEventSink> {
        if let Some(active) = self.active.read().await.as_ref() {
            return Some(active.sink.clone());
        }
        if let Some(operation) = self.operation.read().await.as_ref() {
            return Some(operation.sink.clone());
        }
        if let Some(retained) = self.retained.read().await.as_ref() {
            return Some(retained.sink.clone());
        }
        self.capabilities
            .read()
            .await
            .as_ref()
            .map(|(_, sink, _)| sink.clone())
    }

    /// Recognize observation context without granting permission to start new work.
    async fn has_observation_context(&self) -> bool {
        self.active.read().await.is_some()
            || self.retained.read().await.is_some()
            || self.capabilities.read().await.is_some()
    }

    pub async fn finish_compaction(&self) {
        *self.operation.write().await = None;
    }

    pub async fn has_active_work(&self) -> bool {
        self.active.read().await.is_some() || self.operation.read().await.is_some()
    }

    async fn event_scope(&self) -> Result<EventScope> {
        Ok(self
            .publication_sink()
            .await
            .ok_or_else(|| {
                ProviderError::Execution(ExecutionFault::new(
                    forge_provider_api::lifecycle::ExecutionFaultKind::CompletionUnconfirmed,
                ))
            })?
            .scope()
            .clone())
    }

    async fn is_root(&self, session_id: &str) -> bool {
        if let Some(operation) = self.operation.read().await.as_ref() {
            return operation.session_id == session_id;
        }
        if let Some((root, _, _)) = self.capabilities.read().await.as_ref() {
            return root == session_id;
        }
        self.root_turn
            .read()
            .await
            .as_ref()
            .is_some_and(|root| root.session_id == session_id)
    }

    /// Admit observations only for an opted-in, negotiated interactive binding.
    pub(super) fn enable_child_observation(&self, profile: &std::path::Path) {
        self.children.get_or_init(|| Mutex::new(ChildSessions {
            profile: profile.to_owned(),
            announced: HashSet::new(),
            active: HashMap::new(),
            logs: HashMap::new(),
        }));
    }

    /// Look up an observed turn without granting its session root authorization.
    pub async fn address(&self, session_id: &str) -> Option<TurnAddress> {
        if let Some(root) = self.root_turn.read().await.as_ref()
            && root.session_id == session_id
        {
            return Some(root.address.clone());
        }
        self.children.get()?.lock().await.active.get(session_id)
            .map(|child| child.address().clone())
    }

    async fn root_address(&self) -> Option<TurnAddress> {
        self.root_turn
            .read()
            .await
            .as_ref()
            .map(|root| root.address.clone())
    }

    /// Wait to place an accepted steer until the agent starts answering it.
    ///
    /// A reply streaming now finishes before the agent reads the steer, so the steer is placed
    /// before the first output after that reply ends; otherwise before the next output.
    pub(super) async fn queue_steer_consumption(
        &self,
        scope: &InvocationScope,
        submission_id: SubmissionId,
        text: String,
    ) {
        let mut consumption = self.steer_consumption.lock_unpoisoned();
        let awaits_reply_end = consumption.reply_open;
        consumption.pending.push(PendingSteer {
            scope: scope.clone(),
            submission_id,
            text,
            awaits_reply_end,
        });
    }

    /// Forget a steer the agent never answered, so it is shown as unconfirmed.
    pub(super) async fn discard_steer_consumption(&self, submission_id: &SubmissionId) {
        self.steer_consumption
            .lock_unpoisoned()
            .pending
            .retain(|steer| &steer.submission_id != submission_id);
    }

    /// Place a steer that no reply boundary placed yet, when its own reply ends the turn.
    pub(super) async fn consume_steer(
        &self,
        submission_id: &SubmissionId,
    ) -> Result<(), ProviderError> {
        let steer = {
            let mut consumption = self.steer_consumption.lock_unpoisoned();
            let position = consumption
                .pending
                .iter()
                .position(|steer| &steer.submission_id == submission_id);
            position.map(|position| consumption.pending.remove(position))
        };
        match steer {
            Some(steer) => self.report_consumed(steer).await,
            None => Ok(()),
        }
    }

    /// Note that the reply in progress ended, so a steer accepted during it is read next.
    fn observe_reply_end(&self) {
        let mut consumption = self.steer_consumption.lock_unpoisoned();
        consumption.reply_open = false;
        for steer in &mut consumption.pending {
            steer.awaits_reply_end = false;
        }
    }

    /// Place every steer the agent reads before this output, then mark a reply as streaming.
    async fn release_steers_before_output(&self) -> Result<(), ProviderError> {
        let ready = {
            let mut consumption = self.steer_consumption.lock_unpoisoned();
            consumption.reply_open = true;
            let (ready, waiting) = std::mem::take(&mut consumption.pending)
                .into_iter()
                .partition(|steer| !steer.awaits_reply_end);
            consumption.pending = waiting;
            ready
        };
        for steer in ready {
            self.report_consumed(steer).await?;
        }
        Ok(())
    }

    /// Report a steer's consumption on the root turn that accepted it.
    async fn report_consumed(&self, steer: PendingSteer) -> Result<(), ProviderError> {
        let address = self
            .root_address()
            .await
            .filter(|address| address.scope == steer.scope)
            .ok_or_else(|| provider_failure(ProviderFailureKind::WrongInvocation))?;
        let item_id = ItemId::new(format!("steering:{}", steer.submission_id.as_str())).map_err(
            |source| provider_failure(ProviderFailureKind::Protocol).with_source(source),
        )?;
        for activity in AdapterActivity::input_consumed(
            &address.thread_id,
            &address.turn_id,
            &item_id,
            steer.submission_id,
            steer.text,
        ) {
            self.emit(activity).await?;
        }
        Ok(())
    }

    /// Append text to the identified native stream without inventing empty items.
    async fn message_chunk(
        &self,
        session_id: &str,
        role: Option<AcpMessageRole>,
        native_message_id: Option<&str>,
        text: &str,
    ) -> Result<()> {
        if text.is_empty() {
            return Ok(());
        }
        // Text from a session no `subagent_spawned` announced, or whose child already finished, has
        // no owner to attribute it to. Dropping it keeps one stray chunk from failing the root turn.
        let Some(turn) = self.address(session_id).await else {
            return Ok(());
        };
        let event = {
            let mut messages = self.message.lock().await;
            let messages = messages.entry(turn.clone()).or_default();
            // Chunks extend the open message only while they keep its role and native message ID.
            // Agents that omit `messageId` match on role alone, as ACP v1 allows.
            let (item_id, event) = if let Some(message) = messages.last_mut().filter(|message| {
                !message.closed
                    && message.role == role
                    && message.native_message_id.as_deref() == native_message_id
            }) {
                message.text.push_str(text);
                (
                    message.item_id.clone(),
                    ItemEvent::Message {
                        event: MessageItemEvent::Delta(text.into()),
                    },
                )
            } else {
                let item_id = ItemId::new(uuid::Uuid::new_v4().to_string())?;
                messages.push(AcpMessage {
                    address: turn.clone(),
                    item_id: item_id.clone(),
                    native_message_id: native_message_id.map(str::to_owned),
                    role,
                    text: text.into(),
                    closed: false,
                });
                let start = if role == Some(AcpMessageRole::Reasoning) {
                    ItemStart::Reasoning(ReasoningStart {
                        text: text.into(),
                        kind: ReasoningKind::Full,
                    })
                } else {
                    ItemStart::AgentMessage(AgentMessageStart {
                        text: text.to_owned().into(),
                        classification: message_classification(role),
                    })
                };
                (item_id, ItemEvent::Started(start))
            };
            AdapterActivity::Item {
                thread_id: turn.thread_id.clone(),
                turn_id: turn.turn_id.clone(),
                item_id,
                event,
            }
        };
        self.emit(event).await
    }

    /// Classify prose at native tool boundaries while preserving reasoning identity.
    async fn classify_messages(
        &self,
        address: &TurnAddress,
        last_role: AcpMessageRole,
    ) -> Result<()> {
        let updates = {
            let mut messages = self.message.lock().await;
            let pending = messages.entry(address.clone()).or_default();
            let count = pending
                .iter()
                .filter(|message| message.role.is_none())
                .count();
            pending
                .iter_mut()
                .filter(|message| message.role.is_none())
                .enumerate()
                .map(|(index, message)| {
                    let role = if index + 1 == count {
                        last_role
                    } else {
                        AcpMessageRole::Commentary
                    };
                    message.role = Some(role);
                    message.closed = true;
                    AdapterActivity::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: message.item_id.clone(),
                        event: ItemEvent::Message {
                            event: MessageItemEvent::Classified(message_classification(Some(role))),
                        },
                    }
                })
                .collect::<Vec<_>>()
        };
        for update in updates {
            self.emit(update).await?;
        }
        Ok(())
    }

    /// Release callback state even when delivery fails.
    pub async fn finish(
        &self,
        outcome: forge_provider_api::turn::TurnOutcome,
    ) -> Result<(), ProviderError> {
        self.finish_with_transcript(outcome, None).await
    }

    /// Settle the root turn, using proven native boundaries for its final anonymous ACP item.
    pub(super) async fn finish_with_transcript(
        &self,
        outcome: forge_provider_api::turn::TurnOutcome,
        transcript: Option<crate::events::transcript::TranscriptCursor>,
    ) -> Result<(), ProviderError> {
        if self.active.read().await.is_none() {
            self.finish_compaction().await;
            return Ok(());
        }
        let result: Result<(), ProviderError> = async {
            let root = self.root_address().await;
            if let Some(address) = root {
                let replies = match transcript {
                    Some(cursor) if self.is_admitting() => tokio::select! {
                        biased;
                        _ = self.admission_revocation.cancelled() => None,
                        replies = cursor.replies() => replies,
                    },
                    _ => None,
                };
                self.finish_messages(&address, outcome, replies).await?;
                self.finish_tools(&address).await?;
            }
            Ok(())
        }
        .await;
        *self.retained.write().await = self.active.write().await.take();
        result
    }

    /// Complete each wire message and reconcile the final anonymous response when the log proves it.
    async fn finish_messages(
        &self,
        address: &TurnAddress,
        outcome: forge_provider_api::turn::TurnOutcome,
        replies: Option<crate::events::transcript::TranscriptReplies>,
    ) -> Result<(), ProviderError> {
        // The end of the turn settles every pending role, whatever the outcome. Harness hides an
        // interrupted response and keeps other prose, so a reply left unclassified at an
        // interruption would stay in the transcript as no other provider's does.
        self.classify_messages(address, AcpMessageRole::Response)
            .await?;
        let outcome = if matches!(
            outcome,
            forge_provider_api::turn::TurnOutcome::Completed { .. }
        ) {
            MessageOutcome::Completed
        } else {
            MessageOutcome::Interrupted
        };
        let messages = self
            .message
            .lock()
            .await
            .remove(address)
            .unwrap_or_default();
        // A steer can begin reasoning without emitting prose. Its thought must not hide the
        // earlier completed reply on interruption.
        let mut split = replies.and_then(|replies| {
            let index = messages
                .iter()
                .rposition(|message| message.role == Some(AcpMessageRole::Response))?;
            let response = &messages[index];
            if response.native_message_id.is_some() {
                return None;
            }
            replies
                .split(&response.text, outcome == MessageOutcome::Interrupted)
                .map(|split| (index, split))
        });
        for (index, message) in messages.into_iter().enumerate() {
            if let Some((_, split)) = split.take_if(|(response, _)| *response == index) {
                self.finish_split_message(address, message, split).await?;
            } else {
                self.emit(message.complete(outcome)).await?;
            }
        }
        Ok(())
    }

    /// Reuse the original item for the first reply and give each following reply its own item.
    async fn finish_split_message(
        &self,
        address: &TurnAddress,
        mut response: AcpMessage,
        split: crate::events::transcript::TranscriptSplit,
    ) -> Result<(), ProviderError> {
        response.text = split.first;
        self.emit(response.complete(MessageOutcome::Completed))
            .await?;
        let following_count = split.following.len();
        for (index, text) in split.following.into_iter().enumerate() {
            let item_id = ItemId::new(uuid::Uuid::new_v4().to_string()).map_err(|source| {
                provider_failure(ProviderFailureKind::Protocol).with_source(source)
            })?;
            let text = Arc::new(text);
            let outcome = if index + 1 == following_count && !split.last_completed {
                MessageOutcome::Interrupted
            } else {
                MessageOutcome::Completed
            };
            for activity in AdapterActivity::complete_agent_message(
                &address.thread_id,
                &address.turn_id,
                &item_id,
                AgentMessageStart {
                    text: Arc::clone(&text),
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                },
                MessageCompletion { text, outcome },
            ) {
                self.emit(activity).await?;
            }
        }
        Ok(())
    }

    /// Close unfinished foreground operations at native end before provider collection waits.
    async fn finish_tools(&self, address: &TurnAddress) -> Result<(), ProviderError> {
        let keys = self
            .tool_owner
            .lock()
            .await
            .iter()
            .filter(|(_, owner)| *owner == address)
            .map(|(key, _)| key.clone())
            .collect::<Vec<_>>();
        for key in keys {
            if !self.finished_tool.lock().await.insert(key.clone()) {
                continue;
            }
            let snapshot = self
                .tool
                .lock()
                .await
                .get(&key)
                .cloned()
                .ok_or_else(|| provider_failure(ProviderFailureKind::Protocol))?;
            let (initial_kind, descriptor) = normalize_descriptor(&snapshot, &self.workspace);
            let (item_id, kind, admitted) = self.admit_tool(&key, Some(initial_kind)).await?;
            if admitted {
                let start = match kind {
                    ToolKind::Command => ItemStart::CommandExecution(descriptor.clone()),
                    ToolKind::FileChange => ItemStart::FileChange(descriptor.clone()),
                    ToolKind::ToolCall => ItemStart::ToolCall(descriptor.clone()),
                };
                self.emit(item_activity(address, &item_id, ItemEvent::Started(start)))
                    .await?;
            }
            let completion = ToolCompletion {
                outcome: self.tool_outcome(&key, ToolStatus::Interrupted).await,
                descriptor: Some(descriptor),
                output: None,
                changes: Default::default(),
            };
            let completion = match kind {
                ToolKind::Command => ItemCompletion::CommandExecution(completion),
                ToolKind::FileChange => ItemCompletion::FileChange(completion),
                ToolKind::ToolCall => ItemCompletion::ToolCall(completion),
            };
            self.emit(item_activity(
                address,
                &item_id,
                ItemEvent::Completed(completion),
            ))
            .await?;
        }
        Ok(())
    }

    /// Bind a native permission decision to its original request and invocation.
    async fn authorize(
        &self,
        request: wire::Permission,
    ) -> Result<agent_client_protocol::v1::schema::RequestPermissionResponse> {
        if !self.is_admitting() {
            return Ok(permission_reply(None));
        }
        let Some(options) =
            crate::tools::permission::OncePermissionOptions::parse(&request.options)
        else {
            return Ok(permission_reply(None));
        };
        let session_id = request.session_id.as_str();
        let supplied = request.tool_call;
        let item_id = supplied.tool_call_id.as_str();
        if session_id.is_empty() || item_id.is_empty() {
            return Ok(permission_reply(None));
        }
        let tool_key = (session_id.to_owned(), item_id.to_owned());
        if !self.is_root(session_id).await {
            return Ok(permission_reply(None));
        }
        let (parent_scope, permissions, revocation, generation) = {
            let active = self.active.read().await;
            let active = active.as_ref().ok_or_else(|| {
                ProviderError::Execution(ExecutionFault::new(
                    forge_provider_api::lifecycle::ExecutionFaultKind::CompletionUnconfirmed,
                ))
            })?;
            (
                active.sink.invocation_scope()?.clone(),
                active.permissions.clone(),
                active.revocation.clone(),
                active.generation.clone(),
            )
        };
        let _callback = self.callback_work.read().await;
        let authorizing = async {
            let address = self.tool_owner.lock().await.get(&tool_key).cloned();
            if address.is_none() && !supplied.has_descriptor() {
                return Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionFault::ownership_conflict(),
                ));
            }
            let address = match address {
                Some(address) => address,
                None => self.address(session_id).await.ok_or_else(|| {
                    ProviderError::Execution(ExecutionFault::new(
                        forge_provider_api::lifecycle::ExecutionFaultKind::CompletionUnconfirmed,
                    ))
                })?,
            };
            self.observe_native_start(now_ms()).await?;
            if parent_scope != address.scope {
                return Err(ProviderError::failure(
                    ProviderOperation::TurnStart,
                    ProviderFailureKind::Protocol,
                ));
            }
            if let Some(permissions) = &permissions {
                permissions.before_tool(&address.scope).await?;
            }
            // Combine the sparse request with the original tool observation before consulting policy.
            let observed_tool = self.tool.lock().await.get(&tool_key).cloned();
            let mut tool = observed_tool.clone().unwrap_or_default();
            tool.merge(supplied);
            // The agent reports a tool call before asking to run it, which admits its host item;
            // a request for a call that was never admitted gates no host item.
            let subject = self.admitted_tool.lock().await.get(&tool_key).map_or(
                forge_provider_api::permissions::PermissionSubject::Unattached,
                |admitted| {
                    forge_provider_api::permissions::PermissionSubject::Tool(
                        admitted.item_id.clone(),
                    )
                },
            );
            let mcp_server_names = self.mcp_server_names.get().map_or(&[][..], Vec::as_slice);
            let Ok(request) = crate::tools::permission::permission_request(
                self.kind,
                &tool,
                subject,
                mcp_server_names,
            ) else {
                return Ok(permission_reply(None));
            };
            let mounted_host_tool = mcp_server_names
                .iter()
                .any(|name| name == crate::tools::permission::HOST_TOOL_SERVER)
                && !request.target_list.is_empty()
                && request.target_list.iter().all(|target| {
                    matches!(
                        target,
                        forge_provider_api::permissions::PermissionTarget::HostTool { .. }
                    )
                });
            let resolution = if mounted_host_tool {
                // The native response permits delivery to Forge's mounted endpoint or inspection
                // of its schemas. The endpoint authorizes the actual operation at HTTP dispatch.
                PermissionResponse::Allow
            } else if let Some(permissions) = &permissions {
                permissions.authorize(&address.scope, request).await
            } else if let Some(permission) = &self.permission {
                permission.authorize(address, request).await?
            } else {
                return Err(ProviderError::failure(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Rejected,
                ));
            };
            let current = self.active.read().await.as_ref().is_some_and(|current| {
                Arc::ptr_eq(&current.generation, &generation) && !current.revocation.is_cancelled()
            });
            if !current || !self.is_admitting() {
                return Ok(permission_reply(None));
            }
            if matches!(resolution, PermissionResponse::Allow)
                && let Some(observed) = &observed_tool
            {
                let current = self.tool.lock().await;
                if current.get(&tool_key) != Some(observed) {
                    return Ok(permission_reply(None));
                }
            }
            let option_id = match resolution {
                PermissionResponse::Allow => options.allow,
                PermissionResponse::Deny { reason } => {
                    // ACP returns only an option ID. Preserve the host decision before agy
                    // reports the rejected operation as a generic failed tool.
                    if let Some(item) = self.admitted_tool.lock().await.get_mut(&tool_key) {
                        item.denial = Some(
                            reason
                                .and_then(|text| SanitizedMessage::new(text).ok())
                                .unwrap_or_else(|| {
                                    SanitizedMessage::new("Permission denied")
                                        .expect("static denial is nonempty")
                                }),
                        );
                    }
                    options.reject
                }
                PermissionResponse::Cancelled => {
                    return Ok(permission_reply(None));
                }
            };
            Ok(permission_reply(Some(option_id)))
        };
        tokio::select! {
            biased;
            _ = self.admission_revocation.cancelled() => Ok(permission_reply(None)),
            _ = revocation.cancelled() => Ok(permission_reply(None)),
            result = authorizing => result,
        }
    }
}

impl AcpSessionState {
    async fn admit_update(&self, session_id: &str, kind: &wire::UpdateKind) -> Result<bool> {
        use wire::UpdateKind;
        if !self.has_observation_context().await
            && !matches!(
                kind,
                UpdateKind::AvailableCommandsUpdate
                    | UpdateKind::ConfigOptionUpdate
                    | UpdateKind::CurrentModeUpdate
            )
            && !(self.operation.read().await.is_some()
                && matches!(
                    kind,
                    UpdateKind::CompactionUpdate
                        | UpdateKind::CompactionSummaryChunk
                        | UpdateKind::UsageUpdate
                ))
        {
            return Ok(false);
        }
        if !self.is_root(session_id).await {
            return Ok(matches!(kind, UpdateKind::AgentMessageChunk | UpdateKind::AgentThoughtChunk
                | UpdateKind::ToolCall | UpdateKind::ToolCallUpdate)
                && self.address(session_id).await.is_some());
        }
        if matches!(
            kind,
            UpdateKind::SubagentSpawned | UpdateKind::SubagentStateUpdate | UpdateKind::SubagentUpdate
        ) {
            return Ok(self.children.get().is_some());
        }
        let starts_unowned_work = self.active.read().await.is_none()
            && matches!(
                kind,
                UpdateKind::AgentMessageChunk | UpdateKind::AgentThoughtChunk | UpdateKind::Plan
            );
        if starts_unowned_work {
            return Err(ProviderError::Execution(
                forge_provider_api::lifecycle::ExecutionFault::new(
                    forge_provider_api::lifecycle::ExecutionFaultKind::CompletionUnconfirmed,
                ),
            ));
        }
        // Each model reply ends with `usage_update`; a steer is read by the reply after it.
        match kind {
            UpdateKind::AgentMessageChunk
            | UpdateKind::AgentThoughtChunk
            | UpdateKind::ToolCall => {
                self.release_steers_before_output().await?;
            }
            UpdateKind::UsageUpdate => self.observe_reply_end(),
            _ => {}
        }
        Ok(true)
    }

    /// Drop tool payloads after settlement while retaining IDs that reject replays.
    async fn forget_tools(&self, session_id: &str) {
        self.tool.lock().await.retain(|(session, _), _| session != session_id);
        self.tool_owner.lock().await.retain(|(session, _), _| session != session_id);
        self.admitted_tool.lock().await.retain(|(session, _), _| session != session_id);
        self.started_tool.lock().await.retain(|(session, _)| session != session_id);
    }

    /// Attach a newly announced session to the prompt that received the parent frame.
    async fn start_child(&self, id: &str) -> Result<()> {
        let Some(children) = self.children.get() else { return Ok(()) };
        if id.trim().is_empty() || self.is_root(id).await {
            return self.notice(wire::Notice {
                title: Some(if id.trim().is_empty() {
                    "Antigravity omitted the child session ID. Skipped the spawn observation."
                } else {
                    "Antigravity identified Main as its own child. Skipped the spawn observation."
                }),
                description: None,
            }).await;
        }
        let Some(sink) = self.active.read().await.as_ref().map(|active| active.sink.clone()) else {
            return Ok(());
        };
        let profile = {
            let mut sessions = children.lock().await;
            if !sessions.announced.insert(id.to_owned()) {
                return Ok(());
            }
            sessions.profile.clone()
        };
        let log = wire::transcript::new_child_log(&profile, id).await;
        let started = now_ms();
        self.observe_native_start(started).await?;
        let agent = ObservedAgent::start(
            &sink,
            sink.invocation_scope()?,
            AgentId::new(uuid::Uuid::new_v4().to_string())
                .map_err(|_| provider_failure(ProviderFailureKind::Protocol))?,
            AgentDescription {
                model: None,
                reasoning_effort: None,
                parent_agent_id: None,
                delegation: None,
                thread_id: None,
                definition: AgentProfile::Unavailable,
                nickname: None,
                task: None,
            },
            started,
        ).await?;
        let mut sessions = children.lock().await;
        if let Some(log) = log {
            sessions.logs.insert(id.to_owned(), log);
        }
        sessions.active.insert(id.to_owned(), agent);
        Ok(())
    }

    /// Finish only the announced child, never infer completion from the parent's reply.
    async fn finish_child(&self, child: wire::ChildSession<'_>) -> Result<()> {
        use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
        let outcome = match child.state {
            Some("completed") => TurnOutcome::Completed { stop_reason: TurnCompletionReason::Normal },
            Some("failed") => TurnOutcome::uncertain_failure(),
            Some("cancelled") => TurnOutcome::Interrupted,
            _ => return Ok(()),
        };
        let Some(children) = self.children.get() else { return Ok(()) };
        let id = child.subagent_session_id;
        let Some(address) = children.lock().await.active.get(id).map(|agent| agent.address().clone())
        else {
            return Ok(());
        };
        let log = children.lock().await.logs.remove(id);
        let has_reply = self.message.lock().await.get(&address).is_some_and(|messages| {
            messages.iter().any(|message| {
                matches!(message.role, None | Some(AcpMessageRole::Response))
            })
        });
        if !has_reply && matches!(outcome, TurnOutcome::Completed { .. })
            && let Some(log) = log
            && let Some(answer) = wire::transcript::child_answer(log).await
        {
            // The log may still end at commentary seen before the last tool.
            let repeated = self.message.lock().await.get(&address).is_some_and(|messages| {
                messages.iter().any(|message| {
                    message.role == Some(AcpMessageRole::Commentary) && message.text == answer
                })
            });
            if !repeated {
                self.message_chunk(id, Some(AcpMessageRole::Response), None, &answer).await?;
            }
        }
        self.finish_messages(&address, outcome, None).await?;
        self.finish_tools(&address).await?;
        let Some(agent) = children.lock().await.active.remove(id) else { return Ok(()) };
        self.forget_tools(id).await;
        let now = now_ms();
        let result = TurnResult::new(outcome, now, None, Vec::new(), Vec::new(), None)
            .map_err(|source| provider_failure(ProviderFailureKind::Protocol).with_source(source))?;
        agent.collected(result, now).await
    }

    async fn apply_update(&self, session_id: &str, update: wire::SessionUpdate<'_>) -> Result<()> {
        use wire::SessionUpdate;
        match update {
            SessionUpdate::Spawned(child) => self.start_child(child.subagent_session_id).await?,
            SessionUpdate::ChildState(child) => self.finish_child(child).await?,
            SessionUpdate::ChildMetadata(child) => self.update_child(child).await?,
            SessionUpdate::AvailableCommands => self.publish_capabilities().await,
            SessionUpdate::Configuration(catalog) => {
                self.update_options(catalog.config_options).await
            }
            SessionUpdate::Message { thought, chunk } => {
                let text = chunk
                    .content
                    .and_then(|content| content.text)
                    .unwrap_or_default();
                self.message_chunk(
                    session_id,
                    thought.then_some(AcpMessageRole::Reasoning),
                    chunk.message_id.filter(|id| !id.is_empty()),
                    text,
                )
                .await?;
            }
            SessionUpdate::Tool(tool) => self.observe_tool(session_id, *tool).await?,
            SessionUpdate::Compaction(metadata) => {
                let thread_id = self.event_scope().await?.thread_id().clone();
                if let Some(mut compaction) =
                    metadata.and_then(|update| normalize_compaction(update, thread_id.as_str()))
                {
                    compaction.manual |= self.operation.read().await.is_some();
                    let mut compaction_map = self.compaction.lock().await;
                    if let Some(previous) = compaction_map.get(&compaction.id) {
                        compaction.manual |= previous.manual;
                        if compaction.result.summary_content.is_none() {
                            compaction.result.summary_content =
                                previous.result.summary_content.clone();
                        }
                    }
                    compaction_map.insert(compaction.id.clone(), compaction.clone());
                    drop(compaction_map);
                    self.emit(AdapterActivity::Thread {
                        thread_id: self.event_scope().await?.thread_id().clone(),
                        event: ThreadEvent::compaction_updated(compaction),
                    })
                    .await?;
                } else {
                    self.emit(AdapterActivity::Warning(ProviderWarning {
                        scope: WarningScope::Thread { thread_id },
                        kind: ProviderWarningKind::IncompleteCompactionMetadata,
                        severity: ProviderNoticeSeverity::Warning,
                        message: SanitizedMessage::new(
                            "Provider omitted usable compaction metadata",
                        )
                        .expect("static compaction warning is sanitized"),
                    }))
                    .await?;
                }
            }
            SessionUpdate::Summary(chunk) => {
                if let (Some(id), Some(text)) = (
                    chunk.compaction_id,
                    chunk.content.and_then(|content| content.text),
                ) {
                    let mut compaction_map = self.compaction.lock().await;
                    if let Some(compaction) = compaction_map.get_mut(id) {
                        compaction
                            .result
                            .summary_content
                            .get_or_insert_with(String::new)
                            .push_str(text);
                        let compaction = compaction.clone();
                        drop(compaction_map);
                        self.emit(AdapterActivity::Thread {
                            thread_id: self.event_scope().await?.thread_id().clone(),
                            event: ThreadEvent::compaction_updated(compaction),
                        })
                        .await?;
                    }
                }
            }
            SessionUpdate::Usage(window) => {
                let thread_id = self.event_scope().await?.thread_id().clone();
                if let Some(context) = window.used.zip(window.size).and_then(|(used, size)| {
                    forge_provider_api::context::ContextUsage::reported(used, size)
                }) {
                    self.output.lock().await.metrics.context_usage = Some(context.clone());
                    self.emit(AdapterActivity::Thread {
                        thread_id,
                        event: ThreadEvent::ContextUsage(context),
                    })
                    .await?;
                }
            }
            SessionUpdate::Ignored => {}
            SessionUpdate::Notice(notice) => self.notice(notice).await?,
            SessionUpdate::Unsupported(kind) => self.unsupported_update(&kind).await?,
        }
        Ok(())
    }

    async fn update_child(
        &self,
        child: wire::ChildMetadata,
    ) -> Result<()> {
        let Some(children) = self.children.get() else { return Ok(()) };
        let id = child.session_id.as_str();
        self.start_child(id).await?;
        if let Some(agent) = children.lock().await.active.get_mut(id) {
            agent.update_metadata(child.title, child.description).await?;
        }
        Ok(())
    }

    /// Notify the user without invoking a permission prompt for an elicitation.
    async fn reject_elicitation(&self) -> Result<()> {
        let Some(sink) = self.publication_sink().await else { return Ok(()) };
        sink.activity_writer()
            .send_wait(AdapterActivity::Warning(ProviderWarning {
                scope: WarningScope::Thread {
                    thread_id: sink.scope().thread_id().clone(),
                },
                kind: ProviderWarningKind::NativeNotice {
                    category: ProviderFailureKind::Rejected,
                },
                severity: ProviderNoticeSeverity::Error,
                message: SanitizedMessage::new(
                    "Antigravity requested user input. Forge does not support ACP elicitation.",
                )
                .expect("static elicitation diagnostic is sanitized"),
            }))
            .await?;
        Ok(())
    }

    /// Surface an agent notice as a nonfatal warning at its originating thread.
    async fn notice(&self, notice: wire::Notice<'_>) -> Result<()> {
        let title = notice.title.unwrap_or_default().trim();
        let description = notice.description.unwrap_or_default().trim();
        let text = match (title.is_empty(), description.is_empty()) {
            (false, false) => format!("{title}: {description}"),
            (false, true) => title.to_owned(),
            (true, false) => description.to_owned(),
            (true, true) => return Ok(()),
        };
        if !self.reported_notices.lock().await.insert(text.clone()) {
            return Ok(());
        }
        let thread_id = self.event_scope().await?.thread_id().clone();
        self.emit(AdapterActivity::Warning(ProviderWarning {
            scope: WarningScope::Thread { thread_id },
            kind: ProviderWarningKind::NativeNotice {
                category: forge_provider_api::ProviderFailureKind::Unknown,
            },
            severity: ProviderNoticeSeverity::Warning,
            message: SanitizedMessage::new(text).map_err(|source| {
                ProviderError::failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                    .with_source(source)
            })?,
        }))
        .await?;
        Ok(())
    }

    /// Warn once per binding about a v1 session update kind this adapter does not apply.
    async fn unsupported_update(&self, update_kind: &str) -> Result<()> {
        let update_kind = if update_kind.trim().is_empty() {
            "(missing sessionUpdate)"
        } else {
            update_kind
        };
        if !self
            .unsupported_updates
            .lock()
            .await
            .insert(update_kind.to_owned())
        {
            return Ok(());
        }
        let thread_id = self.event_scope().await?.thread_id().clone();
        self.emit(AdapterActivity::Warning(ProviderWarning {
            scope: WarningScope::Thread { thread_id },
            kind: ProviderWarningKind::UnsupportedNativeEvent,
            severity: ProviderNoticeSeverity::Warning,
            message: SanitizedMessage::new(format!(
                "ACP agent reported session update `{update_kind}`, which Forge does not apply"
            ))
            .map_err(|source| {
                ProviderError::failure(ProviderOperation::TurnStart, ProviderFailureKind::Protocol)
                    .with_source(source)
            })?,
        }))
        .await?;
        Ok(())
    }

    /// Merge one native tool patch and publish changes under the original item identity.
    async fn observe_tool(&self, session_id: &str, update: wire::Tool) -> Result<()> {
        let id = update.tool_call_id.as_str();
        if id.is_empty() {
            return Err(provider_failure(ProviderFailureKind::Protocol));
        }
        let key = (session_id.to_owned(), id.to_owned());
        let finished = self.finished_tool.lock().await.contains(&key);
        if self.active.read().await.is_none() && self.is_root(session_id).await {
            return if finished {
                Ok(())
            } else {
                Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionFault::new(
                        forge_provider_api::lifecycle::ExecutionFaultKind::CompletionUnconfirmed,
                    ),
                ))
            };
        }
        let Some(turn) = self.address(session_id).await else {
            return if finished {
                Ok(())
            } else {
                Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionFault::ownership_conflict(),
                ))
            };
        };

        // Root turn admission rotates the snapshots while terminal native identities survive.
        let mut tool_map = self.tool.lock().await;
        let invocation_started = !tool_map.contains_key(&key);
        if finished && invocation_started {
            return Ok(());
        }
        let snapshot = tool_map.entry(key.clone()).or_default();
        let wire_status = update.status.as_deref().or(snapshot.status.as_deref());
        if finished && wire_status != snapshot.status.as_deref() {
            let status_only_conflict = matches!(wire_status, Some("completed" | "failed"))
                && matches!(snapshot.status.as_deref(), Some("completed" | "failed"))
                && file_changes(&update).is_empty();
            drop(tool_map);
            if status_only_conflict {
                return self.mark_tool_outcome_unconfirmed(&key, &turn).await;
            }
            return Err(ProviderError::Execution(
                forge_provider_api::lifecycle::ExecutionFault::ownership_conflict(),
            ));
        }
        let starts_execution = wire_status.is_some_and(|status| status == "in_progress")
            && wire_status != snapshot.status.as_deref();
        let status = tool_status(wire_status)?;
        let patch = merge_tool_snapshot(snapshot, update)?;
        let completing = status != ToolStatus::Running && !finished;
        if !invocation_started
            && !patch.descriptor_changed
            && !patch.output_changed
            && !patch.changes_changed
            && !starts_execution
            && !completing
        {
            return Ok(());
        }
        let descriptor = (invocation_started || patch.descriptor_changed || completing)
            .then(|| normalize_descriptor(snapshot, &self.workspace));
        let mut output = if patch.output_changed || completing {
            tool_output(snapshot)?
        } else {
            None
        };
        let mut changes = if patch.changes_changed || completing {
            file_changes(snapshot)
        } else {
            ProviderChangeSet::default()
        };
        drop(tool_map);
        {
            let mut owners = self.tool_owner.lock().await;
            let owner = owners.entry(key.clone()).or_insert_with(|| turn.clone());
            if owner != &turn {
                return Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionFault::ownership_conflict(),
                ));
            }
        }
        // Only a first observation makes pending prose commentary; result updates carry no new work.
        if invocation_started {
            self.classify_messages(&turn, AcpMessageRole::Commentary)
                .await?;
        }
        let initial_kind = descriptor.as_ref().map(|(kind, _)| *kind);
        let (item_id, kind, admitted) = self.admit_tool(&key, initial_kind).await?;
        let mut descriptor = descriptor.map(|(_, descriptor)| descriptor);
        if admitted {
            let initial = if completing {
                descriptor.clone()
            } else {
                descriptor.take()
            }
            .expect("initial observation prepared a descriptor");
            let start = match kind {
                ToolKind::Command => ItemStart::CommandExecution(initial),
                ToolKind::FileChange => ItemStart::FileChange(initial),
                ToolKind::ToolCall => ItemStart::ToolCall(initial),
            };
            self.emit(item_activity(&turn, &item_id, ItemEvent::Started(start)))
                .await?;
        } else if patch.descriptor_changed {
            let updated = if completing {
                descriptor.clone()
            } else {
                descriptor.take()
            }
            .expect("descriptor patch prepared a descriptor");
            self.emit(item_activity(
                &turn,
                &item_id,
                ItemEvent::Tool {
                    event: ToolItemEvent::DescriptorUpdated(updated),
                },
            ))
            .await?;
        }

        // Only a positive running observation establishes timing.
        if starts_execution && self.started_tool.lock().await.insert(key.clone()) {
            self.emit(item_activity(
                &turn,
                &item_id,
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            ))
            .await?;
        }
        let root_tool = self.is_root(session_id).await;
        if root_tool && (starts_execution || matches!(status, ToolStatus::Succeeded | ToolStatus::Failed)) {
            self.output.lock().await.evidence.tool_called = true;
        }
        if patch.output_changed && patch.previous_output != output {
            let replacement = if completing {
                output.clone()
            } else {
                output.take()
            };
            self.emit(item_activity(
                &turn,
                &item_id,
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Replace(
                        replacement.unwrap_or_default(),
                    )),
                },
            ))
            .await?;
        }
        if root_tool && status == ToolStatus::Succeeded && !changes.is_empty() {
            self.output.lock().await.evidence.workspace_changed = true;
        }
        if patch.changes_changed && (patch.had_diff || !changes.is_empty()) {
            let replacement = if completing {
                changes.clone()
            } else {
                std::mem::take(&mut changes)
            };
            self.emit(item_activity(
                &turn,
                &item_id,
                ItemEvent::Tool {
                    event: ToolItemEvent::Changes(replacement),
                },
            ))
            .await?;
        }
        if completing && self.finished_tool.lock().await.insert(key.clone()) {
            let completion = ToolCompletion {
                outcome: self.tool_outcome(&key, status).await,
                descriptor,
                output,
                changes,
            };
            let completion = match kind {
                ToolKind::Command => ItemCompletion::CommandExecution(completion),
                ToolKind::FileChange => ItemCompletion::FileChange(completion),
                ToolKind::ToolCall => ItemCompletion::ToolCall(completion),
            };
            self.emit(item_activity(
                &turn,
                &item_id,
                ItemEvent::Completed(completion),
            ))
            .await?;
        }
        Ok(())
    }

    /// A denial ends only this tool, even if the native prompt closes without a tool update.
    async fn tool_outcome(&self, key: &(String, String), status: ToolStatus) -> ToolOutcome {
        if status != ToolStatus::Succeeded
            && let Some(reason) = self
                .admitted_tool
                .lock()
                .await
                .get_mut(key)
                .and_then(|item| item.denial.take())
        {
            return ToolOutcome::Denied { reason };
        }
        tool_outcome(status).expect("only terminal tools have an outcome")
    }

    /// Preserve the first admitted item category as native presentation metadata evolves.
    async fn mark_tool_outcome_unconfirmed(
        &self,
        key: &(String, String),
        turn: &TurnAddress,
    ) -> Result<()> {
        if self.tool_owner.lock().await.get(key) != Some(turn) {
            return Err(ProviderError::Execution(
                forge_provider_api::lifecycle::ExecutionFault::ownership_conflict(),
            ));
        }
        let item_id = {
            let mut tools = self.admitted_tool.lock().await;
            let tool = tools
                .get_mut(key)
                .ok_or_else(|| provider_failure(ProviderFailureKind::Protocol))?;
            if tool.denial.is_some() || tool.outcome_unconfirmed {
                return Ok(());
            }
            tool.outcome_unconfirmed = true;
            tool.item_id.clone()
        };
        tracing::warn!("Antigravity reported conflicting terminal tool outcomes");
        self.emit(item_activity(
            turn,
            &item_id,
            ItemEvent::Tool {
                event: ToolItemEvent::OutcomeUnconfirmed,
            },
        ))
        .await
    }

    async fn admit_tool(
        &self,
        key: &(String, String),
        initial_kind: Option<ToolKind>,
    ) -> Result<(ItemId, ToolKind, bool), ProviderError> {
        let mut items = self.admitted_tool.lock().await;
        if let Some(item) = items.get(key) {
            return Ok((item.item_id.clone(), item.kind, false));
        }
        let initial_kind =
            initial_kind.ok_or_else(|| provider_failure(ProviderFailureKind::Protocol))?;
        let item_id = ItemId::new(uuid::Uuid::new_v4().to_string()).map_err(|source| {
            provider_failure(ProviderFailureKind::Protocol).with_source(source)
        })?;
        items.insert(
            key.clone(),
            AcpToolItem {
                item_id: item_id.clone(),
                kind: initial_kind,
                denial: None,
                outcome_unconfirmed: false,
            },
        );
        Ok((item_id, initial_kind, true))
    }
}

fn tool_output(update: &wire::Tool) -> Result<Option<String>> {
    let text = wire::display_rows(&update.content)
        .filter_map(|block| match block {
            wire::Block::Content {
                content: Some(Some(body)),
                ..
            } if body.kind == "text" => body.text.as_ref().and_then(|text| text.as_deref()),
            _ => None,
        })
        .collect::<Vec<_>>();
    if !text.is_empty() {
        return Ok(Some(text.join("\n")));
    }
    let raw = &update.raw_output;
    if raw.is_null() {
        return Ok(None);
    };
    if let Some(text) = raw.as_str() {
        return Ok(Some(text.into()));
    }
    if let Ok(command) = wire::CommandOutput::deserialize(raw) {
        let text = command.combined_output;
        let exit = command
            .exit_code
            .map(|code| format!("\nExit code: {code}"))
            .unwrap_or_default();
        return Ok(Some(format!("{text}{exit}")));
    }
    serde_json::to_string_pretty(raw)
        .map(Some)
        .map_err(|source| {
            ProviderError::Execution(
                ExecutionFault::new(
                    forge_provider_api::lifecycle::ExecutionFaultKind::InvalidRequiredEvent,
                )
                .with_cause("Antigravity tool output could not be serialized", source),
            )
        })
}

fn file_changes(update: &wire::Tool) -> ProviderChangeSet {
    let deadline = std::time::Instant::now() + std::time::Duration::from_millis(250);
    let file: Vec<_> = wire::display_rows(&update.content)
        .filter_map(|content| {
            let wire::Block::Diff {
                path,
                new_text: Some(Some(after)),
                old_text: before,
                ..
            } = content
            else {
                return None;
            };
            let path = path.as_str();
            let after = after.as_str();
            let before = before.as_ref().and_then(|text| text.as_deref());
            if path.is_empty() {
                return None;
            }
            let kind = if before.is_none() {
                ProviderChangeKind::Add
            } else if update.kind.as_deref() == Some("delete") {
                ProviderChangeKind::Delete
            } else {
                ProviderChangeKind::Update
            };
            let diff = similar::TextDiff::configure()
                .deadline(deadline)
                .diff_lines(before.unwrap_or_default(), after)
                .unified_diff()
                .context_radius(3)
                .header(
                    if before.is_none() { "/dev/null" } else { path },
                    if kind == ProviderChangeKind::Delete {
                        "/dev/null"
                    } else {
                        path
                    },
                )
                .to_string();
            Some(ProviderFileChange {
                path: path.into(),
                move_path: None,
                kind,
                diff,
            })
        })
        .collect();
    ProviderChangeSet::from(file)
}

/// Normalize optional compaction evidence without exposing native error text.
fn normalize_compaction(update: wire::Compaction<'_>, thread_id: &str) -> Option<Compaction> {
    let id = update.compaction_id;
    if id.trim().is_empty() {
        return None;
    }
    let state = match update.status {
        "in_progress" | "started" | "running" => CompactionState::Running,
        "completed" => CompactionState::Completed,
        "failed" => CompactionState::Failed,
        "cancelled" => CompactionState::Unconfirmed,
        _ => return None,
    };
    let summary_content = update.summary.map(|contents| {
        contents
            .iter()
            .filter_map(|content| content.text)
            .collect::<String>()
    });
    let error = (state == CompactionState::Failed).then(|| {
        ProviderFailure::new(
            ProviderOperation::ThreadCompact,
            ProviderFailureKind::Unknown,
        )
        .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain)
    });
    let now = now_ms();
    Some(Compaction {
        id: id.into(),
        thread_id: thread_id.into(),
        state,
        manual: update.meta.and_then(|meta| meta.trigger) == Some("manual")
            || update.trigger == Some("manual"),
        started_at_ms: (state == CompactionState::Running).then_some(now),
        completed_at_ms: (state != CompactionState::Running).then_some(now),
        result: compaction::CompactionResult {
            context_tokens_before: None,
            context_tokens_after: None,
            model: None,
            before_context: None,
            custom_instructions: None,
            summary_content,
            error,
            pre_compaction_tokens: None,
            post_compaction_tokens: None,
            tokens_removed: None,
            pre_compaction_messages_length: None,
            messages_removed: None,
            compaction_tokens_used: None,
            context_window: None,
            conversation_tokens: None,
            system_tokens: None,
            tool_definitions_tokens: None,
            provider_explanation: None,
        },
    })
}

#[async_trait]
impl AcpHandler for AcpSessionState {
    async fn notification(
        &self,
        method: &str,
        parameter: &Value,
    ) -> Result<(), AcpConnectionError> {
        if method != "session/update" {
            return Ok(());
        }
        let observation: Result<()> = async {
            let wire::Notification { session_id, kind } =
                wire::Notification::deserialize(parameter).map_err(|source| {
                    ProviderError::Execution(
                        ExecutionFault::new(
                            forge_provider_api::lifecycle::ExecutionFaultKind::InvalidRequiredEvent,
                        )
                        .with_cause("Antigravity session update could not be decoded", source),
                    )
                })?;
            if self.admit_update(&session_id, &kind).await? {
                let stage = match &kind {
                    wire::UpdateKind::ToolCall => "Antigravity tool call payload",
                    wire::UpdateKind::ToolCallUpdate => "Antigravity tool call update payload",
                    wire::UpdateKind::SubagentSpawned => "Antigravity subagent spawn payload",
                    wire::UpdateKind::SubagentStateUpdate => "Antigravity subagent state payload",
                    wire::UpdateKind::SubagentUpdate => "Antigravity subagent metadata payload",
                    wire::UpdateKind::SessionRewound => "Antigravity session rewind",
                    wire::UpdateKind::AgentMessageChunk => "Antigravity agent message chunk",
                    wire::UpdateKind::AgentThoughtChunk => "Antigravity agent thought chunk",
                    wire::UpdateKind::UsageUpdate => "Antigravity usage report",
                    wire::UpdateKind::AvailableCommandsUpdate => "Antigravity available commands",
                    wire::UpdateKind::ConfigOptionUpdate => "Antigravity config option update",
                    wire::UpdateKind::CurrentModeUpdate => "Antigravity session mode change",
                    wire::UpdateKind::CompactionUpdate => "Antigravity compaction update",
                    wire::UpdateKind::CompactionSummaryChunk => "Antigravity compaction summary",
                    wire::UpdateKind::Plan => "Antigravity plan update",
                    wire::UpdateKind::SessionInfoUpdate => "Antigravity session metadata",
                    wire::UpdateKind::UserMessageChunk => "Antigravity user message chunk",
                    wire::UpdateKind::Notice => "Antigravity notice",
                    wire::UpdateKind::Other(_) => "Antigravity extension update",
                };
                let update = kind.decode(parameter).map_err(|source| {
                    ProviderError::Execution(
                        ExecutionFault::new(
                            forge_provider_api::lifecycle::ExecutionFaultKind::InvalidRequiredEvent,
                        )
                        .with_cause(stage, source),
                    )
                })?;
                self.apply_update(&session_id, update).await?;
            }
            Ok(())
        }
        .await;
        match observation {
            Ok(()) => Ok(()),
            Err(error) => {
                let observation = ExecutionFault::InvalidRequiredEvent
                    .at_provider_stage("Antigravity session/update callback", &error);
                let cause = error;
                self.invalidate_binding(cause.clone()).await;
                if let Some(sink) = self.publication_sink().await {
                    sink.fail(events::EventDeliveryError::Execution(observation));
                }
                Err(AcpConnectionError::Callback(Box::new(cause)))
            }
        }
    }
    async fn request(
        &self,
        request: wire::ClientRequest,
    ) -> Result<wire::ClientReply, AcpConnectionError> {
        let response = match request {
            wire::ClientRequest::Permission(request) => {
                self.authorize(*request).await.map(wire::ClientReply::Permission)
            }
            wire::ClientRequest::MalformedPermission => {
                Ok(wire::ClientReply::Permission(permission_reply(None)))
            }
            wire::ClientRequest::Elicitation => self
                .reject_elicitation()
                .await
                .map(|()| wire::ClientReply::UnsupportedElicitation),
            wire::ClientRequest::Unsupported => Err(ProviderError::failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Protocol,
            )),
        };
        match response {
            Ok(response) => Ok(response),
            Err(error) => {
                self.invalidate_binding(error.clone()).await;
                Err(AcpConnectionError::Callback(Box::new(error)))
            }
        }
    }
}

#[async_trait]
impl crate::input::PromptObservation for AcpSessionState {
    fn published(&self) {
        self.prompt_delivery.send_if_modified(|delivery| {
            let first = *delivery == PromptDelivery::Unpublished;
            if first {
                *delivery = PromptDelivery::Published;
            }
            first
        });
    }

    async fn observed(&self) {
        let mut delivery = self.prompt_delivery.subscribe();
        // The state owns the sender, so the wait ends only on an observation.
        let _ = delivery
            .wait_for(|delivery| *delivery == PromptDelivery::Observed)
            .await;
    }
}

impl AcpSessionState {
    /// Install the binding publisher independently of any foreground invocation.
    pub(super) async fn install_capabilities(
        &self,
        session_id: &str,
        sink: ProviderEventSink,
        manifest: forge_provider_api::capability::CapabilityManifest,
    ) {
        *self.capabilities.write().await = Some((session_id.to_owned(), sink, manifest));
    }

    /// Get support already published on this binding's ordered stream.
    pub(super) async fn effective_capabilities(
        &self,
    ) -> Option<forge_provider_api::capability::CapabilityManifest> {
        self.capabilities
            .read()
            .await
            .as_ref()
            .map(|(_, _, manifest)| manifest.clone())
    }

    /// Publish support changes at the same boundary that replaces the native catalog.
    async fn publish_capabilities(&self) {
        if !self.is_admitting() {
            return;
        }
        let catalog = self.catalog.read().await;
        let effort = super::conversation::supports_effort(&catalog);
        drop(catalog);
        let publication = {
            let mut capabilities = self.capabilities.write().await;
            if !self.is_admitting() {
                return;
            }
            let Some((_, sink, manifest)) = capabilities.as_mut() else {
                return;
            };
            let Some(capability) = manifest.capability.iter_mut().find(|capability| {
                capability.id == forge_provider_api::capability::CapabilityId::EffortSelection
            }) else {
                return;
            };
            let support = if effort {
                forge_provider_api::capability::Support::Supported
            } else {
                forge_provider_api::capability::Support::Unsupported
            };
            if capability.support == support {
                return;
            }
            capability.support = support;
            manifest.effective_revision = manifest.effective_revision.saturating_add(1);
            (sink.clone(), manifest.clone())
        };
        let (sink, capabilities) = publication;
        if !self.is_admitting() {
            return;
        }
        let event = capabilities;
        let delivery = tokio::select! {
            biased;
            _ = self.admission_revocation.cancelled() => return,
            delivery = sink.capabilities_changed(event) => delivery,
        };
        if let Err(error) = delivery {
            sink.fail(error.clone());
            self.invalidate_binding(error.into()).await;
        }
    }

    /// Retain native and host server names for permission routing throughout this binding.
    pub(super) fn set_mcp_server_names(&self, names: Vec<String>) -> Result<()> {
        self.mcp_server_names.set(names).map_err(|_| {
            ProviderError::failure(
                ProviderOperation::ThreadOpen,
                ProviderFailureKind::Initialization,
            )
        })
    }

    /// Get the current model and mode configuration.
    pub(super) async fn catalog(&self) -> crate::events::Catalog {
        self.catalog.read().await.clone()
    }

    /// Install the opening session catalog.
    pub(super) async fn update_catalog(&self, catalog: crate::events::Catalog) {
        *self.catalog.write().await = catalog;
        self.publish_capabilities().await;
    }

    /// Replace only live controls, retaining the original model family snapshot.
    pub(super) async fn update_options(&self, options: Vec<crate::events::ConfigOption>) {
        self.catalog.write().await.config_options = options;
        self.publish_capabilities().await;
    }

    pub async fn take_completion(&self) -> forge_provider_api::completion::ProviderCompletion {
        std::mem::take(&mut *self.output.lock().await)
    }
}

/// Merge present tool fields and distinguish replaced output from omitted result fields.
fn merge_tool_snapshot(snapshot: &mut wire::Tool, update: wire::Tool) -> Result<AcpToolPatch> {
    let changed = |next: &Value, previous: &Value| !next.is_null() && next != previous;
    let content_changed = update.content.is_some() && update.content != snapshot.content;
    let output_changed = content_changed || changed(&update.raw_output, &snapshot.raw_output);
    let kind_changed = update.kind.is_some() && update.kind != snapshot.kind;
    let changes_changed = content_changed || kind_changed;
    let patch = AcpToolPatch {
        descriptor_changed: kind_changed
            || update.title.is_some() && update.title != snapshot.title
            || update.name.is_some() && update.name != snapshot.name
            || update.locations.is_some() && update.locations != snapshot.locations
            || changed(&update.raw_input, &snapshot.raw_input),
        output_changed,
        previous_output: if output_changed {
            tool_output(snapshot)?
        } else {
            None
        },
        changes_changed,
        had_diff: changes_changed
            && wire::display_rows(&snapshot.content)
                .any(|block| matches!(block, wire::Block::Diff { .. })),
    };
    snapshot.merge(update);
    Ok(patch)
}

/// Interpret a missing ACP status as pending and reject an unknown explicit status.
fn tool_status(status: Option<&str>) -> Result<ToolStatus, ProviderError> {
    match status {
        None => Ok(ToolStatus::Running),
        Some("pending" | "in_progress") => Ok(ToolStatus::Running),
        Some("completed") => Ok(ToolStatus::Succeeded),
        Some("failed") => Ok(ToolStatus::Failed),
        Some("denied") => Ok(ToolStatus::Denied),
        Some("cancelled") => Ok(ToolStatus::Cancelled),
        Some("interrupted") => Ok(ToolStatus::Interrupted),
        _ => Err(provider_failure(ProviderFailureKind::Protocol)),
    }
}

/// Translate terminal ACP statuses into sanitized provider outcomes.
fn tool_outcome(status: ToolStatus) -> Option<ToolOutcome> {
    match status {
        ToolStatus::Running => None,
        ToolStatus::Succeeded => Some(ToolOutcome::Succeeded),
        ToolStatus::Failed => Some(ToolOutcome::Failed {
            diagnostic: ToolDiagnostic {
                kind: ProviderFailureKind::Unknown,
                message: diagnostic::SanitizedMessage::new("Provider tool execution failed")
                    .expect("static diagnostic is valid"),
            },
        }),
        ToolStatus::Denied => Some(ToolOutcome::Denied {
            reason: diagnostic::SanitizedMessage::new("Tool execution was denied by the provider")
                .expect("static denial is nonempty"),
        }),
        ToolStatus::Cancelled => Some(ToolOutcome::Cancelled),
        ToolStatus::Interrupted => Some(ToolOutcome::Interrupted),
        ToolStatus::Unknown => Some(ToolOutcome::Unknown),
    }
}

/// Preserve prose classification independently from reasoning streams.
fn message_classification(role: Option<AcpMessageRole>) -> MessageClassification {
    match role {
        Some(AcpMessageRole::Commentary) => {
            MessageClassification::Known(AgentMessageRole::Commentary)
        }
        Some(AcpMessageRole::Response) => MessageClassification::Known(AgentMessageRole::Response),
        Some(AcpMessageRole::Reasoning) | None => MessageClassification::Unclassified,
    }
}

/// Attribute one typed item event to its retained original turn.
fn item_activity(turn: &TurnAddress, item_id: &ItemId, event: ItemEvent) -> AdapterActivity {
    AdapterActivity::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    }
}
