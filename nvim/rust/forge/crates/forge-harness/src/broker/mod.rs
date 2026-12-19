use crate::exchange::ExchangeObservation as _;
use crate::provider::ScopeOwner;
mod continuation_policy;
mod observed_agents;
use crate::provider::session_execution::{InputPresentation, OwnerObservation};
use crate::provider::{HostEvent, PermissionApprovalEvent};
use forge_provider_api::ProviderEvent;
mod clarification;
mod rollback_effect;
pub(crate) use rollback_effect::RollbackEffectResult;
mod acceptance;
pub(crate) use acceptance::{PlanExecutionPreparation, ValidatedPlanExecution};

mod checkpoint_settlement;
mod reported_edits;
pub(crate) use checkpoint_settlement::FinalCheckpointCommit;
pub(crate) mod compaction;
mod configuration;
pub(crate) use compaction::{CompactionEvidenceError, CompactionProvenance, CompactionResult};
pub(crate) use configuration::InheritedModelCatalog;
pub(crate) use configuration::{
    ConfigurationCandidate, ConfigurationCatalogResult, ConfigurationEffect,
    ConfigurationPreparation, ConfigurationReconcileJob, ConfigurationReconcileResult,
    PendingConfigurationRetry, PolicyBaseline,
};
mod execution;
mod execution_progress;
mod plan_execution;
pub(crate) use execution::{
    ActiveExchange, CommittedPlanSubmission, ForegroundAdmission, ForegroundFinalization,
    PlanQuestionResult, PlanSubmissionResult,
};
pub(crate) use execution::{
    DispatchStage, ForegroundFailureContext, ForegroundTransaction, OwnedForegroundTransaction,
    TurnTransaction,
};
pub(crate) use interaction::{AppliedQuestionEffect, StagedHostCompletion};
pub(crate) use plan_execution::{
    CommittedExecutionControl, ExecutionControlEvidence, ExecutionControlReport,
    ExecutionControlStage,
};
mod fork;
mod interaction;
mod live_goal_effect;
mod live_host_effect;
mod prior_finalization;
pub(crate) mod session_message;
pub(crate) use prior_finalization::PriorFinalizationAction;
mod ingest;
pub mod publication;
mod todos;
use publication::{SessionUpdate, TimelineUpdate};
mod check_admission;
mod check_completion;
mod owned_check_completion;
pub(crate) use owned_check_completion::{
    OwnedCheckCompletion, OwnedCheckProgress, OwnedCheckResult,
};
mod agent_catalog;
mod new_session;
pub(crate) mod observation;
mod owner_control;
pub(crate) use checkpoint_settlement::FinalCheckpointResult;
pub(crate) use owner_control::{ExchangeControlSelection, ExchangeControlView};
pub(crate) use prior_finalization::PriorFinalization;
pub(crate) mod plan_entry;
mod project_checks;
use check_admission::AutomaticCheckAction;
mod host_settlement;
pub(crate) use observation::BrokerObserver;

pub(crate) use fork::ForkTarget;
pub use new_session::prepare_new_session;
pub(crate) use new_session::{NewSessionModel, prepare_new_session_with_model};

use self::agent_catalog::agent_summaries;
pub use self::agent_catalog::{AgentSummary, AgentSummaryState};
pub use self::plan_execution::ExecutionControlReply;
use crate::agent::{Agent, AgentRegistry};
use crate::buffer::session::SessionPresentation;
use crate::checkpoint::{GitCheckpoint, checkpoint_diff, checkpoint_diff_for_paths};
use crate::error::{Context, Result};
use crate::exchange::{ActiveWait, Exchange, ExchangeNode, ExchangeState, ProviderChangeIndex};
use crate::goal::{ContinuationDecision, GoalRecord, GoalState};
use crate::permissions::store::PermissionStore;
use crate::plan::state_machine::{PlanEvent, PlanStateMachine};
use crate::plan::{
    ArtifactSummary, PlanElicitation, PlanExecutionLifecycleEvent, PlanExecutionPromptKind,
    PlanExecutionRecord, PlanExecutionState, PlanFileStore, PlanLifecycleKind, PlanLifecycleRecord,
    PlanPrompt, PlanQuestionAnswer, PlanQuestionResponse, PlanQuestionSet, PlanQuestionWithdrawal,
    PlanRecord, PlanReview, PlanState,
};
use crate::protocol::RuntimeMethod;
use crate::provider::approval::PermissionCoordinator;
use crate::provider::{
    HarnessEvent, HarnessEventSink, PromptMode, Provider, ProviderCapability,
    ProviderCatalogRequest, ProviderCompletion, ProviderError, ProviderId, ProviderInput,
    ProviderLaunch, ProviderRequest,
};
use crate::session::{
    ApprovalMode, ContextUsage, HarnessPreference, HarnessSession, ModelSetting, PlanExecutor,
    SessionStore,
};
use crate::storage::SqliteStore;
use crate::task::command::{ExecuteSelection, SessionCommand};
use crate::timeline::stream::TimelinePatch;
use crate::timeline::{
    SessionEventKind, SessionEventRecord, TimelineEntry, TimelineProjection, TimelineProjector,
};
use crate::workspace::WorkspaceKind;
use forge_protocol::message::{Request, Response, SessionEvent};
use forge_trace::TraceStore;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::{
    Arc, RwLock,
    atomic::{AtomicBool, AtomicU64, Ordering},
};
use std::time::{SystemTime, UNIX_EPOCH};
use uuid::Uuid;

/// Render an error followed by its causal chain for diagnostics.
pub(crate) fn display_error_chain(error: &(dyn std::error::Error + 'static)) -> String {
    crate::HarnessError::render_diagnostic(error).0
}

/// Defines wall-clock access consumed by durable timelines.
pub trait Clock: Send + Sync {
    /// Resolve the current Unix time in milliseconds.
    fn now_ms(&self) -> i64;
}

/// Provides system wall-clock time for the production broker.
pub struct SystemClock;

impl Clock for SystemClock {
    fn now_ms(&self) -> i64 {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis() as i64
    }
}

/// Represents initialization state supplied by the Neovim client.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InitializeRequest {
    /// Selects a tool-free Background conversation when enabled.
    #[serde(default)]
    pub background: bool,
    #[serde(default)]
    /// Locates the Forge configuration directory independently of the workspace.
    pub config_dir: Option<String>,
    pub data_root: String,
    #[serde(default)]
    pub permission_file: Option<String>,
    pub workspace: String,
    pub client_id: String,
    #[serde(alias = "backend")]
    pub provider: ProviderLaunch,
    #[serde(default)]
    /// Supplies launch descriptors for root sessions.
    #[serde(alias = "backend_launch_by_provider")]
    pub provider_launch_by_provider: HashMap<ProviderId, ProviderLaunch>,
    #[serde(default = "default_model")]
    pub model: String,
    #[serde(default = "default_effort")]
    pub effort: String,
    pub session_id: Option<String>,
    #[serde(default)]
    pub new_session_name: Option<String>,
    #[serde(default = "default_goal_max_turns")]
    pub goal_max_turns: u32,
}

/// Owns the complete client-visible state until it is published.
#[derive(Debug, Serialize)]
pub struct BrokerSnapshot {
    /// Latest activity committed by the session owner, independent of request callbacks.
    pub activity: crate::exchange::ActivitySnapshot,
    pub(crate) questions: crate::question::QuestionSnapshot,
    pub ask_model: crate::settings::AskModel,
    /// Saved access choices before provider capability limits are applied.
    pub access_preference: crate::session::AccessPolicy,
    /// Confirmed access label computed by the authoritative filesystem policy.
    pub access_abbreviation: String,
    pub subagent_tools: bool,
    pub lsp_tools: bool,
    pub session_tools: bool,
    pub status_thoughts: bool,
    /// Explicit visibility of the exchange token-usage section, enabled when absent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_token_usage: Option<bool>,
    /// Explicit visibility of the exchange context-growth section, disabled when absent.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub show_context_growth: Option<bool>,
    /// Effective visibility of top-level transcript gutter guides.
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
    pub check_editing: bool,
    /// Indicates whether reported tui-test commands are automatically approved.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub tui_test: bool,
    pub runtime_epoch: String,
    pub snapshot_revision: u64,
    pub checks_running: bool,
    pub check_timing: crate::checks::CheckTiming,
    /// Effective completion-check enablement, independent of manual and plan checks.
    pub automatic_checks: bool,
    pub checks_deferred: bool,
    pub active_check_run: Option<String>,
    pub session: HarnessSession,
    pub capability: ProviderCapability,
    pub no_checkpoint: bool,
    pub restore_recovery: Option<InterruptedRestore>,
    pub active_plan: Option<PlanRecord>,
    pub active_elicitation: Option<ActiveElicitation>,
    pub artifact: Vec<ArtifactSummary>,
    #[serde(skip)]
    pub timeline: Vec<TimelineEntry>,
    #[serde(skip)]
    pub(crate) retired_task_notices: Vec<String>,
    pub timeline_revision: u64,
    pub status: crate::session::state_machine::SessionPhase,
    pub active_wait: Option<ActiveWait>,
    /// Advertise on-demand composer recall for this history backend.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub prompt_recall: bool,
    pub agent: AgentSnapshot,
    pub approval: Vec<crate::provider::ApprovalRequestPresentation>,
    pub observed_agents: Vec<crate::agent::ObservedAgent>,
}

impl BrokerSnapshot {
    /// Borrow the root conversation exchanges from the one retained timeline.
    pub fn root_exchanges(&self) -> impl DoubleEndedIterator<Item = &Exchange> {
        self.timeline.iter().filter_map(|entry| match entry {
            TimelineEntry::Exchange { exchange, .. } => Some(exchange.as_ref()),
            _ => None,
        })
    }
}

/// Retains reusable child identities and their durable timelines inside one root.
#[derive(Debug, Serialize)]
pub struct AgentSnapshot {
    pub observed: Vec<ObservedTimeline>,
    /// Snapshot revision of the read that produced this list.
    ///
    /// The editor receives agent lists both in `agent_updated` events and in whole session
    /// snapshots, and a list read earlier can arrive after a later one. The editor keeps the list
    /// with the highest revision, so a stale list cannot show a settled child as running again.
    /// Revisions restart with each host run, which `runtime_epoch` names.
    pub revision: u64,
    pub runtime_epoch: String,
    pub run: Vec<Agent>,
    pub summary: std::collections::HashMap<String, AgentSummary>,
}

/// A picker destination without an assignment, prompt or managed execution identity.
#[derive(Clone, Debug, Serialize)]
pub struct ObservedTimeline {
    pub(crate) id: String,
    pub(crate) parent_exchange: String,
    pub(crate) nickname: String,
    pub(crate) state: &'static str,
    pub(crate) created_at_ms: i64,
}

impl From<&crate::agent::ObservedAgent> for ObservedTimeline {
    fn from(agent: &crate::agent::ObservedAgent) -> Self {
        Self {
            id: agent.history_key(),
            parent_exchange: agent.parent_scope().exchange_id.as_str().to_owned(),
            nickname: agent.label().to_owned(),
            state: if agent.availability() == crate::agent::ObservedAgentAvailability::Unavailable
                && !matches!(agent.state(), crate::agent::ObservedAgentState::Finished(_))
            {
                "incomplete"
            } else {
                crate::buffer::projection::observed_state_label(agent.state())
            },
            created_at_ms: agent.created_at_ms(),
        }
    }
}

/// Identify the saved session and the viewport that will display its preview.
#[derive(Deserialize, Serialize)]
pub struct SessionPreviewRequest {
    pub session_id: String,
    #[serde(default)]
    pub width: forge_buffer::width::WidthProfile,
}

/// Carry the same structured transcript snapshot as an opened timeline.
#[derive(Debug, Serialize, Deserialize)]
pub struct SessionPreview {
    #[serde(flatten)]
    pub transcript: forge_buffer::patch::BufferSnapshot,
    pub show_transcript_guides: bool,
    pub show_exchange_timestamps: bool,
    pub show_sticky_prompt: bool,
}

impl forge_protocol::RpcRequest for SessionPreviewRequest {
    const METHOD: &'static str = "session.preview";
    type Response = SessionPreview;
}

impl SessionPreviewRequest {
    /// Preview a saved session at the default editor width.
    pub fn new(id: &str) -> Self {
        Self {
            session_id: id.to_owned(),
            width: Default::default(),
        }
    }

    /// Read a saved timeline without opening a session controller or acquiring its lease.
    pub(crate) fn read(&self, data_root: &Path) -> Result<SessionPreview> {
        let session_id = self.session_id.as_str();
        let store = crate::storage::HistoryReader::current(data_root)?;
        let (workspace, provider) =
            SessionNotFound::require(store.indexed_preview_scope(session_id)?, session_id)?;
        let settings = crate::settings::SettingsStore::read_only(data_root)?
            .get(&workspace, session_id, &provider)?;
        let entries = store
            .indexed_session_preview_with_usage(
                session_id,
                &self.width,
                settings.desired.heading_display(),
            )?
            .entries;
        let transcript = crate::buffer::session::preview_snapshot(session_id, entries)?;
        Ok(SessionPreview {
            transcript,
            show_transcript_guides: settings.desired.show_transcript_guides.unwrap_or(true),
            show_exchange_timestamps: settings.desired.show_exchange_timestamps.unwrap_or(true),
            show_sticky_prompt: settings.desired.show_sticky_prompt.unwrap_or(true),
        })
    }
}

/// Represents the durable owner and question state presented by the Harness question UI.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ElicitationOwner {
    Plan,
    Interaction,
    #[serde(alias = "plan_acceptance")]
    PlanReview,
}

/// Represents the durable owner and question state presented by the Harness question UI.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ActiveElicitation {
    pub owner: ElicitationOwner,
    pub plan_id: Option<String>,
    pub exchange_id: Option<String>,
    pub elicitation: PlanElicitation,
}

/// Preserve update ordering after durable state has been applied.
pub(crate) struct PendingLivePublication {
    /// Notification emitted before the timeline patch.
    pub(crate) update: SessionUpdate,
    /// Timeline patch captured after applying the event.
    pub(crate) timeline: TimelinePatch,
}

enum TaskStartAcceptance {
    Replay,
    Recorded(Box<crate::timeline::SessionEventRecord>),
}

/// Separate durable provider event application from ordered publication.
pub(crate) enum AppliedProviderEvent {
    /// State application produced no publication.
    None,
    /// Publish one session update.
    Update(SessionUpdate),
    /// Publish an update followed by its timeline patch.
    Live(PendingLivePublication),
    /// Publish a timeline patch.
    Timeline(TimelinePatch),
    /// Publish multiple already-applied effects in their original order.
    Effects(Vec<AppliedProviderEvent>),
}

/// Own ordered presentation delivery independently of mutable broker state.
pub(crate) struct PendingProviderDelivery {
    edits: Option<reported_edits::EditPublication>,
    sink: Option<publication::SessionUpdateSink>,
    updates: Vec<SessionUpdate>,
    events: Vec<SessionEvent>,
}

impl PendingProviderDelivery {
    /// Deliver queued updates in order and collect events for non-streaming callers.
    pub(crate) async fn deliver(mut self) -> Result<Vec<SessionEvent>> {
        if let Some(publication) = self.edits.take()
            && let Some(patch) = publication.project().await?
            && !patch.is_empty()
        {
            let update = SessionUpdate::DocumentChanged { patch };
            if self.sink.is_none() {
                self.events.push(publication::encode_session_event(
                    &publication.session_id,
                    &update,
                )?);
            }
            self.updates.push(update);
        }
        if let Some(sink) = self.sink {
            for update in self.updates {
                sink.send_wait(update).await?;
            }
        }
        Ok(self.events)
    }

    /// Transfer committed update facts to the session owner instead of a separate forwarder.
    /// Buffered fallback events are derived from these updates and must not be sent a second time.
    pub(crate) fn into_updates(self) -> Vec<SessionUpdate> {
        self.updates
    }

    /// Wait until the external forwarder has consumed every update in this batch.
    pub(crate) async fn deliver_and_flush(self) -> Result<Vec<SessionEvent>> {
        let sink = self.sink.clone();
        let events = self.deliver().await?;
        if let Some(sink) = sink {
            sink.flush().await?;
        }
        Ok(events)
    }
}

pub(crate) struct ProviderSteering {
    pub(crate) active: crate::provider::ActiveSteering,
    pub(crate) deferred: std::collections::VecDeque<crate::provider::SteerCommand>,
    pub(crate) pending_deliveries: Arc<SteeringDeliveries>,
    pub(crate) refresh_readiness: bool,
}

impl ProviderSteering {
    /// Close the lane and answer every input the turn admitted but will never deliver.
    ///
    /// A turn that failed or was stopped starts no continuation, yet the owner may retain it
    /// until its provider restarts, and that restart waits for each input's delivery to settle.
    /// Dropping an input answers its delivery from the durable receipt, so the delivery returns
    /// an unsent message to the queue instead of waiting on the retained turn.
    pub(crate) fn release_undelivered(&mut self) {
        self.active.retire();
        self.deferred.clear();
        while self.active.try_receive().is_some() {}
    }
}

/// Track steering work until its result is applied or its unlaunched owner is dropped.
#[derive(Default)]
pub(crate) struct SteeringDeliveries {
    count: std::sync::atomic::AtomicUsize,
    changed: tokio::sync::Notify,
}

impl SteeringDeliveries {
    /// Retain one effect and its eventual owner-applied result.
    fn retain(self: &Arc<Self>) -> SteeringDeliveryGuard {
        self.count.fetch_add(1, Ordering::AcqRel);
        SteeringDeliveryGuard {
            owner: self.clone(),
            publication: None,
        }
    }

    /// Check whether every retained effect has been applied or abandoned.
    fn is_empty(&self) -> bool {
        self.count.load(Ordering::Acquire) == 0
    }
}

/// Release steering ownership on every result, task-failure, and unlaunched-effect path.
pub(crate) struct SteeringDeliveryGuard {
    owner: Arc<SteeringDeliveries>,
    publication: Option<Arc<tokio::sync::Notify>>,
}

impl Drop for SteeringDeliveryGuard {
    fn drop(&mut self) {
        if let Some(publication) = &self.publication {
            publication.notify_one();
        }
        self.owner.count.fetch_sub(1, Ordering::AcqRel);
        self.owner.changed.notify_one();
    }
}

/// Distinguish native completion from a deliberate required-question handoff.
pub(crate) enum ForegroundOutcome {
    NativeReady(Result<crate::provider::ProviderCompletion, crate::provider::ProviderError>),
    RequiredQuestion {
        ready: Result<crate::provider::ProviderCompletion, crate::provider::ProviderError>,
        completion: Box<crate::provider::ProviderCompletion>,
    },
}

/// Own native waiting resources independently of the broker mutex.
pub(crate) struct ForegroundWait<T: Send + 'static> {
    events: crate::provider::events::HarnessEventStream,
    task: tokio::task::JoinSet<Result<T>>,
    pending_submission:
        Option<std::pin::Pin<Box<dyn std::future::Future<Output = Result<T>> + Send>>>,
    result_pending: bool,
    cancellation: Arc<TurnCancellationSignal>,
    tool_admission: Arc<crate::provider::tool_admission::ToolAdmission>,

    stream_open: bool,
}

/// Describe one event returned by the independently owned native wait.
pub(crate) enum NativeForegroundSignal<T> {
    Cancelled,
    ProviderEvent(OwnerObservation),
    NativeReady(T),
}

#[derive(Clone, Copy)]
enum NativeWaitMode {
    Running,
    Collecting,
}

impl<T: Send + 'static> ForegroundWait<T> {
    /// Retain an owned provider future until the owner authorizes its submission.
    pub(crate) fn start(
        events: crate::provider::events::HarnessEventStream,
        submission: impl std::future::Future<Output = Result<T>> + Send + 'static,
        cancellation: Arc<TurnCancellationSignal>,
        tool_admission: Arc<crate::provider::tool_admission::ToolAdmission>,
    ) -> Self {
        Self {
            events,
            task: tokio::task::JoinSet::new(),
            pending_submission: Some(Box::pin(submission)),
            result_pending: false,
            cancellation,
            tool_admission,
            stream_open: true,
        }
    }

    /// Continue the same invocation without replacing its event stream or admission state.
    pub(crate) fn restart(
        &mut self,
        submission: impl std::future::Future<Output = Result<T>> + Send + 'static,
    ) -> Result<()> {
        crate::error::ensure!(
            self.task.is_empty() && self.pending_submission.is_none(),
            "previous provider attempt is still running or awaiting authorization"
        );
        self.pending_submission = Some(Box::pin(submission));
        self.result_pending = false;
        Ok(())
    }

    /// Retain observation of existing native work even after new submission authority is cancelled.
    pub(crate) fn restart_observation(
        &mut self,
        observation: impl std::future::Future<Output = Result<T>> + Send + 'static,
    ) -> Result<()> {
        crate::error::ensure!(
            self.task.is_empty() && self.pending_submission.is_none(),
            "previous provider attempt is still running or awaiting authorization"
        );
        // This future only observes an admitted invocation. Dropping it at the
        // submission gate would discard the checkout needed to commit cancellation.
        self.task.spawn(observation);
        self.result_pending = false;
        Ok(())
    }

    /// Launch only after the owner has applied this update's command transitions.
    pub(crate) fn authorize_submission(&mut self) {
        if let Some(submission) = self.pending_submission.take()
            && !self
                .cancellation
                .requested
                .load(std::sync::atomic::Ordering::Acquire)
        {
            self.task.spawn(submission);
        }
    }

    /// Report actual native work that must settle before synthesizing an undispatched cancellation.
    pub(crate) fn has_dispatched_task(&self) -> bool {
        !self.task.is_empty() || self.result_pending
    }

    /// Release the result-delivery obligation only when the broker processes the native result.
    pub(crate) fn acknowledge_result(&mut self) {
        self.result_pending = false;
    }

    /// Wait for native progress without retaining broker state or a presentation lock.
    pub(crate) async fn next(&mut self) -> Result<NativeForegroundSignal<T>> {
        self.next_in_mode(NativeWaitMode::Running).await
    }

    /// Drain an owner's interrupted attempt without repeating cancellation or timeout signals.
    pub(crate) async fn next_collected(&mut self) -> Result<NativeForegroundSignal<T>> {
        self.next_in_mode(NativeWaitMode::Collecting).await
    }

    async fn next_in_mode(&mut self, mode: NativeWaitMode) -> Result<NativeForegroundSignal<T>> {
        loop {
            tokio::select! {
                biased;
                () = self.cancellation.cancelled(), if matches!(mode, NativeWaitMode::Running) => return Ok(NativeForegroundSignal::Cancelled),
                event = self.events.recv(), if self.stream_open => match event {
                    Ok(Some(event)) => return Ok(NativeForegroundSignal::ProviderEvent(event)),
                    Ok(None) => self.stream_open = false,
                    Err(error) => return Err(error.into()),
                },
                result = self.task.join_next(), if !self.task.is_empty() => {
                    let result = result.context("provider task ended without an outcome")?.context("provider task failed")??;
                    self.result_pending = true;
                    return Ok(NativeForegroundSignal::NativeReady(result));
                }
            }
        }
    }
}

/// Preserve the owner's collection disposition independently of provider cancellation flags.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum ForegroundCollection {
    Cancel(crate::exchange::command::CancelledInputPolicy),
    Restart,
}

/// Describe a single owned foreground wait result for a short broker state step.
pub(crate) enum ForegroundSignal {
    /// Apply a live todo read under the foreground's serialized state lock.
    TodosRead,
    LiveHost(Box<crate::provider::LiveHostEffect>),
    CollectionStarted(ForegroundCollection),
    /// The command response timed out; native cleanup retains ownership.
    CollectionTimedOut,
    CollectionCompleted(
        ForegroundCollection,
        Option<forge_provider_api::CoveredInput>,
    ),
    /// The owner's native collection ended without proving the provider idle, so no
    /// `CollectionCompleted` follows and the owner restarts the provider.
    CollectionFailed,
    AdmissionWorkspaceCompleted(Box<execution::workspace::AdmissionWorkspaceResult>),
    AdmissionRequested,
    AdmissionPrepared,
    FinalizeEffectsRequested,
    PublicationDrained,
    QuestionCatalog(Result<configuration::ModelCatalogResult>),
    ProviderPrepared(Result<Arc<crate::provider::session_execution::SessionExecution>>),
    Native(NativeForegroundSignal<ProviderAttempt>),
    QuestionChanged,
    QuestionStopped(Box<Result<ProviderCompletion>>),
    Checkpoint(Result<crate::checkpoint::CheckpointRecord>),
    UserInput(crate::provider::SteerCommand),
    ExecutionControl(crate::plan::execution::ExecutionControl),
    ExecutionControlEvidence {
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        submission: bool,
        result: Box<Result<plan_execution::ExecutionControlEvidence>>,
    },
    ExecutionControlReport {
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        submission: bool,
        result: Box<Result<plan_execution::ExecutionControlReport>>,
    },
    PlanScan,
    PlanScanned(Box<plan_execution::ExecutionScanResult>),
    FinalCheckpoint(Result<checkpoint_settlement::FinalCheckpointResult>),
    PlanMutationCompleted(Result<execution::plan_effect::PlanMutationResult>),
    AutomaticCheckRefreshed(Box<Result<check_admission::AutomaticCheckRefreshResult>>),
    AutomaticCheckCompleted(Box<Result<check_admission::AutomaticCheckResult>>),
    SettlementReady {
        checkout: crate::provider::session_execution::SettlementCheckout,
        ready: Box<Result<crate::provider::session_execution::NativeReady, ProviderError>>,
    },
    SettlementCommitted(Result<(), crate::provider::session_execution::SettlementError>),
    SessionObservationsReady,
    PublicationFailed(std::io::Error),
    EffectFailed(crate::error::HarnessError),
    CleanupCompleted {
        original: crate::error::HarnessError,
        cleanup: Result<(), ProviderError>,
    },
    FailurePublicationCompleted(Result<Vec<SessionEvent>>),
    FailurePublicationNeedsForward {
        events: Vec<SessionEvent>,
    },
    FailureAdmissionEventsNeedForward {
        events: Vec<SessionEvent>,
    },
    FailureAdmissionEventsForwarded(Result<()>),
    AdmissionEventsNeedForward {
        events: Vec<SessionEvent>,
    },
    AdmissionEventsForwarded(Result<()>),
    CommandEventsNeedForward {
        events: Vec<SessionEvent>,
    },
    CommandEventsForwarded(Result<()>),
    AdmissionCleanupCompleted(execution::failure::AdmissionCleanupResult),
    AdmissionFailureCheckpointCompleted(Result<checkpoint_settlement::FinalCheckpointResult>),
    FailureCheckpointCompleted(Result<checkpoint_settlement::FinalCheckpointResult>),
    FailureBaselineCompleted(execution::failure::FailureBaselineResult),
    PlanSubmissionCompleted(Result<execution::plan_effect::PlanSubmissionResult>),
    PlanQuestionCompleted(Result<execution::plan_effect::PlanQuestionResult>),
    GoalProgressCompleted(Box<Result<execution::goal_effect::GoalProgressResult>>),
    ExecutionProgressCompleted(Box<Result<execution::goal_effect::ExecutionProgressResult>>),
    TaskCompacted(Box<Result<crate::provider::Compaction, crate::provider::ProviderError>>),
    CompactionCompleted(Box<compaction::CompactionResult>),
    FinalizeChecksRequested,
    FinalizeCheckContinuationRequested,
    FinalResponseNeedsForward {
        events: Vec<SessionEvent>,
    },
    FinalResponsePublished(Result<Vec<SessionEvent>>),
    ClarificationNeedsForward {
        events: Vec<SessionEvent>,
    },
    ClarificationPublished(Result<Vec<SessionEvent>>),
    CheckRepairNeedsForward {
        events: Vec<SessionEvent>,
    },
    CheckRepairPublished(Result<Vec<SessionEvent>>),
    PermissionNeedsForward {
        events: Vec<SessionEvent>,
    },
    PermissionPublished(Result<Vec<SessionEvent>>),
    CommandNeedsForward {
        events: Vec<SessionEvent>,
    },
    CommandPublished(Result<Vec<SessionEvent>>),
    AutoCompactionNeedsForward {
        events: Vec<SessionEvent>,
    },
    AutoCompactionPublished(Result<Vec<SessionEvent>>),
    ObservationPublicationDelivered(Result<Vec<SessionEvent>>),
    ObservationPublicationNeedsForward {
        events: Vec<SessionEvent>,
    },
    PublicationDelivered(Vec<SessionEvent>),
    PlanTerminalPublished(Result<Vec<SessionEvent>>),
    PlanTerminalNeedsForward {
        events: Vec<SessionEvent>,
        receipts: OwnedEffectReceipts,
    },
    PriorObservationReady(Result<()>),
    PriorInitialCompleted(Result<crate::checkpoint::CheckpointRecord>),
    PriorFinalCompleted(Result<checkpoint_settlement::FinalCheckpointResult>),
    UserDeliverySettled(Option<crate::provider::SteerCommand>, SteeringDeliveryGuard),
}

impl ForegroundSignal {
    /// Static diagnostic label; never includes command or provider payloads.
    pub(crate) fn diagnostic_name(&self) -> &'static str {
        match self {
            Self::LiveHost(..) => "LiveHost",
            Self::CollectionStarted(..) => "CollectionStarted",
            Self::CollectionTimedOut => "CollectionTimedOut",
            Self::CollectionCompleted(..) => "CollectionCompleted",
            Self::CollectionFailed => "CollectionFailed",
            Self::AdmissionWorkspaceCompleted(..) => "AdmissionWorkspaceCompleted",
            Self::AdmissionRequested => "AdmissionRequested",
            Self::AdmissionPrepared => "AdmissionPrepared",
            Self::FinalizeEffectsRequested => "FinalizeEffectsRequested",
            Self::PublicationDrained => "PublicationDrained",
            Self::QuestionCatalog(..) => "QuestionCatalog",
            Self::ProviderPrepared(..) => "ProviderPrepared",
            Self::Native(NativeForegroundSignal::Cancelled) => "NativeCancelled",
            Self::Native(NativeForegroundSignal::ProviderEvent(_)) => "NativeProviderEvent",
            Self::Native(NativeForegroundSignal::NativeReady(_)) => "NativeReady",
            Self::QuestionChanged => "QuestionChanged",
            Self::QuestionStopped(..) => "QuestionStopped",
            Self::Checkpoint(..) => "Checkpoint",
            Self::UserInput(..) => "UserInput",
            Self::ExecutionControl(..) => "ExecutionControl",
            Self::ExecutionControlEvidence { .. } => "ExecutionControlEvidence",
            Self::ExecutionControlReport { .. } => "ExecutionControlReport",
            Self::PlanScan => "PlanScan",
            Self::TodosRead => "TodosRead",
            Self::PlanScanned(..) => "PlanScanned",
            Self::FinalCheckpoint(..) => "FinalCheckpoint",
            Self::PlanMutationCompleted(..) => "PlanMutationCompleted",
            Self::AutomaticCheckRefreshed(..) => "AutomaticCheckRefreshed",
            Self::AutomaticCheckCompleted(..) => "AutomaticCheckCompleted",
            Self::SettlementReady { .. } => "SettlementReady",
            Self::SettlementCommitted(..) => "SettlementCommitted",
            Self::SessionObservationsReady => "SessionObservationsReady",
            Self::PublicationFailed(..) => "PublicationFailed",
            Self::EffectFailed(..) => "EffectFailed",
            Self::CleanupCompleted { .. } => "CleanupCompleted",
            Self::FailurePublicationCompleted(..) => "FailurePublicationCompleted",
            Self::FailurePublicationNeedsForward { .. } => "FailurePublicationNeedsForward",
            Self::FailureAdmissionEventsNeedForward { .. } => "FailureAdmissionEventsNeedForward",
            Self::FailureAdmissionEventsForwarded(..) => "FailureAdmissionEventsForwarded",
            Self::AdmissionEventsNeedForward { .. } => "AdmissionEventsNeedForward",
            Self::AdmissionEventsForwarded(..) => "AdmissionEventsForwarded",
            Self::CommandEventsNeedForward { .. } => "CommandEventsNeedForward",
            Self::CommandEventsForwarded(..) => "CommandEventsForwarded",
            Self::AdmissionCleanupCompleted(..) => "AdmissionCleanupCompleted",
            Self::AdmissionFailureCheckpointCompleted(..) => "AdmissionFailureCheckpointCompleted",
            Self::FailureCheckpointCompleted(..) => "FailureCheckpointCompleted",
            Self::FailureBaselineCompleted(..) => "FailureBaselineCompleted",
            Self::PlanSubmissionCompleted(..) => "PlanSubmissionCompleted",
            Self::PlanQuestionCompleted(..) => "PlanQuestionCompleted",
            Self::GoalProgressCompleted(..) => "GoalProgressCompleted",
            Self::ExecutionProgressCompleted(..) => "ExecutionProgressCompleted",
            Self::TaskCompacted(..) => "TaskCompacted",
            Self::CompactionCompleted(..) => "CompactionCompleted",
            Self::FinalizeChecksRequested => "FinalizeChecksRequested",
            Self::FinalizeCheckContinuationRequested => "FinalizeCheckContinuationRequested",
            Self::FinalResponseNeedsForward { .. } => "FinalResponseNeedsForward",
            Self::FinalResponsePublished(..) => "FinalResponsePublished",
            Self::ClarificationNeedsForward { .. } => "ClarificationNeedsForward",
            Self::ClarificationPublished(..) => "ClarificationPublished",
            Self::CheckRepairNeedsForward { .. } => "CheckRepairNeedsForward",
            Self::CheckRepairPublished(..) => "CheckRepairPublished",
            Self::PermissionNeedsForward { .. } => "PermissionNeedsForward",
            Self::PermissionPublished(..) => "PermissionPublished",
            Self::CommandNeedsForward { .. } => "CommandNeedsForward",
            Self::CommandPublished(..) => "CommandPublished",
            Self::AutoCompactionNeedsForward { .. } => "AutoCompactionNeedsForward",
            Self::AutoCompactionPublished(..) => "AutoCompactionPublished",
            Self::ObservationPublicationDelivered(..) => "ObservationPublicationDelivered",
            Self::ObservationPublicationNeedsForward { .. } => "ObservationPublicationNeedsForward",
            Self::PublicationDelivered(..) => "PublicationDelivered",
            Self::PlanTerminalPublished(..) => "PlanTerminalPublished",
            Self::PlanTerminalNeedsForward { .. } => "PlanTerminalNeedsForward",
            Self::PriorObservationReady(..) => "PriorObservationReady",
            Self::PriorInitialCompleted(..) => "PriorInitialCompleted",
            Self::PriorFinalCompleted(..) => "PriorFinalCompleted",
            Self::UserDeliverySettled(..) => "UserDeliverySettled",
        }
    }
}

/// Specify whether native settlement exists for the collected invocation.
#[derive(Clone, Copy)]
pub(crate) enum SettlementRequirement {
    /// A dispatched invocation must provide its native settlement ticket.
    Native,
    /// Positive receipt retirement proved collection completed before dispatch.
    CollectedUndispatched,
}

/// Describe the next service action after a short broker state transition.
pub(crate) enum ForegroundAction {
    Wait,
    CancelJobsAndEffect(ForegroundJob),
    WaitForPublicationDrain,
    Effect(ForegroundJob),
    Finish,
    FinishFailure(crate::error::HarnessError),
}

/// Retain effect receipts until a caller has forwarded their session events.
pub(crate) struct OwnedEffectReceipts {
    cell: Arc<crate::provider::session_execution::SettlementCell>,
    ids: Vec<crate::provider::session_execution::HostEffectId>,
}

impl OwnedEffectReceipts {
    /// Mark effects published only after their outbound delivery succeeds.
    pub(crate) fn acknowledge(self) -> Result<()> {
        for id in self.ids {
            self.cell.acknowledge_effect_publication(id)?;
        }
        Ok(())
    }
}

/// Classify work by its authority after the owner begins collection.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ForegroundEffectDisposition {
    /// Complete already-owned cleanup or settlement.
    Settlement,
    /// Retire reserved work through its normal completion signal.
    Retire,
    /// Reject work that would start or mutate an invocation.
    Invocation,
}

/// Own provider work that can run without retaining a broker guard.
pub(crate) enum ForegroundJob {
    AdmissionWorkspace(execution::workspace::AdmissionWorkspaceJob),
    ProviderPrepare(execution::admission::ProviderPrepareJob),
    QuestionCatalog(Box<InheritedModelCatalog>),
    Publication(PendingProviderDelivery),
    FailurePublication(PendingProviderDelivery),
    FailureAdmissionEvents(Vec<SessionEvent>),
    AdmissionEvents(Vec<SessionEvent>),
    CommandEvents(Vec<SessionEvent>),
    AdmissionCleanup(execution::failure::AdmissionCleanupJob),
    AdmissionFailureCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    FinalResponsePublication(
        PendingProviderDelivery,
        Option<Box<crate::buffer::linked_diff::Capture>>,
    ),
    ClarificationPublication(PendingProviderDelivery),
    CheckRepairPublication(PendingProviderDelivery),
    PermissionPublication(PendingProviderDelivery),
    CommandPublication(PendingProviderDelivery),
    AutoCompactionPublication(PendingProviderDelivery),
    ObservationPublication(PendingProviderDelivery),
    FailureCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    FailureBaseline(execution::failure::FailureBaselineJob),
    PlanSubmission(Box<execution::plan_effect::PlanSubmissionJob>),
    LivePlanSubmission(Box<execution::plan_effect::PlanSubmissionJob>),
    LivePlanMutation(Box<execution::plan_effect::PlanMutationJob>),
    PlanQuestion(Box<execution::plan_effect::PlanQuestionJob>),
    GoalProgress(Box<execution::goal_effect::GoalProgressJob>),
    ExecutionProgress(Box<execution::goal_effect::ExecutionProgressJob>),
    TaskCompaction(Box<execution::admission::TaskCompactionJob>),
    Compaction(Box<compaction::CompactionJob>),
    CleanupForeground {
        engine: Arc<crate::provider::session_execution::SessionExecution>,
        native: tokio::task::JoinSet<Result<ProviderAttempt>>,
        original: crate::error::HarnessError,
        scope: crate::provider::InvocationScope,
    },
    QuestionStop {
        provider: Arc<Provider>,
        engine: Arc<crate::provider::session_execution::SessionExecution>,
        scope: crate::provider::InvocationScope,
        fallback: Option<forge_provider_api::ProviderSessionId>,
        checkpoint: Option<String>,
        capability: ProviderCapability,
    },
    PlanTerminalPublication {
        delivery: PendingProviderDelivery,
        cell: Arc<crate::provider::session_execution::SettlementCell>,
        id: crate::provider::session_execution::HostEffectId,
    },
    PriorObservation(prior_finalization::PriorObservationJob),
    PriorInitial(prior_finalization::PriorInitialJob),
    PriorFinal(Box<prior_finalization::PriorFinalJob>),
    PlanScan(Box<plan_execution::ExecutionScanJob>),
    PlanMutation(Box<execution::plan_effect::PlanMutationJob>),
    ExecutionControl {
        job: Box<plan_execution::ExecutionControlJob>,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        submission: bool,
    },
    ExecutionControlReport {
        job: Box<plan_execution::ExecutionControlReportJob>,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        submission: bool,
    },
    AutomaticCheckRefresh(Box<check_admission::AutomaticCheckRefresh>),
    AutomaticCheckRun(Box<check_admission::AutomaticCheckRun>),
    FinalCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    SettlementRefresh {
        engine: Arc<crate::provider::session_execution::SessionExecution>,
        scope: crate::provider::InvocationScope,
        checkout: crate::provider::session_execution::SettlementCheckout,
    },
    SettlementCommit {
        cell: Arc<crate::provider::session_execution::SettlementCell>,
        requirement: SettlementRequirement,
        undispatched: Vec<crate::provider::SteerCommand>,
    },
    UserSteering {
        flight: SteeringDeliveryGuard,
        engine: Arc<crate::provider::session_execution::SessionExecution>,
        scope: crate::provider::InvocationScope,
        input: crate::provider::SteerCommand,
    },
}

impl ForegroundJob {
    /// Identify cleanup and settlement work that remains authorized after new invocation effects close.
    pub(crate) fn disposition(&self) -> ForegroundEffectDisposition {
        match self {
            Self::AdmissionCleanup(_)
            | Self::AdmissionFailureCheckpoint(_)
            | Self::FailureCheckpoint(_)
            | Self::FinalCheckpoint(_)
            | Self::FailureBaseline(_)
            | Self::CleanupForeground { .. }
            | Self::QuestionStop { .. }
            | Self::PriorObservation(_)
            | Self::PriorInitial(_)
            | Self::PriorFinal(_)
            | Self::SettlementRefresh { .. }
            | Self::SettlementCommit { .. }
            | Self::GoalProgress(_)
            | Self::ExecutionProgress(_)
            | Self::PlanSubmission(_)
            | Self::PlanQuestion(_)
            | Self::PlanMutation(_) => ForegroundEffectDisposition::Settlement,
            Self::AdmissionWorkspace(_)
            | Self::ProviderPrepare(_)
            | Self::QuestionCatalog(_)
            | Self::Publication(_)
            | Self::FailurePublication(_)
            | Self::FailureAdmissionEvents(_)
            | Self::AdmissionEvents(_)
            | Self::CommandEvents(_)
            | Self::FinalResponsePublication(..)
            | Self::ClarificationPublication(_)
            | Self::CheckRepairPublication(_)
            | Self::PermissionPublication(_)
            | Self::CommandPublication(_)
            | Self::AutoCompactionPublication(_)
            | Self::ObservationPublication(_)
            | Self::LivePlanMutation(_)
            | Self::LivePlanSubmission(_)
            | Self::TaskCompaction(_)
            | Self::PlanTerminalPublication { .. }
            | Self::PlanScan(_)
            | Self::ExecutionControl { .. }
            | Self::ExecutionControlReport { .. }
            | Self::UserSteering { .. } => ForegroundEffectDisposition::Invocation,
            Self::Compaction(_) | Self::AutomaticCheckRefresh(_) | Self::AutomaticCheckRun(_) => {
                ForegroundEffectDisposition::Retire
            }
        }
    }
    /// Acknowledge discarded work so the reducer cannot wait on a job that never starts.
    pub(crate) fn retire(self) -> ForegroundSignal {
        match self {
            Self::Compaction(job) => ForegroundSignal::CompactionCompleted(Box::new(job.cancel())),
            _ => ForegroundSignal::EffectFailed(TurnCancelled.into()),
        }
    }

    /// Identify presentation batches that must be delivered in session order.
    pub(crate) fn is_publication(&self) -> bool {
        matches!(
            self,
            Self::Publication(_)
                | Self::ObservationPublication(_)
                | Self::FailurePublication(_)
                | Self::FailureAdmissionEvents(_)
                | Self::AdmissionEvents(_)
                | Self::CommandEvents(_)
                | Self::FinalResponsePublication(..)
                | Self::ClarificationPublication(_)
                | Self::CheckRepairPublication(_)
                | Self::PermissionPublication(_)
                | Self::CommandPublication(_)
                | Self::AutoCompactionPublication(_)
                | Self::PlanTerminalPublication { .. }
        )
    }

    /// Run one owned action and return its result to the serialized broker step.
    pub(crate) async fn run(self) -> Result<ForegroundSignal> {
        match self {
            Self::PriorObservation(job) => {
                Ok(ForegroundSignal::PriorObservationReady(job.run().await))
            }
            Self::PriorInitial(job) => Ok(ForegroundSignal::PriorInitialCompleted(job.run().await)),
            Self::PriorFinal(job) => Ok(ForegroundSignal::PriorFinalCompleted(job.run().await)),
            Self::PlanTerminalPublication { delivery, cell, id } => {
                let events = match delivery.deliver_and_flush().await {
                    Ok(events) => events,
                    Err(error) => return Ok(ForegroundSignal::PlanTerminalPublished(Err(error))),
                };
                let receipts = OwnedEffectReceipts {
                    cell,
                    ids: vec![id],
                };
                if !events.is_empty() {
                    return Ok(ForegroundSignal::PlanTerminalNeedsForward { events, receipts });
                }
                Ok(ForegroundSignal::PlanTerminalPublished(
                    receipts.acknowledge().map(|()| events),
                ))
            }
            Self::AdmissionWorkspace(job) => Ok(ForegroundSignal::AdmissionWorkspaceCompleted(
                Box::new(job.run().await),
            )),
            Self::CleanupForeground {
                engine,
                mut native,
                original,
                scope,
            } => {
                // Scoped collection keeps the observation stream open until the interrupted
                // turn's terminal event is drained; closing the engine drops it and records the
                // turn as a disconnected failure instead of an interruption.
                let mut cleanup = if HarnessBroker::collects_exchange_scope(&original) {
                    engine.cancel_exchange(scope.clone()).await
                } else {
                    engine.close().await
                };
                while let Some(result) = native.join_next().await {
                    if let Err(error) = result
                        && cleanup.is_ok()
                    {
                        cleanup = Err(crate::provider::lifecycle_error::classify_source(
                            forge_provider_api::ProviderOperation::ThreadClose,
                            &error,
                        ));
                    }
                }
                Ok(ForegroundSignal::CleanupCompleted { original, cleanup })
            }
            Self::FailureBaseline(job) => {
                Ok(ForegroundSignal::FailureBaselineCompleted(job.run().await))
            }
            Self::FailurePublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::FailurePublicationNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::FailurePublicationCompleted(Ok(events))),
                Err(error) => Ok(ForegroundSignal::FailurePublicationCompleted(Err(error))),
            },
            Self::FailureAdmissionEvents(events) => {
                Ok(ForegroundSignal::FailureAdmissionEventsNeedForward { events })
            }
            Self::AdmissionEvents(events) => {
                Ok(ForegroundSignal::AdmissionEventsNeedForward { events })
            }
            Self::CommandEvents(events) => {
                Ok(ForegroundSignal::CommandEventsNeedForward { events })
            }
            Self::AdmissionCleanup(job) => {
                Ok(ForegroundSignal::AdmissionCleanupCompleted(job.run().await))
            }
            Self::AdmissionFailureCheckpoint(job) => Ok(
                ForegroundSignal::AdmissionFailureCheckpointCompleted(job.run().await),
            ),
            Self::ObservationPublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::ObservationPublicationNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::ObservationPublicationDelivered(Ok(
                    events,
                ))),
                Err(error) => Ok(ForegroundSignal::ObservationPublicationDelivered(Err(
                    error,
                ))),
            },
            Self::FinalResponsePublication(delivery, diff) => {
                if let Some(diff) = diff
                    && let Err(error) = diff.run().await
                {
                    tracing::warn!(%error, "could not pin linked diff revisions");
                }
                match delivery.deliver_and_flush().await {
                    Ok(events) if !events.is_empty() => {
                        Ok(ForegroundSignal::FinalResponseNeedsForward { events })
                    }
                    result => Ok(ForegroundSignal::FinalResponsePublished(result)),
                }
            }
            Self::ClarificationPublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::ClarificationNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::ClarificationPublished(Ok(events))),
                Err(error) => Ok(ForegroundSignal::ClarificationPublished(Err(error))),
            },
            Self::CheckRepairPublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::CheckRepairNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::CheckRepairPublished(Ok(events))),
                Err(error) => Ok(ForegroundSignal::CheckRepairPublished(Err(error))),
            },
            Self::PermissionPublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::PermissionNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::PermissionPublished(Ok(events))),
                Err(error) => Ok(ForegroundSignal::PermissionPublished(Err(error))),
            },
            Self::CommandPublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::CommandNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::CommandPublished(Ok(events))),
                Err(error) => Ok(ForegroundSignal::CommandPublished(Err(error))),
            },
            Self::AutoCompactionPublication(delivery) => match delivery.deliver_and_flush().await {
                Ok(events) if !events.is_empty() => {
                    Ok(ForegroundSignal::AutoCompactionNeedsForward { events })
                }
                Ok(events) => Ok(ForegroundSignal::AutoCompactionPublished(Ok(events))),
                Err(error) => Ok(ForegroundSignal::AutoCompactionPublished(Err(error))),
            },
            Self::FailureCheckpoint(job) => Ok(ForegroundSignal::FailureCheckpointCompleted(
                job.run().await,
            )),
            Self::PlanSubmission(job) | Self::LivePlanSubmission(job) => {
                Ok(ForegroundSignal::PlanSubmissionCompleted(job.run().await))
            }
            Self::PlanQuestion(job) => Ok(ForegroundSignal::PlanQuestionCompleted(job.run().await)),
            Self::GoalProgress(job) => Ok(ForegroundSignal::GoalProgressCompleted(Box::new(
                job.run().await,
            ))),
            Self::ExecutionProgress(job) => Ok(ForegroundSignal::ExecutionProgressCompleted(
                Box::new(job.run().await),
            )),
            Self::TaskCompaction(job) => {
                Ok(ForegroundSignal::TaskCompacted(Box::new(job.run().await)))
            }
            Self::Compaction(job) => Ok(ForegroundSignal::CompactionCompleted(Box::new(
                job.run().await,
            ))),
            Self::ProviderPrepare(job) => Ok(ForegroundSignal::ProviderPrepared(job.run().await)),
            Self::PlanMutation(job) | Self::LivePlanMutation(job) => {
                Ok(ForegroundSignal::PlanMutationCompleted(job.run().await))
            }
            Self::QuestionStop {
                provider,
                engine,
                scope,
                fallback,
                checkpoint,
                capability,
            } => {
                let result = async {
                    let provider_session_id = provider
                        .retained_session_id(&scope.owner())
                        .await
                        .or(fallback);
                    engine
                        .cancel_exchange(scope)
                        .await
                        .context("stop execution for required questions")?;
                    Ok(ProviderCompletion {
                        native: forge_provider_api::completion::ProviderCompletion {
                            provider_session_id,
                            provider_checkpoint_id: checkpoint,
                            capability,
                            ..Default::default()
                        },
                        ..Default::default()
                    })
                }
                .await;
                Ok(ForegroundSignal::QuestionStopped(Box::new(result)))
            }
            Self::QuestionCatalog(job) => Ok(ForegroundSignal::QuestionCatalog(job.run().await)),
            Self::Publication(delivery) => Ok(match delivery.deliver().await {
                Ok(events) => ForegroundSignal::PublicationDelivered(events),
                Err(error) => ForegroundSignal::EffectFailed(error),
            }),
            Self::PlanScan(job) => Ok(ForegroundSignal::PlanScanned(Box::new(job.run().await))),
            Self::ExecutionControl {
                job,
                response,
                submission,
            } => Ok(ForegroundSignal::ExecutionControlEvidence {
                response,
                submission,
                result: Box::new(job.run().await),
            }),
            Self::ExecutionControlReport {
                job,
                response,
                submission,
            } => Ok(ForegroundSignal::ExecutionControlReport {
                response,
                submission,
                result: Box::new(job.run().await),
            }),
            Self::AutomaticCheckRefresh(job) => Ok(ForegroundSignal::AutomaticCheckRefreshed(
                Box::new(job.run().await),
            )),
            Self::AutomaticCheckRun(job) => Ok(ForegroundSignal::AutomaticCheckCompleted(
                Box::new(job.run().await),
            )),
            Self::FinalCheckpoint(job) => Ok(ForegroundSignal::FinalCheckpoint(job.run().await)),
            Self::SettlementRefresh {
                engine,
                scope,
                checkout,
            } => Ok(ForegroundSignal::SettlementReady {
                checkout,
                ready: Box::new(engine.wait_ready(scope).await),
            }),
            Self::SettlementCommit {
                cell,
                requirement,
                undispatched,
            } => {
                use crate::provider::session_execution::SettlementError;
                for input in undispatched {
                    if let Err(error) = input.cancel_undispatched().await {
                        return Ok(ForegroundSignal::SettlementCommitted(Err(
                            SettlementError::Provider(crate::provider::lifecycle_error::classify(
                                forge_provider_api::ProviderOperation::TurnStart,
                                error,
                            )),
                        )));
                    }
                }
                if let Err(error) = cell.validate_effects_settled() {
                    return Ok(ForegroundSignal::SettlementCommitted(Err(
                        SettlementError::Provider(error),
                    )));
                }
                let mut checkout = match cell.checkout() {
                    Ok(checkout) => checkout,
                    Err(error) => {
                        return Ok(ForegroundSignal::SettlementCommitted(Err(
                            SettlementError::Provider(error),
                        )));
                    }
                };
                let result = match checkout.ticket() {
                    Some(ticket) => ticket.commit().await,
                    None => match requirement {
                        SettlementRequirement::Native => Err(SettlementError::Unavailable),
                        SettlementRequirement::CollectedUndispatched => Ok(()),
                    },
                };
                if result.is_ok() {
                    checkout.take();
                }
                Ok(ForegroundSignal::SettlementCommitted(result))
            }
            Self::UserSteering {
                flight,
                engine,
                scope,
                mut input,
            } => {
                let result = match input.deliver_to(&scope) {
                    Ok(()) => engine
                        .steer(scope, input.input.clone(), flight.publication.clone())
                        .await
                        .map_err(crate::error::HarnessError::from),
                    Err(error) => Err(error),
                };
                Ok(match input.settle_delivery(result).await {
                    Ok(input) => ForegroundSignal::UserDeliverySettled(input, flight),
                    Err(error) => ForegroundSignal::EffectFailed(error),
                })
            }
        }
    }
}

/// Move provider submission and its dependencies out of broker state before polling.
pub(crate) enum ProviderAttempt {
    Ready(Box<Result<ProviderCompletion, ProviderError>>),
    Stale {
        request: Box<ProviderRequest>,
        command: Option<Box<crate::provider::SteerCommand>>,
        retry: crate::provider::retry::RetryState,
    },
}

/// Why an open exchange that no continuation will resume is being closed.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum ParkedClosure {
    /// A new admission replaces it.
    Superseded,
    /// The task that owned it was cleared.
    Cleared,
    /// The command that stopped its turn to run it again failed, so nothing will run it again.
    StopFailed,
}

/// What closing a parked exchange left in the session's history.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum ParkedDisposition {
    /// The exchange remains with a terminal or finalizing outcome.
    Closed,
    /// The exchange held no output and was deleted.
    Removed,
}

enum ExternalCompaction {
    Exchange(Box<crate::storage::RetainedCompaction>),
    RestartedExchange(String),
    Session {
        thread_id: String,
        operation_id: String,
    },
}

impl ExternalCompaction {
    fn exchange_id(&self) -> Option<&str> {
        match self {
            Self::Exchange(edit) => Some(&edit.exchange_id),
            Self::RestartedExchange(id) => Some(id),
            Self::Session { .. } => None,
        }
    }
}

/// Signature shared by the exchange methods that record accepted typed input.
pub(crate) struct ProviderSubmission {
    request: ProviderRequest,
    engine: Arc<crate::provider::session_execution::SessionExecution>,
    sink: crate::provider::HarnessEventSink,
    store: Arc<crate::provider::submission::SubmissionStore>,
    continuation: Option<crate::provider::SteerCommand>,
    settlement: Arc<crate::provider::session_execution::SettlementCell>,
    retry: crate::provider::retry::RetryState,
}

impl ProviderSubmission {
    /// Submit one attempt; the normalized callback enforces host checkpoint admission.
    pub(crate) async fn run(self) -> Result<ProviderAttempt> {
        let acceptance_sink = self.sink.clone();
        let response = crate::provider::retry::execute_until_ready(
            self.engine.as_ref(),
            self.request,
            self.sink,
            &self.store,
            self.settlement,
            self.retry,
        );
        let (attempt, command) = if let Some(command) = self.continuation {
            command.complete_with(response, acceptance_sink).await
        } else {
            response.await.map(|attempt| (attempt, None))
        }?;
        Ok(match attempt {
            crate::provider::retry::RetryAttempt::Ready(result) => ProviderAttempt::Ready(result),
            crate::provider::retry::RetryAttempt::Stale(request, retry) => ProviderAttempt::Stale {
                request,
                command: command.map(Box::new),
                retry,
            },
        })
    }
}

pub(crate) struct ExchangeRuntime {
    access_label: Option<&'static str>,
    task_permit: Option<crate::task::TaskPermit>,
    checkpoint: Option<crate::checkpoint::CheckpointTask>,
    tool_gate: Option<crate::checkpoint::ToolGate>,
    exchange_id: String,
    waiting: Option<Box<Exchange>>,
    last_turn_input: Option<(crate::provider::InvocationScope, ProviderInput)>,
    retraction_eligibility: RetractionEligibility,
    /// The latest invocation that streamed items, and whether any of them was model output.
    ///
    /// The exchange-wide `retraction_eligibility` stays consumed after the exchange's first
    /// output, so it cannot tell whether a replayed or continued turn has started. A settings
    /// change read it and interrupted a replayed Claude turn the provider had accepted but not
    /// yet started; the adapter rewound that prompt as unsent and the exchange failed.
    invocation_output: Option<(crate::provider::InvocationScope, RetractionEligibility)>,
    active_wait: Option<ActiveWait>,
}

impl ExchangeRuntime {
    fn tools_blocked(&self) -> bool {
        self.tool_gate.as_ref().is_some_and(|gate| !gate.ready())
    }

    /// Classify one native item for exchange retraction and for its own invocation's start.
    fn observe_native_item(
        &mut self,
        scope: &forge_provider_api::EventScope,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
    ) {
        self.retraction_eligibility.observe_item(item_id, event);
        let forge_provider_api::EventScope::Invocation { invocation } = scope else {
            return;
        };
        if self
            .invocation_output
            .as_ref()
            .is_none_or(|(current, _)| current != invocation)
        {
            self.invocation_output =
                Some((invocation.clone(), RetractionEligibility::output_free()));
        }
        if let Some((_, output)) = &mut self.invocation_output {
            output.observe_item(item_id, event);
        }
    }

    /// Get whether `scope` has streamed no model output, which leaves its send unsettled.
    fn invocation_output_free(&self, scope: &crate::provider::InvocationScope) -> bool {
        self.invocation_output
            .as_ref()
            .is_none_or(|(current, output)| current != scope || output.is_output_free())
    }
}

/// Track whether a provisional prompt is still output-free, so its cancellation may retract it.
///
/// A provider echo of the submitted prompt is not provider activity: Codex reports the prompt as
/// a native user-message item before any assistant work. Every other item, including reasoning,
/// is visible model work, and compaction, and steering acceptance also consume it.
#[derive(Debug)]
enum RetractionEligibility {
    /// Retain echoed user-message items, whose later deltas and completions stay output-free.
    OutputFree {
        user_message_items: std::collections::HashSet<forge_provider_api::ItemId>,
    },
    /// Persist cancellation as a partial exchange because the provider produced activity.
    Consumed,
}

impl RetractionEligibility {
    /// Create the eligibility of a prompt that the provider has not yet answered.
    fn output_free() -> Self {
        Self::OutputFree {
            user_message_items: std::collections::HashSet::new(),
        }
    }

    /// Create the eligibility of an exchange from what opened it.
    ///
    /// The exchange that a task command started records that task's start, and the task
    /// outlives an interrupt as a paused task, so deleting the exchange would leave a task whose
    /// start the transcript no longer shows. Only other openings may be retracted.
    fn for_opening(opening: &crate::exchange::ExchangeOpening) -> Self {
        match opening {
            crate::exchange::ExchangeOpening::TaskStarted { .. } => Self::Consumed,
            crate::exchange::ExchangeOpening::User { .. }
            | crate::exchange::ExchangeOpening::NativeAgent
            | crate::exchange::ExchangeOpening::TaskContinuation { .. } => Self::output_free(),
        }
    }

    /// Get whether no provider activity has consumed the prompt.
    fn is_output_free(&self) -> bool {
        matches!(self, Self::OutputFree { .. })
    }

    /// Record provider activity that makes history retraction unsafe.
    fn consume(&mut self) {
        *self = Self::Consumed;
    }

    /// Classify one native item event as a prompt echo or as provider activity.
    fn observe_item(
        &mut self,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
    ) {
        let Self::OutputFree { user_message_items } = self else {
            return;
        };
        let echo = match event {
            forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                _,
            )) => {
                user_message_items.insert(item_id.clone());
                true
            }
            forge_provider_api::ItemEvent::Started(_)
            | forge_provider_api::ItemEvent::Message { .. }
            | forge_provider_api::ItemEvent::Tool { .. }
            | forge_provider_api::ItemEvent::Completed(_) => user_message_items.contains(item_id),
        };
        if !echo {
            self.consume();
        }
    }
}

impl Drop for ExchangeRuntime {
    fn drop(&mut self) {
        if let Some(gate) = &self.tool_gate {
            gate.complete(Err(crate::checkpoint::CheckpointGateError::OwnerEnded));
        }
    }
}

/// Preserve a settled command through internal foreground delivery.
pub(crate) struct ForegroundResult {
    pub(crate) response: PreparedResponse,
    pub(crate) event: Vec<SessionEvent>,
}

pub(crate) enum PreparedResponse {
    Success(u64, CommandReply),
    Failure(Response),
}
impl PreparedResponse {
    pub(crate) fn error(&self) -> Option<&forge_protocol::message::ProtocolError> {
        match self {
            Self::Success(..) => None,
            Self::Failure(response) => response.error(),
        }
    }
}

impl ForegroundResult {
    fn publish(self) -> Result<DispatchResult> {
        let response = match self.response {
            PreparedResponse::Success(id, value) => Response::success(id, value)?,
            PreparedResponse::Failure(response) => response,
        };
        Ok(DispatchResult {
            response,
            event: self.event,
        })
    }
}

/// Represents one request result plus asynchronous events emitted before its response.
pub struct DispatchResult {
    pub response: Response,
    pub event: Vec<SessionEvent>,
}

/// Own workspace services and retain provider bridges through their local collection.
pub struct BrokerRuntime {
    check_commands: Arc<dyn crate::checks::CheckCommandExecutor>,
    pub(crate) provider_instances: forge_provider_api::registry::ProviderInstanceRegistry,
    pub(crate) providers: forge_provider_api::registry::ProviderCatalog,
    pub(crate) lsp: Arc<crate::tools::lsp::LspService>,
    /// Routes messages between this host's sessions once the owning service binds it.
    pub(crate) session_messages: Arc<session_message::SessionMessageRouter>,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    workspace_kind: WorkspaceKind,
    pub(crate) provider_features: crate::settings::ProviderFeatures,
    pub(crate) settings_cache: crate::settings::SettingsCache,
    provider_launch_by_id: HashMap<crate::provider::ProviderId, ProviderLaunch>,
    provider_runtimes: std::sync::Mutex<HashMap<ProviderRuntimeKey, Arc<ProviderRuntimeStart>>>,
    retired_runtimes: std::sync::Mutex<Vec<Arc<RootProviderRuntime>>>,
    data_root: PathBuf,
    pub(crate) permission_store: Arc<RwLock<PermissionStore>>,
    permission_coordinator: Arc<PermissionCoordinator>,
    trace: Arc<TraceStore>,
}

type ProviderRuntimeStart =
    std::sync::OnceLock<std::result::Result<Arc<RootProviderRuntime>, ProviderError>>;

#[derive(Clone, Eq, Hash, PartialEq)]
struct ProviderRuntimeKey {
    provider: crate::provider::ProviderId,
    command: Vec<String>,
    owner: ProviderRuntimeOwner,
}

#[derive(Clone, Eq, Hash, PartialEq)]
enum ProviderRuntimeOwner {
    Discovery,
    SharedSessions,
    Session(String),
}

/// Select the creation policy that differs from normal conversation startup.
enum SessionStartup<'source> {
    /// Interactive root creation can wait for a valid native binding before inserting.
    Interactive(Option<&'source HarnessSession>),
    NativeFork(Box<ProvisionalFork>),
    /// Only a user selection can move a session between workspaces.
    Resume,
    NewConversation(&'source HarnessSession),
    ProviderDestination(&'source HarnessSession),
    InlineDiscussion {
        id: Uuid,
        reservation: &'source crate::storage::thread::Reservation,
    },
    /// Fork an idle source chat onto the request's provider: provider defaults and the source's
    /// access policy, like a provider destination, saved as a fork of the source with no selected
    /// turn so its first prompts carry the source's `<handoff>`.
    Continuation(&'source HarnessSession),
}

/// Keeps an adapter and its execution owners under the same lifetime.
struct RootProviderRuntime {
    provider: Arc<Provider>,
    execution: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
}

impl RootProviderRuntime {
    fn new(provider: Arc<Provider>, trace: Arc<TraceStore>) -> Self {
        let execution = Arc::new(
            crate::provider::session_execution::SessionExecutionRegistry::new(
                provider.clone(),
                trace,
            ),
        );
        Self {
            provider,
            execution,
        }
    }

    async fn shutdown(&self) -> Result<()> {
        let fence = self.execution.begin_orderly_shutdown().await;
        let native = self.provider.shutdown().await;
        let execution = self.execution.close().await;
        let failure = RuntimeShutdownFailure {
            fence: fence.err(),
            native: native.err(),
            execution: execution.err(),
        };
        if failure.fence.is_some() || failure.native.is_some() || failure.execution.is_some() {
            Err(crate::HarnessError::External(Box::new(failure)))
        } else {
            Ok(())
        }
    }
}

#[derive(Debug)]
struct RuntimeShutdownFailure {
    fence: Option<ProviderError>,
    native: Option<ProviderError>,
    execution: Option<crate::provider::session_execution::RegistryError>,
}

impl std::fmt::Display for RuntimeShutdownFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "provider shutdown did not fully complete")?;
        if let Some(error) = &self.fence {
            write!(formatter, "; admission fence: {error}")?;
        }
        if let Some(error) = &self.native {
            write!(
                formatter,
                "; native shutdown: {}",
                crate::broker::display_error_chain(error)
            )?;
        }
        if let Some(error) = &self.execution {
            write!(formatter, "; execution collection: {error}")?;
        }
        Ok(())
    }
}

impl std::error::Error for RuntimeShutdownFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.fence
            .as_ref()
            .map(|error| error as &(dyn std::error::Error + 'static))
            .or_else(|| {
                self.native
                    .as_ref()
                    .map(|error| error as &(dyn std::error::Error + 'static))
            })
            .or_else(|| {
                self.execution
                    .as_ref()
                    .map(|error| error as &(dyn std::error::Error + 'static))
            })
    }
}

impl BrokerRuntime {
    /// Builds provider infrastructure for a workspace already resolved by the caller.
    /// Session controllers reuse its workspace, permission scope, and caller-owned analysis engine.
    pub fn initialize(
        instances: impl Into<forge_provider_api::registry::ProviderInstanceRegistry>,
        request: &InitializeRequest,
        workspace_kind: WorkspaceKind,
        repositories: Arc<forge_git::store::RepositoryStore>,
        diff: Arc<forge_diff::engine::DiffEngine>,
        syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
        check_commands: Arc<dyn crate::checks::CheckCommandExecutor>,
    ) -> Result<Arc<Self>> {
        let data_root = PathBuf::from(&request.data_root);
        let settings_cache = crate::settings::SettingsCache::new(&data_root)?;
        let workspace = match &workspace_kind {
            WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => {
                path.to_string_lossy().into_owned()
            }
        };
        let trace = Arc::new(crate::trace::open(&data_root)?);
        let permission_file = request
            .permission_file
            .as_deref()
            .map(PathBuf::from)
            .unwrap_or_else(|| data_root.join("permissions.json"));
        let permission_store = Arc::new(RwLock::new(PermissionStore::load(
            permission_file,
            &workspace,
        )?));
        let permission_coordinator =
            Arc::new(PermissionCoordinator::new(Arc::clone(&permission_store)));

        let mut provider_launch_by_id = request.provider_launch_by_provider.clone();
        provider_launch_by_id.insert(request.provider.kind.clone(), request.provider.clone());
        let provider_instances = instances.into();
        Ok(Arc::new(Self {
            providers: provider_instances.catalog(),
            provider_instances,
            check_commands,
            lsp: Arc::new(Default::default()),
            session_messages: Arc::default(),
            repositories,
            diff,
            syntax,
            workspace_kind,
            provider_features: settings_cache.provider_features()?,
            settings_cache,
            provider_launch_by_id,
            provider_runtimes: Default::default(),
            retired_runtimes: Default::default(),
            data_root,
            permission_store,
            permission_coordinator,
            trace,
        }))
    }

    /// Resolve a provider launch against the configuration captured by this host.
    pub(crate) fn provider_launch(&self, provider: &str) -> Result<ProviderLaunch> {
        let kind = self.providers.select(provider)?;
        let launch = self
            .provider_launch_by_id
            .get(&kind)
            .cloned()
            .unwrap_or_else(|| ProviderLaunch {
                kind: kind.clone(),
                command: Vec::new(),
            });
        crate::error::ensure!(
            launch.kind == kind,
            "configured launch has a different provider identity"
        );
        Ok(launch)
    }

    fn provider_runtime(
        &self,
        launch: &ProviderLaunch,
        session_id: Option<&str>,
    ) -> Result<Arc<RootProviderRuntime>> {
        let workspace = match &self.workspace_kind {
            WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => path,
        };
        let configured = self.configured_provider_launch(launch.clone());
        let owner = match session_id {
            None => ProviderRuntimeOwner::Discovery,
            Some(_) if self.provider_instances.shares_sessions(&configured.kind) => {
                ProviderRuntimeOwner::SharedSessions
            }
            Some(session_id) => ProviderRuntimeOwner::Session(session_id.to_owned()),
        };
        let key = ProviderRuntimeKey {
            provider: configured.kind.clone(),
            command: configured.command.clone(),
            owner,
        };
        let reservation = {
            let mut runtimes = self
                .provider_runtimes
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let slot = runtimes.entry(key.clone()).or_default();
            if let Some(Ok(runtime)) = slot.get()
                && !runtime.provider.accepts_new_bindings()
            {
                self.retired_runtimes
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .push(runtime.clone());
                *slot = Default::default();
            }
            slot.clone()
        };
        let purpose = if session_id.is_some() {
            forge_provider_api::registry::ProviderPurpose::Session
        } else {
            forge_provider_api::registry::ProviderPurpose::Discovery
        };
        let result = reservation.get_or_init(|| {
            let provider = Provider::acquire(
                &self.provider_instances,
                purpose,
                configured,
                self.permission_coordinator.clone(),
                self.data_root.clone(),
                workspace,
            )?;
            Ok(Arc::new(RootProviderRuntime::new(
                provider,
                self.trace.clone(),
            )))
        });
        match result {
            Ok(runtime) => Ok(runtime.clone()),
            Err(error) => {
                let mut runtimes = self
                    .provider_runtimes
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if runtimes
                    .get(&key)
                    .is_some_and(|current| Arc::ptr_eq(current, &reservation))
                {
                    runtimes.remove(&key);
                }
                Err(error.clone().into())
            }
        }
    }

    /// Apply the process switches captured during host initialization.
    pub(crate) fn configured_provider_launch(&self, mut launch: ProviderLaunch) -> ProviderLaunch {
        self.provider_features.apply(self.providers, &mut launch);
        launch
    }

    /// Get the adapter and preserve its shared execution lifetime for later session opens.
    pub(crate) fn provider_handle(&self, provider: &str) -> Result<Arc<Provider>> {
        let launch = self.provider_launch(provider)?;
        Ok(self.provider_runtime(&launch, None)?.provider.clone())
    }

    /// Locate the interactive bridge a saved session acquires when it opens.
    pub(crate) fn session_provider_handle(
        &self,
        provider: &str,
        session_id: &str,
    ) -> Result<Arc<Provider>> {
        let launch = self.provider_launch(provider)?;
        Ok(self
            .provider_runtime(&launch, Some(session_id))?
            .provider
            .clone())
    }

    /// Get the workspace that this host can admit sessions for.
    pub(crate) fn workspace_kind(&self) -> &WorkspaceKind {
        &self.workspace_kind
    }

    /// Fence admission, drain provider shutdown evidence, then collect execution owners.
    pub(crate) async fn shutdown(&self) -> Result<()> {
        let reservations: Vec<_> = self
            .provider_runtimes
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .values()
            .cloned()
            .collect();
        let mut providers: Vec<_> = reservations
            .iter()
            .filter_map(|reservation| {
                reservation
                    .get_or_init(|| {
                        Err(ProviderError::failure(
                            forge_provider_api::ProviderOperation::ThreadOpen,
                            forge_provider_api::ProviderFailureKind::BindingClosed,
                        ))
                    })
                    .as_ref()
                    .ok()
                    .cloned()
            })
            .collect();
        providers.extend(
            self.retired_runtimes
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .iter()
                .cloned(),
        );
        let outcomes = futures_util::future::join_all(providers.iter().map(|runtime| async {
            runtime
                .shutdown()
                .await
                .with_context(|| format!("collect {} runtime", runtime.provider.descriptor().label))
        }))
        .await;
        let failures: Vec<_> = outcomes
            .into_iter()
            .filter_map(Result::err)
            .map(|error| crate::provider::lifecycle_error::display(&error))
            .collect();
        crate::error::ensure!(failures.is_empty(), "{}", failures.join("\n"));
        Ok(())
    }

    pub fn trace(&self) -> Arc<TraceStore> {
        Arc::clone(&self.trace)
    }
}

/// Select the current invocation's cancellation signal; workers retain their captured signal.
pub struct TurnCancellation {
    current: std::sync::Mutex<Arc<TurnCancellationSignal>>,
}

/// Interrupt one invocation without allowing a later invocation to reset its signal.
pub(crate) struct TurnCancellationSignal {
    requested: Arc<AtomicBool>,
    submission_cancelled: Arc<AtomicBool>,
    state: tokio::sync::watch::Sender<bool>,
}

impl TurnCancellation {
    fn new() -> Self {
        Self {
            current: std::sync::Mutex::new(Arc::new(TurnCancellationSignal::new())),
        }
    }

    /// Install a new signal without resetting any worker's retained cancellation state.
    pub fn arm(&self) {
        *self
            .current
            .lock()
            .expect("cancellation signal lock poisoned") = Arc::new(TurnCancellationSignal::new());
    }

    /// Capture the signal for work admitted to the current invocation.
    pub(crate) fn capture(&self) -> Arc<TurnCancellationSignal> {
        self.current
            .lock()
            .expect("cancellation signal lock poisoned")
            .clone()
    }

    /// Interrupt the current invocation and close its host callback admission.
    pub fn request(&self) {
        self.capture().request();
    }

    /// Close callback admission while retaining a live native worker for collection.
    pub(crate) fn block_submissions(&self) {
        self.capture()
            .submission_cancelled
            .store(true, Ordering::Release);
    }

    /// Observe interruption of the invocation selected when this subscription is created.
    pub(crate) fn subscribe(&self) -> tokio::sync::watch::Receiver<bool> {
        self.capture().subscribe()
    }

    /// Get the current invocation's synchronous interruption state.
    fn is_requested(&self) -> bool {
        self.capture().requested.load(Ordering::Acquire)
    }

    /// Capture a synchronous interruption flag for a background worker.
    fn requested_flag(&self) -> Arc<AtomicBool> {
        self.capture().requested.clone()
    }

    /// Capture callback admission for one invocation's tool context.
    fn submission_flag(&self) -> Arc<AtomicBool> {
        self.capture().submission_cancelled.clone()
    }

    /// Exercise native collection independently of local worker interruption.
    #[cfg(test)]
    pub(crate) fn request_native_cancel(&self) {
        let signal = self.capture();
        signal.submission_cancelled.store(true, Ordering::Release);
        signal.state.send_replace(true);
    }
}

impl TurnCancellationSignal {
    /// Create a fresh, open invocation signal.
    fn new() -> Self {
        Self {
            requested: Arc::new(AtomicBool::new(false)),
            submission_cancelled: Arc::new(AtomicBool::new(false)),
            state: tokio::sync::watch::channel(false).0,
        }
    }

    /// Close host admission and wake every waiter for this invocation.
    fn request(&self) {
        self.submission_cancelled.store(true, Ordering::Release);
        self.requested.store(true, Ordering::Release);
        self.state.send_replace(true);
    }

    /// Wait for this invocation's signal without observing a replacement invocation.
    async fn cancelled(&self) {
        let mut receiver = self.subscribe();
        while !*receiver.borrow_and_update() {
            if receiver.changed().await.is_err() {
                return;
            }
        }
    }

    /// Observe only this invocation's cancellation state.
    fn subscribe(&self) -> tokio::sync::watch::Receiver<bool> {
        self.state.subscribe()
    }
}

#[derive(Debug)]
/// Rejects a request before it owns or mutates the active execution.
pub struct RequestNotAdmitted(
    /// Describes the unavailable execution or cleanup owner.
    pub &'static str,
);

impl std::fmt::Display for RequestNotAdmitted {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(self.0)
    }
}

impl std::error::Error for RequestNotAdmitted {}

/// Refuses a typed prompt before any provider work, naming why it cannot run.
///
/// Prompt admission refuses some prompts outright, such as a bare `/read` or a typed answer to a
/// question that needs its own source. The refusal is the prompt's outcome, not a turn failure:
/// `admit_prepared_foreground` answers it like a rejected command, so the provider is neither
/// asked to take the prompt nor restarted, and the queue entry keeps this reason.
#[derive(Debug)]
pub struct PromptRefused(pub(crate) String);

impl std::fmt::Display for PromptRefused {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.0)
    }
}

impl std::error::Error for PromptRefused {}

#[derive(Debug)]
/// Rejects a request naming a durable session that does not exist, which no retry can repair.
pub struct SessionNotFound {
    /// Identifies the requested session.
    pub session_id: String,
}

impl SessionNotFound {
    /// Return the loaded session, or the typed absence that clients treat as terminal.
    pub(crate) fn require<Session>(session: Option<Session>, session_id: &str) -> Result<Session> {
        session.ok_or_else(|| {
            Self {
                session_id: session_id.to_owned(),
            }
            .into()
        })
    }
}

impl std::fmt::Display for SessionNotFound {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "session not found: {}", self.session_id)
    }
}

impl std::error::Error for SessionNotFound {}

/// Classify a request failure into the stable wire code clients use to choose retry behavior.
pub fn request_failure_code(error: &crate::error::HarnessError) -> &'static str {
    use crate::HarnessError;
    use crate::exchange::provider_lifecycle::ProviderLifecycleFailure;

    match error.kind() {
        HarnessError::RequestNotAdmitted(_) => "not_admitted",
        HarnessError::TurnCancelled(_) => "turn_cancelled",
        HarnessError::PromptRefused(_) => "prompt_refused",
        HarnessError::SessionNotFound(_) => "session_not_found",
        HarnessError::SessionOwnerUnavailable(_) => "session_not_active",
        HarnessError::ProviderLifecycleFailure(failure)
            if matches!(
                failure.as_ref(),
                ProviderLifecycleFailure::SessionUnavailable(_)
            ) =>
        {
            "session_unavailable"
        }
        _ => "request_failed",
    }
}

#[derive(Debug, Serialize)]
pub struct TurnRetracted {
    prompt: String,
}

impl std::fmt::Display for TurnRetracted {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("Output-free turn retracted")
    }
}

impl std::error::Error for TurnRetracted {}

struct ExchangeAdmission {
    opening: crate::exchange::ExchangeOpening,
    check_owner: Option<String>,
    automatic_owner: Option<String>,
    plan_event_id: Option<String>,
    prompt: String,
}

/// Retain only admission-owned effects and the model selection they ran under.
struct PromptControlSnapshot {
    model: String,
    effort: String,
    context_window: Option<String>,
    service_tier: crate::provider::ServiceTier,
    resolved_model: Option<String>,
    active_task: Option<crate::task::Task>,
    plan: Vec<PromptArtifactChange<PlanRecord>>,
    execution: Vec<PromptArtifactChange<PlanExecutionRecord>>,
}

/// Reverse a provisional write only if its exact resulting content still exists.
struct PromptArtifactChange<Record> {
    id: String,
    before: Option<Record>,
    written: Record,
}

impl<Record: PartialEq> PromptArtifactChange<Record> {
    /// Capture changed or created records across a synchronous admission step.
    fn capture(before: Vec<Record>, after: Vec<Record>, id: impl Fn(&Record) -> &str) -> Vec<Self> {
        let mut original = before
            .into_iter()
            .map(|record| (id(&record).to_owned(), record))
            .collect::<std::collections::HashMap<_, _>>();
        let mut changes = Vec::new();
        for record in after {
            let id = id(&record).to_owned();
            let before = original.remove(&id);
            if before.as_ref() != Some(&record) {
                changes.push(Self {
                    id,
                    before,
                    written: record,
                });
            }
        }
        changes
    }

    /// Check the recorded write against the current owner's value.
    fn still_owns(&self, current: &Record) -> bool {
        current == &self.written
    }
}

/// Retain submission admission and rollback state across independently awaited work.
pub(crate) struct PromptSubmission {
    snapshot: PromptControlSnapshot,
    submitted_prompt: Option<(Option<forge_buffer::identity::DocumentId>, u64)>,
}

impl ExchangeAdmission {
    fn chat(prompt: String) -> Self {
        Self {
            plan_event_id: None,
            check_owner: None,
            automatic_owner: None,
            prompt: prompt.clone(),
            opening: crate::exchange::ExchangeOpening::user_text(prompt),
        }
    }
}

/// Elapsed milliseconds from the start of broker construction at each completed phase.
#[derive(Default, Serialize)]
pub(crate) struct BrokerStartupTiming {
    database_open_ms: f64,
    session_selected_ms: f64,
    settings_applied_ms: f64,
    permissions_loaded_ms: f64,
    services_created_ms: f64,
    timeline_loaded_ms: f64,
    presentation_initialized_ms: f64,
}

struct ProvisionalSession {
    seed_preference: bool,
    fork: Option<Box<ProvisionalFork>>,
}

struct ProvisionalFork {
    preparation: fork::ForkPreparation,
    source_provider: Arc<Provider>,
    copied_identity: Option<forge_provider_api::ProviderSessionId>,
}

/// Coordinates provider turns, durable state, plan review, goals, and interaction checkpoints.
pub struct HarnessBroker {
    pub(crate) providers: forge_provider_api::registry::ProviderCatalog,
    question_model: Option<crate::settings::AskModel>,
    question_discussion: bool,
    pub(crate) questions: Arc<crate::question::QuestionController>,
    pub(crate) question_events: Option<crate::exchange::QuestionEvents>,
    pub(crate) task_controller: Arc<crate::task::SessionTaskController>,
    context_usage_fresh: bool,
    /// Measures the context each root turn adds while it reports context.
    context_growth: crate::exchange::metrics::context::ContextGrowth,
    automatic_compaction_source: Option<crate::storage::AutomaticCompactionSource>,
    latest_standalone_compaction: Option<compaction::StandaloneCompaction>,
    resident_owned_compaction: Option<compaction::ResidentOwnedCompaction>,
    pub(crate) lsp: Arc<crate::tools::lsp::LspService>,
    /// Routes messages between this host's sessions once the owning service binds it.
    pub(crate) session_messages: Arc<session_message::SessionMessageRouter>,
    checkpoint: Option<GitCheckpoint>,
    /// Keep the active exchange's committed baseline for its closing comparison.
    resident_workspace_baseline: Option<Arc<crate::checkpoint::CheckpointRecord>>,
    reported_edits: Option<reported_edits::RootEdits>,
    /// Retain native children under their original provider generation across root turns.
    observed_children: observed_agents::ObservedChildren,
    /// Keep the current Goal observation or Implement baseline across its exchanges.
    resident_task_checkpoint: Option<Arc<crate::checkpoint::CheckpointRecord>>,
    /// Keep the acknowledged Stop until its child work and workspace boundary settle.
    stopped_exchange: Option<Box<Exchange>>,
    recorded_plan_approval: Option<Box<acceptance::RecordedPlanApproval>>,
    /// Cumulative usage inherited by the next root exchange, keyed by its predecessor.
    following_usage: Option<(String, Vec<crate::exchange::ThreadUsageBaseline>)>,
    resident_fork_checkpoint: Option<forge_harness_storage::fork::ResidentCheckpoint>,
    cold_check_setup: Option<(crate::checks::CheckSetupState, i64)>,
    active_operation_id: Option<String>,
    observer: Arc<observation::BrokerObserver>,
    repositories: Arc<forge_git::store::RepositoryStore>,
    diff: Arc<forge_diff::engine::DiffEngine>,
    store: SqliteStore,
    pub(crate) submission_store: Arc<crate::provider::submission::SubmissionStore>,
    plan_file: Arc<PlanFileStore>,
    comparison_retry: Option<Arc<plan_execution::ComparisonRetry>>,
    check_runner: Arc<crate::checks::CheckSupervisor>,
    check_setup: bool,
    /// The session is a chat forked to another provider, so its turns ask storage whether the
    /// source conversation's `<handoff>` is still owed.
    provider_fork: bool,
    /// An uncommitted editor destination, including whether to seed a workspace default.
    provisional: Option<ProvisionalSession>,
    /// Source checkout to mention on the first foreground turn after a move.
    previous_workspace: Option<String>,
    /// Retain the exchange that an output-free cancellation removed through confirmed retraction,
    /// so the exchange owner distinguishes that removal from lost history.
    retracted_exchange_id: Option<String>,
    /// Shares admitted review documents between view requests and serialized question turns.
    pub(crate) plan_review: Arc<crate::plan::review_document::PlanReviewStore>,
    workspace_kind: WorkspaceKind,
    pub(crate) data_root: PathBuf,
    client_id: String,
    provider_launch: ProviderLaunch,
    provider: Arc<Provider>,
    execution_registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    session: HarnessSession,
    capability: ProviderCapability,
    latest_manifest: Option<forge_provider_api::CapabilityManifest>,
    configuration_identity: Option<crate::provider::ConfiguredBindingReceipt>,
    pub(crate) goal_max_turns: u32,
    permission_store: Arc<RwLock<PermissionStore>>,
    permission_coordinator: Arc<PermissionCoordinator>,
    pub(crate) trace: Arc<TraceStore>,
    event_sink: Option<publication::SessionUpdateSink>,
    /// Shared with the session presentation, which renders running elapsed labels from it.
    clock: Arc<dyn Clock>,
    exchange_runtime: Option<ExchangeRuntime>,
    host_settlement: host_settlement::HostSettlementFence,
    pending_host_settlement: Option<Arc<crate::provider::session_execution::SettlementCell>>,
    settlement_events: Vec<SessionEvent>,
    agent_registry: AgentRegistry,
    saved_agent_summary: HashMap<String, AgentSummary>,
    mcp_notice: HashMap<String, String>,
    reported_skill_overrides: HashSet<String>,
    resource_selection: configuration::ResourceSelection,
    new_session_model_verified: bool,
    session_tools_enabled: bool,
    presentation: Arc<std::sync::Mutex<SessionPresentation>>,
    prompt_admission: Option<(Option<forge_buffer::identity::DocumentId>, u64)>,
    pub(crate) input_submission: Option<Arc<crate::provider::submission::Submission>>,
    pub(crate) input_purpose: crate::input::InputPurpose,
    pub(crate) input_wakeup: Option<Arc<tokio::sync::Notify>>,
    pub(crate) history_writer: crate::storage::writer::HistoryWriter,
    pub(crate) pending: Arc<crate::storage::pending_messages::PendingInbox>,
    submitted_attachments: Vec<crate::attachment::InputAttachment>,
    active_wait_projection: Option<ActiveWait>,
    pub(crate) parent_input: crate::provider::SteeringLane,
    timeline_reconciled_after_dispatch: bool,
    turn_cancellation: Arc<TurnCancellation>,
    pub(crate) startup_timing: BrokerStartupTiming,
}

impl HarnessBroker {
    pub(crate) fn is_provisional(&self) -> bool {
        self.provisional.is_some()
    }

    pub(crate) fn pending_native_fork(
        &self,
        target: &ProviderRequest,
    ) -> Option<(Arc<Provider>, crate::provider::ProviderForkRequest)> {
        let fork = self.provisional.as_ref()?.fork.as_ref()?;
        if fork.copied_identity.is_some() {
            return None;
        }
        let mut request = fork.preparation.provider_request.clone()?;
        let source_id = request.source.harness_session_id.clone();
        let source_history = request.source.provider_session_id.clone();
        request.source = target.clone();
        request.source.harness_session_id = source_id;
        request.source.provider_session_id = source_history;
        Some((fork.source_provider.clone(), request))
    }

    pub(crate) fn retain_native_fork_identity(
        &mut self,
        identity: forge_provider_api::ProviderSessionId,
    ) -> Result<()> {
        let fork = self
            .provisional
            .as_mut()
            .and_then(|creation| creation.fork.as_mut())
            .context("native fork reservation is unavailable")?;
        fork.copied_identity = Some(identity.clone());
        self.session.provider_session_id = Some(identity.as_str().to_owned());
        Ok(())
    }

    /// The exchange owner has validated the native generation. Commit once before releasing input.
    pub(crate) fn commit_creation(
        &mut self,
        identity: Option<&forge_provider_api::ProviderSessionId>,
    ) -> Result<()> {
        let Some(creation) = &self.provisional else {
            return Ok(());
        };
        self.provider
            .check_startup_resources(&crate::provider::ThreadOwner::root(&self.session.id))?;
        if let Some(identity) = identity {
            self.session.provider_session_id = Some(identity.as_str().to_owned());
        }
        if let Some(fork) = &creation.fork {
            self.store.commit_owned_fork(
                fork.preparation.storage.clone(),
                fork.preparation.creation.clone(),
                &self.session,
                &self.client_id,
            )?;
            self.presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .commit_fork_lineage();
        } else {
            self.store
                .insert_owned_conversation(&self.session, &self.client_id)?;
        }
        let seed_preference = creation.seed_preference;
        self.provisional = None;
        self.observer.creation_committed()?;
        if seed_preference {
            self.provider.seed_startup_preference(
                &self.session,
                &preference_for_session(&self.session, None, true),
            )?;
        }
        Ok(())
    }

    /// Install a fixture provider before its execution owner is opened.
    #[cfg(test)]
    pub(crate) fn set_provider_for_test(&mut self, provider: Arc<crate::provider::Provider>) {
        self.provider = provider;
    }

    pub(crate) fn execution_registry(
        &mut self,
    ) -> Arc<crate::provider::session_execution::SessionExecutionRegistry> {
        if !self.execution_registry.matches(&self.provider) {
            self.execution_registry = Arc::new(
                crate::provider::session_execution::SessionExecutionRegistry::with_observer(
                    self.provider.clone(),
                    crate::provider::ThreadOwner::root(&self.session.id),
                    self.observer.session_events(),
                    self.trace.clone(),
                ),
            );
        }
        self.execution_registry.clone()
    }

    /// Get the retained host settlement owner without transferring its ticket.
    pub(crate) fn host_settlement(
        &self,
    ) -> Option<Arc<crate::provider::session_execution::SettlementCell>> {
        self.pending_host_settlement.clone()
    }

    /// Clear an exhausted settlement cell after its ticket has been committed or collected.
    pub(crate) fn clear_host_settlement(
        &mut self,
        settlement: &Arc<crate::provider::session_execution::SettlementCell>,
    ) -> Result<()> {
        crate::error::ensure!(
            self.pending_host_settlement
                .as_ref()
                .is_some_and(|current| Arc::ptr_eq(current, settlement)),
            "host settlement belongs to another transaction"
        );
        crate::error::ensure!(
            settlement.is_empty()?,
            "host settlement ticket is still retained"
        );
        self.pending_host_settlement = None;
        Ok(())
    }

    /// Initialize the broker and acquire one writable session lease.
    pub fn initialize(
        providers: forge_provider_api::registry::ProviderCatalog,
        request: InitializeRequest,
    ) -> Result<Self> {
        Self::initialize_with_clock(providers, request, Box::new(SystemClock))
    }

    /// Initialize the broker with an injected clock for deterministic lease tests.
    pub fn initialize_with_clock(
        providers: forge_provider_api::registry::ProviderCatalog,
        request: InitializeRequest,
        clock: Box<dyn Clock>,
    ) -> Result<Self> {
        let workspace_kind = crate::workspace::resolve(Path::new(&request.workspace))?;
        let repositories = Arc::new(forge_git::store::RepositoryStore::default());
        let pool = Arc::new(forge_syntax::workers::AnalysisPool::new(
            forge_syntax::workers::PoolLimits {
                workers: 4,
                jobs: 4,
            },
        ));
        let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
        let diff = forge_diff::engine::DiffEngine::new(
            repositories.analysis.clone(),
            syntax.clone(),
            pool,
            4,
        );
        let runtime = BrokerRuntime::initialize(
            providers,
            &request,
            workspace_kind,
            repositories,
            diff,
            syntax,
            Arc::new(crate::checks::LocalCheckCommands),
        )?;
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::from(clock),
            Some(SessionStartup::Resume),
            None,
            None,
        )
    }

    /// Initialize one session controller against shared provider infrastructure.
    pub fn initialize_with_runtime(
        request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
    ) -> Result<Self> {
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::new(SystemClock),
            Some(SessionStartup::Resume),
            None,
            None,
        )
    }

    pub(crate) fn initialize_interactive(
        request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
    ) -> Result<Self> {
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::new(SystemClock),
            Some(SessionStartup::Interactive(None)),
            None,
            None,
        )
    }

    /// Resolve references from other sessions without moving their execution workspace.
    pub(crate) fn initialize_local(
        request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
    ) -> Result<Self> {
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::new(SystemClock),
            None,
            None,
            None,
        )
    }

    /// Resume Background work in the presentation retained by the same host.
    pub(crate) fn initialize_background(
        request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
        presentation: Arc<std::sync::Mutex<SessionPresentation>>,
    ) -> Result<Self> {
        let session_id = request
            .session_id
            .as_deref()
            .filter(|_| request.background)
            .context("retained Background presentation requires an existing Background session")?;
        let clock = presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .session_clock(session_id)?;
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            clock,
            None,
            Some(presentation),
            None,
        )
    }

    /// Create a root with an optional verified model and a source's access policy.
    ///
    /// A continuation carries the source transcript as a first-turn handoff without sharing the
    /// source provider's conversation.
    pub(crate) fn initialize_new_session(
        request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
        source: Option<&HarnessSession>,
        continuation: bool,
        model: Option<NewSessionModel>,
        interactive: bool,
    ) -> Result<Self> {
        let startup = if interactive
            && !continuation
            && source.is_none_or(|source| request.provider.kind.as_str() == source.provider)
        {
            Some(SessionStartup::Interactive(source))
        } else {
            source.map(|source| {
                if continuation {
                    SessionStartup::Continuation(source)
                } else if request.provider.kind.as_str() == source.provider {
                    SessionStartup::NewConversation(source)
                } else {
                    SessionStartup::ProviderDestination(source)
                }
            })
        };
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::new(SystemClock),
            startup,
            None,
            model,
        )
    }

    /// Create a read-only discussion using the host's configured provider.
    pub(crate) fn initialize_inline_discussion(
        mut request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
        id: Uuid,
        name: String,
        reservation: &crate::storage::thread::Reservation,
    ) -> Result<Self> {
        request.session_id = None;
        request.new_session_name = Some(name);
        request.background = false;
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::new(SystemClock),
            Some(SessionStartup::InlineDiscussion { id, reservation }),
            None,
            None,
        )
    }

    /// Reserve the fork owner and queue without writing a session before its copy succeeds.
    pub(crate) fn initialize_native_fork(
        mut request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
        preparation: fork::ForkPreparation,
        source_provider: Arc<Provider>,
    ) -> Result<Self> {
        request.session_id = None;
        request.new_session_name = Some(preparation.child.name.clone());
        request.provider = runtime.provider_launch(&preparation.child.provider)?;
        request.background = false;
        Self::initialize_with_runtime_and_clock(
            request,
            runtime,
            Arc::new(SystemClock),
            Some(SessionStartup::NativeFork(Box::new(ProvisionalFork {
                preparation,
                source_provider,
                copied_identity: None,
            }))),
            None,
            None,
        )
    }

    fn initialize_with_runtime_and_clock(
        mut request: InitializeRequest,
        runtime: Arc<BrokerRuntime>,
        clock: Arc<dyn Clock>,
        startup: Option<SessionStartup<'_>>,
        presentation: Option<Arc<std::sync::Mutex<SessionPresentation>>>,
        new_session_model: Option<NewSessionModel>,
    ) -> Result<Self> {
        // A continuation takes the source's approval mode and access exactly like a provider
        // destination; only its final write differs.
        let interactive = matches!(
            startup,
            Some(SessionStartup::Interactive(_) | SessionStartup::NativeFork(_))
        );
        let explicit_resume = matches!(
            startup,
            Some(SessionStartup::Resume | SessionStartup::Interactive(None))
        ) && request.session_id.is_some()
            && !request.background;
        let inherited = match &startup {
            Some(
                SessionStartup::NewConversation(source) | SessionStartup::Interactive(Some(source)),
            ) => Some(*source),
            _ => None,
        };
        let (startup, native_fork) = match startup {
            Some(SessionStartup::NativeFork(fork)) => (None, Some(fork)),
            other => (other, None),
        };
        let (policy_source, discussion, continuation) = match startup {
            Some(SessionStartup::ProviderDestination(source)) => (Some(source), None, None),
            Some(SessionStartup::Continuation(source)) => (Some(source), None, Some(source)),
            Some(SessionStartup::InlineDiscussion { id, reservation }) => {
                (None, Some((id, reservation)), None)
            }
            Some(
                SessionStartup::Resume
                | SessionStartup::NewConversation(_)
                | SessionStartup::Interactive(_)
                | SessionStartup::NativeFork(_),
            )
            | None => (None, None, None),
        };
        // One clock measures both the exchange's pauses and the labels the presentation renders,
        // so a label can never be measured on a different timeline than the duration it shows.
        let startup_started = std::time::Instant::now();
        let mut startup_timing = BrokerStartupTiming::default();
        let data_root = PathBuf::from(&request.data_root);
        #[expect(
            clippy::disallowed_methods,
            reason = "the broker owns its store for the session's lifetime and orders it behind the writer through `OrderedConnection`"
        )]
        let mut store = SqliteStore::open(&data_root)?;
        startup_timing.database_open_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        let workspace_kind = runtime.workspace_kind.clone();
        let workspace = match &workspace_kind {
            WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => {
                path.to_string_lossy().into_owned()
            }
        };
        let now_ms = clock.now_ms();
        let permission_store = Arc::clone(&runtime.permission_store);
        let permission_coordinator = Arc::clone(&runtime.permission_coordinator);
        let requested_new_session_name = request.new_session_name.as_deref().map(str::trim);
        let force_new_session = requested_new_session_name.is_some();
        let selected = if let Some(session_id) =
            request.session_id.as_deref().filter(|_| !force_new_session)
        {
            let (selected, overrides, root, pending, revision) =
                store.acquire_session_settings(session_id, &request.client_id)?;
            crate::error::ensure!(
                selected.background == request.background,
                "Background and interactive sessions cannot share a provider conversation"
            );
            if request.background {
                crate::error::ensure!(
                    selected.provider == request.provider.kind.as_str(),
                    "session uses a different configured provider"
                );
            }
            request.provider = runtime.provider_launch(&selected.provider)?;
            Some((selected, overrides, root, pending, revision))
        } else {
            None
        };
        let trace = runtime.trace();
        let provider_descriptor = runtime
            .providers
            .resolve(&request.provider.kind)?
            .descriptor();
        let mut workspace_settings = runtime
            .settings_cache
            .workspace(&workspace, request.provider.kind.as_str())?;
        let mut created_session = false;
        let (mut session, mut overrides, root_history, pending_config, mut question_revision) =
            if let Some(fork) = &native_fork {
                created_session = true;
                (
                    fork.preparation.child.clone(),
                    fork.preparation.storage.overrides(),
                    false,
                    false,
                    0,
                )
            } else {
                match (selected, inherited) {
                    (Some(selected), _) => selected,
                    (None, Some(source)) => {
                        created_session = true;
                        let child = new_session::from_source(
                            source.clone(),
                            workspace_settings.choice.as_ref(),
                            &request.client_id,
                            requested_new_session_name,
                            now_ms,
                            provider_descriptor.capability.native_compact,
                        );
                        (child, None, true, false, 0)
                    }
                    (None, None) => {
                        let latest_session = if force_new_session {
                            None
                        } else {
                            store.acquire_latest_conversation(
                                &workspace,
                                request.provider.kind.as_str(),
                                &request.client_id,
                            )?
                        };
                        match latest_session {
                            Some(selected) => {
                                crate::error::ensure!(
                                    !selected.0.background
                                        && selected.0.provider == request.provider.kind.as_str()
                                        && selected.0.purpose
                                            == crate::session::SessionPurpose::Conversation,
                                    "selected conversation changed before acquisition"
                                );
                                selected
                            }
                            None => {
                                created_session = true;
                                let preference = if request.background {
                                    None
                                } else {
                                    workspace_settings.choice.as_ref()
                                };
                                let selection = crate::settings::InitialModel::inherit(
                                    request.model,
                                    request.effort,
                                    preference,
                                );
                                let session_id = discussion
                                    .as_ref()
                                    .map_or_else(Uuid::new_v4, |(id, _)| *id)
                                    .to_string();
                                let mut session = HarnessSession {
                                    aside: None,
                                    git_checkpoints_disabled: false,
                                    purpose: if discussion.is_some() {
                                        crate::session::SessionPurpose::InlineDiscussion
                                    } else {
                                        crate::session::SessionPurpose::Conversation
                                    },
                                    primary_agent_id: forge_thread_identity::primary_agent_id(
                                        &session_id,
                                    ),
                                    id: session_id,
                                    name: requested_new_session_name.unwrap_or_default().to_owned(),
                                    workspace: workspace.clone(),
                                    provider: request.provider.kind.to_string(),
                                    provider_session_id: None,
                                    provider_checkpoint_id: None,
                                    model: selection.model,
                                    model_label: selection.model_label,
                                    provider_label: provider_descriptor.label.clone(),
                                    resolved_model: None,
                                    effort: selection.effort,
                                    plan_executor: preference
                                        .as_ref()
                                        .map_or_else(Default::default, |value| {
                                            value.plan_executor.clone()
                                        }),
                                    plan_compact: preference
                                        .as_ref()
                                        .is_some_and(|value| value.plan_compact),
                                    approval_timeout: Default::default(),
                                    tool_timeout: Default::default(),
                                    context_window: selection.context_window,
                                    service_tier: selection.service_tier,
                                    access: preference
                                        .as_ref()
                                        .map(|value| value.access.clone())
                                        .unwrap_or_default(),
                                    shell: preference
                                        .as_ref()
                                        .map_or(Default::default(), |preference| preference.shell),
                                    approval_mode: ApprovalMode::Ask,
                                    active_task: None,
                                    created_at_ms: now_ms,
                                    updated_at_ms: now_ms,
                                    lease_owner: None,
                                    native_fork: false,
                                    native_compact: provider_descriptor.capability.native_compact,
                                    context_usage: None,
                                    background: request.background,
                                    auto_compaction: Default::default(),
                                    last_compaction_turn: None,
                                };
                                session.acquire_lease(&request.client_id)?;
                                (session, None, continuation.is_none(), false, 0)
                            }
                        }
                    }
                }
            };
        startup_timing.session_selected_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        if pending_config && store.recover_configuration_intent(&session.id)? {
            (session, overrides, _, _, question_revision) =
                store.acquire_session_settings(&session.id, &request.client_id)?;
            workspace_settings = runtime
                .settings_cache
                .workspace(&workspace, &session.provider)?;
        }
        let moved = !crate::workspace::same(&session.workspace, &workspace);
        let mut destination_repository = None;
        let previous = session.workspace.clone();
        if moved {
            crate::error::ensure!(
                explicit_resume && session.purpose == crate::session::SessionPurpose::Conversation,
                "session uses a different workspace"
            );
            Self::check_restore_journal(&store, &session.id)?;
            destination_repository =
                forge_harness_storage::session::row::repository_id(&workspace)?;
            let source_repository = store.session_repository(&session.id)?;
            if destination_repository.is_none() || source_repository != destination_repository {
                // The plan history remains readable, but its execution authority is local.
                session.active_task = None;
            }
            session.workspace.clone_from(&workspace);
            let preference = workspace_settings.choice.as_ref();
            session.access = preference
                .as_ref()
                .map(|value| value.access.clone())
                .unwrap_or_default();
            session.shell = preference
                .as_ref()
                .map(|value| value.shell)
                .unwrap_or_default();
            session.approval_mode = ApprovalMode::Ask;
        }
        if session.provider_label.is_empty() {
            session.provider_label = provider_descriptor.label.clone();
        }
        session.updated_at_ms = now_ms;
        let mut shared = workspace_settings.catalog.settings.clone();
        if moved {
            overrides = store.destination_overrides(&session.id)?;
        }
        if let Some(overrides) = overrides {
            shared.desired.inherit(overrides);
        }
        let discussion_writes = (!created_session
            && session.purpose == crate::session::SessionPurpose::InlineDiscussion)
            .then(|| {
                (
                    session.access.write_access,
                    session.access.writable_directory.clone(),
                )
            });
        shared.desired.apply(
            runtime.providers,
            &mut session,
            provider_descriptor.capability.native_compact,
        )?;
        if let Some((scope, directories)) = discussion_writes {
            // Inherited settings must not grant writes when resuming a read-only discussion.
            session.access.write_access = scope;
            session.access.writable_directory = directories;
        }
        if let Some(source) = policy_source {
            crate::settings::PortableSettings {
                approval_mode: Some(source.approval_mode),
                access: Some(source.access.clone()),
                ..Default::default()
            }
            .apply(
                runtime.providers,
                &mut session,
                provider_descriptor.capability.native_compact,
            )?;
        }
        if created_session && native_fork.is_none() && !request.background {
            shared.apply_provider_defaults(&mut session, workspace_settings.choice.as_ref())?;
        }
        let new_session_model_verified = new_session_model.is_some();
        if let Some(model) = new_session_model {
            model.apply(&mut session);
        }
        if request.background || discussion.is_some() {
            session.access.write_access = crate::session::WriteScope::Off;
        }
        if discussion.is_some() {
            session.access.writable_directory.clear();
            provider_descriptor
                .capability
                .validate_access(&session.access)
                .context("provider cannot enforce read-only discussion access")?;
        }
        permission_coordinator.configure_timeout(&session.id, session.approval_timeout)?;
        startup_timing.settings_applied_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        store.lock_session(&session.id, &request.client_id)?;
        let submission_store = crate::provider::submission::SubmissionStore::open(&data_root)?;
        let provisional = interactive && created_session && !request.background;
        if moved {
            store.resume_workspace(
                &session,
                &request.client_id,
                &previous,
                destination_repository.as_deref(),
            )?;
        } else if let Some((_, reservation)) = discussion {
            store.event_standalone_discussion_create(&session, reservation)?;
        } else if let Some(source) = continuation {
            // One transaction refuses a busy source and records the source as the fork parent;
            // the owned save that follows publishes the new session like any other.
            store.create_continuation(&source.id, &session)?;
            store.save_session(&session)?;
        } else if created_session && !provisional {
            store.save_session(&session)?;
        }
        if let Some(source) = policy_source {
            crate::settings::SettingsStore::open(&data_root)?.patch(
                crate::settings::SettingTarget {
                    scope: crate::settings::SettingScope::Session,
                    workspace: &session.workspace,
                    session: &session.id,
                },
                &crate::settings::PortableSettings {
                    access: Some(source.access.clone()),
                    ..Default::default()
                },
            )?;
        }
        // Opening saved sessions must not turn their models into workspace defaults.
        let seed_preference = created_session
            && native_fork.is_none()
            && !new_session_model_verified
            && workspace_settings.choice.is_none()
            && !request.background
            && session.purpose == crate::session::SessionPurpose::Conversation;
        if seed_preference && !provisional {
            crate::storage::preferences::seed_preference(
                &data_root,
                &session.workspace,
                &session.provider,
                &preference_for_session(&session, None, true),
            )?;
        }
        let provider_runtime = runtime.provider_runtime(&request.provider, Some(&session.id))?;
        let provider = provider_runtime.provider.clone();
        // Only an attached editor starts its binding immediately. Deferred owners
        // resolve resources at first use, after any intervening configuration changes.
        if interactive && !session.background {
            provider.seed_startup_resources(
                &session,
                runtime.settings_cache.clone(),
                workspace_settings,
                shared.desired.clone(),
            );
        }
        let mut capability = provider_descriptor.capability.clone();
        capability.native_fork = session.native_fork || capability.native_fork;
        capability.native_compact = session.native_compact || capability.native_compact;
        let task_checkpoint = match session.active_task.as_ref().map(|task| &task.workflow) {
            Some(crate::task::WorkflowSnapshot::Goal { goal }) => goal.observed_checkpoint.as_ref(),
            Some(crate::task::WorkflowSnapshot::Implement { execution }) => {
                execution.record.baseline_checkpoint.as_ref()
            }
            Some(crate::task::WorkflowSnapshot::Plan { .. }) | None => None,
        };
        let resident_task_checkpoint = task_checkpoint
            .map(|id| -> Result<_> {
                let mut checkpoint = store
                    .load_checkpoint(id)?
                    .with_context(|| format!("workspace checkpoint {id} is missing"))?;
                checkpoint.id.clone_from(id);
                Ok(Arc::new(checkpoint))
            })
            .transpose()?;
        let (following_usage, cold_check_setup) = if created_session {
            (None, None)
        } else {
            (
                store.following_session_metrics(&session.id)?,
                store
                    .current_exchange_state(&session.id)?
                    .follow_up_check_setup(),
            )
        };
        let agent_registry = AgentRegistry::from_run_list(Vec::new());
        let runs = agent_registry.list();
        let saved_agent_summary = agent_summaries(&runs, &[]);
        permission_coordinator.apply_write_scope(&session.id, session.access.write_access);
        startup_timing.permissions_loaded_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        runtime
            .lsp
            .set_enabled(&session.id, shared.desired.lsp_tools.unwrap_or(false));
        let presentation = presentation.unwrap_or_else(|| {
            Arc::new(std::sync::Mutex::new(SessionPresentation::with_clock(
                session.id.clone(),
                Arc::clone(&clock),
            )))
        });
        if let Some(lineage) = native_fork
            .as_ref()
            .and_then(|fork| fork.preparation.storage.lineage())
        {
            presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .stage_fork_lineage(lineage);
        }
        let heading_display = shared.desired.heading_display();
        let check_runner = crate::checks::CheckSupervisor::open(
            crate::checks::CheckSupervisorContext {
                executor: runtime.check_commands.clone(),
                session_id: session.id.clone(),
                data_root: data_root.clone(),
                workspace: PathBuf::from(&session.workspace),
                root: crate::storage::state::directory(&data_root)
                    .join(&session.id)
                    .join("checks"),
            },
            Arc::clone(&presentation),
        )?;
        let mut plan_file = PlanFileStore::new(&data_root, &session.workspace)?;
        plan_file.analysis = Arc::new(crate::plan::analysis::PlanAnalysisCache::new(Some(
            runtime.syntax.clone(),
        )));
        let plan_file = Arc::new(plan_file);
        let questions = Arc::new(crate::question::QuestionController::open_session(
            runtime.providers,
            &data_root,
            &session.id,
            Path::new(&session.workspace),
            created_session,
            Some(question_revision),
        )?);
        let input = Arc::new(crate::input::SessionInputQueue::open(
            &data_root,
            &session.id,
            session.purpose == crate::session::SessionPurpose::InlineDiscussion,
            &submission_store,
            Path::new(&session.workspace),
        )?);
        let history_writer = crate::storage::writer::HistoryWriter::for_root(&data_root)?;
        let pending = history_writer.attach_pending(&session.id, input.changed.clone())?;
        check_runner.attach_delivery(Arc::clone(&pending));
        questions.attach_delivery(Arc::clone(&pending));
        let observer = Arc::new(observation::BrokerObserver {
            providers: runtime.providers,
            presentation: Arc::clone(&presentation),
            pending: pending.clone(),
            input: input.clone(),
            activity: RwLock::new(Default::default()),
            questions: questions.clone(),
            admission: if created_session {
                store.new_session_admission(&session.id)?
            } else {
                store.session_admission(&session.id)?
            },
            input_schedule: tokio::sync::watch::channel(Default::default()).0,
            lsp: runtime.lsp.clone(),
            status_thoughts: AtomicBool::new(shared.desired.status_thoughts.unwrap_or(true)),
            compaction_waiting: AtomicBool::new(false),
            check_editing: Arc::new(AtomicBool::new(
                shared.desired.check_editing.unwrap_or(false),
            )),
            completion_queue: crate::checks::CompletionQueue::new(input),
            session_events: RwLock::new(
                provider_runtime
                    .execution
                    .observer(crate::provider::ThreadOwner::root(&session.id))?,
            ),
            data_root: data_root.clone(),
            session_id: session.id.clone(),
            runtime_epoch: Uuid::new_v4().to_string(),
            session_metadata: store.session_metadata_writer(&session.id, &request.client_id)?,
            name_target: std::sync::Mutex::new(None),
            snapshot_revision: AtomicU64::new(0),
            opening_projection: RwLock::new(if created_session && (root_history || provisional) {
                Some(Arc::new(observation::OpeningProjection::fresh(
                    shared.desired.clone(),
                    shared.ask_model()?,
                )))
            } else {
                None
            }),
            reserved_session: RwLock::new(provisional.then(|| session.clone())),
            metadata: RwLock::new(observation::ObservationMetadata {
                revision: 0,
                capability: capability.clone(),
                manifest: None,
                active_wait: None,
                no_checkpoint: !session.git_checkpoints_enabled()
                    || matches!(workspace_kind, WorkspaceKind::Untracked(_)),
                context_usage: session.context_usage.clone(),
                compaction_started_at_ms: None,
            }),
            plan_file: Arc::clone(&plan_file),
            permission_coordinator: Arc::clone(&permission_coordinator),
            permission_store: Arc::clone(&permission_store),
            check_runner: Arc::clone(&check_runner),
        });
        startup_timing.services_created_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        // Decided once: only a chat forked to another provider ever owes a handoff, so other
        // sessions never read history while preparing a turn.
        let provider_fork = if root_history {
            false
        } else if created_session {
            continuation.is_some()
        } else {
            store.event_is_continuation(&session.id)?
        };
        let mut broker = Self {
            providers: runtime.providers,
            provider_fork,
            provisional: provisional.then_some(ProvisionalSession {
                seed_preference,
                fork: native_fork,
            }),
            previous_workspace: if created_session {
                store.bind_new_exchange_origin(&session)?;
                None
            } else {
                store.bind_exchange_origin(&session.id)?
            },
            question_model: None,
            question_discussion: false,
            question_events: None,
            questions,
            task_controller: Arc::new(crate::task::SessionTaskController::new(
                observer.admission.clone(),
            )?),
            submission_store,
            context_usage_fresh: false,
            context_growth: Default::default(),
            automatic_compaction_source: store.indexed_automatic_compaction_source(&session.id)?,
            latest_standalone_compaction: None,
            resident_owned_compaction: None,
            lsp: runtime.lsp.clone(),
            session_messages: Arc::clone(&runtime.session_messages),
            active_operation_id: None,
            observer,
            repositories: Arc::clone(&runtime.repositories),
            checkpoint: match &workspace_kind {
                WorkspaceKind::Git(workspace) if session.git_checkpoints_enabled() => {
                    Some(GitCheckpoint::new(workspace))
                }
                _ => None,
            },
            diff: Arc::clone(&runtime.diff),
            store,
            plan_file,
            comparison_retry: None,
            check_runner,
            check_setup: false,
            retracted_exchange_id: None,
            workspace_kind,
            data_root,
            client_id: request.client_id,
            provider_launch: request.provider,
            execution_registry: provider_runtime.execution.clone(),
            provider,
            session,
            capability,
            latest_manifest: None,
            configuration_identity: None,
            goal_max_turns: request.goal_max_turns,
            permission_store,
            permission_coordinator,
            trace,
            plan_review: Arc::new(crate::plan::review_document::PlanReviewStore::default()),
            event_sink: None,
            clock,
            exchange_runtime: None,
            resident_workspace_baseline: None,
            reported_edits: None,
            observed_children: Default::default(),
            resident_task_checkpoint,
            stopped_exchange: None,
            recorded_plan_approval: None,
            following_usage,
            resident_fork_checkpoint: None,
            cold_check_setup,
            host_settlement: Default::default(),
            pending_host_settlement: None,
            settlement_events: Vec::new(),
            agent_registry,
            saved_agent_summary,
            mcp_notice: HashMap::new(),
            reported_skill_overrides: HashSet::new(),
            resource_selection: configuration::ResourceSelection::from(&shared.desired),
            new_session_model_verified,
            session_tools_enabled: shared.desired.session_tools.unwrap_or(true),
            presentation,
            prompt_admission: None,
            input_submission: None,
            input_purpose: crate::input::InputPurpose::User,
            input_wakeup: None,
            history_writer,
            pending,
            active_wait_projection: None,
            parent_input: Default::default(),
            submitted_attachments: Vec::new(),
            timeline_reconciled_after_dispatch: false,
            turn_cancellation: Arc::new(TurnCancellation::new()),
            startup_timing,
        };
        broker.refresh_input_schedule()?;
        let initial_timeline = if created_session && (root_history || broker.is_provisional()) {
            broker.observer.publish_resident(&broker)?.timeline
        } else {
            broker.observer.reconcile(&broker, &[])?.timeline
        };
        broker.startup_timing.timeline_loaded_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
        {
            let mut presentation = broker
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            if root_history {
                presentation.mark_root_history();
            }
            if created_session && root_history {
                presentation.stage_empty_history(broker.data_root.clone());
            }
            presentation.set_heading_display(heading_display)?;
            if presentation.revision() == 0 {
                presentation.initialize(initial_timeline)?;
            } else {
                presentation.reconcile(initial_timeline)?;
            }
        }
        broker.startup_timing.presentation_initialized_ms =
            startup_started.elapsed().as_secs_f64() * 1000.0;
        let timing = &broker.startup_timing;
        let mut previous = 0.0;
        for (phase, elapsed_ms) in [
            ("database_open", timing.database_open_ms),
            ("session_selected", timing.session_selected_ms),
            ("settings_applied", timing.settings_applied_ms),
            ("permissions_loaded", timing.permissions_loaded_ms),
            ("services_created", timing.services_created_ms),
            ("timeline_loaded", timing.timeline_loaded_ms),
            (
                "presentation_initialized",
                timing.presentation_initialized_ms,
            ),
        ] {
            tracing::info!(
                event_name = "startup.broker",
                session_id = broker.observer.session_id(),
                phase,
                elapsed_ms,
                duration_ms = elapsed_ms - previous
            );
            previous = elapsed_ms;
        }
        Ok(broker)
    }

    /// Share the out-of-band cancellation signal with the broker transport loop.
    pub fn turn_cancellation(&self) -> Arc<TurnCancellation> {
        Arc::clone(&self.turn_cancellation)
    }

    /// Clone the provider control boundary for out-of-band active-turn requests.
    pub fn provider_handle(&self) -> Arc<Provider> {
        Arc::clone(&self.provider)
    }

    pub(crate) fn checks(&self) -> Arc<crate::checks::CheckSupervisor> {
        Arc::clone(&self.check_runner)
    }

    /// Build the stable provider-catalog identity used outside serialized broker dispatch.
    pub fn provider_catalog_request(&self) -> Result<ProviderCatalogRequest> {
        Ok(ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: self.session.id.clone(),
            workspace: self.session.workspace.clone(),
            access: self.session.access.clone(),
            approval_mode: self.session.approval_mode,
            provider_session_id: self
                .session
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
        })
    }

    /// Capture the current configuration for a native conversation without submitting input.
    pub(crate) fn interactive_open_request(&self) -> Result<Option<ProviderRequest>> {
        (!self.session.background
            && self.session.purpose == crate::session::SessionPurpose::Conversation)
            .then(|| self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat))
            .transpose()
    }

    fn control_turn_context(&self, mode: PromptMode) -> Result<crate::tools::ControlTurnContext> {
        let permission_policy = self
            .permission_store
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
            .refreshed()?;
        let (generation, task) = self.task_controller.callback_snapshot()?;
        if mode == PromptMode::Background {
            let mut context = crate::tools::ControlTurnContext::inactive(mode);
            context.task_controller = Some(self.task_controller.clone());
            context.permission_required = true;
            context.permission_policy = Some(permission_policy);
            context.task_generation = Some(generation);
            context.task_permit = task.map(|task| task.permit());
            return Ok(context);
        }
        let plan = self.observer.admission.runtime()?.active_plan.clone();
        let document = if let Some(plan) = &plan {
            match self
                .plan_file
                .read_working_document(&self.session.id, &plan.id)
            {
                Ok(document) => Some(document),
                // A working document is optional until the first draft is saved.
                Err(error) if matches!(error.kind(), crate::HarnessError::Io(io) if io.kind() == std::io::ErrorKind::NotFound) => {
                    None
                }
                Err(error) => return Err(error),
            }
        } else {
            None
        };
        let capture_width = document
            .as_ref()
            .and_then(|document| document.design.as_ref())
            .map(|design| design.line_width);
        // Only a chat continued from another provider whose own conversation has no started
        // turn receives its source's record; storage decides from saved turns.
        // Read through the shared read pool: live history forbids reads on the history writer.
        let handoff = if self.provider_fork {
            crate::storage::HistoryReader::current(&self.data_root)?
                .event_continuation_handoff(&self.session.id)?
                .map(Arc::new)
        } else {
            None
        };
        Ok(crate::tools::ControlTurnContext {
            provider_completion: Default::default(),
            questions: Some(self.questions.clone()),
            question_events: self.question_events.clone(),
            live_host_effects: None,
            question_invocation: None,
            question_exchange_id: self
                .exchange_runtime
                .as_ref()
                .map(|runtime| runtime.exchange_id.clone()),
            question_discussion: self.question_discussion,
            report: None,
            task_controller: Some(self.task_controller.clone()),
            task_start: match &self.input_purpose {
                crate::input::InputPurpose::TaskEntry { start, .. } => start.clone(),
                _ => None,
            },
            task_authority_progress: None,
            task_permit: task.as_ref().map(|task| task.permit()),
            task_generation: Some(generation),
            permission_policy: Some(permission_policy),
            permission_required: true,
            tool_admission: None,
            file_permissions: None,
            submission_cancelled: Some(self.turn_cancellation.submission_flag()),
            checkpoint: self
                .exchange_runtime
                .as_ref()
                .and_then(|runtime| runtime.tool_gate.clone()),
            checks: None,
            check_shell: self.session.shell,
            mode,
            plan_state: plan.as_ref().map(|plan| plan.state),
            plan_document: document,
            plan_authoring: if mode == PromptMode::ExecutePlan && !self.question_discussion {
                self.current_execution()?
                    .map(|execution| self.amendment_scope(&execution))
                    .transpose()?
            } else if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                && !self.question_discussion
                && plan
                    .as_ref()
                    .is_some_and(|plan| plan.state != crate::plan::PlanState::ConfiguringChecks)
            {
                plan.as_ref().map(|plan| {
                    crate::plan::PlanAuthoringScope::new(
                        self.plan_file.clone(),
                        self.session.id.clone(),
                        plan.id.clone(),
                        self.session.access.write_access,
                        capture_width,
                    )
                })
            } else {
                None
            },
            // A paused task is named as paused in every turn; otherwise Plan, Execute, and Goal
            // turns carry their workflow material as the `<task>` section.
            task_instructions: if let Some(paused) =
                task.as_ref().and_then(Self::paused_task_instructions)
            {
                Some(paused)
            } else {
                match mode {
                    PromptMode::Plan | PromptMode::PlanDiscussion => {
                        plan.as_ref()
                            .map(|plan| crate::provider::TaskInstructions::Plan {
                                request: plan.request.clone(),
                            })
                    }
                    PromptMode::ExecutePlan => self.execution_task_instructions()?,
                    PromptMode::GoalContinuation => self.current_goal()?.map(|goal| {
                        crate::provider::TaskInstructions::Goal(
                            forge_provider_api::forge::GoalTask {
                                objective: goal.objective,
                            },
                        )
                    }),
                    _ => None,
                }
            },
            resolved_question_digest_set: plan
                .as_ref()
                .map(|plan| {
                    plan.question_ledger
                        .resolution
                        .iter()
                        .map(|item| item.content_digest.clone())
                        .collect()
                })
                .unwrap_or_default(),
            has_active_elicitation: plan.as_ref().is_some_and(|plan| plan.elicitation.is_some()),
            has_active_execution: self.current_execution()?.is_some_and(|execution| {
                !matches!(
                    execution.state,
                    PlanExecutionState::Complete | PlanExecutionState::Cancelled
                )
            }),
            workspace_root: Some(PathBuf::from(&self.session.workspace)),
            repository: None,
            repository_access: None,
            repository_process: None,
            harness: None,
            lsp: None,
            aside: crate::tools::AsideToolScope::open(&self.session, &self.session_messages),
            execution: None,
            handoff,
        })
    }

    /// Share the out-of-band permission lane with the broker transport loop.
    pub fn permission_coordinator(&self) -> Arc<PermissionCoordinator> {
        Arc::clone(&self.permission_coordinator)
    }

    /// Build the initial snapshot returned by the initialize response.
    pub fn snapshot(&self) -> Result<BrokerSnapshot> {
        self.observer.publish(self)
    }

    fn session_view(&self) -> Result<HarnessSession> {
        if self.is_provisional() {
            return self.resident_session_view();
        }
        let mut session = self.session.clone();
        let committed = self
            .store
            .load_session(&session.id)?
            .context("observed session is missing")?;
        session.name = committed.name;
        session.active_task = committed.active_task;
        Ok(session)
    }

    fn resident_session_view(&self) -> Result<HarnessSession> {
        let mut session = self.session.clone();
        if session.id == self.observer.session_id() {
            if let Some(name) = self.observer.session_metadata.published_name() {
                session.name = name;
            }
            session.active_task = self.task_controller.current()?;
        }
        Ok(session)
    }

    /// Generate one tool-free Background exchange using its durable provider conversation.
    pub(crate) async fn generate_background(
        &mut self,
        input: String,
        selection: crate::settings::ValidatedModelSelection,
        policy: crate::session::AutoCompaction,
        sink: publication::SessionUpdateSink,
    ) -> Result<String> {
        crate::error::ensure!(
            self.session.background,
            "Background request requires a Background session"
        );
        selection.apply(&mut self.session);
        self.observer
            .record_context_usage(&self.session.id, self.session.context_usage.as_ref())?;
        self.context_usage_fresh &= self.session.context_usage.is_some();
        self.session.access.write_access = crate::session::WriteScope::Off;
        self.session.auto_compaction = policy;
        self.checkpoint = None;
        self.event_sink = Some(sink);
        self.save_session()?;
        // Background generation is outside the `<forge>` protocol: its input is plain text.
        let result = self
            .run_interaction_input(
                input.clone(),
                PromptMode::Background,
                Some(ExchangeAdmission::chat(input.clone())),
                ProviderInput::kind(forge_provider_api::forge::TurnKind::Background {
                    input: forge_provider_api::PromptInput::Text(input),
                }),
            )
            .await;
        self.event_sink = None;
        result?;
        self.save_session()?;
        let exchange = self
            .store
            .latest_exchange(&self.session.id)?
            .context("Background exchange is missing")?;
        let text = exchange
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .filter(|message| {
                message.kind() == crate::turn::MessageKind::Assistant
                    && message.delivery() == crate::turn::MessageDelivery::Final
            })
            .map(|message| message.text())
            .collect::<Vec<_>>()
            .join("\n");
        Ok(text)
    }

    /// Compact once per newly completed provider turn while retaining the full timeline.
    pub(crate) async fn auto_compact(&mut self) -> Result<()> {
        if self.authorize_automatic_compaction()?.is_some() {
            self.compact_session(false).await?;
        }
        Ok(())
    }

    /// Shares the read-only session boundary with out-of-band controls.
    pub(crate) fn observer(&self) -> Arc<observation::BrokerObserver> {
        Arc::clone(&self.observer)
    }

    /// Route one client request through the owning feature boundary.
    pub async fn dispatch(&mut self, request: Request) -> DispatchResult {
        let id = request.id;
        let method = match RuntimeMethod::decode(&request.method) {
            Ok(method) => method,
            Err(error) => {
                return DispatchResult {
                    response: Response::failure(id, "unknown_method", error.to_string()),
                    event: Vec::new(),
                };
            }
        };
        if method == RuntimeMethod::SessionPromptSubmit {
            return Box::pin(self.dispatch_local_prompt(request)).await;
        }
        self.timeline_reconciled_after_dispatch = false;
        if method == RuntimeMethod::SessionCommandApply {
            #[derive(Deserialize)]
            struct CommandIdentity {
                operation_id: Option<String>,
            }
            self.active_operation_id = request
                .decode_params::<CommandIdentity>()
                .ok()
                .and_then(|identity| identity.operation_id);
        } else {
            self.active_operation_id = None;
        }
        let command = if method == RuntimeMethod::SessionQuestionContinue {
            Err(crate::error::HarnessError::Rejected(
                "workflow continuation must route through the session coordinator".to_string(),
            ))
        } else {
            crate::task::command::SessionCommand::parse_request(&request)
        };
        let mut outcome = match command {
            Ok(Some(command)) => self
                .commit_session_command(command)
                .and_then(|reply| encode_reply(id, reply)),
            Err(error) => Err(error),
            Ok(None) => match self.request_attachments(&request) {
                Ok(attachments) => {
                    self.submitted_attachments = attachments;
                    let outcome = self.dispatch_inner(method, request).await;
                    self.submitted_attachments.clear();
                    outcome
                }
                Err(error) => Err(error),
            },
        };
        if let Err(error) = self.refresh_input_schedule() {
            outcome = Err(error.context("publish input deadline"));
        }
        match outcome {
            Ok(DispatchResult {
                response,
                mut event,
            }) => {
                if method.settles_task() {
                    self.active_wait_projection = None;
                }
                let timeline_patch = match self.reconcile_after_dispatch() {
                    Ok(timeline_patch) => timeline_patch,
                    Err(error) => {
                        return DispatchResult {
                            response: Response::failure(
                                id,
                                "timeline_projection_failed",
                                error.to_string(),
                            ),
                            event: Vec::new(),
                        };
                    }
                };
                if !timeline_patch.is_empty() {
                    match self.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        timeline_patch.notification(),
                    ) {
                        Ok(timeline_event) => event.push(timeline_event),
                        Err(error) => {
                            return DispatchResult {
                                response: Response::failure(
                                    id,
                                    "timeline_patch_failed",
                                    error.to_string(),
                                ),
                                event: Vec::new(),
                            };
                        }
                    }
                }
                DispatchResult { response, event }
            }
            Err(error) => {
                if method.settles_task() {
                    self.active_wait_projection = None;
                }
                let mut event = Vec::new();
                if let Ok(timeline_patch) = self.reconcile_after_dispatch()
                    && !timeline_patch.is_empty()
                    && let Ok(timeline_event) = self.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        timeline_patch.notification(),
                    )
                {
                    event.push(timeline_event);
                }
                if let crate::error::HarnessError::TurnRetracted(retracted) = error.kind() {
                    return DispatchResult {
                        response: Response::failure_with_details(
                            id,
                            "turn_retracted",
                            retracted.to_string(),
                            retracted,
                        )
                        .expect("retracted prompt contains only text"),
                        event,
                    };
                }
                let code = request_failure_code(&error);
                DispatchResult {
                    response: Response::failure(id, code, crate::storage::error_message(&error)),
                    event,
                }
            }
        }
    }

    /// Route one client request while forwarding provider updates as they arrive.
    pub async fn dispatch_stream(
        &mut self,
        request: Request,
        event_sink: publication::SessionUpdateSink,
    ) -> DispatchResult {
        self.event_sink = Some(event_sink);
        let result = Box::pin(self.dispatch(request)).await;
        self.event_sink = None;
        result
    }

    /// Resolve the shared source selection before dispatch consumes method-specific fields.
    fn request_attachments(
        &self,
        request: &Request,
    ) -> Result<Vec<crate::attachment::InputAttachment>> {
        #[derive(Deserialize, Default)]
        struct InputSources {
            #[serde(default)]
            attachments: Vec<crate::attachment::AttachmentSelection>,
        }
        let sources = request
            .decode_params::<Option<InputSources>>()?
            .unwrap_or_default();
        crate::attachment::resolve_selections(
            std::path::Path::new(self.session.workspace.as_str()),
            sources.attachments,
        )
    }

    // Select the handler before polling so unrelated workflow futures do not share a stack frame.
    fn dispatch_inner(
        &mut self,
        method: RuntimeMethod,
        request: Request,
    ) -> futures_util::future::BoxFuture<'_, Result<DispatchResult>> {
        let id = request.id;
        match method {
            RuntimeMethod::SessionCheckComplete => Box::pin(async move {
                let result = (CommandReply::snapshot(self.snapshot()?), Vec::new());
                self.settle_automatic_checks(result, PromptMode::Chat)
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionCheckOverride => Box::pin(async {
                crate::error::bail!(
                    "check preferences must be submitted through the session command owner"
                )
            }),
            RuntimeMethod::SessionCheckList => {
                Box::pin(async move { encode_reply(id, (self.check_catalog()?, Vec::new())) })
            }
            RuntimeMethod::SessionCheckStatus => Box::pin(async move {
                encode_reply(
                    id,
                    (
                        self.check_status(request.decode_params()?).await?,
                        Vec::new(),
                    ),
                )
            }),
            RuntimeMethod::SessionCheckDelete => Box::pin(async move {
                encode_reply(
                    id,
                    (
                        self.delete_check(request.decode_params()?).await?,
                        Vec::new(),
                    ),
                )
            }),
            RuntimeMethod::SessionCommandApply => Box::pin(async move {
                #[derive(Deserialize)]
                struct TaskCommand {
                    action: String,
                }
                let action = request
                    .decode_params::<TaskCommand>()
                    .context("action is required")?;
                match action.action.as_str() {
                    "undo" => {
                        #[derive(Deserialize)]
                        struct Undo {
                            rollback: RollbackTarget,
                        }
                        let Undo { rollback } = request
                            .decode_params()
                            .context("undo requires rollback selection")?;
                        self.transition_undo(rollback)
                            .await
                            .and_then(|reply| encode_reply(id, reply))
                    }
                    "permission" | "configure" | "compact" => crate::error::bail!(
                        "configuration changes must be submitted through the session command owner"
                    ),
                    _ => crate::error::bail!("unknown task action"),
                }
            }),
            RuntimeMethod::SessionProviderModelList => Box::pin(async move {
                self.list_provider_model()
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionPlanEntityRename
            | RuntimeMethod::SessionPlanTestDelete
            | RuntimeMethod::SessionPlanCheckUpdate => Box::pin(async {
                crate::error::bail!("review edits must be submitted through the task command owner")
            }),
            RuntimeMethod::SessionQuestionContinue => Box::pin(async move {
                #[derive(Deserialize)]
                struct Continuation {
                    #[serde(default, deserialize_with = "present_parameter")]
                    target: Option<crate::plan::question_answer::PlanQuestionTarget>,
                }
                let continuation = request
                    .decode_params::<Continuation>()
                    .context("question target changed before continuation")?;
                if let Some(target) = continuation.target {
                    let active = self
                        .snapshot()?
                        .active_elicitation
                        .context("question set is no longer active")?;
                    let owner_id = active.exchange_id.as_ref().or(active.plan_id.as_ref());
                    crate::error::ensure!(
                        active.owner == target.owner.elicitation_owner()
                            && owner_id == Some(&target.id)
                            && active.elicitation.question_set.id == target.set_id
                            && active.elicitation.revision == target.revision,
                        "question target changed before continuation"
                    );
                    crate::error::ensure!(
                        active
                            .elicitation
                            .question_set
                            .questions
                            .iter()
                            .all(|question| active
                                .elicitation
                                .answer
                                .iter()
                                .any(|answer| answer.question_id == question.id)),
                        "question answers have not all committed"
                    );
                }
                self.continue_question()
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionExchangeRollbackPrepare => Box::pin(async move {
                self.prepare_rollback(request.decode_params()?)
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionExchangeRollbackApply => Box::pin(async move {
                self.apply_rollback(request.decode_params()?)
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionConfigure => Box::pin(async move {
                self.configure_session(request.decode_params()?)
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionCompact => Box::pin(async move {
                self.compact_session(true)
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            RuntimeMethod::SessionTurnCancel => Box::pin(async move {
                self.cancel_settled_execution()
                    .await
                    .and_then(|reply| encode_reply(id, reply))
            }),
            _ => Box::pin(self.dispatch_local(method, request)),
        }
    }

    async fn dispatch_local(
        &mut self,
        method: RuntimeMethod,
        request: Request,
    ) -> Result<DispatchResult> {
        let id = request.id;
        if !matches!(
            method,
            RuntimeMethod::SessionStateGet
                | RuntimeMethod::SessionList
                | RuntimeMethod::SessionPreview
        ) {
            self.save_session()?;
        }
        match method {
            RuntimeMethod::SessionCheckEditingSet => {
                crate::error::bail!("check editing policy requires the session exchange owner")
            }
            RuntimeMethod::SessionTuiTestToggle => {
                crate::error::bail!("tui-test policy requires the session exchange owner")
            }
            RuntimeMethod::SessionTaskGet => {
                encode_reply(id, (self.task_controller.current()?, Vec::new()))
            }
            RuntimeMethod::SessionLspAuthorize
            | RuntimeMethod::SessionLspRespond
            | RuntimeMethod::SessionLspAnalyze
            | RuntimeMethod::SessionCommandOperationGet
            | RuntimeMethod::SessionHealthGet => {
                crate::error::bail!("control requires the service coordinator")
            }
            RuntimeMethod::SessionStateGet => encode_reply(id, (self.snapshot()?, Vec::new())),
            RuntimeMethod::HostTraceStatus => encode_reply(id, (self.trace.status(), Vec::new())),
            RuntimeMethod::HostTraceConfigure => {
                #[derive(Deserialize)]
                struct TraceConfiguration {
                    level: forge_trace::LogLevel,
                }
                let TraceConfiguration { level } = request
                    .decode_params()
                    .context("logging level is required")?;
                encode_reply(id, (self.trace.configure(level)?, Vec::new()))
            }
            RuntimeMethod::SessionTraceClear => encode_reply(
                id,
                (self.trace.clear_session(&self.session.id)?, Vec::new()),
            ),
            RuntimeMethod::ProviderModelPinList | RuntimeMethod::ProviderModelPinSet => {
                crate::error::bail!("model pins require the service coordinator")
            }
            RuntimeMethod::ProviderModelJumplistGet | RuntimeMethod::ProviderModelJumplistSet => {
                crate::error::bail!("model jumplists require the service coordinator")
            }
            RuntimeMethod::SessionAgentHistoryList => {
                let mut snapshot = self.observer.agent_snapshot(self)?;
                let mut saved = self.store.observed_destinations(&self.session.id)?;
                let live = snapshot
                    .observed
                    .iter()
                    .map(|child| (&child.parent_exchange, &child.id))
                    .collect::<std::collections::HashSet<_>>();
                saved.retain(|child| !live.contains(&(&child.parent_exchange, &child.id)));
                snapshot.observed.extend(saved);
                snapshot.observed.sort_by_key(|child| child.created_at_ms);
                encode_reply(id, (snapshot, Vec::new()))
            }
            RuntimeMethod::SessionAgentModelList => {
                crate::error::bail!("model discovery requires the shared provider catalog")
            }
            RuntimeMethod::AgentProfileGet | RuntimeMethod::AgentProfileSave => {
                crate::error::bail!("Native agent preferences require the shared provider catalog")
            }
            RuntimeMethod::PermissionsDocumentOpen
            | RuntimeMethod::PermissionsDocumentSave
            | RuntimeMethod::SessionDelete
            | RuntimeMethod::SessionList
            | RuntimeMethod::SessionPromptHistoryRecord => {
                let value = self
                    .observer
                    .query(method, &request)?
                    .context("session observation is unavailable")?;
                encode_reply(id, (value, Vec::new()))
            }
            RuntimeMethod::SessionPermissionSet => {
                #[derive(Deserialize)]
                struct PermissionRequest {
                    change: crate::task::PermissionChange,
                    #[serde(default, deserialize_with = "selection")]
                    permission_selection: Option<crate::task::PermissionSelection>,
                    operation_id: Option<String>,
                    #[serde(rename = "_command")]
                    command: Option<crate::command::CommandIdentity>,
                }
                fn selection<'de, D: serde::Deserializer<'de>>(
                    input: D,
                ) -> std::result::Result<Option<crate::task::PermissionSelection>, D::Error>
                {
                    crate::task::PermissionSelection::deserialize(input).map(Some)
                }
                let request: PermissionRequest = request.decode_params()?;
                let captured = self.prepare_permission_configuration(
                    request.change,
                    request.permission_selection,
                    request
                        .operation_id
                        .or_else(|| request.command.map(|command| command.id)),
                )?;
                let committed = self.commit_permission_configuration(captured)?;
                let events = committed.delivery.deliver().await?;
                encode_reply(id, (committed.value, events))
            }
            method if observation::saved::handles(method) => {
                let value = self
                    .observer
                    .query(method, &request)?
                    .context("saved read is unavailable")?;
                encode_reply(id, (value, Vec::new()))
            }
            RuntimeMethod::SessionQuestionAnswer => self
                .answer_question(request.decode_params()?)
                .and_then(|reply| encode_reply(id, reply)),
            RuntimeMethod::SessionQuestionSkip => {
                #[derive(Deserialize)]
                struct SkipQuestion {
                    question_id: String,
                }
                let SkipQuestion { question_id } = request.decode_params()?;
                self.answer_question(QuestionChoice {
                    question_id,
                    response: PlanQuestionResponse::Skipped,
                })
                .and_then(|reply| encode_reply(id, reply))
            }
            RuntimeMethod::SessionInputTimeoutConfigure => {
                crate::error::bail!("input timeout settings require the service coordinator")
            }
            RuntimeMethod::SessionExchangeRollbackPreview => encode_reply(
                id,
                (
                    self.observer
                        .query(RuntimeMethod::SessionExchangeRollbackPreview, &request)?
                        .context("rollback preview observation is unavailable")?,
                    Vec::new(),
                ),
            ),
            RuntimeMethod::SessionNew => self
                .new_session(
                    request
                        .decode_params::<Option<crate::protocol::session::NewSessionRequest>>()?
                        .unwrap_or_default(),
                )
                .await
                .and_then(|reply| encode_reply(id, reply)),
            RuntimeMethod::SessionPreview => encode_reply(
                id,
                (
                    request
                        .decode_params::<SessionPreviewRequest>()?
                        .read(&self.data_root)?,
                    Vec::new(),
                ),
            ),
            RuntimeMethod::SessionRename => {
                let renamed = self.observer.rename_session(request.decode_params()?)?;
                self.session.name.clone_from(&renamed.name);
                encode_reply(id, (renamed, Vec::new()))
            }
            RuntimeMethod::SessionStop | RuntimeMethod::SessionTerminate => crate::error::bail!(
                "session retirement must route through the process-wide session coordinator"
            ),
            RuntimeMethod::SessionFork => crate::error::bail!(
                "session.fork must route through the process-wide session coordinator"
            ),
            RuntimeMethod::HostShutdown => {
                self.release_lease()?;
                #[derive(Serialize)]
                struct ShutdownReceipt {
                    #[serde(rename = "host.shutdown")]
                    shutdown: bool,
                }
                encode_reply(id, (ShutdownReceipt { shutdown: true }, Vec::new()))
            }
            RuntimeMethod::SessionInputApply
            | RuntimeMethod::SessionInputGet
            | RuntimeMethod::SessionInputOperationGet
            | RuntimeMethod::SessionTurnSteer
            | RuntimeMethod::SessionApprovalResolve
            | RuntimeMethod::SessionProviderSkillList
            | RuntimeMethod::SettingsSkillSetEnabled
            | RuntimeMethod::SessionProviderMcpList
            | RuntimeMethod::SessionProviderContextGet
            | RuntimeMethod::SessionProviderCapabilitiesGet
            | RuntimeMethod::SettingsGet
            | RuntimeMethod::SettingsUpdate
            | RuntimeMethod::SettingsImportPreview
            | RuntimeMethod::SettingsImportApply
            | RuntimeMethod::SettingsMcpSetEnabled => {
                crate::error::bail!("Harness control method requires the process coordinator")
            }
            _ => crate::error::bail!("method requires asynchronous handler routing"),
        }
    }

    fn current_plan_id(&self) -> Result<Option<String>> {
        Ok(self
            .task_controller
            .current()?
            .and_then(|task| match task.workflow.clone() {
                crate::task::WorkflowSnapshot::Plan { plan } => Some(plan.artifact.id),
                crate::task::WorkflowSnapshot::Implement { execution } => {
                    Some(execution.record.plan_id)
                }
                crate::task::WorkflowSnapshot::Goal { .. } => None,
            }))
    }

    fn publish_plan(&mut self, plan: &PlanRecord) -> Result<()> {
        let current = self.task_controller.current()?;
        if let Some(task) = current.filter(|task| {
            matches!(&task.workflow,
            crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id)
        }) {
            self.task_controller.apply(
                &mut self.store,
                &task.permit(),
                crate::task::TaskEvent::PlanArtifactUpdated(Box::new(plan.clone())),
                self.clock.now_ms(),
            )
        } else {
            self.store.save_plan(plan)
        }
    }

    fn task_prompt_mode(&self) -> Result<PromptMode> {
        let Some(task) = self.task_controller.current()? else {
            return Ok(PromptMode::Chat);
        };
        if task.status() == crate::task::TaskStatus::Paused || !task.entry_accepted() {
            return Ok(PromptMode::Chat);
        }
        Ok(match task.workflow.clone() {
            crate::task::WorkflowSnapshot::Goal { .. } => PromptMode::GoalContinuation,
            crate::task::WorkflowSnapshot::Implement { .. } => PromptMode::ExecutePlan,
            crate::task::WorkflowSnapshot::Plan { plan } => {
                if plan.artifact.state == PlanState::AwaitingReview {
                    PromptMode::PlanDiscussion
                } else {
                    PromptMode::Plan
                }
            }
        })
    }

    fn current_execution(&self) -> Result<Option<PlanExecutionRecord>> {
        Ok(self.capture_execution()?.map(|capture| capture.record))
    }

    fn current_task_is_plan(&self) -> Result<bool> {
        Ok(matches!(
            self.task_prompt_mode()?,
            PromptMode::Plan | PromptMode::PlanDiscussion
        ))
    }

    async fn pause_task(&mut self, clear: bool) -> Result<(BrokerSnapshot, Vec<SessionEvent>)> {
        let (_, events) = self.retry_finalization().await?;
        self.comparison_retry = None;
        let current = self.task_controller.current()?;
        if let Some(task) = current {
            self.task_controller.change(
                &mut self.store,
                Some(&task.revision),
                if clear {
                    crate::task::TaskChange::Clear
                } else {
                    crate::task::TaskChange::Pause
                },
                self.clock.now_ms(),
            )?;
        }
        Ok((self.snapshot()?, events))
    }

    async fn transition_undo(
        &mut self,
        rollback: RollbackTarget,
    ) -> Result<(RestoreReceipt, Vec<SessionEvent>)> {
        crate::error::ensure!(
            rollback.scope.as_deref() == Some("conversation"),
            "undo requires conversation rollback scope"
        );
        self.pause_task(false).await?;
        self.cancel_settled_execution().await?;
        self.rollback_conversation(rollback).await
    }

    fn command_operation_id(&self) -> String {
        self.active_operation_id
            .clone()
            .filter(|id| !id.is_empty())
            .unwrap_or_else(|| Uuid::new_v4().to_string())
    }

    async fn list_provider_model(
        &mut self,
    ) -> Result<(Vec<crate::provider::ProviderModel>, Vec<SessionEvent>)> {
        let context = self
            .provider
            .query_context(&self.provider_catalog_request()?)
            .await?;
        let mut model_list = self.provider.model_list(context).await?;
        let preference = self
            .store
            .load_preference(&self.session.workspace, &self.session.provider)?;
        crate::provider::select_model_settings(&mut model_list, preference.as_ref());
        let event = Vec::new();
        Ok((model_list, event))
    }

    /// Capture prompt admission and rollback ownership before executing its workflow.
    fn begin_prompt_submission(
        &mut self,
        admission: Option<LocalPromptAdmission>,
    ) -> Result<PromptSubmission> {
        let snapshot = PromptControlSnapshot {
            model: self.session.model.clone(),
            effort: self.session.effort.clone(),
            context_window: self.session.context_window.clone(),
            service_tier: self.session.service_tier,
            resolved_model: self.session.resolved_model.clone(),
            active_task: self.task_controller.current()?,
            execution: Vec::new(),
            plan: Vec::new(),
        };
        self.prompt_admission = admission.map(|submission| (submission.document, submission.token));
        let submitted_prompt = self.prompt_admission.clone();
        Ok(PromptSubmission {
            snapshot,
            submitted_prompt,
        })
    }

    /// Finalize admission and rollback state after the owned prompt workflow ends.
    fn prepare_retracted_control_restore(&mut self, snapshot: PromptControlSnapshot) -> Result<()> {
        let controller = self.task_controller.clone();
        controller
            .with_task_snapshot(|current| self.restore_retracted_host_snapshot(snapshot, current))
    }

    /// Restore dependent artifacts while the shared task mutation gate excludes new authority.
    fn restore_retracted_host_snapshot(
        &mut self,
        snapshot: PromptControlSnapshot,
        current: Option<crate::task::Task>,
    ) -> Result<()> {
        let same_task = match (&current, &snapshot.active_task) {
            (Some(current), Some(original)) => {
                current.revision == original.revision && current.same_contract(original)
            }
            (None, None) => true,
            _ => false,
        };
        if same_task {
            for change in snapshot.execution {
                if let Some(current) = self.store.load_plan_execution(&change.id)?
                    && change.still_owns(&current)
                {
                    if let Some(before) = change.before {
                        self.store.save_plan_execution(&before)?;
                    } else {
                        crate::error::bail!("cannot retract a committed plan execution");
                    }
                }
            }
            for change in snapshot.plan {
                if let Some(current) = self.store.load_plan(&change.id)?
                    && change.still_owns(&current)
                {
                    if let Some(before) = change.before {
                        self.store.save_plan(&before)?;
                    } else {
                        self.plan_file.delete_plan(&self.session.id, &change.id)?;
                        self.store.delete_plan(&change.id)?;
                    }
                }
            }
        }
        // A model observed during provisional execution belongs to the retracted prompt unless
        // a later configuration selected a different execution contract.
        if self.session.model == snapshot.model
            && self.session.effort == snapshot.effort
            && self.session.context_window == snapshot.context_window
            && self.session.service_tier == snapshot.service_tier
        {
            self.retain_resolved_model(snapshot.resolved_model)?;
        }
        self.session.active_task = current;
        self.comparison_retry = None;
        // A native usage sample predates the cut and cannot authorize maintenance.
        self.context_usage_fresh = false;
        Ok(())
    }

    fn answer_plan_question_choice(
        &mut self,
        choice: QuestionChoice,
    ) -> Result<(PlanRecord, Vec<SessionEvent>)> {
        let mut plan = self.active_elicitation_plan()?;
        let QuestionChoice {
            question_id,
            response,
        } = choice;
        plan.elicitation
            .as_mut()
            .context("active plan has no elicitation state")?
            .answer(&question_id, response)?;
        plan.updated_at_ms = self.clock.now_ms();
        self.publish_plan(&plan)?;
        let event = self.event(
            forge_protocol::contract::SessionEventName::PlanQuestionUpdated,
            PlanQuestionUpdated { plan: &plan },
        )?;
        Ok((plan, vec![event]))
    }

    fn answer_plan_review_choice(
        &mut self,
        choice: QuestionChoice,
    ) -> Result<(BrokerSnapshot, Vec<SessionEvent>)> {
        let mut plan = self.active_plan_review()?;
        let QuestionChoice {
            question_id,
            response,
        } = choice;
        plan.review
            .as_mut()
            .context("active plan has no acceptance state")?
            .elicitation
            .answer(&question_id, response)?;
        plan.updated_at_ms = self.clock.now_ms();
        self.publish_plan(&plan)?;
        let snapshot = self.snapshot()?;
        let event = self.event(
            forge_protocol::contract::SessionEventName::PlanAcceptanceUpdated,
            &snapshot.active_elicitation,
        )?;
        Ok((snapshot, vec![event]))
    }

    fn answer_question(
        &mut self,
        choice: QuestionChoice,
    ) -> Result<(BrokerSnapshot, Vec<SessionEvent>)> {
        if self.active_plan_has_review_questions()? {
            return self.answer_plan_review_choice(choice);
        }
        if self.active_plan_awaits_input()? {
            let (_, event) = self.answer_plan_question_choice(choice)?;
            return Ok((self.snapshot()?, event));
        }
        let QuestionChoice {
            question_id,
            response,
        } = choice;
        let mut interaction = self.active_interaction_elicitation()?;
        interaction
            .elicitation_mut()
            .context("active interaction has no elicitation state")?
            .answer(&question_id, response)?;
        self.store
            .save_interaction_question(&interaction, self.clock.now_ms())?;
        let snapshot = self.snapshot()?;
        let event = self.event(
            forge_protocol::contract::SessionEventName::QuestionUpdated,
            &snapshot.active_elicitation,
        )?;
        Ok((snapshot, vec![event]))
    }

    /// Record one explicit conversational answer against the durable elicitation owner.
    fn answer_active_elicitation_from_model(
        &mut self,
        answer: PlanQuestionAnswer,
        event: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        let has_pending_question;
        if self.active_plan_awaits_input()? {
            let mut plan = self.active_elicitation_plan()?;
            let elicitation = plan
                .elicitation
                .as_mut()
                .context("active plan has no elicitation state")?;
            elicitation.answer_from_model(&answer.question_id, answer.response)?;
            has_pending_question = elicitation.current_question().is_some();
            plan.updated_at_ms = self.clock.now_ms();
            self.publish_plan(&plan)?;
        } else {
            let mut interaction = self.active_interaction_elicitation()?;
            let elicitation = interaction
                .elicitation_mut()
                .context("active interaction has no elicitation state")?;
            elicitation.answer_from_model(&answer.question_id, answer.response)?;
            has_pending_question = elicitation.current_question().is_some();
            self.store
                .save_interaction_question(&interaction, self.clock.now_ms())?;
        }
        if has_pending_question {
            event.push(self.event(
                forge_protocol::contract::SessionEventName::QuestionUpdated,
                self.snapshot()?.active_elicitation,
            )?);
        }
        Ok(())
    }

    /// Remove the durable elicitation only when the provider reports that no decision remains.
    fn withdraw_active_elicitation(
        &mut self,
        withdrawal: PlanQuestionWithdrawal,
        event: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        let reason = withdrawal.reason.trim();
        crate::error::ensure!(!reason.is_empty(), "question withdrawal reason is required");
        if self.active_plan_awaits_input()? {
            let mut plan = self.active_elicitation_plan()?;
            let elicitation = plan
                .elicitation
                .take()
                .context("active plan has no elicitation state")?;
            let now_ms = self.clock.now_ms();
            for question in &elicitation.question_set.questions {
                plan.question_ledger.resolve(question, None, now_ms);
            }
            PlanStateMachine::apply(&mut plan, PlanEvent::FeedbackConsumed, now_ms)?;
            plan.generation.reset_no_progress();
            self.publish_plan(&plan)?;
            let lifecycle = PlanLifecycleRecord {
                title: plan.title.clone(),
                anchor: Some(self.plan_exchange_anchor(&plan.id)?),
                id: Uuid::new_v4().to_string(),
                session_id: self.session.id.clone(),
                plan_id: plan.id.clone(),
                kind: PlanLifecycleKind::QuestionWithdrawn,
                model_revision: plan.model_revision,
                user_revision: plan.user_revision,
                overall_comment: None,
                annotation: Vec::new(),
                question: Some(elicitation.question_set),
                answer: Some(reason.to_owned()),
                created_at_ms: self.clock.now_ms(),
            };
            self.store.save_plan_lifecycle(&lifecycle)?;
            event.push(self.event(
                forge_protocol::contract::SessionEventName::PlanQuestionWithdrawn,
                PlanLifecycle {
                    plan: Some(&plan),
                    lifecycle: Some(&lifecycle),
                },
            )?);
            return Ok(());
        }
        let mut interaction = self.active_interaction_elicitation()?;
        interaction.set_awaiting_input(false);
        interaction.set_elicitation(None);
        self.store
            .settle_interaction_question(&interaction, Some(reason), self.clock.now_ms())?;
        event.push(self.event(
            forge_protocol::contract::SessionEventName::QuestionWithdrawn,
            ExchangeReason {
                exchange_id: &interaction.id,
                reason,
            },
        )?);
        Ok(())
    }

    /// Replace the pending owner question set when a clarification turn asks again.
    fn replace_active_elicitation(
        &mut self,
        question: PlanQuestionSet,
        event: &mut Vec<SessionEvent>,
    ) -> Result<bool> {
        if self.active_plan_awaits_input()? {
            let mut plan = self.active_elicitation_plan()?;
            let Some(question) = plan.question_ledger.unresolved(question) else {
                return Ok(true);
            };
            plan.elicitation
                .as_mut()
                .context("active plan has no elicitation state")?
                .replace_question_set(question.clone());
            plan.updated_at_ms = self.clock.now_ms();
            self.publish_plan(&plan)?;
            let lifecycle = PlanLifecycleRecord {
                title: plan.title.clone(),
                anchor: Some(self.plan_exchange_anchor(&plan.id)?),
                id: Uuid::new_v4().to_string(),
                session_id: self.session.id.clone(),
                plan_id: plan.id.clone(),
                kind: PlanLifecycleKind::QuestionAsked,
                model_revision: plan.model_revision,
                user_revision: plan.user_revision,
                overall_comment: None,
                annotation: Vec::new(),
                question: Some(question.clone()),
                answer: None,
                created_at_ms: self.clock.now_ms(),
            };
            self.store.save_plan_lifecycle(&lifecycle)?;
            event.push(self.event(
                forge_protocol::contract::SessionEventName::PlanQuestion,
                PlanQuestionEvent {
                    plan: &plan,
                    lifecycle: &lifecycle,
                    question: &question,
                },
            )?);
            return Ok(true);
        }
        let Some(mut owner) = self.find_active_interaction_elicitation()? else {
            return Ok(false);
        };
        owner
            .elicitation_mut()
            .context("active interaction has no elicitation state")?
            .replace_question_set(question);
        self.store
            .save_interaction_question(&owner, self.clock.now_ms())?;
        event.push(self.event(
            forge_protocol::contract::SessionEventName::Question,
            QuestionEvent {
                owner: "interaction",
                plan_id: None,
                exchange_id: &owner.id,
                elicitation: owner.elicitation(),
            },
        )?);
        Ok(true)
    }

    fn active_plan_awaits_input(&self) -> Result<bool> {
        Ok(self
            .observer
            .admission
            .runtime()?
            .active_plan
            .as_deref()
            .is_some_and(|plan| {
                plan.state == PlanState::AwaitingInput && plan.elicitation.is_some()
            }))
    }

    fn active_plan_has_review_questions(&self) -> Result<bool> {
        Ok(self
            .observer
            .admission
            .runtime()?
            .active_plan
            .as_deref()
            .is_some_and(|plan| plan.review_questions().is_some()))
    }

    fn active_plan_review(&self) -> Result<PlanRecord> {
        let runtime = self.observer.admission.runtime()?;
        let plan = runtime.active_plan.as_deref().context("no active plan")?;
        crate::error::ensure!(
            plan.review_questions().is_some(),
            "active plan has no review questions"
        );
        Ok(plan.clone())
    }

    fn active_interaction_elicitation(&self) -> Result<Exchange> {
        self.find_active_interaction_elicitation()?
            .context("no interaction awaits user input")
    }

    fn find_active_interaction_elicitation(&self) -> Result<Option<Exchange>> {
        self.store.pending_exchange(&self.session.id)
    }

    /// Capture the owning planning exchange for a user review or question action.
    fn plan_exchange_anchor(&self, plan_id: &str) -> Result<crate::plan::ExchangeAnchor> {
        if let Some(anchor) = self
            .store
            .list_plan_lifecycle(&self.session.id)?
            .into_iter()
            .rev()
            .filter(|lifecycle| lifecycle.plan_id == plan_id)
            .find_map(|lifecycle| lifecycle.anchor)
        {
            return Ok(anchor);
        }
        let exchange = self
            .store
            .latest_exchange(&self.session.id)?
            .context("planning event has no owning exchange")?;
        Ok(crate::plan::ExchangeAnchor::capture(&exchange))
    }

    async fn continue_question(&mut self) -> Result<(CommandReply, Vec<SessionEvent>)> {
        if self.active_plan_has_review_questions()? {
            return self.continue_plan_review().await;
        }
        if self.active_plan_awaits_input()? {
            crate::error::bail!("plan questions must continue through the session command owner");
        }
        let mut interaction = self.active_interaction_elicitation()?;
        let elicitation = interaction
            .take_elicitation()
            .context("active interaction has no elicitation state")?;
        let feedback = elicitation.feedback();
        if interaction.check_setup.is_some()
            && elicitation.answer.iter().any(|answer| {
                answer.source == crate::session::ResolutionSource::User
                    && !matches!(answer.response, PlanQuestionResponse::Skipped)
            })
        {
            interaction.check_setup = Some(crate::checks::CheckSetupState::Reviewed);
        }
        interaction.set_awaiting_input(false);
        interaction.node_list.visit_mut(|node| {
            if let ExchangeNode::QuestionPresented {
                question, answer, ..
            } = node
                && question.id == elicitation.question_set.id
            {
                *answer = Some(feedback.as_str().into());
            }
        });
        interaction.append_question_input(
            crate::exchange::InputIntent::Answer,
            feedback.clone(),
            crate::exchange::QuestionInput {
                set_id: elicitation.question_set.id.clone(),
                question_id: None,
                answer: elicitation.answer.clone(),
            },
            self.clock.now_ms(),
        )?;
        self.store
            .settle_interaction_question(&interaction, None, self.clock.now_ms())?;
        let prompt = ProviderInput::new(match crate::plan::resolved_questions(&elicitation) {
            Some(answers) => forge_provider_api::forge::TurnInput::new(
                forge_provider_api::forge::TurnKind::WorkflowAnswers { answers },
            ),
            None => crate::plan::task_step(forge_provider_api::forge::TaskStep::AnswersResolved),
        });
        let (value, mut event) = if matches!(
            self.task_prompt_mode()?,
            PromptMode::Plan | PromptMode::PlanDiscussion
        ) {
            self.run_planning_interaction(prompt, None).await?
        } else {
            self.run_interaction(prompt, PromptMode::Chat, None).await?
        };
        event.insert(
            0,
            self.event(
                forge_protocol::contract::SessionEventName::QuestionAnswered,
                QuestionAnswered {
                    exchange_id: &interaction.id,
                    question: &elicitation.question_set,
                    answer: &elicitation.answer,
                },
            )?,
        );
        Ok((value, event))
    }

    /// Publish canonical input ownership after a durable state transition.
    pub(crate) fn refresh_input_schedule(&self) -> Result<()> {
        let runtime = self.observer.admission.runtime()?;
        let plan = runtime.active_plan.as_deref();
        let plan_input = plan
            .filter(|plan| plan.state == PlanState::AwaitingInput)
            .and_then(|plan| {
                plan.elicitation
                    .as_ref()
                    .map(|input| (format!("plan:{}", plan.id), input))
            });
        let interaction = plan_input
            .is_none()
            .then(|| self.questions.latest_interaction())
            .flatten();
        let input = plan_input.or_else(|| {
            interaction
                .as_ref()
                .map(|(id, input)| (format!("exchange:{id}"), input))
        });
        let next = crate::session::InputSchedule {
            identity: input
                .as_ref()
                .map(|(owner, input)| format!("{owner}:{}", input.question_set.id)),
            deadline: input.as_ref().and_then(|(_, input)| input.deadline.clone()),
            question_revision: input.as_ref().map(|(_, input)| input.revision),
            approval_allowed: input.is_none()
                && plan.is_none_or(|plan| plan.review_questions().is_none()),
            ..Default::default()
        };
        self.observer
            .input_schedule
            .send_if_modified(|current| current.update(next, self.clock.now_ms()));
        Ok(())
    }

    /// Revalidate timeout evidence only when the exchange owner considers automatic work eligible.
    pub(crate) fn approval_timeout_ready(&mut self, revision: u64) -> Result<bool> {
        self.refresh_input_schedule()?;
        let current = self.observer.input_schedule.borrow();
        if current.revision != revision
            || !current.approval_allowed
            || self.turn_cancellation.is_requested()
        {
            return Ok(false);
        }
        let owner = crate::provider::ThreadOwner::root(&self.session.id);
        Ok(!self.active_plan_has_review_questions()?
            && self.permission_coordinator.has_timeout_feedback(&owner)?)
    }

    fn active_elicitation_plan(&self) -> Result<PlanRecord> {
        let runtime = self.observer.admission.runtime()?;
        let plan = runtime.active_plan.as_deref().context("no active plan")?;
        crate::error::ensure!(
            plan.state == PlanState::AwaitingInput && plan.elicitation.is_some(),
            "active plan is not awaiting planning input"
        );
        Ok(plan.clone())
    }

    async fn run_interaction(
        &mut self,
        input: ProviderInput,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let text = input.text();
        let result = self
            .run_interaction_input(text, mode, admission, input)
            .await?;
        if mode == PromptMode::Chat && !self.question_discussion {
            self.advance_configured_plan_now(None)?;
        }
        Ok(result)
    }

    async fn run_planning_interaction(
        &mut self,
        prompt: ProviderInput,
        admission: Option<ExchangeAdmission>,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let task = self
            .task_controller
            .current()?
            .context("planning requires an active task")?;
        let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            crate::error::bail!("planning requires a Plan task");
        };
        let mode = if plan.artifact.state == PlanState::AwaitingReview {
            PromptMode::PlanDiscussion
        } else {
            PromptMode::Plan
        };
        let result = self.run_interaction(prompt, mode, admission).await;
        if let Err(error) = &result
            && !matches!(error.kind(), crate::error::HarnessError::TurnCancelled(_))
            && let Some(current) = self.task_controller.current()?
            && task.permit().validate_observation(Some(&current)).is_ok()
            && let Err(persistence) = self.task_controller.apply(
                &mut self.store,
                &current.permit(),
                crate::task::TaskEvent::PlanGenerationFailed,
                self.clock.now_ms(),
            )
            && !matches!(persistence.kind(), crate::error::HarnessError::StaleTask(_))
        {
            return Err(persistence).context("persist planning failure");
        }
        result
    }

    async fn run_interaction_input(
        &mut self,
        text: String,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
        input: ProviderInput,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        self.context_usage_fresh = false;
        Box::pin(self.run_interaction_input_inner(text, mode, admission, input)).await
    }

    async fn settle_automatic_checks(
        &mut self,
        mut result: (CommandReply, Vec<SessionEvent>),
        mode: PromptMode,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        use crate::checks::{AutomaticChecks, CheckState, RunRequest};
        if !matches!(
            mode,
            PromptMode::Chat | PromptMode::RequestChanges | PromptMode::GoalContinuation
        ) || self.check_setup
            || self.questions.has_interaction()
        {
            return Ok(result);
        }
        let Some(mut interaction) = self.store.latest_exchange(&self.session.id)? else {
            return Ok(result);
        };
        if interaction.state() != ExchangeState::Complete
            || interaction.awaiting_input()
            || interaction.check_setup.is_some()
        {
            return Ok(result);
        }
        if self.task_controller.current()?.is_some() {
            return Ok(result);
        }
        let settings = crate::settings::SettingsStore::open(&self.data_root)?;
        let check_settings = settings
            .get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?
            .desired;
        if !check_settings.automatic_checks_enabled() {
            self.observer.completion_queue.finish()?;
            return Ok(result);
        }
        if !self.automatic_check_configuration_available()? {
            return Ok(result);
        }
        let Some(change_owner) = interaction.check_owner.clone() else {
            return Ok(result);
        };
        let owner = change_owner.clone();
        let mut automatic = AutomaticChecks::open(&self.check_runner.root, &owner)?;
        let timing = check_settings.check_timing.unwrap_or_default();
        if self
            .observer
            .completion_queue
            .defer(timing, &change_owner)?
        {
            automatic.pending = true;
            automatic.save()?;
            CheckSettlement::Deferred {
                checks_deferred: true,
            }
            .attach(&mut result.0)?;
            return Ok(result);
        }
        loop {
            if !settings
                .get(
                    &self.session.workspace,
                    &self.session.id,
                    &self.session.provider,
                )?
                .desired
                .automatic_checks_enabled()
            {
                automatic.pending = false;
                automatic.blocked = None;
                automatic.delivered.clear();
                automatic.repair_prompt = None;
                automatic.repair_exchange = None;
                automatic.save()?;
                self.observer.completion_queue.finish()?;
                return Ok(result);
            }
            if self.turn_cancellation.is_requested() {
                return Err(crate::error::HarnessError::from(TurnCancelled));
            }
            if let Some(id) = self.check_runner.active()? {
                self.check_runner.status(&id, 30_000, false).await?;
                continue;
            }
            let mut run = self.check_runner.prepare_request(
                self.store
                    .capture_timeline_owner(&self.session.id, &interaction.id)?,
                RunRequest::default(),
                None,
                self.session.shell,
                "Automatic completion checks".into(),
            )?;
            if !run
                .commands
                .iter()
                .any(|command| command.state != CheckState::Skipped)
            {
                self.observer.completion_queue.finish()?;
                automatic.pending = false;
                automatic.blocked = None;
                automatic.delivered.clear();
                automatic.repair_prompt = None;
                automatic.repair_exchange = None;
                automatic.save()?;
                return Ok(result);
            }
            automatic.pending = true;
            automatic.save()?;
            run.context.automatic = true;
            let check_scope = interaction
                .turn
                .last()
                .map(|turn| turn.provider().scope.clone());
            let run = self
                .check_runner
                .run(
                    run,
                    self.event_sink.clone(),
                    Some(self.turn_cancellation.subscribe()),
                    None,
                )
                .await?;
            if let Some(scope) = &check_scope {
                self.refresh_settlement(&mut interaction, scope).await?;
            }
            if run.state == CheckState::Interrupted {
                return Err(crate::error::HarnessError::from(TurnCancelled));
            }
            if !settings
                .get(
                    &self.session.workspace,
                    &self.session.id,
                    &self.session.provider,
                )?
                .desired
                .automatic_checks_enabled()
            {
                continue;
            }
            if run.state == CheckState::Stale {
                continue;
            }
            let repair = automatic.observe(&run)?;
            if matches!(run.state, CheckState::Stopped | CheckState::ExecutionError) {
                CheckSettlement::Finished {
                    automatic_checks: AutomaticCheckStatus::Running {
                        run_id: run.id.to_string(),
                        state: run.state,
                    },
                }
                .attach(&mut result.0)?;
                return Ok(result);
            }
            if let Some(reason) = &automatic.blocked {
                self.emit_session_update(
                    SessionUpdate::Diagnostic {
                        diagnostic: publication::DiagnosticView {
                            kind: forge_provider_api::ProviderFailureKind::Unknown,
                            message: forge_provider_api::SanitizedMessage::new(reason.clone())
                                .expect("host diagnostic is nonempty"),
                            severity: publication::DiagnosticSeverity::Warning,
                            scope: crate::provider::EventScope::Binding {
                                thread_id: forge_provider_api::ThreadId::from(
                                    crate::provider::ThreadOwner::root(&self.session.id),
                                ),
                            },
                            native_scope: forge_provider_api::WarningScope::Provider,
                        },
                    },
                    &mut result.1,
                )
                .await?;
                CheckSettlement::Finished {
                    automatic_checks: AutomaticCheckStatus::Blocked {
                        run_id: run.id.to_string(),
                        blocked: reason.to_owned(),
                    },
                }
                .attach(&mut result.0)?;
                return Ok(result);
            }
            let Some(prompt) = repair else {
                self.observer.completion_queue.finish()?;
                CheckSettlement::Finished {
                    automatic_checks: AutomaticCheckStatus::Running {
                        run_id: run.id.to_string(),
                        state: run.state,
                    },
                }
                .attach(&mut result.0)?;
                return Ok(result);
            };
            let mut admission = ExchangeAdmission::chat(String::new());
            admission.check_owner = Some(change_owner.clone());
            admission.automatic_owner = Some(owner.clone());
            let input = ProviderInput::kind(forge_provider_api::forge::TurnKind::CheckRepair {
                repair: prompt,
            });
            let repaired = Box::pin(self.run_interaction_input_inner(
                input.text(),
                PromptMode::Chat,
                Some(admission),
                input,
            ))
            .await?;
            result.0 = repaired.0;
            result.1.extend(repaired.1);
            let latest = self
                .store
                .latest_exchange(&self.session.id)?
                .context("repair exchange disappeared")?;
            automatic.repair_exchange = Some(latest.id.clone());
            automatic.save()?;
            if latest.state() != ExchangeState::Complete
                || latest.awaiting_input()
                || self.questions.has_interaction()
            {
                return Ok(result);
            }
        }
    }

    /// Start checkpoint acquisition and tool gating without awaiting the worker.
    fn begin_exchange_runtime(&mut self, interaction: &mut Exchange, now_ms: i64) -> Result<()> {
        self.require_restore_recovered()?;
        self.reported_edits = Some(reported_edits::RootEdits::open(interaction));
        let tool_gate = self
            .checkpoint
            .as_ref()
            .map(|_| crate::checkpoint::ToolGate::new());
        let checkpoint = self.checkpoint.clone().map(|checkpoint| {
            let objects = self.store.objects.clone();
            let repositories = Arc::clone(&self.repositories);
            let session_id = self.session.id.clone();
            crate::checkpoint::CheckpointTask(tokio::spawn(async move {
                checkpoint
                    .capture(&objects, &repositories, &session_id, now_ms)
                    .await
                    .map_err(
                        |source| crate::checkpoint::CheckpointFailure::SnapshotCapture {
                            source: Box::new(source),
                        },
                    )
            }))
        });
        self.active_wait_projection = None;
        self.exchange_runtime = Some(ExchangeRuntime {
            access_label: None,
            task_permit: self
                .task_controller
                .current()?
                .filter(|task| task.entry_accepted())
                .map(|task| task.permit()),
            checkpoint,
            tool_gate,
            exchange_id: interaction.id.clone(),
            waiting: None,
            last_turn_input: None,
            retraction_eligibility: RetractionEligibility::for_opening(&interaction.opening),
            invocation_output: None,
            active_wait: None,
        });
        Ok(())
    }

    pub(crate) fn finish_initial_checkpoint(
        &mut self,
        runtime: &mut ExchangeRuntime,
        interaction: &mut Exchange,
        result: Result<crate::checkpoint::CheckpointRecord>,
    ) -> Result<()> {
        runtime.checkpoint.take();
        let saved = result.and_then(|mut checkpoint| {
            crate::error::ensure!(crate::workspace::same(&checkpoint.workspace, &self.session.workspace),
                "initial checkpoint crossed a worktree boundary");
            let task = self.task_controller.current()?.filter(|task| runtime.task_permit.as_ref()
                .is_some_and(|permit| permit.task_id() == &task.id));
            let execution = task.as_ref().and_then(|task| match &task.workflow {
                crate::task::WorkflowSnapshot::Implement { execution } => Some(execution),
                _ => None,
            });
            let queued_owner = if execution.is_none() {
                self.observer.completion_queue.owner()?
            } else {
                None
            };
            // Every exchange of the selected task shares the task's change baseline, including the
            // exchange that delivers the task's still-pending input, whose permit is withheld until
            // delivery is accepted. Otherwise that exchange would start a new baseline and drop
            // changes an earlier, cancelled turn of the same task made.
            let task_owner = self
                .task_controller
                .current()?
                .map(|task| task.id.as_str().to_owned());
            let owner = interaction
                .check_owner
                .as_ref()
                .or(queued_owner.as_ref())
                .or(task_owner.as_ref())
                .unwrap_or(&interaction.id)
                .clone();
            checkpoint.id = self.store.checkpoint_identity(&checkpoint)?;
            let checkpoint_id = self.store.save_initial_checkpoint(&checkpoint, interaction, &owner)?;
            let checkpoint = Arc::new(checkpoint);
            self.resident_workspace_baseline = Some(Arc::clone(&checkpoint));
            interaction.check_owner = Some(owner);
            interaction.checkpoint_before = Some(checkpoint_id.clone());
            if let Some(task) = task
                && matches!(&task.workflow, crate::task::WorkflowSnapshot::Implement { execution } if execution.record.baseline_checkpoint.is_none())
            {
                self.task_controller.apply(&mut self.store, &task.permit(),
                    crate::task::TaskEvent::ExecutionBaselineCaptured(checkpoint_id), self.clock.now_ms())?;
                self.resident_task_checkpoint = Some(Arc::clone(&checkpoint));
            }
            if let Some(task) = self.task_controller.current()?
                && matches!(&task.workflow, crate::task::WorkflowSnapshot::Goal { goal } if goal.observed_checkpoint.is_none())
            {
                self.task_controller.apply(
                    &mut self.store,
                    &task.permit(),
                    crate::task::TaskEvent::GoalWorkspaceObserved(
                        interaction.checkpoint_before.clone().context("goal opening checkpoint is missing")?,
                    ),
                    self.clock.now_ms(),
                )?;
                self.resident_task_checkpoint = Some(checkpoint);
            }
            Ok(())
        });
        if let Some(gate) = &runtime.tool_gate {
            gate.complete(
                saved
                    .as_ref()
                    .map(|_| ())
                    .map_err(|_| crate::checkpoint::CheckpointGateError::Persistence),
            );
        }
        saved
    }

    async fn collect_initial_checkpoint(
        &mut self,
        runtime: &mut ExchangeRuntime,
        interaction: &mut Exchange,
    ) -> Result<()> {
        let Some(task) = runtime.checkpoint.as_mut() else {
            return Ok(());
        };
        let result = (&mut task.0)
            .await
            .context("checkpoint worker failed")
            .and_then(|result| result.map_err(crate::error::HarnessError::from));
        self.finish_initial_checkpoint(runtime, interaction, result)
    }

    async fn collect_active_initial_checkpoint(
        &mut self,
        interaction: &mut Exchange,
    ) -> Result<()> {
        if !self.exchange_runtime.as_ref().is_some_and(|runtime| {
            runtime.exchange_id == interaction.id && runtime.checkpoint.is_some()
        }) {
            return Ok(());
        }
        let mut runtime = self.exchange_runtime.take().expect("checked runtime");
        let result = self
            .collect_initial_checkpoint(&mut runtime, interaction)
            .await;
        self.exchange_runtime = Some(runtime);
        result
    }

    fn resume_exchange_runtime(&mut self, interaction: &Exchange) -> Result<()> {
        self.require_restore_recovered()?;
        if self
            .reported_edits
            .as_ref()
            .is_some_and(|edits| edits.owner != interaction.id)
        {
            self.reported_edits = None;
        }
        self.exchange_runtime = Some(ExchangeRuntime {
            access_label: None,
            task_permit: self
                .task_controller
                .current()?
                .filter(|task| task.entry_accepted())
                .map(|task| task.permit()),
            checkpoint: None,
            tool_gate: None,
            exchange_id: interaction.id.clone(),
            waiting: None,
            last_turn_input: None,
            retraction_eligibility: RetractionEligibility::Consumed,
            invocation_output: None,
            active_wait: None,
        });
        Ok(())
    }

    /// Revoke question delivery before native cancellation can release its waiting tools.
    pub(crate) fn cancel_question_delivery(&mut self) -> Result<Vec<String>> {
        let lost = self.revoke_question_delivery()?;
        self.report_lost_questions(&lost)
    }

    /// Retry finalization without submitting provider input or replaying tool execution.
    async fn cancel_settled_execution(
        &mut self,
    ) -> Result<(CancellationReceipt, Vec<SessionEvent>)> {
        let mut event = Vec::new();
        let notice_owners = self.cancel_question_delivery()?;
        if !notice_owners.is_empty() {
            let patch = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .refresh_settled_task_notice_exchanges(&self.store, &notice_owners)?;
            if !patch.is_empty() {
                event.push(self.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    patch.notification(),
                )?);
            }
        }
        if self
            .current_goal()?
            .is_some_and(|goal| matches!(goal.state, GoalState::Active | GoalState::Paused))
        {
            let (_, goal_event) =
                self.commit_session_command(SessionCommand::pause(self.command_operation_id()))?;
            event.extend(goal_event);
        }
        if let Some(mut exchange) = self
            .store
            .exchange_in_state(&self.session.id, ExchangeState::Running)?
        {
            crate::error::ensure!(
                exchange.execution_started_at_ms().is_none()
                    && exchange
                        .turn
                        .iter()
                        .all(|turn| turn.state() != crate::turn::TurnState::Running),
                "execution must settle before idle cancellation"
            );
            exchange.begin_finalization(
                crate::exchange::ExchangeOutcome::Cancelled,
                self.clock.now_ms(),
            )?;
            self.store
                .save_event_finalization(&exchange, self.clock.now_ms())?;
        }
        let (result, finalization_event) = self.retry_finalization().await?;
        event.extend(finalization_event);
        Ok((result, event))
    }

    async fn retry_finalization(&mut self) -> Result<(CancellationReceipt, Vec<SessionEvent>)> {
        let Some(exchange) = self.settle_finalizing_exchange().await? else {
            return Ok((
                CancellationReceipt {
                    cancel_requested: true,
                    finalized_exchange_id: None,
                },
                Vec::new(),
            ));
        };
        let result = CancellationReceipt {
            cancel_requested: true,
            finalized_exchange_id: Some(exchange.id.clone()),
        };
        let mut events = vec![self.event(
            forge_protocol::contract::SessionEventName::ExchangeComplete,
            ExchangeStatus {
                id: &exchange.id,
                state: exchange.state(),
            },
        )?];
        {
            self.publish_indexed_settlement(exchange, &mut events)?;
        }
        Ok((result, events))
    }

    async fn settle_finalizing_exchange(&mut self) -> Result<Option<Exchange>> {
        let Some(mut exchange) = self.owner_finalizing_exchange()? else {
            return Ok(None);
        };
        if let Err(error) = self
            .require_settled_resident_descendants(&exchange)
            .context("finalization retry requires settled child work")
        {
            exchange.finalization_error = Some(crate::broker::display_error_chain(&error));
            self.store
                .save_event_finalization(&exchange, self.clock.now_ms())?;
            return Err(error);
        }
        let outcome = exchange
            .finalization_outcome()
            .context("finalization outcome is missing")?;
        Box::pin(self.capture_final_checkpoint(&mut exchange, outcome)).await?;
        self.exchange_runtime = None;
        self.save_session()?;
        Ok(Some(exchange))
    }

    async fn capture_final_checkpoint(
        &mut self,
        interaction: &mut Exchange,
        outcome: crate::exchange::ExchangeOutcome,
    ) -> Result<Option<String>> {
        self.persist_finalization_entry(interaction, outcome, self.clock.now_ms())?;
        let scope = interaction
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone());
        if let Some(scope) = &scope {
            self.host_settlement.begin_settlement(scope);
        }
        let result: Result<Option<String>> = async {
            if let Some(scope) = &scope {
                self.refresh_settlement(interaction, scope).await?;
            }
            let outcome = interaction.finalization_outcome().unwrap_or(outcome);
            self.require_settled_resident_descendants(interaction)
                .context("checkpoint save requires settled child work")?;
            if outcome == crate::exchange::ExchangeOutcome::Cancelled
                && let Some(runtime) = self.exchange_runtime.as_mut().filter(|runtime| {
                    runtime.exchange_id == interaction.id && runtime.tools_blocked()
                })
            {
                runtime
                    .tool_gate
                    .as_ref()
                    .expect("blocked tool gate")
                    .complete(Err(crate::checkpoint::CheckpointGateError::OwnerEnded));
                runtime.checkpoint.take();
            } else if self.checkpoint.is_none() {
                let mut changes = crate::exchange::ProviderDiffBuilder::default();
                self.visit_provider_exchanges(interaction, |_, exchange| changes.record(exchange))?;
                interaction.attributed_diff_text = changes.finish();
                interaction.attributed_matches_checkpoint = false;
            } else {
                self.collect_active_initial_checkpoint(interaction).await?;
                let captured = match self.prepare_final_checkpoint(interaction, outcome) {
                    Ok(capture) => capture.run().await,
                    Err(error) => Err(error),
                };
                if let Some(scope) = &scope {
                    self.refresh_settlement(interaction, scope).await?;
                }
                match captured
                    .and_then(|capture| self.commit_final_checkpoint(interaction, capture))
                {
                    Ok(FinalCheckpointCommit::Committed(id)) => return Ok(Some(id)),
                    Ok(FinalCheckpointCommit::Stale) => {
                        interaction.finalization_error =
                            Some("closing checkpoint became stale".into());
                    }
                    Err(error) if interaction.is_finished() => return Err(error),
                    Err(error) => {
                        interaction.finalization_error =
                            Some(crate::broker::display_error_chain(&error))
                    }
                }
            }
            self.require_settled_resident_descendants(interaction)?;
            self.prepare_agent_totals(interaction)?;
            let outcome = interaction.finalization_outcome().unwrap_or(outcome);
            interaction.commit_finish(outcome, self.clock.now_ms(), |closed, _| {
                self.store.save_event_exchange_close(closed)
            })?;
            self.reported_edits.take();
            self.resident_workspace_baseline.take();
            self.remember_following_usage(interaction);
            Ok(None)
        }
        .await;
        if let Some(scope) = &scope {
            self.host_settlement.end_settlement(scope);
        }
        result
    }

    fn interaction_provider_change_index(
        &self,
        interaction: &Exchange,
    ) -> Result<ProviderChangeIndex> {
        let mut index = ProviderChangeIndex::default();
        self.visit_provider_exchanges(interaction, |_, exchange| index.record(exchange))?;
        Ok(index)
    }

    fn visit_provider_exchanges(
        &self,
        interaction: &Exchange,
        mut visit: impl FnMut(Option<&str>, &Exchange),
    ) -> Result<()> {
        use crate::storage::{DescendantObligation, DescendantUnsettled};

        let children = |exchange: &Exchange| {
            exchange
                .node_list
                .iter()
                .filter_map(|node| match node {
                    ExchangeNode::AgentReference { agent } => Some((
                        exchange.id.clone(),
                        agent.child_agent_id.clone(),
                        agent.child_exchange_id.clone(),
                    )),
                    _ => None,
                })
                .collect::<Vec<_>>()
        };
        visit(None, interaction);
        let mut pending = children(interaction);
        if pending.is_empty() {
            return Ok(());
        }
        let presentation = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        let mut visited = HashSet::new();
        visited.insert(interaction.id.clone());
        while let Some((parent_id, child_session_id, exchange_id)) = pending.pop() {
            if !visited.insert(exchange_id.clone()) {
                continue;
            }
            let record = presentation.resident_exchange(&exchange_id);
            // A managed route identifies a child session whose primary agent owns the exchange.
            let agent_id = forge_thread_identity::primary_agent_id(&child_session_id);
            let obligation = match record {
                None => Some(DescendantObligation::Missing),
                Some(child)
                    if child.session_id != child_session_id || child.agent_id != agent_id =>
                {
                    Some(DescendantObligation::OwnerMismatch)
                }
                Some(_) => None,
            };
            if let Some(obligation) = obligation {
                return Err(DescendantUnsettled {
                    parent_exchange_id: Some(parent_id),
                    agent_id,
                    exchange_id,
                    state: record.map(Exchange::state),
                    obligation,
                }
                .into());
            }
            let record = record.expect("validated resident assignment");
            visit(Some(&parent_id), record);
            pending.extend(children(record));
        }
        Ok(())
    }

    /// Snapshot native counters without traversing the parent transcript.
    fn prepare_agent_totals(&self, parent: &mut Exchange) -> Result<()> {
        self.observed_children.apply_totals(parent);
        let runtime = self.observer.admission.runtime()?;
        parent.metrics.question_counts = Some(
            self.questions
                .decision_counts(parent, runtime.active_plan.as_deref()),
        );
        Ok(())
    }

    /// Confirm child settlement from retained executions while the parent still owns them.
    fn require_settled_resident_descendants(&self, parent: &Exchange) -> Result<()> {
        use crate::storage::{DescendantObligation, DescendantUnsettled};

        let mut unresolved = None;
        self.visit_provider_exchanges(parent, |parent_id, exchange| {
            let Some(parent_id) = parent_id else { return };
            let obligation = if exchange
                .turn
                .iter()
                .any(|turn| turn.completed_at_ms().is_none())
            {
                Some(DescendantObligation::RunningTurn)
            } else if !exchange.is_finished() {
                Some(DescendantObligation::Unfinished)
            } else {
                None
            };
            if let Some(obligation) = obligation {
                unresolved.get_or_insert_with(|| DescendantUnsettled {
                    parent_exchange_id: Some(parent_id.to_owned()),
                    agent_id: exchange.agent_id.clone(),
                    exchange_id: exchange.id.clone(),
                    state: Some(exchange.state()),
                    obligation,
                });
            }
        })?;
        if let Some(unsettled) = unresolved {
            return Err(unsettled.into());
        }
        Ok(())
    }

    /// Transfer one active exchange runtime to a service-owned foreground transaction.
    fn begin_owned_foreground(
        &mut self,
        staged_interaction: &mut Option<execution::admission::StagedInteraction>,
        scope: crate::provider::InvocationScope,
        pending_message_ids: Arc<[String]>,
    ) -> Result<OwnedForegroundTransaction> {
        let interaction = &staged_interaction
            .as_ref()
            .context("staged interaction is missing")?
            .exchange;
        crate::error::ensure!(
            scope.owner() == crate::provider::ThreadOwner::root(&self.session.id)
                && scope.exchange_id
                    == forge_provider_api::ExchangeId::from(interaction.id.as_str()),
            "foreground transaction crosses execution ownership"
        );
        let runtime = self
            .exchange_runtime
            .as_ref()
            .context("active interaction timeline is missing")?;
        crate::error::ensure!(
            runtime.exchange_id == interaction.id,
            "foreground runtime belongs to another exchange"
        );
        if let Some(permit) = &runtime.task_permit {
            permit.validate(self.task_controller.current()?.as_ref())?;
        }
        let interaction = staged_interaction
            .take()
            .expect("staged interaction validated above")
            .exchange;
        let mut runtime = self
            .exchange_runtime
            .take()
            .expect("runtime validated above");
        runtime.waiting.take();
        Ok(OwnedForegroundTransaction {
            scope,
            pending_message_ids,
            interaction: crate::broker::ActiveExchange::new(interaction),
            runtime: Some(runtime),
        })
    }

    /// Apply one owned provider event and retain its independent presentation effects.
    pub(crate) fn apply_owned_foreground(
        &mut self,
        transaction: &mut OwnedForegroundTransaction,
        provider_event: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
    ) -> Result<(AppliedProviderEvent, Vec<SessionEvent>)> {
        if observed_agents::is_child(&provider_event) {
            return Ok((self.apply_observed_child(&provider_event)?, Vec::new()));
        }
        crate::error::ensure!(
            transaction.scope.owner() == crate::provider::ThreadOwner::root(&self.session.id)
                && provider_event.scope().owner() == transaction.scope.owner(),
            "foreground event crosses execution ownership"
        );
        let previous_invocation = provider_event
            .scope()
            .invocation()
            .filter(|scope| *scope != &transaction.scope);
        crate::error::ensure!(
            previous_invocation
                .is_none_or(|scope| transaction.interaction.record().has_invocation(scope)),
            "foreground event crosses invocation ownership"
        );
        let (receipt, pending_message_ids) = if previous_invocation.is_some() {
            (None, &[][..])
        } else {
            (receipt, transaction.pending_message_ids.as_ref())
        };
        let runtime = transaction
            .runtime
            .as_mut()
            .context("foreground transaction already committed")?;
        // Native facts remain attributable to this exact scope after its task ends.
        // Callback admission and continuation retain their separate authority checks.
        let mut events = Vec::new();
        let effects = transaction.interaction.apply_provider_event(
            self,
            runtime,
            provider_event,
            &mut events,
            receipt,
            pending_message_ids,
        )?;
        Ok((effects, events))
    }

    /// Apply one foreground observation and capture its unlocked publication job.
    pub(crate) fn apply_foreground_observation(
        &mut self,
        transaction: &mut ForegroundTransaction,
        observation: OwnerObservation,
    ) -> Result<PendingProviderDelivery> {
        let observation = match observation {
            OwnerObservation::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                let applied = self.apply_observed_file_change(&binding_id, &scope, &change)?;
                return self.prepare_provider_delivery(applied);
            }
            OwnerObservation::Event(event) => event,
            OwnerObservation::InputAcceptance {
                scope,
                receipt,
                presentation,
            } => {
                // An acceptance belongs to this exchange's input, not to one invocation: a steer
                // the provider refused is resent as a successor's prompt, and that continuation's
                // receipt is published under the successor invocation. Any invocation this
                // owner admitted for the exchange is this foreground's own.
                crate::error::ensure!(
                    scope == transaction.state.scope
                        || scope.owner() == transaction.state.scope.owner()
                            && scope.exchange_id == transaction.state.scope.exchange_id
                            && transaction.engine.admitted_invocation(&scope)?,
                    "acceptance receipt crosses foreground invocation"
                );
                let runtime = transaction
                    .state
                    .runtime
                    .as_mut()
                    .context("foreground runtime missing")?;
                let applied = transaction.state.interaction.apply_input_acceptance(
                    self,
                    runtime,
                    &scope,
                    &receipt,
                    &presentation,
                )?;
                return self.prepare_provider_delivery(applied);
            }
        };

        if observed_agents::is_child(&observation) {
            let applied = self.apply_observed_child(&observation)?;
            return self.prepare_provider_delivery(applied);
        }
        if let HarnessEvent::Native {
            source,
            scope,
            event,
        } = &observation
            && let ProviderEvent::Thread {
                thread_id,
                event: forge_provider_api::ThreadEvent::ContextUsage(report),
            } = event.as_ref()
        {
            let foreground = (transaction.finalization.is_none()
                && transaction.collection.is_none()
                && !transaction.failure_cleanup_active)
                .then_some(&mut transaction.state);
            let (notification, change) = ingest::thread::apply_context_report(
                self,
                &source.binding_id,
                scope,
                foreground,
                thread_id,
                report,
            )?;
            let change = change.map_or(
                crate::exchange::ExchangeChange::Unchanged,
                crate::exchange::ExchangeChange::Context,
            );
            let applied = publication::publish_change(
                self,
                transaction.state.interaction.record(),
                change,
                notification,
            )?;
            return self.prepare_provider_delivery(applied);
        }
        if let Some(scope) = observation.scope().invocation()
            && scope != &transaction.state.scope
            && !transaction.state.interaction.record().has_invocation(scope)
        {
            crate::error::ensure!(
                scope.owner() == transaction.state.scope.owner()
                    && scope.exchange_id == transaction.state.scope.exchange_id
                    && transaction.engine.admitted_invocation(scope)?,
                "foreground successor has no owner-issued invocation admission"
            );
            transaction.state.pending_message_ids =
                transaction.engine.pending_message_ids(scope)?;
            if let Some(runtime) = transaction.state.runtime.as_mut() {
                runtime.last_turn_input = Some((scope.clone(), transaction.request.input.clone()));
            }
            transaction.state.scope = scope.clone();
        }
        let retraction_boundary = match &observation {
            HarnessEvent::Native { scope, event, .. } => match event.as_ref() {
                ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(completed),
                    ..
                } if scope.invocation() == Some(&transaction.state.scope) => {
                    completed.result().checkpoint_id().cloned()
                }
                ProviderEvent::Provider { .. }
                | ProviderEvent::Thread { .. }
                | ProviderEvent::Turn { .. }
                | ProviderEvent::Item { .. }
                | ProviderEvent::Agent { .. } => None,
            },
            HarnessEvent::Host { .. } => None,
        };
        if let Some(runtime) = transaction.state.runtime.as_mut() {
            runtime.access_label = Some(transaction.request.access.abbreviation());
        }
        let receipt = transaction
            .request
            .submission
            .as_ref()
            .map(|submission| submission.receipt_id());
        let (applied, mut events) =
            self.apply_owned_foreground(&mut transaction.state, observation, receipt)?;
        if let Some(boundary) = retraction_boundary {
            transaction.retraction_boundary = Some((transaction.state.scope.clone(), boundary));
        }
        let mut delivery = self.prepare_provider_delivery(applied)?;
        events.append(&mut delivery.events);
        delivery.events = events;
        Ok(delivery)
    }

    /// Route an admitted user input to an owned native steer or the retained queue.
    pub(crate) fn prepare_foreground_input(
        &self,
        transaction: &mut ForegroundTransaction,
        input: crate::provider::SteerCommand,
    ) -> ForegroundAction {
        if self.capability.native_steer {
            let publication = Arc::new(tokio::sync::Notify::new());
            transaction.user_publication = Some(publication.clone());
            let mut flight = transaction.steering.pending_deliveries.retain();
            flight.publication = Some(publication);
            ForegroundAction::Effect(ForegroundJob::UserSteering {
                flight,
                engine: transaction.engine.clone(),
                scope: transaction.state.scope.clone(),
                input,
            })
        } else {
            transaction.steering.deferred.push_back(input);
            ForegroundAction::Wait
        }
    }

    /// Commit the initial checkpoint without opening a provider-scheduled successor.
    pub(crate) fn apply_foreground_checkpoint(
        &mut self,
        transaction: &mut ForegroundTransaction,
        result: Result<crate::checkpoint::CheckpointRecord>,
    ) -> Result<ForegroundAction> {
        let runtime = transaction
            .state
            .runtime
            .as_mut()
            .context("foreground runtime is missing")?;
        transaction
            .state
            .interaction
            .finish_initial_checkpoint(self, runtime, result)?;
        Ok(ForegroundAction::Wait)
    }

    /// Capture a plan scan as owned work that can run without the broker lock.
    pub(crate) fn prepare_foreground_control(
        &self,
        transaction: &ForegroundTransaction,
        control: crate::plan::execution::ExecutionControl,
    ) -> ForegroundAction {
        let crate::plan::execution::ExecutionControl {
            task_permit,
            scope,
            execution_id,
            generation,
            operation,
            response,
        } = control;
        let submission = matches!(
            &operation,
            crate::plan::execution::ExecutionOperation::Submit { .. }
        );
        let job = (|| {
            crate::error::ensure!(
                scope.thread_id == transaction.state.scope.thread_id
                    && scope.exchange_id == transaction.state.scope.exchange_id,
                "execution control belongs to another foreground"
            );
            self.prepare_execution_control(
                &execution_id,
                generation,
                &task_permit,
                operation,
                transaction.state.interaction.record(),
                &scope,
            )
        })();
        match job {
            Ok(job) => ForegroundAction::Effect(ForegroundJob::ExecutionControl {
                job: Box::new(job),
                response,
                submission,
            }),
            Err(error) => {
                let _ = response.send(Err(error));
                ForegroundAction::Wait
            }
        }
    }

    /// Apply evidence under the broker guard and stage a report capture if required.
    pub(crate) fn apply_foreground_control_evidence(
        &mut self,
        transaction: &mut ForegroundTransaction,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        submission: bool,
        result: Result<plan_execution::ExecutionControlEvidence>,
    ) -> Result<ForegroundAction> {
        let stage = result.and_then(|evidence| {
            transaction
                .state
                .interaction
                .apply_execution_control(self, evidence)
        });
        match stage {
            Ok(plan_execution::ExecutionControlStage::Report(job)) => Ok(ForegroundAction::Effect(
                ForegroundJob::ExecutionControlReport {
                    job,
                    response,
                    submission,
                },
            )),
            Ok(plan_execution::ExecutionControlStage::Pending(pending)) => {
                let result = (|| -> Result<ExecutionControlReply> {
                    crate::error::ensure!(
                        transaction.pending_execution_phase.is_none(),
                        "a phase request is already pending"
                    );
                    let acknowledgement = pending.acknowledgement();
                    let authority = transaction
                        .task_authority
                        .clone()
                        .context("phase invocation authority is missing")?;
                    authority.seal_mutations(|| {
                        self.store.record_task_terminal_request(
                            &self.session.id,
                            pending.request_id(),
                            Some(pending.task_id()),
                            &pending,
                            None,
                        )?;
                        transaction.pending_execution_phase = Some(pending);
                        Ok(())
                    })?;
                    Ok(acknowledgement)
                })();
                let _ = response.send(result);
                Ok(ForegroundAction::Wait)
            }
            Ok(plan_execution::ExecutionControlStage::Complete(committed)) => {
                if submission
                    && committed.review_state == Some(PlanState::AwaitingReview)
                    && let Some(task) = self.task_controller.current()?
                    && let Some(authority) = &transaction.task_authority
                {
                    authority.advance(task.permit())?;
                }
                self.finish_foreground_control(
                    response,
                    transaction.state.interaction.record(),
                    Ok(*committed),
                )
            }
            Err(error) => self.finish_foreground_control(
                response,
                transaction.state.interaction.record(),
                Err(error),
            ),
        }
    }

    /// Commit report evidence and deliver the control result or open revision review.
    pub(crate) fn apply_foreground_control_report(
        &mut self,
        transaction: &mut ForegroundTransaction,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        submission: bool,
        result: Result<plan_execution::ExecutionControlReport>,
    ) -> Result<ForegroundAction> {
        match result {
            Ok(report) if !submission => {
                let result = (|| -> Result<ExecutionControlReply> {
                    crate::error::ensure!(
                        transaction.pending_execution_phase.is_none(),
                        "a phase request is already pending"
                    );
                    let pending = match self.defer_execution_control_report(report)? {
                        plan_execution::ReportDecision::Explain(detail) => return Ok(detail),
                        plan_execution::ReportDecision::Ready(pending) => pending,
                    };
                    let acknowledgement = pending.acknowledgement();
                    let authority = transaction
                        .task_authority
                        .clone()
                        .context("phase invocation authority is missing")?;
                    authority.seal_mutations(|| {
                        self.store.record_task_terminal_request(
                            &self.session.id,
                            pending.request_id(),
                            Some(pending.task_id()),
                            &pending,
                            None,
                        )?;
                        transaction.pending_execution_phase = Some(pending);
                        Ok(())
                    })?;
                    Ok(acknowledgement)
                })();
                let _ = response.send(result);
                Ok(ForegroundAction::Wait)
            }
            result => {
                let result = result.and_then(|report| {
                    transaction
                        .state
                        .interaction
                        .commit_execution_control_report(self, report)
                });
                self.finish_foreground_control(
                    response,
                    transaction.state.interaction.record(),
                    result,
                )
            }
        }
    }

    fn finish_foreground_control(
        &mut self,
        response: tokio::sync::oneshot::Sender<Result<ExecutionControlReply>>,
        interaction: &Exchange,
        result: Result<plan_execution::CommittedExecutionControl>,
    ) -> Result<ForegroundAction> {
        let committed = match result {
            Ok(committed) => committed,
            Err(error) => {
                let _ = response.send(Err(error));
                return Ok(ForegroundAction::Wait);
            }
        };
        let _ = response.send(Ok(committed.value));
        let patch = match committed
            .projection
            .map(|review| self.present_execution_review(interaction, review))
            .transpose()?
            .flatten()
        {
            Some(patch) => patch,
            None => self.reconcile_committed_live_interaction(interaction)?,
        };
        Ok(ForegroundAction::Effect(ForegroundJob::Publication(
            self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
        )))
    }

    /// Capture a plan scan as owned work that can run without the broker lock.
    pub(crate) fn prepare_foreground_scan(
        &self,
        transaction: &ForegroundTransaction,
    ) -> Result<ForegroundJob> {
        let execution_id = transaction
            .execution_id
            .as_deref()
            .context("foreground execution is missing")?;
        Ok(ForegroundJob::PlanScan(Box::new(
            self.prepare_execution_scan(execution_id)?,
        )))
    }

    /// Revalidate a completed scan and stage its ordered live updates.
    pub(crate) fn apply_foreground_scan(
        &mut self,
        transaction: &ForegroundTransaction,
        result: plan_execution::ExecutionScanResult,
    ) -> Result<ForegroundAction> {
        let Some(progress) = self.commit_execution_scan(
            &transaction.state.scope,
            result,
            transaction.plan_scan_hold(),
        )?
        else {
            return Ok(ForegroundAction::Wait);
        };
        let patch = self.publish_retained_root_status(transaction.state.interaction.record())?;
        let applied = AppliedProviderEvent::Effects(vec![
            AppliedProviderEvent::Timeline(patch),
            AppliedProviderEvent::Update(SessionUpdate::PlanProgress { progress }),
        ]);
        Ok(ForegroundAction::Effect(ForegroundJob::Publication(
            self.prepare_provider_delivery(applied)?,
        )))
    }

    /// Prepare ordered effects while holding broker state; delivery may run after releasing it.
    pub(crate) fn prepare_provider_delivery(
        &self,
        applied: AppliedProviderEvent,
    ) -> Result<PendingProviderDelivery> {
        let mut updates = Vec::new();
        let mut events = Vec::new();
        let mut pending = vec![applied];
        while let Some(effect) = pending.pop() {
            let (update, timeline) = match effect {
                AppliedProviderEvent::None => (None, None),
                AppliedProviderEvent::Update(update) => (Some(update), None),
                AppliedProviderEvent::Live(pending) => {
                    (Some(pending.update), Some(pending.timeline))
                }
                AppliedProviderEvent::Timeline(patch) => (None, Some(patch)),
                AppliedProviderEvent::Effects(effects) => {
                    pending.extend(effects.into_iter().rev());
                    continue;
                }
            };
            if let Some(update) = update {
                if update.wakes_input()
                    && let Some(wakeup) = &self.input_wakeup
                {
                    wakeup.notify_one();
                }
                if self.event_sink.is_none() {
                    events.push(publication::encode_session_event(
                        &self.session.id,
                        &update,
                    )?);
                }
                updates.push(update);
            }
            if let Some(patch) = timeline
                && !patch.is_empty()
            {
                if self.event_sink.is_none() {
                    events.push(self.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        patch.notification(),
                    )?);
                }
                updates.push(SessionUpdate::DocumentChanged { patch });
            }
        }
        Ok(PendingProviderDelivery {
            edits: self
                .reported_edits
                .as_ref()
                .and_then(|edits| edits.publication(&self.session.id, &self.presentation)),
            sink: self.event_sink.clone(),
            updates,
            events,
        })
    }

    /// Validate ownership and apply supported provider state without awaiting publication.
    pub(crate) fn apply_provider_event(
        &mut self,
        runtime: &mut ExchangeRuntime,
        interaction: &mut Exchange,
        observation: HarnessEvent,
        _events: &mut Vec<SessionEvent>,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &[String],
    ) -> Result<AppliedProviderEvent> {
        let scope = observation.scope();
        if scope.owner() != crate::provider::ThreadOwner::root(&self.session.id) {
            return self.apply_observed_child(&observation);
        }

        crate::error::ensure!(
            scope.owner() == crate::provider::ThreadOwner::root(&self.session.id),
            "root event crosses original owner"
        );
        if let Some(invocation) = scope.invocation() {
            crate::error::ensure!(
                invocation.exchange_id
                    == forge_provider_api::ExchangeId::from(interaction.id.as_str())
                    || interaction.has_invocation(invocation),
                "event has no owning exchange"
            );
        }
        match &observation {
            HarnessEvent::Native {
                source,
                scope,
                event,
            } => match event.as_ref() {
                ProviderEvent::Agent { .. } => self.apply_observed_child(&observation),
                ProviderEvent::Provider {
                    event: forge_provider_api::ProviderConnectionEvent::Unavailable(_),
                } => self.apply_observed_child(&observation),
                ProviderEvent::Provider {
                    event:
                        forge_provider_api::ProviderConnectionEvent::CapabilitiesChanged(manifest),
                } => {
                    if self.provider.binding_source_status(
                        &source.binding_id,
                        &scope.owner(),
                        None,
                    )? == crate::provider::NativeBindingStatus::Active
                    {
                        self.apply_effective_capabilities(manifest.clone())?;
                    }
                    Ok(AppliedProviderEvent::None)
                }
                ProviderEvent::Thread {
                    thread_id,
                    event: forge_provider_api::ThreadEvent::IdentityResolved(id),
                } => {
                    if self.provider.binding_source_status(
                        &source.binding_id,
                        &scope.owner(),
                        Some(thread_id),
                    )? == crate::provider::NativeBindingStatus::RetiredKnown
                    {
                        return Ok(AppliedProviderEvent::None);
                    }
                    self.retain_session_identity(&scope.owner(), id)?;
                    Ok(AppliedProviderEvent::None)
                }
                ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::CompactionUpdated { .. },
                    thread_id,
                } => {
                    if self.provider.binding_source_status(
                        &source.binding_id,
                        &scope.owner(),
                        Some(thread_id),
                    )? == crate::provider::NativeBindingStatus::RetiredKnown
                    {
                        return Ok(AppliedProviderEvent::None);
                    }
                    Ok(
                        match self.apply_compaction_observation(
                            runtime,
                            interaction,
                            observation,
                        )? {
                            Some(patch) => AppliedProviderEvent::Timeline(patch),
                            None => AppliedProviderEvent::None,
                        },
                    )
                }
                ProviderEvent::Thread {
                    thread_id,
                    event: forge_provider_api::ThreadEvent::ContextUsage(usage),
                } => {
                    let (notification, _) = ingest::thread::apply_context_report(
                        self,
                        &source.binding_id,
                        scope,
                        None,
                        thread_id,
                        usage,
                    )?;
                    Ok(notification
                        .map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update))
                }
                ProviderEvent::Provider { .. }
                | ProviderEvent::Thread { .. }
                | ProviderEvent::Turn { .. }
                | ProviderEvent::Item { .. } => self.apply_exchange_content(
                    runtime,
                    interaction,
                    observation,
                    receipt,
                    pending_message_ids,
                ),
            },
            HarnessEvent::Host { scope, event } => match event {
                HostEvent::CapabilitiesNegotiated {
                    binding_id,
                    manifest,
                    history,
                    skill_overrides,
                } => {
                    let warning = self.apply_negotiated_capabilities(
                        scope,
                        binding_id,
                        manifest,
                        history.as_ref(),
                        skill_overrides,
                    )?;
                    Ok(warning.map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update))
                }
                HostEvent::DirectoryAccessGranted(grant) => Ok(AppliedProviderEvent::Update(
                    self.apply_directory_access(vec![grant.grant.clone()])?,
                )),
                HostEvent::PermissionApproval {
                    execution_kind,
                    event,
                } => Ok(
                    match self.apply_approval_observation(
                        interaction,
                        scope.clone(),
                        *execution_kind,
                        event.clone(),
                    )? {
                        Some(pending) => AppliedProviderEvent::Live(pending),
                        None => AppliedProviderEvent::None,
                    },
                ),
                HostEvent::RetryUpdated { .. } => {
                    self.apply_provider_retry(interaction, &observation)
                }
                HostEvent::SkillRead { .. } | HostEvent::Failure { .. } => {
                    self.apply_exchange_content(runtime, interaction, observation, None, &[])
                }
            },
        }
    }

    /// Persist directory grants and prepare the resulting session update.
    fn apply_directory_access(
        &mut self,
        grants: Vec<crate::permissions::directory::DirectoryGrant>,
    ) -> Result<SessionUpdate> {
        for grant in grants {
            let directories = match grant.operation {
                crate::permissions::directory::DirectoryOperation::Read => {
                    &mut self.session.access.readable_directory
                }
                crate::permissions::directory::DirectoryOperation::Write => {
                    &mut self.session.access.writable_directory
                }
            };
            if !directories.contains(&grant.path) {
                directories.push(grant.path);
            }
        }
        self.save_session()?;
        self.session.active_task = self.task_controller.current()?;
        Ok(SessionUpdate::ExecutionState {
            snapshot: Box::new(self.snapshot()?),
        })
    }

    /// Forget negotiated support only after the prior binding generation has been collected.
    pub(crate) fn clear_effective_capabilities(&mut self) -> Result<()> {
        let capability = self.provider.descriptor().capability.clone();
        let mut published = self
            .observer
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        published.capability = capability.clone();
        published.manifest = None;
        self.capability = capability;
        self.latest_manifest = None;
        Ok(())
    }

    /// Adopt a bridge-published open or configuration manifest for the root conversation.
    ///
    /// Child bindings negotiate their own manifests, which never change the root session's
    /// persisted fork and compaction support, so this applies only root-owned snapshots. A
    /// manifest queued by a binding that retired before observation is stale, matching the
    /// native capability path's active-binding gate.
    fn apply_negotiated_capabilities(
        &mut self,
        scope: &forge_provider_api::EventScope,
        binding_id: &forge_provider_api::BindingId,
        manifest: &forge_provider_api::CapabilityManifest,
        history: Option<&forge_provider_api::ProviderSessionId>,
        skill_overrides: &[String],
    ) -> Result<Option<SessionUpdate>> {
        if scope.owner() == crate::provider::ThreadOwner::root(&self.session.id)
            && self
                .provider
                .binding_source_status(binding_id, &scope.owner(), None)?
                == crate::provider::NativeBindingStatus::Active
        {
            self.apply_effective_capabilities(manifest.clone())?;
            self.observer
                .publish_thread_name(Some((&self.provider, binding_id)));
            // Some providers report the conversation ID only in the open result.
            if let Some(history) = history
                && self.session.provider_session_id.as_deref() != Some(history.as_str())
            {
                self.retain_session_identity(&scope.owner(), history)?;
            }
            let warnings = skill_overrides
                .iter()
                .filter(|message| self.reported_skill_overrides.insert((*message).clone()))
                .map(String::as_str)
                .collect::<Vec<_>>();
            if !warnings.is_empty() {
                return Ok(Some(self.resource_warning(warnings.join("\n"))));
            }
        }
        Ok(None)
    }

    /// Apply an ordered negotiated snapshot before later input or configuration admission.
    fn apply_effective_capabilities(
        &mut self,
        manifest: forge_provider_api::CapabilityManifest,
    ) -> Result<()> {
        use forge_provider_api::capability::{CapabilityId, Support};
        crate::error::ensure!(
            manifest.provider == self.provider.descriptor().kind,
            "capability snapshot crosses provider ownership"
        );
        if self
            .latest_manifest
            .as_ref()
            .is_some_and(|current| current.effective_revision > manifest.effective_revision)
        {
            return Ok(());
        }
        let supports = |id| {
            manifest.capability.iter().any(|capability| {
                capability.id == id
                    && matches!(
                        capability.support,
                        Support::Supported | Support::Limited { .. }
                    )
            })
        };
        let mut capability = self.capability.clone();
        capability.native_fork = supports(CapabilityId::NativeFork);
        capability.native_compact = supports(CapabilityId::NativeCompact);
        capability.native_steer = supports(CapabilityId::NativeSteer);
        capability.native_turn_rollback = supports(CapabilityId::NativeTurnRollback);
        capability.native_conversation_rewind = supports(CapabilityId::NativeConversationRewind);
        capability.model_selection = supports(CapabilityId::ModelSelection);
        capability.effort_selection = supports(CapabilityId::EffortSelection);
        capability.fast_mode = supports(CapabilityId::FastMode);
        capability.ultrafast_mode = supports(CapabilityId::UltrafastMode);
        capability.os_sandbox = supports(CapabilityId::OsSandbox);
        capability.background_terminals = supports(CapabilityId::BackgroundTerminals);
        capability.permission_control = supports(CapabilityId::PermissionCallbacks);
        capability.compaction.lifecycle = supports(CapabilityId::CompactionLifecycle);
        capability.compaction.background = supports(CapabilityId::BackgroundCompaction);
        capability.compaction.summary = supports(CapabilityId::CompactionSummary);
        capability.compaction.metrics = supports(CapabilityId::CompactionMetrics);
        capability.catalog.skill = supports(CapabilityId::SkillCatalog);
        capability.catalog.mcp = supports(CapabilityId::McpCatalog);
        let native_flags_changed = self.session.native_fork != capability.native_fork
            || self.session.native_compact != capability.native_compact;
        let committed = (native_flags_changed && !self.is_provisional())
            .then(|| {
                self.store.save_session_native_capabilities(
                    &self.session.id,
                    &self.client_id,
                    &capability,
                    self.clock.now_ms(),
                )
            })
            .transpose()?;
        let mut published = self
            .observer
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        published.capability = capability.clone();
        published.manifest = Some(manifest.clone());
        if let Some((name, updated_at_ms)) = committed {
            self.session.name = name;
            self.session.updated_at_ms = updated_at_ms;
        }
        self.session.native_fork = capability.native_fork;
        self.session.native_compact = capability.native_compact;
        self.capability = capability;
        self.latest_manifest = Some(manifest);
        drop(published);
        self.observer.admission.changed.notify_one();
        Ok(())
    }

    /// Apply the resident retry schedule and update its status.
    fn apply_provider_retry(
        &mut self,
        exchange: &mut Exchange,
        observation: &HarnessEvent,
    ) -> Result<AppliedProviderEvent> {
        let Some((address, previous)) = self.observe_provider_retry(exchange, observation)? else {
            return Ok(AppliedProviderEvent::None);
        };
        let status = self.live_interaction_status(Some(exchange))?;
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_provider_retry(
                exchange,
                &address,
                previous.as_ref(),
                Some((
                    &status,
                    self.observer.status_thoughts.load(Ordering::Relaxed),
                )),
            )?;
        let patch = match patch {
            Some(patch) => patch,
            None => self.reconcile_committed_live_interaction(exchange)?,
        };
        Ok(AppliedProviderEvent::Timeline(patch))
    }

    fn observe_provider_retry(
        &mut self,
        exchange: &mut Exchange,
        observation: &HarnessEvent,
    ) -> Result<
        Option<(
            crate::provider::TurnAddress,
            Option<crate::provider::retry::ProviderRetry>,
        )>,
    > {
        let HarnessEvent::Host {
            scope,
            event:
                event @ HostEvent::RetryUpdated {
                    thread_id, turn_id, ..
                },
        } = observation
        else {
            unreachable!("retry observation");
        };
        let Some(invocation) = scope.invocation() else {
            return Ok(None);
        };
        let address = crate::provider::TurnAddress {
            scope: invocation.clone(),
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
        };
        let previous = exchange.provider_retry.clone();
        let elapsed = exchange.metrics.observed_elapsed_ms;
        let now_ms = self.clock.now_ms();
        if !exchange.observe_host_event(scope, event, now_ms)? {
            return Ok(None);
        }
        if exchange.provider_retry == previous && exchange.metrics.observed_elapsed_ms == elapsed {
            return Ok(None);
        }
        Ok(Some((address, previous)))
    }

    /// Apply approval ownership and return ordered publication work without awaiting delivery.
    fn apply_approval_observation(
        &mut self,
        interaction: &mut Exchange,
        scope: crate::provider::EventScope,
        execution_kind: crate::provider::ApprovalExecutionKind,
        update: PermissionApprovalEvent,
    ) -> Result<Option<PendingLivePublication>> {
        if update.is_requested()
            && !self.permission_coordinator.has_pending_request(
                update.request_id().as_str(),
                &scope,
                execution_kind,
            )?
        {
            return Ok(None);
        }
        let Some(previous) = interaction.commit_approval_observation(
            &scope,
            &update,
            self.clock.now_ms(),
            |staged, previous| {
                self.store
                    .save_approval_observation(staged, &update, previous)
            },
        )?
        else {
            return Ok(None);
        };
        let status = self.live_interaction_status(Some(interaction))?;
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_approval_observation(
                interaction,
                &update,
                &previous,
                Some((
                    &status,
                    self.observer.status_thoughts.load(Ordering::Relaxed),
                )),
            )?;
        let timeline = match patch {
            Some(patch) => patch,
            None => self.reconcile_timeline()?,
        };
        Ok(Some(PendingLivePublication {
            update: SessionUpdate::Approval {
                execution_owner: scope.owner().clone(),
                execution_kind,
                update: Box::new(update),
            },
            timeline,
        }))
    }

    /// Apply an already committed acceptance receipt directly to its original session input owner.
    pub(crate) fn apply_input_acceptance(
        &mut self,
        runtime: &mut ExchangeRuntime,
        interaction: &mut Exchange,
        scope: &crate::provider::InvocationScope,
        receipt: &Arc<crate::provider::submission::Submission>,
        acknowledgement: &InputPresentation,
    ) -> Result<AppliedProviderEvent> {
        let submission = receipt.record()?;
        let input_id = submission
            .input_message_id
            .clone()
            .unwrap_or_else(|| receipt.receipt_id().as_str().to_owned());
        let mut effects = Vec::new();
        let mut accepted_input_projected = false;
        let now_ms = self.clock.now_ms();
        match acknowledgement {
            // A task entry is the exchange's own prompt, so its acceptance is not provider
            // activity and an output-free cancellation may still retract it.
            InputPresentation::TaskStarted { start, prompt } => {
                let task_event = match Self::commit_accepted_task_start(
                    &mut self.store,
                    interaction,
                    scope,
                    &input_id,
                    start,
                    prompt,
                    now_ms,
                )? {
                    TaskStartAcceptance::Replay => {
                        return Ok(AppliedProviderEvent::Effects(effects));
                    }
                    TaskStartAcceptance::Recorded(event) => *event,
                };
                runtime.active_wait = None;
                let status = self.live_interaction_status(Some(interaction))?;
                let patch = self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .publish_task_start(
                        interaction,
                        task_event,
                        &status,
                        self.observer.status_thoughts.load(Ordering::Relaxed),
                    )?;
                let patch = match patch {
                    Some(patch) => patch,
                    None => self.reconcile_timeline()?,
                };
                effects.push(AppliedProviderEvent::Update(SessionUpdate::Timeline {
                    update: TimelineUpdate::Node { prompt: None },
                }));
                effects.push(AppliedProviderEvent::Timeline(patch));
            }
            InputPresentation::Message {
                turn,
                text,
                delivery,
            } => {
                let questions = self.questions.snapshot()?;
                let content = crate::question::input_content(turn, text, &questions)?;
                let (intent, text) = content.exchange_input();
                // Accepted steering joins the native history, so retraction is no longer safe.
                runtime.retraction_eligibility.consume();
                if *receipt.input_presentation().borrow() {
                    return Ok(AppliedProviderEvent::Effects(effects));
                }
                let waiting_for_agent = interaction.metrics.waiting_for_agent();
                let mut prepared = interaction.prepare_accepted_input(
                    scope,
                    input_id,
                    receipt.receipt_id().clone(),
                    intent,
                    text,
                    *delivery,
                    now_ms,
                )?;
                prepared
                    .retain_steering_attachments(*delivery, submission.request.input.attachments());
                let (prompt_id, committed_placement) = Self::commit_accepted_input(
                    &mut self.store,
                    interaction,
                    scope,
                    receipt.receipt_id(),
                    prepared,
                    now_ms,
                )?;
                let compatible = !waiting_for_agent
                    && runtime.active_wait.is_none()
                    && self.active_wait_projection.is_none()
                    && !questions
                        .questions
                        .iter()
                        .any(|question| question.exchange_id == interaction.id);
                runtime.active_wait = None;
                receipt.mark_input_presented();
                let patch = if let Some(placement) = committed_placement.filter(|_| compatible) {
                    let status = self.live_interaction_status(Some(interaction))?;
                    self.presentation
                        .lock()
                        .map_err(|_| {
                            crate::HarnessError::Poisoned("session presentation lock poisoned")
                        })?
                        .publish_root_input_acceptance(
                            interaction,
                            &prompt_id,
                            scope,
                            &placement,
                            &status,
                            self.observer.status_thoughts.load(Ordering::Relaxed),
                        )?
                } else {
                    None
                };
                // Consumption remains independent of presentation: typed answers are visible on
                // acceptance, while this notification still reports only consumed prompts.
                let prompt = interaction
                    .input_node(&prompt_id)
                    .expect("accepted input remains retained");
                let prompt = prompt
                    .consumption
                    .is_consumed()
                    .then(|| Box::new(prompt.clone()));
                let update = SessionUpdate::Timeline {
                    update: TimelineUpdate::Node { prompt },
                };
                if let Some(timeline) = patch {
                    effects.push(AppliedProviderEvent::Live(PendingLivePublication {
                        update,
                        timeline,
                    }));
                    accepted_input_projected = true;
                } else {
                    effects.push(self.prepare_live_interaction(update, interaction)?);
                }
            }
        }
        self.active_wait_projection = runtime.active_wait.clone();
        let update = SessionUpdate::Timeline {
            update: TimelineUpdate::Wait {
                exchange_id: interaction.id.clone(),
                wait: runtime.active_wait.clone(),
            },
        };
        if accepted_input_projected {
            effects.push(AppliedProviderEvent::Update(update));
        } else {
            effects.push(self.prepare_live_interaction(update, interaction)?);
        }
        Ok(AppliedProviderEvent::Effects(effects))
    }

    /// Persist accepted input once under the journal's original owner, including after UI failure.
    fn apply_durable_input_acceptance(
        store: &mut SqliteStore,
        questions: &crate::question::QuestionController,
        interaction: &mut Exchange,
        scope: &crate::provider::InvocationScope,
        receipt: &Arc<crate::provider::submission::Submission>,
        presentation: &InputPresentation,
        now_ms: i64,
    ) -> Result<()> {
        crate::error::ensure!(
            scope.exchange_id.as_str() == interaction.id
                && scope.owner().session_id().as_str() == interaction.session_id
                && scope.owner().agent_id().as_str() == interaction.agent_id,
            "accepted input crosses original ownership"
        );
        let submission = receipt.record()?;
        let id = submission
            .input_message_id
            .clone()
            .unwrap_or_else(|| receipt.receipt_id().as_str().to_owned());
        match presentation {
            InputPresentation::Message {
                turn,
                text,
                delivery,
            } => {
                let content = crate::question::input_content(turn, text, &questions.snapshot()?)?;
                let (intent, text) = content.exchange_input();
                let mut prepared = interaction.prepare_accepted_input(
                    scope,
                    id,
                    receipt.receipt_id().clone(),
                    intent,
                    text,
                    *delivery,
                    now_ms,
                )?;
                prepared
                    .retain_steering_attachments(*delivery, submission.request.input.attachments());
                Self::commit_accepted_input(
                    store,
                    interaction,
                    scope,
                    receipt.receipt_id(),
                    prepared,
                    now_ms,
                )?;
            }
            InputPresentation::TaskStarted { start, prompt } => {
                Self::commit_accepted_task_start(
                    store,
                    interaction,
                    scope,
                    &id,
                    start,
                    prompt,
                    now_ms,
                )?;
            }
        }
        receipt.mark_input_presented();
        Ok(())
    }

    /// Record a task start and release its child wait before changing the retained exchange.
    fn commit_accepted_task_start(
        store: &mut SqliteStore,
        interaction: &mut Exchange,
        scope: &crate::provider::InvocationScope,
        input_id: &str,
        start: &crate::exchange::TaskStart,
        prompt: &str,
        now_ms: i64,
    ) -> Result<TaskStartAcceptance> {
        let event = crate::timeline::SessionEventRecord {
            id: format!("{}:task-start:{input_id}", interaction.session_id),
            session_id: interaction.session_id.clone(),
            owner: crate::timeline::TimelineOwner::exchange(interaction),
            created_at_ms: now_ms,
            detail: SessionEventKind::TaskStarted {
                start: start.clone(),
                prompt: prompt.to_owned(),
            },
        };
        if !store.save_task_start_acceptance(interaction, scope, &event, false)? {
            return Ok(TaskStartAcceptance::Replay);
        }
        interaction.observe_blocker("agent_wait".into(), false, now_ms);
        Ok(TaskStartAcceptance::Recorded(Box::new(event)))
    }

    /// Persist a prepared acknowledgement, then apply its source edit to the live owner.
    fn commit_accepted_input(
        store: &mut SqliteStore,
        interaction: &mut Exchange,
        scope: &crate::provider::InvocationScope,
        receipt: &forge_provider_api::SubmissionId,
        prepared: crate::exchange::PreparedInput,
        now_ms: i64,
    ) -> Result<(String, Option<crate::exchange::CommittedInputPlacement>)> {
        let committed_placement =
            if let Some(edit) = interaction.accepted_input_source_edit(&prepared) {
                store.save_addressed_input_acceptance(
                    interaction,
                    scope,
                    receipt,
                    prepared.prompt(interaction),
                    edit,
                    now_ms,
                )?;
                Some(edit.committed())
            } else {
                {
                    // The queue can commit acceptance before the transcript observes the receipt.
                    store.save_indexed_input_acceptance(
                        interaction,
                        scope,
                        receipt,
                        prepared.prompt(interaction),
                        now_ms,
                    )?;
                }
                None
            };
        let prompt_id = interaction.apply_prepared_input(prepared).id.clone();
        // The wait ends when the input reaches the provider, before the model reads it.
        interaction.observe_blocker("agent_wait".into(), false, now_ms);

        Ok((prompt_id, committed_placement))
    }

    /// Apply compaction state and return the timeline publication effect.
    fn apply_compaction_observation(
        &mut self,
        runtime: &mut ExchangeRuntime,
        interaction: &mut Exchange,
        provider_event: HarnessEvent,
    ) -> Result<Option<TimelinePatch>> {
        let now_ms = provider_event.observed_at_ms(self.clock.now_ms());
        let address = observed_compaction_address(&provider_event);
        let root = crate::provider::ThreadOwner::root(&self.session.id);
        let (scope, compaction) =
            into_compaction_observation(provider_event, &root, self.session.context_usage.as_ref());
        let owns_resident_attempt = self.owns_resident_compaction(&compaction);
        let matches_exchange = |exchange: &Exchange| {
            exchange.compactions().any(|existing| {
                existing.thread_id == compaction.thread_id && existing.id == compaction.id
            }) || scope.invocation().map_or_else(
                || {
                    crate::provider::ThreadOwner::root(&exchange.session_id)
                        .thread_id()
                        .as_str()
                        == compaction.thread_id
                },
                |invocation| invocation.exchange_id.as_str() == exchange.id,
            )
        };

        // New observations can open under the resident owner without a history probe.
        // A native identity collision sends the observation to its addressed saved owner.
        let mut retained_elsewhere = false;
        if !owns_resident_attempt {
            if matches_exchange(interaction) {
                match compaction::retain_root_compaction(
                    self,
                    interaction,
                    &compaction,
                    now_ms,
                    address.as_ref(),
                    &root,
                ) {
                    Ok(change) => {
                        runtime.retraction_eligibility.consume();
                        let patch = publication::project_change(
                            self,
                            interaction,
                            change,
                            publication::ProjectionTarget::Root,
                        )?;
                        return match patch {
                            Some(patch) => Ok(Some(patch)),
                            None => self
                                .reconcile_committed_live_interaction(interaction)
                                .map(Some),
                        };
                    }
                    Err(error)
                        if matches!(
                            error.kind(),
                            crate::error::HarnessError::ExistingCompactionOwner(_)
                        ) =>
                    {
                        retained_elsewhere = true
                    }
                    Err(error) => return Err(error),
                }
            }
        }

        if !owns_resident_attempt
            && !retained_elsewhere
            && address.is_none()
            && self
                .compaction_exchange_owner(&compaction, scope.invocation())?
                .is_none()
            && self
                .store
                .load_session_compaction(&self.session.id, &compaction.thread_id, &compaction.id)?
                .is_none()
        {
            return Ok(None);
        }
        let committed = self.retain_external_compaction(compaction, address.as_ref(), now_ms)?;
        if owns_resident_attempt
            && let ExternalCompaction::RestartedExchange(id) = &committed
            && let Some(patch) = self.publish_restart_compaction(id, Some(interaction))?
        {
            return Ok(Some(patch));
        }
        if interaction.state() == ExchangeState::Running
            && interaction.agent_id == forge_thread_identity::primary_agent_id(&self.session.id)
            && let ExternalCompaction::Exchange(edit) = &committed
            && edit.exchange_id != interaction.id
        {
            let patch = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .update_retained_exchange_compaction(
                    (&interaction.id, ExchangeState::Running),
                    edit,
                    None,
                    self.observer.status_thoughts.load(Ordering::Relaxed),
                )?;
            if let Some(patch) = patch {
                return Ok(Some(patch));
            }
        }
        if let Some(id) = committed.exchange_id()
            && self.store.has_exchange_summary(&self.session.id, id)?
        {
            return Ok(Some(self.refresh_indexed_exchange(id)?));
        }
        let patch = match committed {
            ExternalCompaction::Session {
                thread_id,
                operation_id,
            } => self.reconcile_session_compaction(&thread_id, &operation_id)?,
            ExternalCompaction::Exchange(_) | ExternalCompaction::RestartedExchange(_) => {
                self.reconcile_timeline()?
            }
        };
        Ok(Some(patch))
    }

    /// Apply a late observation to its settled owner and retain its ordered effects.
    fn apply_settled_parent_event(
        &mut self,
        current: &Exchange,
        observation: &HarnessEvent,
    ) -> Result<Option<AppliedProviderEvent>> {
        if let Some(address) = Self::read_row_turn(observation)
            && !current.has_turn(&address)
            && let Some(patch) = self.publish_late_read_rows(
                observation,
                &address,
                Some(current),
                self.clock.now_ms(),
            )?
        {
            return Ok(Some(patch.map_or(
                AppliedProviderEvent::None,
                AppliedProviderEvent::Timeline,
            )));
        }
        let Some(address) = native_turn_address(observation) else {
            return Ok(None);
        };
        if current.has_turn(&address) {
            return Ok(None);
        }
        if address.scope.exchange_id.as_str() == current.id
            && matches!(
                observation,
                HarnessEvent::Native { event, .. }
                    if matches!(
                        event.as_ref(),
                        ProviderEvent::Turn {
                            event: forge_provider_api::TurnEvent::Started(_),
                            ..
                        }
                    )
            )
        {
            // Native start establishes the address of an already admitted invocation.
            return Ok(None);
        }
        match self.commit_settled_turn_metadata(observation, &address)? {
            crate::storage::SettledTurnMetadata::Unresolved => {}
            crate::storage::SettledTurnMetadata::Duplicate
            | crate::storage::SettledTurnMetadata::Retracted => {
                return Ok(Some(AppliedProviderEvent::None));
            }
            crate::storage::SettledTurnMetadata::Committed {
                exchange_id, edit, ..
            } => {
                let patch =
                    self.publish_committed_turn_metadata(&exchange_id, &edit, Some(current))?;
                let mut effects = SessionUpdate::from_observation(observation)
                    .map(AppliedProviderEvent::Update)
                    .into_iter()
                    .collect::<Vec<_>>();
                effects.push(AppliedProviderEvent::Timeline(patch));
                return Ok(Some(AppliedProviderEvent::Effects(effects)));
            }
        }
        if let Some(patch) = self.publish_late_turn_update(observation, &address, Some(current))? {
            return Ok(Some(patch.map_or(
                AppliedProviderEvent::None,
                AppliedProviderEvent::Timeline,
            )));
        }
        Ok(Some(AppliedProviderEvent::None))
    }

    fn commit_settled_turn_metadata(
        &mut self,
        observation: &HarnessEvent,
        address: &crate::provider::TurnAddress,
    ) -> Result<crate::storage::SettledTurnMetadata> {
        let HarnessEvent::Native { event, .. } = observation else {
            return Ok(crate::storage::SettledTurnMetadata::Unresolved);
        };
        let ProviderEvent::Turn {
            event:
                event @ (forge_provider_api::TurnEvent::ModelResolved(_)
                | forge_provider_api::TurnEvent::Error { .. }),
            ..
        } = event.as_ref()
        else {
            return Ok(crate::storage::SettledTurnMetadata::Unresolved);
        };
        {
            let mut presentation = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            if let Some(exchange) =
                presentation.retracted_exchange_mut(address.scope.exchange_id.as_str())
                && exchange.has_turn(address)
            {
                exchange.edit(&address.scope)?.apply_metadata(
                    address,
                    event,
                    self.clock.now_ms(),
                    |exchange, edit| self.store.save_turn_metadata(exchange, edit),
                )?;
                return Ok(crate::storage::SettledTurnMetadata::Retracted);
            }
        }
        self.store
            .save_settled_turn_metadata(&self.session.id, address, event, self.clock.now_ms())
    }

    fn publish_committed_turn_metadata(
        &mut self,
        exchange_id: &str,
        edit: &crate::turn::TurnMetadataEdit,
        current: Option<&Exchange>,
    ) -> Result<TimelinePatch> {
        if let Some(patch) = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_turn_metadata(exchange_id, edit)?
        {
            return Ok(patch);
        }
        self.recover_late_projection(exchange_id, current)
    }

    /// Resolve native start replays and late evidence under the original turn address.
    fn publish_late_turn_update(
        &mut self,
        observation: &HarnessEvent,
        address: &crate::provider::TurnAddress,
        current: Option<&Exchange>,
    ) -> Result<Option<Option<TimelinePatch>>> {
        let HarnessEvent::Native { event, .. } = observation else {
            return Ok(None);
        };
        if let ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Started(start),
            ..
        } = event.as_ref()
        {
            let resident_start = current
                .and_then(|exchange| exchange.turn_by_address(address))
                .map(crate::turn::Turn::started_at_ms)
                .or(self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .retained_native_exchange(address.scope.exchange_id.as_str())
                    .and_then(|exchange| exchange.turn_by_address(address))
                    .map(crate::turn::Turn::started_at_ms));
            if let Some(resident_start) = resident_start {
                crate::error::ensure!(
                    resident_start == start.started_at_ms,
                    "native start timestamp cannot change"
                );
                return Ok(Some(None));
            }
            let replay =
                self.store
                    .native_start_replay(&self.session.id, address, start.started_at_ms)?;
            return Ok(replay.then_some(None));
        }
        if let ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(completed),
            ..
        } = event.as_ref()
        {
            return self.publish_retained_terminal(address, completed, current);
        }
        if let ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Usage(report),
            ..
        } = event.as_ref()
        {
            use crate::storage::SettledUsage;
            return match self
                .store
                .save_settled_usage(&self.session.id, address, report)?
            {
                SettledUsage::Unresolved => Ok(None),
                SettledUsage::Duplicate => Ok(Some(None)),
                SettledUsage::Committed {
                    exchange_id,
                    turn_count,
                    elapsed_ms,
                    mutation,
                    following,
                } => {
                    if let Some((id, baseline)) = &mut self.following_usage
                        && id == &exchange_id
                    {
                        *baseline = following;
                    }
                    let patch = self
                        .presentation
                        .lock()
                        .map_err(|_| {
                            crate::HarnessError::Poisoned("session presentation lock poisoned")
                        })?
                        .update_exchange_usage(&exchange_id, turn_count, elapsed_ms, *mutation)?;
                    let patch = match patch {
                        Some(patch) => patch,
                        None => self.recover_late_projection(&exchange_id, current)?,
                    };
                    Ok(Some(Some(patch)))
                }
            };
        }
        let ProviderEvent::Item { item_id, event, .. } = event.as_ref() else {
            return Ok(None);
        };
        let call = || crate::turn::ToolAddress {
            turn: address.clone(),
            item_id: item_id.clone(),
        };
        match event {
            forge_provider_api::ItemEvent::Tool {
                event: forge_provider_api::ToolItemEvent::Output(update),
            } => {
                let patch = self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .update_resident_tool_output(call(), update)?;
                Ok(Some(patch))
            }
            event if crate::exchange::tool_event(event) => match self.store.update_settled_tool(
                &self.session.id,
                call(),
                event,
                self.clock.now_ms(),
            )? {
                crate::storage::SettledToolUpdate::Unresolved => Ok(None),
                crate::storage::SettledToolUpdate::Ignored => Ok(Some(None)),
                crate::storage::SettledToolUpdate::Updated {
                    exchange_id,
                    record,
                } => {
                    let patch = self
                        .presentation
                        .lock()
                        .map_err(|_| {
                            crate::HarnessError::Poisoned("session presentation lock poisoned")
                        })?
                        .update_background_tool(&exchange_id, *record)?;
                    let patch = match patch {
                        Some(patch) => patch,
                        None => self.recover_late_projection(&exchange_id, current)?,
                    };
                    Ok(Some(Some(patch)))
                }
            },
            _ if self
                .store
                .provider_turn_settled(&self.session.id, address)? =>
            {
                Ok(Some(None))
            }
            _ => Ok(None),
        }
    }

    fn publish_retained_terminal(
        &mut self,
        address: &crate::provider::TurnAddress,
        completed: &forge_provider_api::CompletedTurn,
        current: Option<&Exchange>,
    ) -> Result<Option<Option<TimelinePatch>>> {
        use crate::storage::SettledTerminal;

        let exchange_id = address.scope.exchange_id.as_str();
        let now_ms = self.clock.now_ms();
        {
            let mut presentation = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            if let Some(exchange) = presentation.retained_native_exchange(exchange_id)
                && exchange
                    .turn_by_address(address)
                    .is_some_and(|turn| turn.state() != crate::turn::TurnState::Running)
            {
                let Some(terminal) = exchange.prepare_terminal_turn(address, completed, now_ms)?
                else {
                    return Ok(Some(None));
                };
                if self
                    .store
                    .save_retained_terminal_turn(exchange, &terminal)?
                {
                    return Ok(Some(presentation.update_terminal_turn(
                        exchange_id,
                        &terminal,
                        None,
                    )?));
                }
            }
        }
        if self
            .store
            .settled_terminal_replay(&self.session.id, address, completed)?
        {
            return Ok(Some(None));
        }
        match self
            .store
            .save_settled_terminal_turn(&self.session.id, address, completed, now_ms)?
        {
            SettledTerminal::Unresolved => Ok(None),
            SettledTerminal::Duplicate => Ok(Some(None)),
            SettledTerminal::Committed { exchange_id } => Ok(Some(Some(
                self.recover_late_projection(&exchange_id, current)?,
            ))),
        }
    }

    /// Repair a missing or incompatible presentation after the original durable owner committed.
    fn recover_late_projection(
        &mut self,
        exchange_id: &str,
        current: Option<&Exchange>,
    ) -> Result<TimelinePatch> {
        if self
            .store
            .has_exchange_summary(&self.session.id, exchange_id)?
        {
            return self.refresh_indexed_exchange(exchange_id);
        }
        self.settle_late_projection_writes()?;
        let owner = self
            .store
            .load_exchange_metadata(exchange_id)?
            .context("committed timeline owner disappeared")?;
        self.present_owned_history(owner, current)
    }

    fn present_owned_history(
        &mut self,
        exchange: Exchange,
        current: Option<&Exchange>,
    ) -> Result<TimelinePatch> {
        if self
            .store
            .has_exchange_summary(&self.session.id, &exchange.id)?
        {
            return self.refresh_indexed_exchange(&exchange.id);
        }
        let status = self.live_interaction_status(current)?;
        self.present_owned_projection(exchange, status, None)
    }

    fn refresh_indexed_exchange(&self, exchange_id: &str) -> Result<TimelinePatch> {
        self.settle_late_projection_writes()?;
        self.presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .refresh_indexed_exchange(&self.store, exchange_id)
    }

    fn settle_late_projection_writes(&self) -> Result<()> {
        if let Some(failure) = self.store.history_write_failure(&self.session.id) {
            return Err(failure.into());
        }
        Ok(())
    }

    fn publish_indexed_settlement(
        &self,
        exchange: Exchange,
        events: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        let patch = self.present_admitted_interaction(exchange)?;
        if !patch.is_empty() {
            events.push(self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?);
        }
        Ok(())
    }

    /// Publish an admitted root even when its opening hasn't reached the presentation.
    fn present_admitted_interaction(&self, mut exchange: Exchange) -> Result<TimelinePatch> {
        self.observer
            .admission
            .project_task_notices(&mut exchange)?;
        let status = self.live_interaction_status(Some(&exchange))?;
        let questions = self.live_question_rows(&exchange)?;
        let settled = exchange.is_finished().then(|| exchange.id.clone());
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_live_with_questions(
                Some(exchange),
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
                questions,
            )?;
        if let Some(id) = settled {
            self.observer
                .admission
                .acknowledge_task_notice_projection(&id)?;
        }
        Ok(patch)
    }

    /// Recover a foreground projection after its source mutation committed.
    fn reconcile_committed_live_interaction(&self, source: &Exchange) -> Result<TimelinePatch> {
        self.present_admitted_interaction(source.clone())
    }

    fn present_owned_projection(
        &mut self,
        mut exchange: Exchange,
        status: crate::session::state_machine::SessionPhase,
        questions: Option<crate::question::QuestionRows>,
    ) -> Result<TimelinePatch> {
        self.observer
            .admission
            .project_task_notices(&mut exchange)?;
        let settled = exchange.is_finished().then(|| exchange.id.clone());
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .replace_owned_exchange(
                exchange,
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
                questions,
            )?;
        let patch = match patch {
            Some(patch) => patch,
            None => self.reconcile_timeline()?,
        };
        if let Some(id) = settled {
            self.observer
                .admission
                .acknowledge_task_notice_projection(&id)?;
        }
        Ok(patch)
    }

    /// Apply and deliver a settled-owner event in staged-interface tests.
    #[cfg(test)]
    async fn test_apply_settled_parent_event(
        &mut self,
        current: &Exchange,
        provider_event: &HarnessEvent,
        event: &mut Vec<SessionEvent>,
    ) -> Result<bool> {
        let Some(applied) = self.apply_settled_parent_event(current, provider_event)? else {
            return Ok(false);
        };
        let delivery = self.prepare_provider_delivery(applied)?;
        event.extend(delivery.deliver().await?);
        Ok(true)
    }

    /// Capture a committed update and timeline patch without awaiting a presentation sink.
    fn prepare_live_interaction(
        &mut self,
        update: impl Into<publication::LiveUpdate>,
        interaction: &Exchange,
    ) -> Result<AppliedProviderEvent> {
        let (notification, incremental) = match update.into() {
            publication::LiveUpdate::QuestionWaitChanged(questions) => {
                let status = self.live_interaction_status(Some(interaction))?;
                let patch = self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .update_question_waits(
                        interaction,
                        &status,
                        self.observer.status_thoughts.load(Ordering::Relaxed),
                        questions,
                    )?;
                (None, patch)
            }
            publication::LiveUpdate::Notification(update) => (Some(*update), None),
        };
        let patch = match incremental {
            Some(patch) => patch,
            None => self.reconcile_committed_live_interaction(interaction)?,
        };
        let mut effects = Vec::new();
        if let Some(update) = notification {
            effects.push(AppliedProviderEvent::Update(update));
        }
        effects.push(AppliedProviderEvent::Timeline(patch));
        Ok(AppliedProviderEvent::Effects(effects))
    }

    fn read_row_turn(observation: &HarnessEvent) -> Option<crate::provider::TurnAddress> {
        let (scope, thread_id, turn_id) = match observation {
            HarnessEvent::Native { scope, event, .. } => {
                let ProviderEvent::Turn {
                    thread_id,
                    turn_id,
                    event: forge_provider_api::TurnEvent::InstructionRead(_),
                } = event.as_ref()
                else {
                    return None;
                };
                (scope, thread_id, turn_id)
            }
            HarnessEvent::Host {
                scope,
                event:
                    HostEvent::SkillRead {
                        thread_id, turn_id, ..
                    },
            } => (scope, thread_id, turn_id),
            HarnessEvent::Host { .. } => return None,
        };
        Some(crate::provider::TurnAddress {
            scope: scope.invocation()?.clone(),
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
        })
    }

    fn publish_late_read_rows(
        &mut self,
        observation: &HarnessEvent,
        address: &crate::provider::TurnAddress,
        current: Option<&Exchange>,
        now_ms: i64,
    ) -> Result<Option<Option<TimelinePatch>>> {
        use crate::storage::RetainedRead;
        use forge_exchange::ReadEvidence;

        if address.thread_id != address.scope.thread_id || address.turn_id != address.scope.turn_id
        {
            return Ok(Some(None));
        }
        let evidence = match observation {
            HarnessEvent::Native { event, .. } => match event.as_ref() {
                ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::InstructionRead(read),
                    ..
                } => ReadEvidence::Instruction(read),
                _ => return Ok(None),
            },
            HarnessEvent::Host {
                event: HostEvent::SkillRead { read, .. },
                ..
            } => ReadEvidence::Skills(read),
            HarnessEvent::Host { .. } => return Ok(None),
        };
        match self.store.save_retained_read_rows(
            &self.session.id,
            address,
            evidence,
            current.is_some(),
            now_ms,
        )? {
            RetainedRead::Unresolved => Ok(None),
            RetainedRead::Unchanged => Ok(Some(None)),
            RetainedRead::Committed(edit) => {
                let exchange_id = edit.exchange_id.clone();
                let appended = !edit.rows.is_empty();
                let patch = self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .append_retained_read_rows(address, edit)?;
                if patch.is_some() || !appended {
                    return Ok(Some(patch));
                }
                Ok(Some(Some(
                    self.recover_late_projection(&exchange_id, current)?,
                )))
            }
        }
    }

    async fn emit_session_update(
        &mut self,
        update: SessionUpdate,
        event: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        if update.wakes_input()
            && let Some(wakeup) = &self.input_wakeup
        {
            wakeup.notify_one();
        }
        if let Some(event_sink) = self.event_sink.as_ref() {
            if let Err(error) = event_sink.send_wait(update).await {
                self.event_sink = None;
                return Err(error.into());
            }
        } else {
            event.push(self.event(
                forge_protocol::contract::SessionEventName::ProviderEvent,
                update,
            )?);
        }
        Ok(())
    }

    pub(crate) fn presentation(&self) -> Arc<std::sync::Mutex<SessionPresentation>> {
        Arc::clone(&self.presentation)
    }

    /// Reconcile durable state into the next session-local timeline revision.
    fn reconcile_timeline(&mut self) -> Result<TimelinePatch> {
        self.reconcile_presentation_snapshot()
            .map(|(_, patch)| patch)
    }

    fn reconcile_presentation_snapshot(&self) -> Result<(AgentSnapshot, TimelinePatch)> {
        let snapshot = {
            let retained = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .live_root_exchange_ids();
            self.observer.reconcile(self, &retained)?
        };
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .reconcile_with_status_thoughts(
                &self.store,
                snapshot.timeline,
                self.observer.status_thoughts.load(Ordering::Relaxed),
                snapshot.retired_task_notices,
            )?;
        Ok((snapshot.agent, patch))
    }

    fn reconcile_after_dispatch(&mut self) -> Result<TimelinePatch> {
        if self.timeline_reconciled_after_dispatch {
            self.timeline_reconciled_after_dispatch = false;
            let revision = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .revision();
            return Ok(TimelinePatch {
                session_id: self.session.id.clone(),
                base_revision: revision,
                revision,
                operation: Vec::new(),
            });
        }
        self.reconcile_timeline()
    }

    fn publish_retained_root_status(&mut self, interaction: &Exchange) -> Result<TimelinePatch> {
        let status = self.live_interaction_status(Some(interaction))?;
        let status_thoughts = self.observer.status_thoughts.load(Ordering::Relaxed);
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .publish_root_status(interaction, &status, status_thoughts)?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.reconcile_committed_live_interaction(interaction),
        }
    }

    fn publish_idle_status(&mut self) -> Result<TimelinePatch> {
        let status = self.live_interaction_status(None)?;
        self.presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_live_with_questions(
                None,
                status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
                None,
            )
    }

    /// Stop, persist, and publish the exchange clock in one presentation critical section.
    ///
    /// The presentation renders running elapsed labels from its last snapshot and the shared
    /// clock while it holds its lock. A pause measured outside that lock lets a refresh between
    /// the measurement and the paused snapshot extend a label past the duration the exchange
    /// keeps, and the settled heading then reads lower than one the editor already showed.
    /// Measuring under the lock orders every refresh before the pause instant, where its label
    /// cannot exceed the kept duration, or after the paused snapshot, which no longer ticks.
    pub(crate) fn present_clock_stop(&mut self, exchange: &mut Exchange) -> Result<TimelinePatch> {
        let presentation = Arc::clone(&self.presentation);
        let mut presentation = presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        let previous = exchange.clock;
        let now_ms = self.clock.now_ms();
        exchange.pause(now_ms);
        let status = self.live_interaction_status(Some(exchange))?;
        let status_thoughts = self.observer.status_thoughts.load(Ordering::Relaxed);
        if let Some(patch) =
            presentation.pause_exchange_clock(exchange, previous, &status, status_thoughts)?
        {
            return Ok(patch);
        }
        let questions = self.live_question_rows(exchange)?;
        presentation.update_live_with_questions(
            Some(exchange.clone()),
            status,
            status_thoughts,
            questions,
        )
    }

    /// Place the question store's current rows alongside the proposed source update.
    ///
    /// A live update otherwise rebuilds the presented exchange from its record and carries the
    /// question rows over from the previous frame, so an answer the store accepted while the turn
    /// that asked runs, such as one returned to a waiting `question_ask`, kept reading `Awaiting
    /// answer` until the next full snapshot. `None` means no question belongs to the exchange.
    fn live_question_rows(
        &self,
        exchange: &Exchange,
    ) -> Result<Option<crate::question::QuestionRows>> {
        let questions = self.questions.exchange_questions(&exchange.id)?;
        crate::question::QuestionRows::for_exchange(exchange, &questions)
    }

    fn live_interaction_status(
        &self,
        interaction: Option<&Exchange>,
    ) -> Result<crate::session::state_machine::SessionPhase> {
        let runtime = self.store.session_admission(&self.session.id)?.runtime()?;
        let mut status = crate::session::state_machine::SessionPhase::resolve_status(
            runtime.plan.as_ref(),
            self.active_wait_projection.as_ref(),
            interaction,
        );
        let waiting = if matches!(
            status,
            crate::session::state_machine::SessionPhase::Idle
                | crate::session::state_machine::SessionPhase::Paused { .. }
        ) && let Some(exchange) =
            interaction.filter(|exchange| exchange.is_waiting() && !exchange.cancellation_requested)
        {
            self.exchange_has_outstanding_deliverables(&exchange.id)?
        } else {
            false
        };
        if waiting {
            status =
                crate::session::state_machine::SessionPhase::working_between_turns(interaction);
        }
        if let Some(task) = &runtime.active_task {
            match &task.workflow {
                crate::task::WorkflowSnapshot::Implement { execution } => {
                    status.apply_execution(&execution.record)
                }
                _ if task.status() == crate::task::TaskStatus::Paused => status = status.paused(),
                _ => {}
            }
        }
        Ok(self
            .observer
            .hand_off_phase(runtime.active_task.as_ref(), status)?
            .blocked_by(runtime.active_task.as_ref()))
    }

    #[cfg(test)]
    async fn test_stage_interaction_for_turn(
        &mut self,
        text: &str,
        admit_exchange: bool,
        now_ms: i64,
    ) -> Result<(Exchange, bool, Vec<SessionEvent>)> {
        let (mut interaction, admitted, mut events, effects) =
            self.stage_interaction_for_turn(text, admit_exchange, now_ms, None)?;
        if admitted {
            self.store
                .save_allocated_exchange_opening(&mut interaction, None, None)?;
        } else {
            interaction.resume(now_ms)?;
        }
        for effect in effects {
            let delivery = self.prepare_provider_delivery(effect)?;
            events.extend(delivery.deliver().await?);
        }
        Ok((interaction, admitted, events))
    }

    /// Carry committed provider cumulative usage forward to the next root exchange.
    fn remember_following_usage(&mut self, exchange: &Exchange) {
        if exchange.session_id == self.session.id && exchange.is_finished() {
            self.following_usage = Some((
                exchange.id.clone(),
                exchange.metrics.following_usage_baseline(),
            ));
            self.resident_fork_checkpoint = exchange.turn.last().and_then(|turn| {
                let checkpoint_id = turn.provider_boundary()?.as_str().to_owned();
                let provider_session_id = self.session.provider_session_id.clone()?;
                Some(forge_harness_storage::fork::ResidentCheckpoint {
                    exchange_id: exchange.id.parse().ok()?,
                    turn_id: turn.id().parse().ok()?,
                    native: forge_harness_storage::fork::NativeBoundary {
                        provider_session_id,
                        checkpoint_id,
                    },
                })
            });
        }
    }

    /// Close an open exchange that no continuation will resume, keeping checkpoint capture owned.
    ///
    /// A Harness-authored continuation in which the model produced nothing is removed instead:
    /// it holds no work, so a closed copy would only draw its notice above an empty heading. The
    /// exchange a user prompt or task start opened is always kept, since it records that input.
    ///
    /// A cleared task cancels the work it collected, so its exchange is cancelled. An exchange
    /// whose stopping command failed ends failed, with the reason its caller recorded. Otherwise the
    /// outcome follows the provider turns the exchange actually started when a new admission
    /// supersedes it. A still-running turn makes it interrupted, and recorded turns complete it.
    /// An exchange without any turn never reached the provider, so it is cancelled rather than
    /// reported as completed work. A captured baseline leaves the exchange finalizing for prior
    /// finalization to settle.
    pub(super) fn close_parked_exchange(
        &mut self,
        exchange: &mut Exchange,
        closure: ParkedClosure,
        now_ms: i64,
    ) -> Result<ParkedDisposition> {
        self.review_approval_reject(&exchange.id, "planning exchange was displaced")?;
        if exchange.is_output_free_continuation() {
            self.store
                .retract_resident_exchange(exchange, now_ms, &[])?;
            if self
                .exchange_runtime
                .as_ref()
                .is_some_and(|runtime| runtime.exchange_id == exchange.id)
            {
                self.exchange_runtime = None;
            }
            return Ok(ParkedDisposition::Removed);
        }
        let outcome = if closure == ParkedClosure::StopFailed {
            crate::exchange::ExchangeOutcome::Failed
        } else if closure == ParkedClosure::Cleared || exchange.turn.is_empty() {
            crate::exchange::ExchangeOutcome::Cancelled
        } else if exchange
            .turn
            .iter()
            .any(|turn| turn.state() == crate::turn::TurnState::Running)
        {
            crate::exchange::ExchangeOutcome::Interrupted
        } else {
            crate::exchange::ExchangeOutcome::Complete
        };
        if exchange.checkpoint_before.is_some() {
            self.persist_finalization_entry(exchange, outcome, now_ms)?;
        } else {
            let task_close = self.task_owns_question_gate(exchange)?;
            self.prepare_agent_totals(exchange)?;
            exchange.commit_finish(outcome, now_ms, |closed, _| {
                if task_close {
                    self.store.exchange_close_commit(closed, None, None, None)?;
                    Ok(())
                } else {
                    self.store.save_event_exchange_close(closed)
                }
            })?;
            self.remember_following_usage(exchange);
        }
        Ok(ParkedDisposition::Closed)
    }

    /// Retire the check results a parked exchange still owes when a new admission supersedes it.
    ///
    /// A task change or other collection cancels the running turn's checks and parks its
    /// exchange for the next admission to close. Their results can no longer reach that exchange,
    /// so they are dropped as a Stop drops them. Children, steers, and checks still running
    /// uncancelled keep their claim, and the admission guard still waits for them. An exchange
    /// no collection parked (`Exchange::collection` unset), such as one waiting for a check
    /// result to start its next turn, keeps every claim.
    fn retire_superseded_check_results(&mut self, parked: &Exchange) -> Result<()> {
        if parked.collection.is_none() {
            return Ok(());
        }
        let waiting = self.exchange_waiting_for_deliverables()?;
        if waiting.as_ref().map(|id| id.as_str()) != Some(parked.id.as_str())
            || !self
                .check_runner
                .exchange_owes_only_retired_checks(&parked.id)?
        {
            return Ok(());
        }
        let inbox = self.pending.clone();
        let runner = self.check_runner.clone();
        runner.commit_exchange_stop(&parked.id, &inbox, || {
            self.store
                .remove_collected_check_results(&parked.session_id, &parked.id)
        })?;
        Ok(())
    }

    /// Admit a turn and stage any previous-exchange presentation work without delivery.
    fn stage_interaction_for_turn(
        &mut self,
        text: &str,
        admit_exchange: bool,
        now_ms: i64,
        selected: Option<&crate::provider::ExchangeId>,
    ) -> Result<(Exchange, bool, Vec<SessionEvent>, Vec<AppliedProviderEvent>)> {
        let resident = self.owner_current_exchange()?;
        if !admit_exchange {
            let interaction = resident
                .filter(|exchange| selected.is_none_or(|selected| selected.as_str() == exchange.id))
                .context("continuation has no resident exchange")?;
            return Ok((interaction, false, Vec::new(), Vec::new()));
        }
        // The parked exchange this admission supersedes may still name checks its collection
        // cancelled; drop those before the guard, which protects results someone still wants.
        if let Some(parked) = resident
            .as_ref()
            .filter(|exchange| exchange.state() == ExchangeState::Running)
        {
            self.retire_superseded_check_results(parked)?;
        }
        crate::error::ensure!(
            !self.exchange_waits_for_deliverables()?,
            "the current exchange is waiting for check results"
        );
        let event = Vec::new();
        let mut effects = Vec::new();
        let mut metrics = self.following_usage.as_ref().map_or_else(
            crate::exchange::ExchangeMetrics::default,
            |(_, baseline)| crate::exchange::ExchangeMetrics::from_usage_baseline(baseline.clone()),
        );
        if let Some(mut previous) =
            resident.filter(|exchange| exchange.state() == ExchangeState::Running)
        {
            metrics = crate::exchange::ExchangeMetrics::following(&previous.metrics);
            match self.close_parked_exchange(&mut previous, ParkedClosure::Superseded, now_ms)? {
                ParkedDisposition::Closed => effects.push(AppliedProviderEvent::Timeline(
                    self.present_admitted_interaction(previous)?,
                )),
                ParkedDisposition::Removed => effects.push(AppliedProviderEvent::Timeline(
                    self.present_live_retraction(previous)?,
                )),
            }
        }
        Ok((
            Exchange {
                finalization_error: None,
                collection: None,
                cancellation_requested: false,
                stop_unrecorded_provider_work: false,
                check_owner: None,
                input_message_id: None,
                provider_retry: None,
                agent_id: self.session.primary_agent_id.clone(),
                id: String::new(),
                session_id: self.session.id.clone(),
                ordinal: 0,
                prompt: text.to_owned(),
                opening: crate::exchange::ExchangeOpening::user_text(text.to_owned()),
                opening_access_label: None,
                approval_mode: Some(self.session.approval_mode),
                phase: crate::exchange::ExchangePhase::Running,
                checkpoint_before: None,
                checkpoint_after: None,
                attributed_diff_text: None,
                checkpoint_diff_text: None,
                attributed_matches_checkpoint: false,
                provider_checkpoint_id: None,
                approval_resolution: Vec::new(),
                tool_timeout: Vec::new(),
                host_file_changes: Vec::new(),
                check_setup: None,
                turn: Vec::new(),
                turn_by_invocation: Default::default(),
                created_at_ms: now_ms,
                tool_counter: Default::default(),
                content_index: Default::default(),
                entry: Default::default(),
                node_list: Default::default(),
                metrics,
                comment: Vec::new(),
                closed_input_consumption: Vec::new(),

                question: crate::exchange::ExchangeQuestion::None,
                clock: crate::exchange::ExchangeClock::Running {
                    elapsed_ms: 0,
                    started_at_ms: now_ms,
                },
            },
            true,
            event,
            effects,
        ))
    }

    fn accept_review(
        &mut self,
        selection: ExecuteSelection,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let mut command = SessionCommand::execute(self.command_operation_id(), selection);
        command.response = crate::task::command::CommandResponse::Snapshot;
        self.commit_session_command(command)
    }

    async fn continue_plan_review(&mut self) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let plan = self.active_plan_review()?;
        let acceptance = plan
            .review
            .as_ref()
            .context("active plan has no acceptance state")?;
        let approval_mode = acceptance.approval_mode()?;
        self.accept_review(ExecuteSelection {
            plan_id: Some(plan.id),
            digest: Some(acceptance.review_digest.clone()),
            saved_source_digest: acceptance.saved_source_digest.clone(),
            approval_mode: Some(approval_mode),
            comment: acceptance.overall_comment.clone(),
            ..Default::default()
        })
    }

    /// Apply one goal turn's evidence, settling any terminal request it carried.
    ///
    /// Harness refuses a completion request whose source it cannot certify. The refusal keeps the
    /// goal active and reaches the model through the continuation's notice; it never fails the
    /// foreground, because a failed foreground closes the provider thread the goal still needs.
    fn apply_goal_evidence_strict(
        &mut self,
        evidence: crate::goal::TurnEvidence,
        permit: Option<crate::task::TaskPermit>,
        (completed_turn, owner): (crate::task::TaskTurnId, crate::timeline::TimelineOwner),
        control: Option<&crate::goal::GoalControl>,
        workspace: Option<(&execution::goal_effect::GoalWorkspace, Option<String>)>,
        event: &mut Vec<SessionEvent>,
    ) -> Result<bool> {
        let Some(permit) = permit else {
            return Ok(false);
        };
        let task = self
            .task_controller
            .current()?
            .ok_or(crate::task::StaleTask)?;
        if task.kind() == crate::task::TaskKind::Plan {
            return Err(crate::task::StaleTask.into());
        }
        let mut evidence = evidence;
        let mut refused_control = None;
        if task.kind() == crate::task::TaskKind::Goal
            && (evidence.structured_complete
                || control.is_some_and(|control| {
                    control.termination == crate::goal::GoalTermination::Complete
                }))
        {
            let (workspace, _) = workspace
                .as_ref()
                .context("goal completion requires reserved workspace evidence")?;
            // A refused completion is an ordinary turn outcome: the goal stays active and its next
            // turn tells the model why, instead of failing the foreground that asked.
            let refusal = match workspace {
                execution::goal_effect::GoalWorkspace::Reserved(_) => None,
                execution::goal_effect::GoalWorkspace::Unprotected { .. } => {
                    Some(execution::goal_effect::GOAL_WORKSPACE_BUSY.to_owned())
                }
            };
            if let Some(reason) = refusal {
                evidence.structured_complete = false;
                refused_control = control.map(|control| crate::goal::GoalControl {
                    refusal: Some(reason),
                    ..control.clone()
                });
            }
        }
        let control = refused_control.as_ref().or(control);
        let observed_workspace = workspace
            .as_ref()
            .map(|(workspace, _)| (*workspace).checkpoint());
        let workspace =
            workspace.map(|(workspace, previous)| (workspace.checkpoint().clone(), previous));
        let observed = match control {
            Some(control) => self.task_controller.observe_goal_control(
                &mut self.store,
                control,
                workspace,
                (completed_turn.clone(), owner),
                evidence,
                self.clock.now_ms(),
            ),
            None => self.task_controller.observe_goal_with_workspace(
                &mut self.store,
                &permit,
                workspace,
                (completed_turn.clone(), owner),
                evidence,
                self.clock.now_ms(),
            ),
        };
        let (observed, decision) = observed?;
        if let Some(checkpoint) = observed_workspace
            && !matches!(decision, ContinuationDecision::Stop)
        {
            match self.task_controller.current()? {
                Some(active)
                    if active.id == task.id
                        && active.observed_turn.as_ref() == Some(&completed_turn) =>
                {
                    if let crate::task::WorkflowSnapshot::Goal { goal } = &active.workflow
                        && let Some(id) = &goal.observed_checkpoint
                        && self
                            .resident_task_checkpoint
                            .as_ref()
                            .is_none_or(|resident| resident.id != *id)
                    {
                        self.resident_task_checkpoint =
                            Some(Arc::new(crate::checkpoint::CheckpointRecord {
                                id: id.clone(),
                                ..checkpoint.clone()
                            }));
                    }
                }
                None => self.resident_task_checkpoint = None,
                Some(_) => {}
            }
        }
        let goal = GoalRecord {
            id: task.id.as_str().into(),
            session_id: self.session.id.clone(),
            objective: observed.objective,
            state: observed.state,
            continuation: observed.continuation,
            created_at_ms: task.created_at_ms,
            updated_at_ms: self.clock.now_ms(),
        };
        let continuing = match decision {
            ContinuationDecision::Continue | ContinuationDecision::RetryNoProgress => {
                event.push(self.event(
                    if task.kind() == crate::task::TaskKind::Goal {
                        forge_protocol::contract::SessionEventName::GoalChanged
                    } else {
                        forge_protocol::contract::SessionEventName::GoalContinueRequested
                    },
                    &goal,
                )?);
                true
            }
            ContinuationDecision::Complete
            | ContinuationDecision::Blocked
            | ContinuationDecision::Stalled => {
                event.push(self.event(
                    forge_protocol::contract::SessionEventName::GoalChanged,
                    &goal,
                )?);
                false
            }
            ContinuationDecision::Stop => return Ok(false),
        };
        Ok(continuing)
    }

    fn active_goal(&self) -> Result<GoalRecord> {
        self.current_goal()?.context("no active goal")
    }

    /// Name the session's task as paused while it is paused, for every turn's `<task>` section.
    fn paused_task_instructions(
        task: &crate::task::Task,
    ) -> Option<crate::provider::TaskInstructions> {
        use forge_provider_api::forge::{PausedTask, PausedTaskKind};
        if task.status() != crate::task::TaskStatus::Paused {
            return None;
        }
        let (kind, objective) = match &task.workflow {
            crate::task::WorkflowSnapshot::Goal { goal } => {
                (PausedTaskKind::Goal, goal.objective.clone())
            }
            crate::task::WorkflowSnapshot::Plan { plan } => {
                (PausedTaskKind::Plan, plan.artifact.request.clone())
            }
            crate::task::WorkflowSnapshot::Implement { execution } => {
                (PausedTaskKind::Execute, execution.title.clone())
            }
        };
        Some(crate::provider::TaskInstructions::Paused(PausedTask {
            kind,
            objective,
        }))
    }

    fn current_goal(&self) -> Result<Option<GoalRecord>> {
        if let Some(task) = self.task_controller.current()? {
            let (objective, state, continuation) = match &task.workflow {
                crate::task::WorkflowSnapshot::Goal { goal } => (
                    goal.objective.clone(),
                    goal.state,
                    goal.continuation.clone(),
                ),
                crate::task::WorkflowSnapshot::Implement { execution } => (
                    execution.title.clone(),
                    match execution.record.state {
                        PlanExecutionState::Active => GoalState::Active,
                        PlanExecutionState::Paused => GoalState::Paused,
                        PlanExecutionState::Complete => GoalState::Complete,
                        PlanExecutionState::Cancelled => GoalState::Cleared,
                        PlanExecutionState::Stalled => GoalState::Stalled,
                        PlanExecutionState::Blocked => GoalState::Blocked,
                    },
                    execution.continuation.clone(),
                ),
                crate::task::WorkflowSnapshot::Plan { .. } => return Ok(None),
            };
            return Ok(Some(GoalRecord {
                id: task.id.as_str().into(),
                session_id: self.session.id.clone(),
                objective,
                state,
                continuation,
                created_at_ms: task.created_at_ms,
                updated_at_ms: task.updated_at_ms,
            }));
        }
        Ok(None)
    }

    /// Capture the retained preview selected by a transport request.
    pub(crate) fn rollback_token(
        &self,
        preview_id: &str,
    ) -> std::result::Result<
        crate::exchange::rollback::PreparedRollbackToken,
        crate::exchange::rollback::RollbackFailure,
    > {
        let preview = crate::checkpoint::RestorePreview::load(
            &self.store.objects,
            &self.session.id,
            preview_id,
        )
        .map_err(|_| crate::exchange::rollback::RollbackFailure::AuthorityUnavailable)?;
        let mut token = crate::exchange::rollback::PreparedRollbackToken::capture(&preview)?;
        if let Some(original) = &preview.recovery_of {
            let revision = self.restore_revision()?;
            if &revision.preview_id != original {
                return Err(crate::exchange::rollback::RollbackFailure::StaleAuthority);
            }
            if let crate::exchange::rollback::PreparedRollbackToken::Workspace {
                recovery, ..
            } = &mut token
            {
                *recovery = Some(revision);
            }
        }
        Ok(token)
    }

    /// Capture interrupted restore authority for a transport recovery request.
    pub(crate) fn restore_revision(
        &self,
    ) -> std::result::Result<
        crate::exchange::rollback::RestoreRevision,
        crate::exchange::rollback::RollbackFailure,
    > {
        let journal =
            crate::checkpoint::RestoreJournal::load(&self.store.objects, &self.session.id)
                .map_err(|_| crate::exchange::rollback::RollbackFailure::AuthorityUnavailable)?
                .ok_or(crate::exchange::rollback::RollbackFailure::JournalMissing)?;
        crate::exchange::rollback::RestoreRevision::capture(&journal)
    }

    /// Capture file and history authority before a rollback enters the FIFO.
    pub(crate) fn capture_rollback(
        &self,
        command: &crate::exchange::rollback::RollbackCommand,
    ) -> std::result::Result<
        crate::exchange::rollback::RollbackCommand,
        crate::exchange::rollback::RollbackFailure,
    > {
        use crate::exchange::rollback::{PreparedRollbackToken, RollbackCommand, RollbackFailure};
        let mut captured = command.clone();
        match &mut captured {
            RollbackCommand::Prepare(selection)
            | RollbackCommand::Apply(PreparedRollbackToken::Conversation { selection }) => {
                let exchanges = self
                    .store
                    .list_exchange(&self.session.id)
                    .map_err(|_| RollbackFailure::AuthorityUnavailable)?;
                if !exchanges
                    .last()
                    .is_some_and(|exchange| exchange.id == selection.latest_exchange_id)
                {
                    return Err(RollbackFailure::StaleAuthority);
                }
                selection.capture_history(&exchanges)?;
            }
            RollbackCommand::Apply(PreparedRollbackToken::Workspace {
                preview_id,
                digest,
                recovery,
            }) => {
                let preview = crate::checkpoint::RestorePreview::load(
                    &self.store.objects,
                    &self.session.id,
                    preview_id,
                )
                .map_err(|_| RollbackFailure::AuthorityUnavailable)?;
                PreparedRollbackToken::Workspace {
                    preview_id: preview_id.clone(),
                    digest: digest.clone(),
                    recovery: recovery.clone(),
                }
                .validate(&preview)?;
                if let Some(revision) = recovery {
                    let journal = crate::checkpoint::RestoreJournal::load(
                        &self.store.objects,
                        &self.session.id,
                    )
                    .map_err(|_| RollbackFailure::AuthorityUnavailable)?
                    .ok_or(RollbackFailure::JournalMissing)?;
                    revision.validate(&journal)?;
                } else if preview.recovery_of.is_some() {
                    return Err(RollbackFailure::StaleAuthority);
                }
            }
            RollbackCommand::ResumeRestore(revision)
            | RollbackCommand::PrepareUndoRestore(revision) => {
                let journal =
                    crate::checkpoint::RestoreJournal::load(&self.store.objects, &self.session.id)
                        .map_err(|_| RollbackFailure::AuthorityUnavailable)?
                        .ok_or(RollbackFailure::JournalMissing)?;
                revision.validate(&journal)?;
            }
        }
        Ok(captured)
    }

    async fn prepare_rollback(
        &mut self,
        params: crate::protocol::rollback::PrepareRollback,
    ) -> Result<(crate::protocol::rollback::RestorePreview, Vec<SessionEvent>)> {
        let crate::protocol::rollback::PrepareRollback { exchange_id, .. } = params;
        let exchange_id = self
            .store
            .checkpoint_owner(&self.session.id, &exchange_id)?;
        let interaction = self.store.list_exchange(&self.session.id)?;
        let target_index = interaction
            .iter()
            .position(|item| item.id == exchange_id)
            .context("interaction not found")?;
        crate::error::ensure!(
            interaction[target_index].disposition() == crate::exchange::HistoryDisposition::Current,
            "selected exchange no longer belongs to the current workspace history"
        );
        crate::error::ensure!(
            interaction
                .iter()
                .skip(target_index)
                .all(|exchange| exchange.is_finished()),
            "rollback requires settled exchanges"
        );
        crate::exchange::rollback::require_workspace_checkpoints(&interaction[target_index..])?;
        self.store
            .require_settled_exchange_tree(
                &self.session.id,
                &interaction
                    .iter()
                    .skip(target_index)
                    .map(|exchange| exchange.id.clone())
                    .collect::<Vec<_>>(),
            )
            .context("rollback requires settled child work")?;
        use crate::storage::ExchangeCheckpointRole;
        let (expected_exchange, expected_role) = interaction
            .iter()
            .rev()
            .find(|item| item.disposition() != crate::exchange::HistoryDisposition::Superseded)
            .and_then(|item| match item.disposition() {
                crate::exchange::HistoryDisposition::Current => item
                    .checkpoint_after
                    .as_ref()
                    .map(|_| (item, ExchangeCheckpointRole::Closing)),
                crate::exchange::HistoryDisposition::RolledBack => item
                    .checkpoint_before
                    .as_ref()
                    .map(|_| (item, ExchangeCheckpointRole::Initial)),
                crate::exchange::HistoryDisposition::Superseded => None,
            })
            .context("latest interaction has no checkpoint")?;
        let expected = self
            .store
            .load_exchange_checkpoint(expected_exchange, expected_role)?
            .context("latest checkpoint is missing")?;
        let target = self
            .store
            .load_exchange_checkpoint(&interaction[target_index], ExchangeCheckpointRole::Initial)?
            .context("selected interaction has no checkpoint")?;
        crate::error::ensure!(
            expected.session_id == self.session.id && target.session_id == self.session.id,
            "workspace rollback checkpoint belongs to another session"
        );
        let WorkspaceKind::Git(workspace) = &self.workspace_kind else {
            crate::error::bail!("rollback is unavailable because this session has NO CHECKPOINT")
        };
        self.require_restore_recovered()?;
        let repository_id = self.store.rollback_repository(
            workspace,
            interaction[target_index..]
                .iter()
                .filter(|exchange| {
                    exchange.disposition() == crate::exchange::HistoryDisposition::Current
                })
                .chain([expected_exchange]),
        )?;
        let objects = self.store.objects.clone();
        let workspace = workspace.to_owned();
        let exchange_ids = interaction
            .iter()
            .skip(target_index)
            .map(|exchange| exchange.id.clone())
            .collect();
        let preview = tokio::task::spawn_blocking(move || {
            let mut preview = crate::checkpoint::RestorePreview::prepare_in_repository(
                &objects,
                &workspace,
                &expected,
                &target,
                repository_id,
            )?;
            preview.exchange_ids = exchange_ids;
            preview.save(&objects)?;
            Ok::<_, crate::error::HarnessError>(preview)
        })
        .await
        .context("restore preparation worker failed")??;
        let summary = crate::protocol::rollback::RestorePreview::page(
            &preview.id,
            preview.path.len(),
            &preview.warning,
            0,
        );
        Ok((summary, Vec::new()))
    }

    fn require_restore_recovered(&self) -> Result<()> {
        Self::check_restore_journal(&self.store, &self.session.id)
    }

    /// Keep recovery attached to the checkout that owns the interrupted restore.
    fn check_restore_journal(store: &SqliteStore, session_id: &str) -> Result<()> {
        if let Some(progress) =
            crate::checkpoint::RestoreJournal::progress(&store.objects, session_id)?
        {
            crate::error::ensure!(
                progress.state == crate::checkpoint::RestoreState::Complete,
                "an interrupted restore requires recovery before new workspace work; open Harness undo"
            );
        }
        Ok(())
    }

    async fn apply_rollback(
        &mut self,
        params: RollbackTarget,
    ) -> Result<(RestoreReceipt, Vec<SessionEvent>)> {
        match params.scope.as_deref().unwrap_or("workspace") {
            "conversation" => return self.rollback_conversation(params).await,
            "workspace" => {}
            _ => crate::error::bail!("unknown rollback scope"),
        }
        let preview_id = params.preview_id.context("preview_id is required")?;
        let objects = self.store.objects.clone();
        let session_id = self.session.id.clone();
        let preview = tokio::task::spawn_blocking(move || {
            crate::checkpoint::RestorePreview::load(&objects, &session_id, &preview_id)
        })
        .await
        .context("restore preview read failed")??;
        crate::error::ensure!(
            crate::workspace::same(&preview.workspace, &self.session.workspace),
            "restore preview belongs to another workspace"
        );
        let exchanges = self.store.list_exchange(&self.session.id)?;
        crate::error::ensure!(
            exchanges.iter().all(|exchange| exchange.is_finished()),
            "cancel or finish the active exchange before restoring files"
        );
        if let Some(first) = preview.exchange_ids.first() {
            let position = exchanges
                .iter()
                .position(|exchange| &exchange.id == first)
                .context("restore exchange disappeared")?;
            crate::error::ensure!(
                exchanges[position..]
                    .iter()
                    .map(|exchange| &exchange.id)
                    .eq(preview.exchange_ids.iter())
                    && exchanges[position].disposition()
                        == crate::exchange::HistoryDisposition::Current,
                "restore preview is stale: exchange history changed"
            );
            self.native_rewind(&exchanges, position)?;
            self.store
                .require_settled_exchange_tree(&self.session.id, &preview.exchange_ids)
                .context("rollback requires settled child work")?;
        }
        let journal = GitCheckpoint::new(&preview.workspace)
            .apply_preview(
                Arc::clone(&self.repositories),
                self.store.objects.clone(),
                preview,
                false,
            )
            .await?;
        self.finish_restore(journal).await
    }

    async fn finish_restore(
        &mut self,
        mut journal: crate::checkpoint::RestoreJournal,
    ) -> Result<(RestoreReceipt, Vec<SessionEvent>)> {
        // A host exit after the database commit leaves FilesComplete evidence.
        // Reconcile that commit rather than mutating the task or provider twice.
        let history = self.store.list_exchange(&self.session.id)?;
        let committed = !journal.preview.exchange_ids.is_empty()
            && journal
                .preview
                .exchange_ids
                .iter()
                .enumerate()
                .all(|(index, id)| {
                    let expected = if index == 0 {
                        crate::exchange::HistoryDisposition::RolledBack
                    } else {
                        crate::exchange::HistoryDisposition::Superseded
                    };
                    history
                        .iter()
                        .any(|exchange| &exchange.id == id && exchange.disposition() == expected)
                });
        let events = if committed {
            Vec::new()
        } else {
            self.finish_conversation_rollback(&journal.preview.exchange_ids)
                .await?
        };
        journal.state = crate::checkpoint::RestoreState::Complete;
        journal.save(&self.store.objects)?;
        Ok((
            RestoreReceipt {
                restored: true,
                scope: None,
            },
            events,
        ))
    }

    async fn rollback_conversation(
        &mut self,
        params: RollbackTarget,
    ) -> Result<(RestoreReceipt, Vec<SessionEvent>)> {
        self.require_restore_recovered()?;
        let requested = params.exchange_id.context("exchange_id is required")?;
        let target = self.store.checkpoint_owner(&self.session.id, &requested)?;
        let expected_latest = params
            .latest_exchange_id
            .context("latest_exchange_id is required")?;
        let exchanges = self.store.list_exchange(&self.session.id)?;
        crate::error::ensure!(
            exchanges
                .last()
                .is_some_and(|exchange| exchange.id == expected_latest),
            "conversation changed; select the rollback interaction again"
        );
        let position = exchanges
            .iter()
            .position(|exchange| exchange.id == target)
            .context("rollback interaction disappeared")?;
        crate::error::ensure!(
            exchanges[position].disposition() == crate::exchange::HistoryDisposition::Current,
            "selected interaction has already been rolled back"
        );
        crate::error::ensure!(
            exchanges.iter().all(|exchange| exchange.is_finished()),
            "cancel or finish active work before conversation rollback"
        );
        let ids = exchanges[position..]
            .iter()
            .map(|exchange| exchange.id.clone())
            .collect::<Vec<_>>();
        self.store
            .require_settled_exchange_tree(&self.session.id, &ids)
            .context("rollback requires settled child work")?;
        let events = self.finish_conversation_rollback(&ids).await?;
        Ok((
            RestoreReceipt {
                restored: true,
                scope: Some("conversation"),
            },
            events,
        ))
    }

    async fn finish_conversation_rollback(
        &mut self,
        exchange_ids: &[String],
    ) -> Result<Vec<SessionEvent>> {
        let Some(first) = exchange_ids.first() else {
            return Ok(Vec::new());
        };
        let exchanges = self.store.list_exchange(&self.session.id)?;
        let position = exchanges
            .iter()
            .position(|exchange| &exchange.id == first)
            .context("rollback interaction disappeared")?;
        let native = self.native_rewind(&exchanges, position)?;
        if let Some(native) = &native {
            self.provider
                .thread_rewind(native.request.clone(), native.after.clone())
                .await
                .context("provider conversation rewind failed")?;
        }
        let mut session = self.session.clone();
        if let Some(task) = self.task_controller.current()? {
            self.task_controller.change(
                &mut self.store,
                Some(&task.revision),
                crate::task::TaskChange::Clear,
                self.clock.now_ms(),
            )?;
            session.active_task = None;
            self.comparison_retry = None;
        }
        self.apply_rewound_conversation(&mut session, native.as_ref())?;
        self.store.record_rollback(&session, exchange_ids)?;
        self.session = session;
        self.automatic_compaction_source = self
            .store
            .indexed_automatic_compaction_source(&self.session.id)?;
        self.observer
            .record_context_usage(&self.session.id, self.session.context_usage.as_ref())?;
        self.context_usage_fresh = false;
        self.rolled_back_events(exchange_ids)
    }

    /// Announce a committed conversation rollback together with the transcript
    /// patch that removes the rolled-back exchanges. Lua treats
    /// `interaction_rolled_back` as a state refresh, which never rewrites the
    /// transcript document, so the patch must travel with the event.
    pub(super) fn rolled_back_events(
        &mut self,
        exchange_ids: &[String],
    ) -> Result<Vec<SessionEvent>> {
        self.following_usage = self.store.following_session_metrics(&self.session.id)?;
        self.cold_check_setup = self
            .store
            .current_exchange_state(&self.session.id)?
            .follow_up_check_setup();
        let first = exchange_ids
            .first()
            .context("rollback requires an exchange")?;
        let exchange = self
            .store
            .load_exchange(first)?
            .filter(|exchange| exchange.session_id == self.session.id)
            .context("rolled-back interaction disappeared")?;
        let mut events = vec![self.event(
            forge_protocol::contract::SessionEventName::InteractionRolledBack,
            exchange,
        )?];
        {
            let patch = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .refresh_rolled_back_exchanges(&self.store, exchange_ids)?;
            if !patch.is_empty() {
                events.push(self.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    patch.notification(),
                )?);
            }
        }
        let patch = self.reconcile_timeline()?;
        if !patch.is_empty() {
            events.push(self.event(
                forge_protocol::contract::SessionEventName::DocumentChanged,
                patch.notification(),
            )?);
        }
        Ok(events)
    }

    async fn new_session(
        &mut self,
        params: crate::protocol::session::NewSessionRequest,
    ) -> Result<(BrokerSnapshot, Vec<SessionEvent>)> {
        let model = NewSessionModel::resolve(
            || Ok(self.provider.clone()),
            &self.session.workspace,
            &params,
        )
        .await?;
        let now_ms = self.clock.now_ms();
        let child = prepare_new_session_with_model(
            self.providers,
            &self.data_root,
            &self.client_id,
            self.provider_launch.kind.as_str(),
            self.capability.native_compact,
            &self.session.id,
            params.name.as_deref(),
            now_ms,
            model,
        )?;
        let snapshot = self.snapshot_for_session(child.clone())?;
        Ok((
            snapshot,
            vec![SessionEvent::new(
                child.id.clone(),
                forge_protocol::contract::SessionEventName::SessionCreated,
                child,
            )?],
        ))
    }

    async fn configure_session(
        &mut self,
        request: crate::protocol::configuration::ConfigureSession,
    ) -> Result<(HarnessSession, Vec<SessionEvent>)> {
        let (_, patch) = request.into_patch()?;
        let preparation = self.prepare_configuration(patch.fields())?;
        let models = if preparation.needs_catalog() {
            let result = self.prepare_configuration_catalog()?.run().await?;
            self.commit_configuration_catalog(result)?
        } else {
            Vec::new()
        };
        let mut candidate = self.build_configuration_candidate(preparation, &models)?;
        if let Some(job) = self.prepare_candidate_reconcile(&candidate)? {
            let result = job.run().await?;
            self.certify_candidate_reconcile(&mut candidate, result)?;
        }
        let session = self.commit_configuration_candidate(candidate)?;
        let event = self.configuration_event(self.observer.publish_client_snapshot(self)?)?;
        Ok((session, vec![event]))
    }

    /// Resolve persisted ownership across primary and child-agent exchanges.
    fn compaction_exchange_owner(
        &self,
        compaction: &crate::provider::Compaction,
        scope: Option<&crate::provider::InvocationScope>,
    ) -> Result<Option<String>> {
        self.store.exchange_compaction_owner(
            &self.session.id,
            &compaction.thread_id,
            &compaction.id,
            scope.map(|owner| owner.exchange_id.as_str()),
        )
    }

    /// Commit an active exchange's compaction before publishing its in-memory evidence.
    fn publish_exchange_compaction(
        &mut self,
        exchange: &Exchange,
        position: usize,
    ) -> Result<TimelinePatch> {
        let status = self.live_interaction_status(Some(exchange))?;
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_exchange_compaction(
                exchange,
                position,
                &status,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )?;
        match patch {
            Some(patch) => Ok(patch),
            None => self.reconcile_committed_live_interaction(exchange),
        }
    }

    fn retain_live_exchange_compaction(
        &mut self,
        exchange: &mut Exchange,
        compaction: &crate::provider::Compaction,
        now_ms: i64,
        address: Option<&crate::provider::TurnAddress>,
    ) -> Result<usize> {
        let retained = self.store.retain_active_exchange_compaction(
            &self.session.id,
            exchange,
            compaction,
            now_ms,
            address,
        )?;
        let (position, _) = exchange
            .project_retained_compaction_edit(&retained.node, &retained.predecessor)?
            .context("committed compaction lost its live source row")?;
        if self
            .automatic_compaction_source
            .as_ref()
            .is_some_and(|source| source.exchange_id == exchange.id)
        {
            self.record_automatic_compaction_source(exchange);
        }
        Ok(position)
    }

    /// Merge active and background notifications into their persisted timeline owner.
    fn retain_external_compaction(
        &mut self,
        compaction: crate::provider::Compaction,
        address: Option<&crate::provider::TurnAddress>,
        now_ms: i64,
    ) -> Result<ExternalCompaction> {
        if let Some(edit) = self.retain_owned_compaction_progress(&compaction, now_ms)? {
            return Ok(edit);
        }
        let scope = address.map(|address| &address.scope);
        if let Some(exchange) = self.compaction_exchange_owner(&compaction, scope)? {
            if self.store.merge_indexed_restart_compaction(
                &self.session.id,
                &exchange,
                &compaction,
                now_ms,
            )? {
                return Ok(ExternalCompaction::RestartedExchange(exchange));
            }
            if let Some(address) = address
                && exchange != address.scope.exchange_id.as_str()
                && let Some(edit) = self.store.admit_late_exchange_compaction(
                    &self.session.id,
                    address,
                    &compaction,
                    now_ms,
                )?
            {
                return Ok(ExternalCompaction::Exchange(Box::new(edit)));
            }
            let edit = self
                .store
                .observe_retained_exchange_compaction(
                    &self.session.id,
                    &exchange,
                    &compaction,
                    now_ms,
                )?
                .context("the retained compaction disappeared from its exchange")?;
            Ok(ExternalCompaction::Exchange(Box::new(edit)))
        } else {
            let existing = self.store.load_session_compaction(
                &self.session.id,
                &compaction.thread_id,
                &compaction.id,
            )?;
            let thread_id = compaction.thread_id.clone();
            let operation_id = compaction.id.clone();
            // An existing operation keeps its original owner even if this update is turnless.
            let target = if existing.is_some() {
                compaction::CompactionTarget::OtherOwner
            } else {
                compaction::compaction_target(
                    None,
                    address,
                    &compaction,
                    &crate::provider::ThreadOwner::root(&self.session.id),
                )
            };
            let record = if let Some(mut record) = existing {
                if let SessionEventKind::Compaction {
                    compaction: existing,
                } = &mut record.detail
                {
                    existing.observe(compaction, now_ms);
                }
                record
            } else {
                // The observer can receive a turn's first compaction event after its foreground
                // has released the inbox. The retained invocation still owns that event.
                if let Some(address) = address
                    && let Some(edit) = self.store.admit_late_exchange_compaction(
                        &self.session.id,
                        address,
                        &compaction,
                        now_ms,
                    )?
                {
                    return Ok(ExternalCompaction::Exchange(Box::new(edit)));
                }
                SessionEventRecord {
                    id: format!(
                        "{}:compaction:{}:{}",
                        self.session.id, compaction.thread_id, compaction.id
                    ),
                    session_id: self.session.id.clone(),
                    owner: crate::timeline::TimelineOwner::session(&self.session.id),
                    created_at_ms: now_ms,
                    detail: SessionEventKind::Compaction {
                        compaction: (compaction.observed(now_ms)).into(),
                    },
                }
            };
            self.store.save_session_event(&record)?;
            if target == compaction::CompactionTarget::BetweenTurns {
                self.context_growth.invalidate();
            }
            self.record_standalone_compaction(&record)?;
            Ok(ExternalCompaction::Session {
                thread_id,
                operation_id,
            })
        }
    }

    fn reconcile_session_compaction(
        &mut self,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<TimelinePatch> {
        if let Some((_, patch)) = self.publish_standalone_compaction(thread_id, operation_id)? {
            return Ok(patch);
        }
        let document = {
            Some(
                self.presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .refresh_indexed_compaction(&self.store, thread_id, operation_id)?,
            )
        };
        let status = self.reconcile_timeline()?;
        Ok(if status.is_empty() {
            document.unwrap_or(status)
        } else {
            status
        })
    }

    fn publish_idle_exchange_compaction(
        &self,
        edit: &crate::storage::RetainedCompaction,
    ) -> Result<Option<TimelinePatch>> {
        let Some((root, state)) = self.store.compaction_status_root(&self.session.id)? else {
            return Ok(None);
        };
        let settled_phase = if edit.exchange_id == root {
            // Required questions and session operations can override the finished exchange's
            // compaction phase. Reconcile their composed status when either is active.
            if self.standalone_compaction_start().is_some()
                || self.questions.snapshot()?.required_pending()
            {
                return Ok(None);
            }
            Some(self.live_interaction_status(None)?)
        } else {
            None
        };
        self.presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .update_retained_exchange_compaction(
                (&root, state),
                edit,
                settled_phase,
                self.observer.status_thoughts.load(Ordering::Relaxed),
            )
    }

    /// Deliver queued session observations in provider order under broker ownership.
    pub(crate) fn drain_session_events(&mut self) -> Result<Vec<SessionEvent>> {
        let mut updates = std::mem::take(&mut self.settlement_events);
        let inbox = self.observer.session_events();
        // A live foreground applies the inbox in its own publication order; it hands any
        // remainder back when its claim ends.
        if inbox.foreground_claimed() {
            return Ok(updates);
        }
        for observation in inbox.drain()? {
            updates.extend(self.observe_session_event(observation)?);
        }
        Ok(updates)
    }

    /// Retain session notifications after provider execution has released the broker.
    pub(crate) fn observe_session_event(
        &mut self,
        observation: OwnerObservation,
    ) -> Result<Vec<SessionEvent>> {
        let observation = match observation {
            OwnerObservation::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                let applied = self.apply_observed_file_change(&binding_id, &scope, &change)?;
                return Ok(self.prepare_provider_delivery(applied)?.events);
            }
            OwnerObservation::Event(event) => event,
            OwnerObservation::InputAcceptance {
                scope,
                receipt,
                presentation,
            } => {
                let exchange_id = scope.exchange_id.as_str();
                let now_ms = self.clock.now_ms();
                if let Some(parked) = self
                    .exchange_runtime
                    .as_mut()
                    .and_then(|runtime| runtime.waiting.as_deref_mut())
                    .filter(|exchange| exchange.id == exchange_id)
                {
                    Self::apply_durable_input_acceptance(
                        &mut self.store,
                        &self.questions,
                        parked,
                        &scope,
                        &receipt,
                        &presentation,
                        now_ms,
                    )?;
                    let source = parked.clone();
                    let patch = self.present_admitted_interaction(source)?;
                    return Ok(if patch.is_empty() {
                        Vec::new()
                    } else {
                        vec![self.event(
                            forge_protocol::contract::SessionEventName::DocumentChanged,
                            patch.notification(),
                        )?]
                    });
                }
                let current = self.retained_settlement_exchange(exchange_id)?;
                let resident = current.is_some();
                let mut interaction = match current {
                    Some(exchange) => exchange,
                    None => self
                        .store
                        .load_exchange(exchange_id)?
                        .context("accepted receipt has no original exchange")?,
                };
                Self::apply_durable_input_acceptance(
                    &mut self.store,
                    &self.questions,
                    &mut interaction,
                    &scope,
                    &receipt,
                    &presentation,
                    now_ms,
                )?;
                let patch = if resident {
                    self.present_admitted_interaction(interaction)?
                } else {
                    self.recover_late_projection(exchange_id, None)?
                };
                return Ok(if patch.is_empty() {
                    Vec::new()
                } else {
                    vec![self.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        patch.notification(),
                    )?]
                });
            }
        };

        crate::error::ensure!(
            observation.scope().owner().session_id().as_str() == self.session.id,
            "session observation crosses original ownership"
        );
        if observation.scope().owner() != crate::provider::ThreadOwner::root(&self.session.id)
            || matches!(
                &observation,
                HarnessEvent::Native {
                    event: boxed_native_event,
                    ..
                }
             if matches!(boxed_native_event.as_ref(), ProviderEvent::Agent { .. }))
        {
            return self.observe_child_session_event(&observation);
        }
        if matches!(
           &observation,
           HarnessEvent::Native {
               event: boxed_native_event,
               ..
           }
        if matches!(boxed_native_event.as_ref(), ProviderEvent::Provider {
                   event: forge_provider_api::ProviderConnectionEvent::Unavailable(_)
               }))
        {
            return self.observe_child_session_event(&observation);
        }
        if let HarnessEvent::Host {
            scope,
            event:
                HostEvent::CapabilitiesNegotiated {
                    binding_id,
                    manifest,
                    history,
                    skill_overrides,
                },
        } = &observation
        {
            let warning = self.apply_negotiated_capabilities(
                scope,
                binding_id,
                manifest,
                history.as_ref(),
                skill_overrides,
            )?;
            return warning
                .into_iter()
                .map(|update| {
                    self.event(
                        forge_protocol::contract::SessionEventName::ProviderEvent,
                        &update,
                    )
                })
                .collect();
        }
        let now_ms = observation.observed_at_ms(self.clock.now_ms());
        if let HarnessEvent::Native { scope, event, .. } = &observation
            && let ProviderEvent::Item { event, .. } = event.as_ref()
            && crate::exchange::tool_event(event)
            && let Some(invocation) = scope.invocation()
            && self
                .exchange_runtime
                .as_ref()
                .and_then(|runtime| runtime.waiting.as_ref())
                .is_some_and(|exchange| exchange.has_invocation(invocation))
        {
            let mut runtime = self
                .exchange_runtime
                .take()
                .expect("checked parked runtime");
            let mut exchange = runtime.waiting.take().expect("checked parked exchange");
            let mut events = Vec::new();
            let applied = self.apply_provider_event(
                &mut runtime,
                &mut exchange,
                observation,
                &mut events,
                None,
                &[],
            );
            runtime.waiting = Some(exchange);
            self.exchange_runtime = Some(runtime);
            events.extend(self.prepare_provider_delivery(applied?)?.events);
            return Ok(events);
        }
        if let HarnessEvent::Native {
            source,
            scope,
            event,
        } = &observation
        {
            let event = event.as_ref();
            match event {
                ProviderEvent::Provider {
                    event:
                        forge_provider_api::ProviderConnectionEvent::CapabilitiesChanged(manifest),
                } => {
                    if self.provider.binding_source_status(
                        &source.binding_id,
                        &scope.owner(),
                        None,
                    )? == crate::provider::NativeBindingStatus::Active
                    {
                        self.apply_effective_capabilities(manifest.clone())?;
                    }
                    return Ok(Vec::new());
                }
                ProviderEvent::Thread {
                    thread_id,
                    event: forge_provider_api::ThreadEvent::ContextUsage(usage),
                } => {
                    let (notification, _) = ingest::thread::apply_context_report(
                        self,
                        &source.binding_id,
                        scope,
                        None,
                        thread_id,
                        usage,
                    )?;
                    return notification
                        .map(|update| {
                            self.event(
                                forge_protocol::contract::SessionEventName::ProviderEvent,
                                &update,
                            )
                        })
                        .transpose()
                        .map(|event| event.into_iter().collect());
                }
                ProviderEvent::Thread {
                    thread_id,
                    event: forge_provider_api::ThreadEvent::IdentityResolved(id),
                } => {
                    if self.provider.binding_source_status(
                        &source.binding_id,
                        &scope.owner(),
                        Some(thread_id),
                    )? == crate::provider::NativeBindingStatus::RetiredKnown
                    {
                        return Ok(Vec::new());
                    }
                    self.retain_session_identity(&scope.owner(), id)?;
                    return Ok(Vec::new());
                }
                ProviderEvent::Thread {
                    event: forge_provider_api::ThreadEvent::CompactionUpdated { .. },
                    thread_id,
                } => {
                    if self.provider.binding_source_status(
                        &source.binding_id,
                        &scope.owner(),
                        Some(thread_id),
                    )? == crate::provider::NativeBindingStatus::RetiredKnown
                    {
                        return Ok(Vec::new());
                    }
                    let address = observed_compaction_address(&observation);
                    let (_, compaction) = into_compaction_observation(
                        observation,
                        &crate::provider::ThreadOwner::root(&self.session.id),
                        self.session.context_usage.as_ref(),
                    );
                    let owns_resident_attempt = self.owns_resident_compaction(&compaction);
                    let committed =
                        self.retain_external_compaction(compaction, address.as_ref(), now_ms)?;
                    if owns_resident_attempt
                        && let ExternalCompaction::RestartedExchange(id) = &committed
                        && let Some(patch) = self.publish_restart_compaction(id, None)?
                    {
                        return if patch.is_empty() {
                            Ok(Vec::new())
                        } else {
                            Ok(vec![self.event(
                                forge_protocol::contract::SessionEventName::DocumentChanged,
                                patch.notification(),
                            )?])
                        };
                    }
                    let patch = match &committed {
                        ExternalCompaction::Exchange(edit) => {
                            self.publish_idle_exchange_compaction(edit)?
                        }
                        ExternalCompaction::RestartedExchange(_)
                        | ExternalCompaction::Session { .. } => None,
                    };
                    let patch = match patch {
                        Some(patch) => patch,
                        None => match &committed {
                            ExternalCompaction::Session {
                                thread_id,
                                operation_id,
                            } => self.reconcile_session_compaction(thread_id, operation_id)?,
                            ExternalCompaction::Exchange(_)
                            | ExternalCompaction::RestartedExchange(_) => {
                                self.reconcile_timeline()?
                            }
                        },
                    };
                    let mut events = Vec::new();
                    if !patch.is_empty() {
                        events.push(self.event(
                            forge_protocol::contract::SessionEventName::DocumentChanged,
                            patch.notification(),
                        )?);
                    }
                    if let Some(id) = committed.exchange_id()
                        && self.store.has_exchange_summary(&self.session.id, id)?
                    {
                        let patch = self.refresh_indexed_exchange(id)?;
                        if !patch.is_empty() {
                            events.push(self.event(
                                forge_protocol::contract::SessionEventName::DocumentChanged,
                                patch.notification(),
                            )?);
                        }
                    }
                    return Ok(events);
                }
                ProviderEvent::Provider { .. }
                | ProviderEvent::Thread { .. }
                | ProviderEvent::Agent { .. } => return self.idle_observation_events(&observation),
                ProviderEvent::Turn { .. } | ProviderEvent::Item { .. } => {}
            }
        }
        if let Some(address) = Self::read_row_turn(&observation)
            && let Some(patch) =
                self.publish_late_read_rows(&observation, &address, None, now_ms)?
        {
            return Ok(match patch {
                Some(patch) if !patch.is_empty() => {
                    vec![self.event(
                        forge_protocol::contract::SessionEventName::DocumentChanged,
                        patch.notification(),
                    )?]
                }
                _ => Vec::new(),
            });
        }
        if let Some(address) = native_turn_address(&observation) {
            match self.commit_settled_turn_metadata(&observation, &address)? {
                crate::storage::SettledTurnMetadata::Unresolved => {}
                crate::storage::SettledTurnMetadata::Duplicate
                | crate::storage::SettledTurnMetadata::Retracted => {
                    return self.idle_observation_events(&observation);
                }
                crate::storage::SettledTurnMetadata::Committed {
                    exchange_id,
                    turn_id,
                    edit,
                } => {
                    let mut updates = Vec::new();
                    if let crate::turn::TurnMetadataChange::Model { model, .. } = &edit.change
                        && let HarnessEvent::Native { source, scope, .. } = &observation
                        && self.store.latest_root_turn_is(
                            &self.session.id,
                            &exchange_id,
                            &turn_id,
                        )?
                        && self
                            .provider
                            .binding_source_status(
                                &source.binding_id,
                                &scope.owner(),
                                Some(&address.thread_id),
                            )
                            .is_ok_and(|status| {
                                status == crate::provider::NativeBindingStatus::Active
                            })
                    {
                        self.retain_resolved_model(Some(model.model_id.as_str().to_owned()))?;
                        updates.push(self.event(
                            forge_protocol::contract::SessionEventName::ProviderEvent,
                            SessionUpdate::Runtime {
                                session_id: self.session.id.clone(),
                                runtime: crate::provider::ProviderRuntime {
                                    provider: self.session.provider.clone(),
                                    model: self.session.resolved_model.clone(),
                                },
                            },
                        )?);
                    }
                    let patch = self.publish_committed_turn_metadata(&exchange_id, &edit, None)?;
                    if !patch.is_empty() {
                        updates.push(self.event(
                            forge_protocol::contract::SessionEventName::DocumentChanged,
                            patch.notification(),
                        )?);
                    }
                    return if updates.is_empty() {
                        self.idle_observation_events(&observation)
                    } else {
                        Ok(updates)
                    };
                }
            }
            if let Some(patch) = self.publish_late_turn_update(&observation, &address, None)? {
                return Ok(match patch {
                    Some(patch) if !patch.is_empty() => {
                        vec![self.event(
                            forge_protocol::contract::SessionEventName::DocumentChanged,
                            patch.notification(),
                        )?]
                    }
                    _ => Vec::new(),
                });
            }
        }
        self.idle_observation_events(&observation)
    }

    fn idle_observation_events(&self, observation: &HarnessEvent) -> Result<Vec<SessionEvent>> {
        Ok(match SessionUpdate::from_observation(observation) {
            Some(update) => vec![self.event(
                forge_protocol::contract::SessionEventName::ProviderEvent,
                &update,
            )?],
            None => Vec::new(),
        })
    }

    /// Preserve the local driver's compatibility entry while sharing owned compaction settlement.
    async fn compact_session(
        &mut self,
        manual: bool,
    ) -> Result<(BrokerSnapshot, Vec<SessionEvent>)> {
        // The first input opens the native conversation, so compacting an unused chat would
        // open an empty provider conversation solely to compact it.
        crate::error::ensure!(
            self.session.provider_session_id.is_some()
                || !self.store.list_exchange(&self.session.id)?.is_empty(),
            "Nothing to compact: this conversation has no provider history yet"
        );
        let registry = self.execution_registry();
        registry
            .owner(crate::provider::ThreadOwner::root(&self.session.id))
            .await?;
        let provenance = if manual {
            compaction::CompactionProvenance::Manual
        } else {
            compaction::CompactionProvenance::Automatic {
                turn_id: self
                    .session
                    .last_compaction_turn
                    .clone()
                    .context("automatic compaction requires its authorizing turn")?,
            }
        };
        let (job, started) = self.prepare_owned_compaction(provenance, None)?;
        let mut events = started.deliver_and_flush().await?;
        let observer = self.observer.session_events();
        let work = job.run();
        tokio::pin!(work);
        let result = loop {
            events.extend(self.drain_session_events()?);
            tokio::select! {
                result = &mut work => break result,
                ready = observer.notified() => ready?,
            }
        };
        events.extend(self.drain_session_events()?);
        let (completed, failure, _) = self.commit_owned_compaction(result)?;
        events.extend(completed.deliver_and_flush().await?);
        if let Some(error) = failure {
            return Err(error);
        }
        Ok((self.snapshot()?, events))
    }

    fn snapshot_for_session(&mut self, session: HarnessSession) -> Result<BrokerSnapshot> {
        let parent_session = std::mem::replace(&mut self.session, session);
        let child_workspace = crate::workspace::resolve(Path::new(&self.session.workspace))?;
        let parent_workspace = std::mem::replace(&mut self.workspace_kind, child_workspace);
        let child_registry = AgentRegistry::from_run_list(Vec::new());
        let parent_registry = std::mem::replace(&mut self.agent_registry, child_registry);
        let parent_runtime = self.exchange_runtime.take();
        let snapshot = self.snapshot();
        self.session = parent_session;
        self.workspace_kind = parent_workspace;
        self.agent_registry = parent_registry;
        self.exchange_runtime = parent_runtime;
        snapshot
    }

    /// Bind the current foreground's input decorations and tool context to an invocation snapshot.
    pub(crate) fn provider_request(
        &self,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let mut request = self.input_submission_request(input, mode)?;
        if !self.submitted_attachments.is_empty() {
            request.input = request
                .input
                .with_attachments(self.submitted_attachments.clone());
        }
        request.access = self.foreground_access(request.access);
        request.control_context = Some(self.control_turn_context(request.mode)?);
        if let Some(authoring) = request
            .control_context
            .as_ref()
            .and_then(|context| context.plan_authoring.as_ref())
        {
            let directory = authoring.directory().to_string_lossy().into_owned();
            let baseline = authoring
                .readable_directory()
                .to_string_lossy()
                .into_owned();
            if mode != PromptMode::ExecutePlan {
                request.access.effective_write_roots = Some(Arc::new(vec![directory.clone()]));
            }
            let mut roots = vec![directory, baseline];
            if let Some(report) = authoring.report_directory() {
                roots.push(report.display().to_string());
            }
            request.access.effective_read_roots = Some(Arc::new(roots));
        }
        if let Some(selection) = &self.question_model {
            let model = selection
                .model
                .clone()
                .unwrap_or_else(|| self.session.model.clone());
            if model != request.model {
                request.context_window = None;
            }
            request.model = model;
            request.effort = selection.effort.clone().unwrap_or_else(|| "default".into());
            request.service_tier = selection.service_tier.unwrap_or_default();
        }
        Ok(request)
    }

    /// Apply the write restriction of question discussions to the foreground's selected access.
    fn foreground_access(
        &self,
        mut access: crate::session::AccessPolicy,
    ) -> crate::session::AccessPolicy {
        if self.question_discussion {
            access.write_access = crate::session::WriteScope::Off;
            access.writable_directory.clear();
        }
        access
    }

    fn event(
        &self,
        name: forge_protocol::contract::SessionEventName,
        payload: impl Serialize,
    ) -> Result<SessionEvent> {
        Ok(SessionEvent::new(self.session.id.clone(), name, payload)?)
    }

    /// Clear the retracted prompt's derived name when no other exchange belongs to the session.
    fn release_retracted_prompt_name(&mut self, removed: &Exchange) -> Result<()> {
        if self.following_usage.is_some()
            || self
                .observer
                .admission
                .has_open_exchange(Some(&removed.id))?
        {
            return Ok(());
        }
        self.release_automatic_session_name(&removed.id)
    }

    /// Clear a derived name after the owner establishes that the conversation is empty.
    fn release_automatic_session_name(&mut self, opening_exchange_id: &str) -> Result<()> {
        if let Some(updated_at_ms) = self.store.release_automatic_session_name(
            &self.session.id,
            &self.client_id,
            opening_exchange_id,
            self.clock.now_ms(),
        )? {
            self.session.name.clear();
            self.session.updated_at_ms = updated_at_ms;
            self.observer.publish_thread_name(None);
        }
        Ok(())
    }

    fn record_context_usage(&mut self, usage: Option<crate::session::ContextUsage>) -> Result<()> {
        // Clearing the meter means the context changed without a measurement, such as a model
        // change or a rewind, so the next turn cannot start from the last one.
        self.observer
            .record_context_usage(&self.session.id, usage.as_ref())?;
        if usage.is_none() {
            self.context_growth.invalidate();
        }
        self.session.context_usage = usage;
        self.context_usage_fresh = true;
        Ok(())
    }

    fn retain_resolved_model(&mut self, model: Option<String>) -> Result<()> {
        if self.is_provisional() {
            self.session.resolved_model = model;
            return Ok(());
        }
        if self.session.resolved_model == model {
            return Ok(());
        }
        let updated_at_ms = self.clock.now_ms();
        self.store.save_resolved_session_model(
            &self.session.id,
            &self.client_id,
            model.as_deref(),
            updated_at_ms,
        )?;
        self.session.resolved_model = model;
        self.session.updated_at_ms = updated_at_ms;
        Ok(())
    }

    fn save_session_completion_metadata(&mut self) -> Result<()> {
        let approval_timeout = self
            .permission_coordinator
            .approval_timeout(&self.session.id)?;
        let (name, updated_at_ms) = self.store.save_completed_session_metadata(
            &self.session.id,
            &self.client_id,
            &self.session.provider_label,
            approval_timeout,
            self.clock.now_ms(),
        )?;
        self.session.approval_timeout = approval_timeout;
        self.session.name = name;
        self.session.updated_at_ms = updated_at_ms;
        Ok(())
    }

    fn save_session(&mut self) -> Result<()> {
        self.session.approval_timeout = self
            .permission_coordinator
            .approval_timeout(&self.session.id)?;
        let now_ms = self.clock.now_ms();
        self.session.acquire_lease(&self.client_id)?;
        self.session.updated_at_ms = now_ms;
        self.store
            .save_owned_session(&self.session, &self.client_id)?;
        self.session.name = self
            .store
            .load_session(&self.session.id)?
            .context("owned session is missing")?
            .name;
        Ok(())
    }

    fn save_preference(&mut self, update_model_preference: bool) -> Result<()> {
        if self.session.background {
            return Ok(());
        }
        let previous = self
            .store
            .load_preference(&self.session.workspace, &self.session.provider)?;
        let preference = preference_for_session(&self.session, previous, update_model_preference);
        self.store
            .save_preference(&self.session.workspace, &self.session.provider, &preference)
    }

    pub(crate) fn release_lease(&mut self) -> Result<()> {
        self.store
            .release_session_lease(&self.session.id, &self.client_id)
    }

    /// Resolve the durable data root for diagnostics and manual verification.
    pub fn data_root(&self) -> &Path {
        &self.data_root
    }
}

impl Drop for HarnessBroker {
    fn drop(&mut self) {
        let _ = self.release_lease();
    }
}

/// Resolve the admitted turn explicitly named by a compaction notification.
fn observed_compaction_address(observation: &HarnessEvent) -> Option<crate::provider::TurnAddress> {
    let HarnessEvent::Native { scope, event, .. } = observation else {
        return None;
    };
    let ProviderEvent::Thread {
        thread_id,
        event:
            forge_provider_api::ThreadEvent::CompactionUpdated {
                turn_id: Some(turn_id),
                ..
            },
    } = event.as_ref()
    else {
        return None;
    };
    Some(crate::provider::TurnAddress {
        scope: scope.invocation()?.clone(),
        thread_id: thread_id.clone(),
        turn_id: turn_id.clone(),
    })
}

/// Move the owned scope and record after dispatch has identified a compaction observation.
fn into_compaction_observation(
    observation: HarnessEvent,
    root: &crate::provider::ThreadOwner,
    usage: Option<&ContextUsage>,
) -> (crate::provider::EventScope, crate::provider::Compaction) {
    let HarnessEvent::Native { scope, event, .. } = observation else {
        unreachable!("compaction dispatch requires a native observation");
    };
    let ProviderEvent::Thread {
        event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
        ..
    } = *event
    else {
        unreachable!("compaction dispatch requires a compaction update");
    };
    let mut compaction = *compaction;
    compaction::fill_context_before(&mut compaction, root, usage.map(|usage| usage.used));
    (scope, compaction)
}

/// Resolve the original typed native turn using the already retained operational owner.
fn native_turn_address(observation: &HarnessEvent) -> Option<crate::provider::TurnAddress> {
    let HarnessEvent::Native { scope, event, .. } = observation else {
        return None;
    };
    match event.as_ref() {
        ProviderEvent::Turn {
            thread_id, turn_id, ..
        }
        | ProviderEvent::Item {
            thread_id, turn_id, ..
        } => Some(crate::provider::TurnAddress {
            scope: scope.invocation()?.clone(),
            thread_id: thread_id.clone(),
            turn_id: turn_id.clone(),
        }),
        ProviderEvent::Provider { .. }
        | ProviderEvent::Thread { .. }
        | ProviderEvent::Agent { .. } => None,
    }
}

fn preference_for_session(
    session: &HarnessSession,
    previous: Option<HarnessPreference>,
    update_model_preference: bool,
) -> HarnessPreference {
    let confirmed_revision = previous
        .as_ref()
        .and_then(|preference| preference.confirmed_revision);
    let (model, effort, model_setting) = match previous {
        Some(previous) if !update_model_preference => {
            (previous.model, previous.effort, previous.model_setting)
        }
        previous => {
            let mut model_setting = previous
                .map(|preference| preference.model_setting)
                .unwrap_or_default();
            // A session that never saw the catalog keeps the label an earlier selection learned.
            let label = session.model_label.clone().or_else(|| {
                model_setting
                    .get(&session.model)
                    .and_then(|setting| setting.label.clone())
            });
            model_setting.insert(
                session.model.clone(),
                ModelSetting {
                    reasoning: (session.effort != "default").then(|| session.effort.clone()),
                    context_window: session.context_window.clone(),
                    label,
                },
            );
            (session.model.clone(), session.effort.clone(), model_setting)
        }
    };
    HarnessPreference {
        access: session.access.clone(),
        shell: session.shell,

        model,
        effort,
        model_setting,
        service_tier: session.service_tier,
        plan_executor: session.plan_executor.clone(),
        plan_compact: session.plan_compact,
        approval_timeout: session.approval_timeout,
        tool_timeout: session.tool_timeout,
        confirmed_revision,
    }
}

/// Decode advisory fields independently from the in-memory RPC parameters.
fn parameter_hint<'de, D: serde::Deserializer<'de>, T: Deserialize<'de> + Default>(
    input: D,
) -> Result<T, D::Error> {
    Ok(T::deserialize(input).unwrap_or_default())
}

/// An omitted parameter is optional, but a supplied value must satisfy its contract.
fn present_parameter<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    T::deserialize(input).map(Some)
}

#[derive(Deserialize)]
struct QuestionChoice {
    question_id: String,
    response: PlanQuestionResponse,
}

#[derive(Deserialize)]
struct RollbackTarget {
    #[serde(default, deserialize_with = "parameter_hint")]
    scope: Option<String>,
    #[serde(default, deserialize_with = "parameter_hint")]
    exchange_id: Option<String>,
    #[serde(default, deserialize_with = "parameter_hint")]
    latest_exchange_id: Option<String>,
    #[serde(default, deserialize_with = "parameter_hint")]
    preview_id: Option<String>,
}

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct InterruptedRestore {
    pub applied: usize,
    pub files: usize,
}

#[derive(Serialize)]
struct SessionChanged<'a> {
    snapshot: &'a BrokerSnapshot,
}

#[derive(Serialize)]
struct ExchangeStatus<'a> {
    id: &'a str,
    state: ExchangeState,
}
#[derive(Serialize)]
struct PlanLifecycle<'a> {
    plan: Option<&'a PlanRecord>,
    lifecycle: Option<&'a PlanLifecycleRecord>,
}
#[derive(Serialize)]
struct PlanQuestionEvent<'a> {
    plan: &'a PlanRecord,
    lifecycle: &'a PlanLifecycleRecord,
    question: &'a PlanQuestionSet,
}
/// Internal admission always carries a document field, even for a detached prompt.
#[derive(Deserialize, Serialize)]
struct LocalPromptAdmission {
    #[serde(deserialize_with = "Deserialize::deserialize")]
    document: Option<forge_buffer::identity::DocumentId>,
    token: u64,
}

#[derive(Serialize)]
struct PromptParameters<'a> {
    text: &'a str,
}
#[derive(Serialize)]
struct PlanQuestionUpdated<'a> {
    plan: &'a PlanRecord,
}
/// Carry a session command result until the selected caller publishes it.
#[derive(Debug, Default, Serialize)]
#[serde(untagged)]
pub(crate) enum CommandReply {
    #[default]
    Empty,
    Snapshot {
        #[serde(flatten)]
        snapshot: Box<BrokerSnapshot>,
        #[serde(flatten)]
        checks: Option<CheckSettlement>,
    },
    Prompt(Box<PromptReceipt>),
    Receipt {
        id: String,
        #[serde(flatten)]
        state: crate::protocol::CommandCompletionState,
        action: &'static str,
    },
}

impl CommandReply {
    fn snapshot(snapshot: BrokerSnapshot) -> Self {
        Self::Snapshot {
            snapshot: Box::new(snapshot),
            checks: None,
        }
    }
    fn exchange_id(&self) -> Option<&str> {
        match self {
            Self::Prompt(receipt) => Some(&receipt.exchange.id),
            _ => None,
        }
    }
}

fn encode_reply<T: Serialize>(
    id: u64,
    (reply, event): (T, Vec<SessionEvent>),
) -> Result<DispatchResult> {
    Ok(DispatchResult {
        response: Response::success(id, reply)?,
        event,
    })
}

#[derive(Debug, Serialize)]
pub(crate) struct PromptReceipt {
    exchange: SettledExchange,
    session: HarnessSession,
    capability: ProviderCapability,
    #[serde(flatten)]
    checks: Option<CheckSettlement>,
}
#[derive(Debug, Serialize)]
struct SettledExchange {
    id: String,
    state: ExchangeState,
}

/// Check completion augments either a broker snapshot or the last repair exchange.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub(crate) enum CheckSettlement {
    Deferred {
        checks_deferred: bool,
    },
    Finished {
        automatic_checks: AutomaticCheckStatus,
    },
}
impl CheckSettlement {
    fn attach(self, response: &mut CommandReply) -> Result<()> {
        let checks = match response {
            CommandReply::Snapshot { checks, .. } => checks,
            CommandReply::Prompt(receipt) => &mut receipt.checks,
            _ => crate::error::bail!(
                "automatic checks require a session snapshot or a prompt receipt"
            ),
        };
        *checks = Some(self);
        Ok(())
    }
}

#[derive(Debug, Serialize)]
#[serde(untagged)]
pub(crate) enum AutomaticCheckStatus {
    Running {
        run_id: String,
        state: crate::checks::CheckState,
    },
    Blocked {
        run_id: String,
        blocked: String,
    },
}
#[derive(Serialize)]
struct QuestionAnswered<'a> {
    exchange_id: &'a str,
    question: &'a PlanQuestionSet,
    answer: &'a [PlanQuestionAnswer],
}
#[derive(Serialize)]
struct ExchangeReason<'a> {
    exchange_id: &'a str,
    reason: &'a str,
}
#[derive(Serialize)]
struct QuestionEvent<'a> {
    owner: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    plan_id: Option<Option<String>>,
    exchange_id: &'a str,
    elicitation: Option<&'a PlanElicitation>,
}

#[derive(Serialize)]
struct CancellationReceipt {
    cancel_requested: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    finalized_exchange_id: Option<String>,
}
#[derive(Serialize)]
struct RestoreReceipt {
    restored: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    scope: Option<&'static str>,
}
#[derive(Serialize)]
struct FailureTrace {
    error: String,
}
#[derive(Serialize)]
struct ProviderErrorEvent {
    kind: &'static str,
    text: String,
}

fn resolve_fork_name(
    name: Option<&str>,
    source_name: &str,
    existing_name_set: &HashSet<String>,
) -> String {
    name.map(str::trim)
        .filter(|name| !name.is_empty())
        .map(str::to_owned)
        .unwrap_or_else(|| {
            let base_name = if source_name.is_empty() {
                "fork".to_owned()
            } else {
                format!("{source_name}-fork")
            };
            (0_u64..)
                .map(|ordinal| format!("{base_name}-{ordinal}"))
                .find(|candidate| !existing_name_set.contains(candidate))
                .expect("fork ordinal space is unbounded")
        })
}

fn default_model() -> String {
    "default".into()
}
fn default_effort() -> String {
    "default".into()
}
fn default_goal_max_turns() -> u32 {
    20
}

pub use forge_provider_api::error::TurnCancelled;

#[cfg(test)]
pub(crate) mod test;
