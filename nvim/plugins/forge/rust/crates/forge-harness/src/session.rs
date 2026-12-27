//! Run provider turns, apply session commands and keep the active exchange available between turns.
use crate::history::session::repository as session_history;
pub(crate) use crate::error::SessionUnavailableError;
pub(crate) use crate::session_info::AsideOrigin;
pub(crate) use crate::session_info::ContextUsage;
pub(crate) use crate::session_info::ForkCreation;
pub use crate::session_info::HarnessPreference;
pub(crate) use crate::session_info::ModelSetting;
pub(crate) use crate::session_info::PlanExecutor;
pub use crate::session_info::SessionInfo;
pub use crate::session_info::SessionPurpose;
mod snapshot;
pub(crate) use crate::plan_answer::ActiveElicitation;
pub(crate) use snapshot::AgentSnapshot;
pub(crate) use snapshot::InterruptedRestore;
pub(crate) use snapshot::LiveSessionSnapshot;
mod turn_cancellation;
pub(crate) use turn_cancellation::TurnCancellation;
pub(crate) use turn_cancellation::TurnCancellationSignal;
pub mod shell;
pub(crate) use forge_checks::CheckShell;
pub(crate) use forge_protocol::timeout::InputTimeoutError;
pub use forge_protocol::timeout::{InputDeadline, InputTimeout, ResolutionSource, TimeoutUnit};
pub use forge_provider_api::access::AccessPolicy;
pub use forge_provider_api::access::DirectoryScope;
pub use forge_provider_api::access::WriteScope;
pub mod phase;
pub use forge_provider_api::approval::ApprovalMode;

/// Operations and data owned for the lifetime of one session.
pub mod agents;

/// Evaluate requests against active session permissions.
pub mod approvals;

/// Describe available provider and host operations.
pub(crate) mod capabilities;

/// Coordinate the session’s running checks.
pub mod checks;

/// Coordinate workspace checkpoints.
pub mod checkpoints;

/// Apply recurring goal decisions.

/// Own queued input and steering.
pub mod input;

/// Release the next request when this session accepts a command.
pub mod ordering;

mod review_feedback;

/// Own the current provider binding and replacement.
pub mod provider;

/// Retain pending questions and route answers.
pub(crate) mod questions;

/// Record command IDs and their results for retries.
mod initialize_request;
pub(crate) mod provider_slot;
pub use initialize_request::InitializeRequest;
pub(crate) use initialize_request::SourceLocations;
mod workspace_runtime;
pub(crate) use workspace_runtime::WorkspaceRuntime;

/// Apply session task changes.
pub(crate) mod tasks;

/// Run tools for this session.
pub mod tools;

/// Keep live timeline changes in session order.
pub mod timeline;

/// Construct recorded turns for session tests.
#[cfg(test)]
pub(crate) mod turn_fixtures;

mod active_command;

mod activity;

pub use activity::ActivityPhase;
pub use activity::ActivitySnapshot;

pub(crate) mod command;

mod compaction;

mod configuration;

mod error;

#[cfg(test)]
pub mod fixture;

pub(crate) mod event;

mod input_command;

pub(crate) use input_command::prepare_provisional_input;

pub(crate) mod input_target;

pub(crate) mod recovery;

pub use forge_exchange::ExchangeChange;
pub(crate) use forge_exchange::ExchangeEdit;
pub use forge_exchange::ToolEdit;

pub(crate) mod provider_lifecycle;

/// Resources retained by a running session.
mod services;

mod task_command;

mod task_input;

mod turn_interrupt;
mod turn_stop;

pub(crate) use services::SessionServices;

pub(crate) mod run;

pub(crate) mod command_records;

mod turn_change;
mod turn_command;

use forge_exchange::node;

mod session_queue;

pub mod editor;

pub(crate) use editor::SessionEditor;
pub(crate) use updates::EditorUpdate;

mod question_input;
pub(crate) use question_input::QuestionInputError;

mod question_event;

mod question_tool;

pub(crate) use question_event::QuestionChange;
pub(crate) use question_event::QuestionCreation;
pub(crate) use question_event::QuestionCreationOrigin;
pub(crate) use question_event::QuestionEventError;
pub(crate) use question_event::QuestionEvents;
#[cfg(test)]
pub(crate) use question_event::QuestionOperationId;
pub(crate) use question_event::QuestionToolCall;

mod command_queue;

mod reconnect;

pub mod rollback;

pub(crate) use reconnect::ReconnectError;
pub(crate) use reconnect::ReconnectSnapshot;

mod settings;

mod shutdown;

pub(crate) use session_queue::SessionQueue;
pub(crate) use session_queue::SessionSender;

#[cfg(test)]
pub use forge_exchange::CompactionPredecessor;
pub use forge_exchange::Exchange;
pub use forge_exchange::ExchangeActivity;
pub use forge_exchange::ExchangeChangeResult;
pub use forge_exchange::ExchangeCollection;
pub(crate) use forge_exchange::ExchangeEntry;
pub use forge_exchange::ExchangeOpening;
pub use forge_exchange::ExchangeOutcome;
pub use forge_exchange::ExchangeState;
pub use forge_exchange::HistoryDisposition;
pub use forge_exchange::PreparedInput;
pub use forge_exchange::TaskStart;
pub(crate) use forge_exchange::TerminalCompactionPolicy;
pub use forge_exchange::TerminalTurn;
pub use forge_exchange::ToolCounter;
pub use forge_exchange::change::ProviderChangeIndex;
pub use forge_exchange::lifecycle::ExchangeClock;
pub use forge_exchange::lifecycle::ExchangePhase;
pub use forge_exchange::metrics::ExchangeMetrics;
pub use forge_exchange::metrics::ThreadUsageBaseline;
pub(crate) use forge_exchange::tool_event;
pub use forge_exchange::turn::ToolCall;
pub use node::ArtifactChange;
pub(crate) use node::DeclarationRevision;
pub use node::ExchangeInput;
pub use node::ExchangeNode;
pub use node::InputConsumption;
pub use node::PlanCommentResolution;
pub use node::PlanSubmissionNodes;

use crate::session::provider::ThreadScope;
mod agent_events;
use crate::session::provider::events::QueueItem;
use crate::session::provider::{HostEvent, PermissionApprovalEvent};
use forge_provider_api::ProviderEvent;
mod plan_review;
pub(crate) mod rollback_job;
pub(crate) use plan_review::PlanExecutionDecision;
pub(crate) use plan_review::ValidatedPlanExecution;

mod checkpoint_settlement;
pub(crate) mod compaction_history;
mod edits;
pub(crate) mod provider_settings;
pub(crate) use compaction_history::CompactionEvidenceError;
pub use compaction_history::CompactionResult;
pub(crate) use provider_settings::ConfigurationCatalogResult;
pub(crate) use provider_settings::InheritedModelCatalog;
pub(crate) use provider_settings::PolicyBaseline;
pub(crate) use provider_settings::ProviderSettingsUpdate;
pub(crate) use provider_settings::ProviderSettingsWrite;
pub(crate) use provider_settings::SettingsActivation;
pub(crate) use provider_settings::SettingsDraft;
pub(crate) use provider_settings::ValidatedSettings;
pub(crate) mod exchange;
mod plan_execution;
pub(crate) use plan_execution::PlanVerificationError;
pub(crate) use exchange::ActiveExchange;
use exchange::ExchangeAction;
use exchange::ExchangeEvent;
pub(crate) use exchange::ExchangeResult;
pub(crate) use exchange::InputRequest;
pub(crate) use exchange::RunningTurn;
pub(crate) use exchange::SendStage;
pub(crate) use exchange::StopReason;
pub(crate) mod fork;
mod pending_updates;
mod provider_events;
pub(crate) mod provider_request;
mod todos;
mod tool_callback;
pub(crate) use tool_callback::ToolRejectedError;
pub(crate) mod updates;
use pending_updates::PendingUpdates;
use updates::SessionUpdate;
mod name;
mod new_session;
mod open;
pub(crate) mod plan_entry;
mod project_checks;
mod stop;
mod view;
pub(crate) use view::SessionView;

pub use fork::ForkTarget;
pub(crate) use new_session::NewSessionModel;
pub(crate) use open::SessionOpening;

pub(crate) use self::plan_execution::PlanToolReply;
use crate::clock::{Clock, SystemClock};
use crate::error::{Context, Result};
use crate::history::HistoryStore;
use crate::plan::state_machine::{PlanEvent, PlanStateMachine};
use crate::plan::{
    ArtifactSummary, PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanExecutionState,
    PlanFileStore, PlanLifecycleKind, PlanLifecycleRecord, PlanPrompt, PlanRecord, PlanReview,
    PlanState,
};
use crate::session::checkpoints::{GitCheckpoint, checkpoint_diff};
use crate::session::provider::ProviderRuntime;
use crate::session::provider::approval::Approvals;
use crate::session::provider::{
    HarnessEvent, HarnessEventSink, PromptMode, Provider, ProviderCapability, ProviderError,
    ProviderInput, ProviderRequest, ProviderSessionSettings, TurnReport,
};
use crate::session::timeline::SessionTimeline;
use crate::session::timeline::TimelineChange;
use crate::session::timeline::{SessionEventKind, SessionEventRecord, TimelineEntry};
use crate::workspace::WorkspaceKind;
use forge_protocol::message::SessionEvent;
use serde::Serialize;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{
    Arc, RwLock,
    atomic::{AtomicBool, AtomicU64, Ordering},
};
use uuid::Uuid;

/// Choose the exchange for a turn before committing its input.
enum TurnTarget<'a> {
    Open(&'a ExchangeAdmission),
    Current,
    Resume(&'a crate::session::provider::ExchangeId),
    Answer(&'a crate::session::questions::QuestionRecord),
}

struct ExchangeAdmission {
    opening: crate::session::ExchangeOpening,
    check_scope_id: Option<String>,
    plan_event_id: Option<String>,
    prompt: String,
    /// This turn configures the project's checks before its plan.
    check_setup: bool,
}

impl ExchangeAdmission {
    fn chat(prompt: String) -> Self {
        Self {
            plan_event_id: None,
            check_setup: false,
            check_scope_id: None,
            prompt: prompt.clone(),
            opening: crate::session::ExchangeOpening::user_text(prompt),
        }
    }
}

struct ProvisionalSession {
    seed_preference: bool,
    fork: Option<Box<ProvisionalFork>>,
}

pub(crate) struct ProvisionalFork {
    pub(crate) pending: fork::PendingFork,
    pub(crate) source_provider: Option<Arc<Provider>>,
}

/// Coordinates provider turns, durable state, plan review, goals, and interaction checkpoints.
pub struct Session {
    source_locations: SourceLocations,
    pub(crate) runtime: Arc<WorkspaceRuntime>,
    /// The model answering a question about the plan or a choice, until that input ends.
    question_model: Option<crate::settings::AskModel>,
    pub(crate) question_events: Option<crate::session::QuestionEvents>,
    pub(crate) tasks: Arc<crate::session::tasks::SessionTasks>,
    /// Measures the context each root turn adds while it reports context.
    context_growth: forge_exchange::metrics::context::ContextGrowth,
    compactions: compaction_history::Compactions,
    checkpoint: Option<GitCheckpoint>,
    edits: Option<edits::ExchangeEdits>,
    /// Retain native children under their original provider generation across root turns.
    child_routes: agent_events::ChildRoutes,
    /// Workspace checkpoint for a goal or implementation across exchanges.
    task_checkpoint: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    /// Digests of the planned files after the last implementation turn without Git checkpoints.
    planned_sources: HashMap<String, String>,
    recorded_plan_approval: Option<Box<plan_review::approval::RecordedPlanApproval>>,
    /// Cumulative usage inherited by the next root exchange, keyed by its predecessor.
    following_usage: Option<(String, Vec<crate::session::ThreadUsageBaseline>)>,
    fork_checkpoint: Option<forge_history::fork::ForkCheckpoint>,
    /// When saved history's latest exchange opened, if it was still setting up checks.
    cold_check_setup: Option<i64>,
    view: Arc<SessionView>,
    pub(crate) name: Arc<name::SessionName>,
    pub(crate) provider_events: Arc<provider::SessionEvents>,
    store: HistoryStore,
    pub(crate) submission_store: Arc<crate::session::provider::submission::SubmissionStore>,
    /// The session is a chat forked to another provider, so its turns ask storage whether the
    /// source conversation's `<handoff>` is still owed.
    provider_fork: bool,
    /// An uncommitted editor destination, including whether to seed a workspace default.
    provisional: Option<ProvisionalSession>,
    /// Source checkout to mention on the first provider turn after a move.
    previous_workspace: Option<String>,
    /// ID of the empty exchange hidden by Stop. A missing history row alone cannot confirm cancellation.
    removed_exchange_id: Option<forge_provider_api::ExchangeId>,
    /// Shares admitted review documents between view requests and serialized question turns.
    pub(crate) plan_review: Arc<crate::plan::review_document::PlanReviewStore>,
    client_id: String,
    provider_runtime: Arc<ProviderRuntime>,
    info: SessionInfo,
    capability: ProviderCapability,
    latest_manifest: Option<forge_provider_api::CapabilityManifest>,
    last_settings_change: Option<crate::session::provider::SettingsChange>,
    /// Newest saved settings revision this session applied since it opened.
    applied_settings_revision: Option<u64>,
    pub(crate) goal_max_turns: u32,
    event_sink: Option<updates::SessionUpdateSink>,
    /// Shared with the session timeline, which renders running elapsed labels from it.
    clock: Arc<dyn Clock>,
    exchange: Option<ActiveExchange>,
    resource_selection: provider_settings::ResourceSelection,
    new_session_model_verified: bool,
    /// Each configuration snapshot holds a receiver until its authority expires.
    configuration_readers: tokio::sync::watch::Sender<()>,
    pub(in crate::session) session_updates: Option<updates::SessionUpdateSink>,
    submitted_attachments: Vec<crate::attachment::InputAttachment>,
    pub(crate) parent_input: crate::session::provider::SteeringLane,
    turn_cancellation: Arc<TurnCancellation>,
}

impl Session {
    /// Acquire the session lease and create the state the session loop needs.
    pub(crate) fn open(
        request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
        opening: SessionOpening<'_>,
    ) -> Result<Self> {
        open::open_with_clock(request, runtime, Arc::new(SystemClock), opening)
    }

    /// Apply one event and decide what the session needs from the next independent operation.
    pub(in crate::session) fn update_input(
        &mut self,
        request: &mut InputRequest,
        event: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        let sink = request.update_sink();
        self.with_update_sink(&sink, |session| {
            let action = exchange::update_exchange(session, request, event)
                .or_else(|error| exchange::end_input::end_input(request, error))?;
            if matches!(action, ExchangeAction::Finish(_) | ExchangeAction::Stopped(..)) {
                exchange::release_exchange_after(session, request);
            }
            Ok(action)
        })
    }

    /// Collect session updates for one operation, then restore the previous sink.
    pub(crate) fn with_update_sink<T>(
        &mut self,
        sink: &updates::SessionUpdateSink,
        apply: impl FnOnce(&mut Self) -> Result<T>,
    ) -> Result<T> {
        let previous = self.event_sink.replace(sink.clone());
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| apply(self)));
        self.event_sink = previous;
        match result {
            Ok(result) => result,
            Err(panic) => std::panic::resume_unwind(panic),
        }
    }

    pub(crate) fn is_provisional(&self) -> bool {
        self.provisional.is_some()
    }

    pub(crate) fn pending_native_fork(
        &self,
        target: &ProviderRequest,
    ) -> Option<(Arc<Provider>, crate::session::provider::ProviderForkRequest)> {
        let fork = self.provisional.as_ref()?.fork.as_ref()?;
        let mut request = fork.pending.provider_request.clone()?;
        let source_id = request.source.harness_session_id.clone();
        let source_history = request.source.provider_session_id.clone();
        request.source = target.clone();
        request.source.harness_session_id = source_id;
        request.source.provider_session_id = source_history;
        Some((
            fork.source_provider
                .clone()
                .unwrap_or_else(|| self.provider_runtime.provider.clone()),
            request,
        ))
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
        fork.pending.provider_request = None;
        self.info.provider_session_id = Some(identity.as_str().to_owned());
        Ok(())
    }

    /// Persist a provisional session or fork before releasing queued input.
    pub(crate) fn commit_creation(
        &mut self,
        identity: Option<&forge_provider_api::ProviderSessionId>,
    ) -> Result<()> {
        let Some(creation) = &self.provisional else {
            return Ok(());
        };
        self.provider_runtime.provider.check_startup_resources(
            &crate::session::provider::ThreadIdentity::root(&self.info.id),
        )?;
        if let Some(identity) = identity {
            self.info.provider_session_id = Some(identity.as_str().to_owned());
        }
        if let Some(fork) = &creation.fork {
            session_history::commit_fork(
                &mut self.store,
                fork.pending.record.clone(),
                fork.pending.creation.clone(),
                &self.info,
                &self.client_id,
            )?;
            SessionTimeline::lock(&self.view.timeline)?.commit_fork_lineage();
        } else {
            session_history::insert_session(&self.store, &self.info, &self.client_id)?;
        }
        let seed_preference = creation.seed_preference;
        self.provisional = None;
        self.view.creation_committed()?;
        if seed_preference {
            self.provider_runtime
                .provider
                .seed_startup_preference(&self.info, &preference_for_session(&self.info, None))?;
        }
        Ok(())
    }

    /// Set the fixture provider and route its events to the session queue.
    #[cfg(test)]
    pub(crate) fn set_provider_for_test(&mut self, provider: Arc<Provider>) {
        let runtime = ProviderRuntime::new(provider, self.runtime.trace.clone());
        runtime.install_test_event_queue(
            &provider::SessionId::from(self.info.id.as_str()),
            self.provider_events.current(),
        );
        self.provider_runtime = Arc::new(runtime);
    }

    /// Reacquire the configured runtime only after the old session's observations drain.
    pub(crate) fn replace_invalidated_instance(
        &mut self,
    ) -> Result<Arc<crate::session::provider::threads::EventQueue>> {
        let launch = self.runtime.provider_launch(&self.info.provider)?;
        let runtime = self.runtime.provider_runtime(
            &launch,
            &self.info.id,
            Some(&self.provider_runtime.provider),
        )?;
        let events = runtime.event_queue(&provider::SessionId::from(self.info.id.as_str()))?;
        self.provider_runtime = runtime;
        Ok(events)
    }

    /// Capture this generation so cleanup can run after the caller releases the session state.
    pub(crate) fn drain_provider(
        &self,
    ) -> impl std::future::Future<Output = Result<()>> + Send + 'static {
        let host = self.runtime.clone();
        let runtime = self.provider_runtime.clone();
        async move { host.release_session_provider(runtime).await }
    }

    /// Get the registry paired with the session's current provider.
    pub(crate) fn provider_threads(&self) -> Arc<crate::session::provider::ProviderRuntime> {
        Arc::clone(&self.provider_runtime)
    }

    /// Share the out-of-band cancellation signal with the session state transport loop.
    pub(crate) fn turn_cancellation(&self) -> Arc<TurnCancellation> {
        Arc::clone(&self.turn_cancellation)
    }

    /// Clone the provider control boundary for out-of-band active-turn requests.
    pub(crate) fn provider_handle(&self) -> Arc<Provider> {
        Arc::clone(&self.provider_runtime.provider)
    }

    /// Get the settings used to look up this session in the provider catalog.
    pub(crate) fn provider_session_settings(&self) -> Result<ProviderSessionSettings> {
        Ok(ProviderSessionSettings {
            harness_session_id: self.info.id.clone(),
            workspace: self.info.workspace.clone(),
            access: self.info.access.clone(),
            approval_mode: self.info.approval_mode,
            provider_session_id: self
                .info
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
        })
    }

    /// Capture the current configuration for a native conversation without submitting input.
    pub(crate) fn interactive_open_request(&self) -> Result<Option<ProviderRequest>> {
        (self.info.purpose == crate::session::SessionPurpose::Chat
            || self
                .provisional
                .as_ref()
                .is_some_and(|creation| creation.fork.is_some()))
        .then(|| provider_request::provider_request(self, ProviderInput::from_user_text(""), PromptMode::Chat))
        .transpose()
    }

    /// Read committed client state and cache its metadata.
    pub fn snapshot(&self) -> Result<LiveSessionSnapshot> {
        self.snapshot_and_cache_metadata(view::SnapshotSource::ClientState)
    }

    /// Read current state and cache its metadata without loading the saved transcript.
    pub(crate) fn live_snapshot(&self) -> Result<LiveSessionSnapshot> {
        self.snapshot_and_cache_metadata(view::SnapshotSource::Live)
    }

    fn snapshot_and_cache_metadata(
        &self,
        source: view::SnapshotSource<'_>,
    ) -> Result<LiveSessionSnapshot> {
        let metadata = exchange::timeline_updates::snapshot_metadata(self);
        let mut session = self.info.clone();
        if let Some(name) = self.name.cached_name() {
            session.name = name;
        }
        let mut snapshot =
            self.view
                .build_snapshot(&self.store, session, &metadata, metadata.revision, source)?;
        // Opening and live snapshots leave the child destinations to the session.
        if snapshot.agent.children.is_empty() {
            snapshot.agent.children = agent_events::child_destinations(self)?;
        }
        self.view.cache_metadata(metadata)?;
        Ok(snapshot)
    }

    fn session_view(&self) -> Result<SessionInfo> {
        if self.is_provisional() {
            return self.live_session_view();
        }
        let mut session = self.info.clone();
        let committed = self
            .store
            .load_session(&session.id)?
            .context("observed session is missing")?;
        session.name = committed.name;
        session.active_task = committed.active_task;
        Ok(session)
    }

    fn live_session_view(&self) -> Result<SessionInfo> {
        let mut session = self.info.clone();
        if session.id == self.view.session_id() {
            if let Some(name) = self.name.cached_name() {
                session.name = name;
            }
            session.active_task = self.tasks.current()?;
        }
        Ok(session)
    }

    /// Share session data that callers can read while the session is busy.
    pub(crate) fn view(&self) -> Arc<SessionView> {
        Arc::clone(&self.view)
    }

    /// List the session's live and saved native agents without repeating active entries.
    pub(crate) fn agent_history(&self) -> Result<AgentSnapshot> {
        let mut snapshot = self.agent_snapshot()?;
        let mut saved = self.store.child_destinations(&self.info.id)?;
        let live = snapshot
            .children
            .iter()
            .map(|child| (&child.parent_exchange, &child.id))
            .collect::<std::collections::HashSet<_>>();
        saved.retain(|child| !live.contains(&(&child.parent_exchange, &child.id)));
        snapshot.children.extend(saved);
        snapshot.children.sort_by_key(|child| child.created_at_ms);
        Ok(snapshot)
    }

    fn agent_snapshot(&self) -> Result<AgentSnapshot> {
        let revision = self.view.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        Ok(AgentSnapshot {
            children: agent_events::child_destinations(self)?,
            revision,
            runtime_epoch: self.view.runtime_epoch().to_owned(),
        })
    }

    fn task_prompt_mode(&self) -> Result<PromptMode> {
        let Some(task) = self.tasks.current()? else {
            return Ok(PromptMode::Chat);
        };
        if task.status() == crate::task::TaskStatus::Paused || !task.entry_accepted() {
            return Ok(PromptMode::Chat);
        }
        Ok(match task.workflow.clone() {
            crate::task::WorkflowSnapshot::Goal { .. } => PromptMode::Goal,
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

    #[cfg(test)]
    fn current_execution(&self) -> Result<Option<PlanExecutionRecord>> {
        let Some(task) = self.tasks.current()? else {
            return Ok(None);
        };
        Ok(plan_execution::execution_record(self, &task)?.cloned())
    }

    fn interaction_provider_change_index(&self, interaction: &Exchange) -> ProviderChangeIndex {
        let mut index = ProviderChangeIndex::default();
        index.record(interaction);
        index
    }

    /// Ask the editor to read the session state again.
    fn state_changed(&self) -> Result<EditorUpdate> {
        #[derive(Serialize)]
        struct StateChanged {}
        self.event(
            forge_protocol::contract::SessionEventName::StateChanged,
            StateChanged {},
        )
    }

    fn event(
        &self,
        name: forge_protocol::contract::SessionEventName,
        payload: impl Serialize,
    ) -> Result<EditorUpdate> {
        Ok(SessionEvent::new(self.info.id.clone(), name, payload)?.into())
    }

    /// Clear the generated name if the removed prompt was the only exchange.
    fn clear_name_for_removed_prompt(&mut self, removed: &Exchange) -> Result<()> {
        if self.following_usage.is_some()
            || self
                .view
                .session_cache
                .has_open_exchange(Some(&removed.id))?
        {
            return Ok(());
        }
        self.release_automatic_session_name(&removed.id)
    }

    /// Clear the generated name once the opening exchange is gone.
    fn release_automatic_session_name(&mut self, opening_exchange_id: &str) -> Result<()> {
        if let Some(updated_at_ms) = session_history::release_automatic_session_name(
            &self.store,
            &self.info.id,
            &self.client_id,
            opening_exchange_id,
            self.clock.now_ms(),
        )? {
            self.info.name.clear();
            self.info.updated_at_ms = updated_at_ms;
            self.name.update_provider_thread(&self.info.id, None);
        }
        Ok(())
    }

    fn record_context_usage(&mut self, usage: Option<crate::session::ContextUsage>) -> Result<()> {
        // Clearing the meter means the context changed without a measurement, such as a model
        // change or a rewind, so the next turn cannot start from the last one.
        self.view
            .record_context_usage(&self.info.id, usage.as_ref())?;
        if usage.is_none() {
            self.context_growth.invalidate();
        }
        self.info.context_usage = usage;
        Ok(())
    }

    fn retain_resolved_model(&mut self, model: Option<String>) -> Result<()> {
        if self.is_provisional() {
            self.info.resolved_model = model;
            return Ok(());
        }
        if self.info.resolved_model == model {
            return Ok(());
        }
        let updated_at_ms = self.clock.now_ms();
        session_history::save_resolved_session_model(
            &self.store,
            &self.info.id,
            &self.client_id,
            model.as_deref(),
            updated_at_ms,
        )?;
        self.info.resolved_model = model;
        self.info.updated_at_ms = updated_at_ms;
        Ok(())
    }

    fn save_turn_metadata(&mut self) -> Result<()> {
        let approval_timeout = self.view.approvals.approval_timeout(&self.info.id)?;
        let (name, updated_at_ms) = session_history::save_completed_session_metadata(
            &self.store,
            &self.info.id,
            &self.client_id,
            &self.info.provider_label,
            approval_timeout,
            self.clock.now_ms(),
        )?;
        self.info.approval_timeout = approval_timeout;
        self.info.name = name;
        self.info.updated_at_ms = updated_at_ms;
        Ok(())
    }

    fn save_session(&mut self) -> Result<()> {
        self.info.approval_timeout = self.view.approvals.approval_timeout(&self.info.id)?;
        let now_ms = self.clock.now_ms();
        self.info.acquire_lease(&self.client_id)?;
        self.info.updated_at_ms = now_ms;
        session_history::save_leased_session(&mut self.store, &self.info, &self.client_id)?;
        self.info.name = self
            .store
            .load_session(&self.info.id)?
            .context("owned session is missing")?
            .name;
        Ok(())
    }

    pub(crate) fn release_lease(&mut self) -> Result<()> {
        self.store
            .release_session_lease(&self.info.id, &self.client_id)
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        let _ = self.release_lease();
    }
}

fn preference_for_session(
    session: &SessionInfo,
    previous: Option<HarnessPreference>,
) -> HarnessPreference {
    let mut model_setting = previous
        .map(|preference| preference.model_setting)
        .unwrap_or_default();
    // Keep a catalog label learned by an earlier session if this one has none.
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
    HarnessPreference {
        access: session.access.clone(),
        shell: session.shell,

        model: session.model.clone(),
        effort: session.effort.clone(),
        model_setting,
        service_tier: session.service_tier,
        plan_executor: session.plan_executor.clone(),
        approval_timeout: session.approval_timeout,
        tool_timeout: session.tool_timeout,
    }
}

pub(crate) use forge_provider_api::error::TurnCancelledError;

#[cfg(test)]
pub(crate) mod test;
