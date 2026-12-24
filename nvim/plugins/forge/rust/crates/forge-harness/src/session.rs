//! Run provider turns, apply session commands and keep the active exchange available between turns.
mod session_info;
pub use session_info::{
    AsideOrigin, ContextUsage, HarnessPreference, SessionInfo, ModelSetting, PlanExecutor,
    SessionPurpose, catalog_model_label,
};
pub(crate) use session_info::ForkCreation;
mod request_error;
pub use request_error::{
    PromptRejectedError, RequestAdmissionError, SessionLeaseConflictError, SessionUnavailableError,
    TurnWithdrawnError, request_failure_code,
};
mod snapshot;
pub use snapshot::{AgentSnapshot, InterruptedRestore, LiveSessionSnapshot};
pub use planning::question_answer::{ActiveElicitation, PlanQuestionSource};
mod turn_cancellation;
pub use turn_cancellation::TurnCancellation;
pub(crate) use turn_cancellation::TurnCancellationSignal;
mod prompt_rollback;
pub(crate) use prompt_rollback::PromptControlSnapshot;
use prompt_rollback::PromptArtifactChange;
mod shell;
mod timeout;
pub use forge_provider_api::access::{AccessPolicy, DirectoryScope, WriteScope};
pub use shell::CheckShell;
pub(crate) use shell::ShellCommand;
pub(crate) use timeout::InputSchedule;
pub use timeout::{InputDeadline, InputTimeout, InputTimeoutError, ResolutionSource, TimeoutUnit};
pub mod continuation;
pub mod phase;
pub use forge_provider_api::approval::ApprovalMode;

pub(crate) use forge_history::exchange::read::ContextRead;
/// Operations and data owned for the lifetime of one session.
pub mod agents;

/// Evaluate requests against active session permissions.
pub mod approvals;

/// Describe available provider and host operations.
pub mod capabilities;

/// Coordinate the session’s running checks.
pub mod checks;

/// Coordinate workspace checkpoints.
pub mod checkpoints;

/// Apply recurring goal decisions.
pub mod goals;

/// Own queued input and steering.
pub(crate) mod input;

/// Release the next request when this session accepts a command.
pub mod ordering;

/// Coordinate plan capture and execution.
pub mod planning;

/// Own the current provider binding and replacement.
pub mod provider;

/// Retain pending questions and route answers.
pub(crate) mod questions;

/// Record command IDs and their results for retries.
pub mod receipts;
pub(crate) mod provider_slot;

mod runtime;
pub use runtime::{InitializeRequest, SourceLocations};
pub(crate) use runtime::WorkspaceRuntime;

/// Apply session task changes.
pub mod tasks;

/// Run tools for this session.
pub mod tools;

/// Order live changes before publication.
pub mod timeline;

/// Construct recorded turns for session tests.
#[cfg(test)]
pub(crate) mod turn_fixtures;

mod active_command;

mod activity;

pub use activity::{ActivityPhase, ActivitySnapshot};

pub(crate) mod command;

mod compaction;

mod configuration;

mod failure;

#[cfg(test)]
pub(crate) mod fixture;

mod notification;

pub(crate) use failure::storage_failure;


mod input_command;

pub(crate) use input_command::prepare_provisional_input;

pub(crate) mod input_target;

mod observation_recovery;

pub(crate) mod recovery;

pub(crate) use forge_exchange::{ExchangeChange, ExchangeEdit, MessageChange, ToolEdit};

pub(crate) mod provider_lifecycle;

/// Resources retained by a running session.
mod services;

mod task_command;

mod task_input;

mod exchange_stop;

pub(crate) use services::SessionServices;

mod run;

pub(crate) mod command_records;


mod native_command;

use forge_exchange::node;

mod session_queue;


pub(crate) mod publication;

pub(crate) use publication::SessionPublications;

mod question_input;

#[cfg(test)]
pub(crate) use question_input::{QuestionInputError, QuestionInputProgress};

mod question_event;

mod question_tool;

mod question_wait;

pub(crate) use session_queue::{QuestionEvents, QuestionUpdatePermit};
#[cfg(test)]
pub(crate) use question_event::QuestionOperationId;
pub(crate) use question_event::{
    QuestionChange, QuestionCreation, QuestionCreationOrigin, QuestionEventError, QuestionToolCall,
};
pub(crate) use question_wait::QuestionWaitRetirement;

mod command_queue;

mod reconnect;

pub(crate) mod rollback;

mod rollback_run;

pub(crate) use reconnect::{ReconnectError, ReconnectSnapshot};

mod settings;

mod shutdown;

pub(crate) use session_queue::{SessionQueue, SessionSender};

mod record;

#[cfg(test)]
pub(crate) use forge_exchange::CompactionPredecessor;
pub use forge_exchange::change::ProviderChangeIndex;
pub(crate) use forge_exchange::lifecycle::{ExchangeClock, ExchangePhase, ExchangeQuestion};
pub use forge_exchange::metrics::ExchangeMetrics;
pub(crate) use forge_exchange::metrics::ThreadUsageBaseline;
use forge_exchange::source_sequence;
pub use forge_exchange::{ExchangeOpening, TaskStart};
pub(crate) use forge_exchange::tool_event;
pub use forge_exchange::turn::ToolCall;
pub(crate) use forge_exchange::{
    NativeTurnStart, PreparedInput, TerminalCompactionPolicy, TerminalTurn,
};
pub(crate) use forge_exchange::ExchangeChangeResult;
pub use forge_exchange::{
    Commentary, CommentarySource, CommentaryTools, ExchangeEntry, ToolCounter,
};
pub(crate) use forge_exchange::ThoughtCall;
pub use forge_exchange::{
    Exchange, ExchangeCollection, ExchangeComment, ExchangeOutcome, ExchangeState,
    HistoryDisposition,
};
pub(crate) use forge_exchange::ExchangeActivity;
pub(crate) use forge_exchange::HostFileChangeEdit;
pub(crate) use node::PlanSubmissionNodes;
pub use node::{
    ArtifactChange, DeclarationRevision, ExchangeInput, ExchangeNode, InputConsumption,
    InputIntent, PlanCommentResolution, QuestionInput, VerificationResult,
};
pub(crate) use record::ExchangeObservation;
pub use source_sequence::SourceSequence;

use crate::session::provider::ThreadScope;
mod agent_events;
use crate::session::provider::events::QueueItem;
use crate::session::provider::{HostEvent, PermissionApprovalEvent};
use forge_provider_api::ProviderEvent;
mod clarification;
mod rollback_job;
mod plan_review;
pub(crate) use plan_review::{PlanExecutionDecision, ValidatedPlanExecution};

mod checkpoint_settlement;
pub(crate) mod compaction_history;
mod provider_settings;
mod reported_edits;
pub(crate) use compaction_history::{CompactionEvidenceError, CompactionResult};
pub(crate) use provider_settings::InheritedModelCatalog;
pub(crate) use provider_settings::{
    ConfigurationCatalogResult, SettingsActivation, ProviderSettingsUpdate,
    ProviderSettingsWrite, PolicyBaseline, SettingsDraft, ValidatedSettings,
};
mod active_exchange;
mod turn;
mod execution_progress;
mod plan_execution;
pub(crate) use active_exchange::ActiveExchange;
use active_exchange::ExchangeRuntime;
pub(crate) use turn::{
    SendStage, ForegroundAction, TurnStart, ForegroundCollection,
    ForegroundJob, ForegroundResult, ForegroundSignal, TurnPublication,
    RunningTurn, TurnContext, TurnExecutionError, ForegroundTurn, TurnPhase,
};
mod fork;
mod turn_result;
mod turn_input;
mod tool_callback;
mod prior_finalization;
pub(crate) use prior_finalization::PriorFinalizationAction;
mod provider_events;
mod provider_request;
pub mod updates;
mod todos;
use updates::{PendingUpdates, SessionUpdate};
mod new_session;
pub(crate) mod observation;
mod open;
mod stop;
pub(crate) use checkpoint_settlement::FinalCheckpointResult;
pub(crate) use prior_finalization::PriorFinalization;
mod turn_settlement;
pub(crate) mod plan_entry;
mod project_checks;
pub(crate) use observation::SessionObserver;

pub(crate) use fork::ForkTarget;
pub(crate) use new_session::NewSessionModel;
pub(crate) use open::NewSessionOpening;
use open::SessionOpening;

pub use self::plan_execution::ExecutionControlReply;
use crate::clock::{Clock, SystemClock};
use crate::error::{Context, Result};
use crate::history::HistoryStore;
use crate::protocol::RuntimeMethod;
use crate::session::provider::ProviderRuntime;
use crate::session::checkpoints::{GitCheckpoint, checkpoint_diff};
use crate::session::goals::{GoalRecord, GoalState};
use crate::session::planning::state_machine::{PlanEvent, PlanStateMachine};
use crate::session::planning::{
    ArtifactSummary, PlanExecutionLifecycleEvent, PlanExecutionPromptKind,
    PlanExecutionRecord, PlanExecutionState, PlanFileStore, PlanLifecycleKind, PlanLifecycleRecord,
    PlanPrompt, PlanQuestionAnswer, PlanQuestionResponse, PlanQuestionSet, PlanRecord, PlanReview,
    PlanState,
};
use crate::session::timeline::SessionTimeline;
use crate::session::provider::approval::Approvals;
use crate::session::provider::{
    HarnessEvent, HarnessEventSink, PromptMode, Provider, ProviderCapability, TurnReport,
    ProviderError, ProviderInput, ProviderRequest,
    ProviderSessionSettings,
};
use crate::session::timeline::TimelineChange;
use crate::session::timeline::{
    SessionEventKind, SessionEventRecord, TimelineEntry,
};
use crate::workspace::WorkspaceKind;
use forge_protocol::message::{ProtocolError, Response, SessionEvent};
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::{
    Arc, RwLock,
    atomic::{AtomicBool, AtomicU64, Ordering},
};
use uuid::Uuid;

/// Send these events before the response to their request.
pub(crate) struct SessionReply {
    pub response: Response,
    pub event: Vec<SessionEvent>,
}

/// Choose the exchange for a turn before committing its input.
enum TurnTarget<'a> {
    Open(&'a ExchangeAdmission),
    Current,
    Resume(&'a crate::session::provider::ExchangeId),
    Answer(&'a crate::session::questions::QuestionRecord),
    Clarification(Arc<Exchange>),
}

struct ExchangeAdmission {
    opening: crate::session::ExchangeOpening,
    check_scope_id: Option<String>,
    plan_event_id: Option<String>,
    prompt: String,
}

impl ExchangeAdmission {
    fn chat(prompt: String) -> Self {
        Self {
            plan_event_id: None,
            check_scope_id: None,
            prompt: prompt.clone(),
            opening: crate::session::ExchangeOpening::user_text(prompt),
        }
    }
}

/// Elapsed milliseconds from the start of session state construction at each completed phase.
#[derive(Default, Serialize)]
pub(crate) struct SessionStartupTiming {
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
    pending: fork::PendingFork,
    source_provider: Option<Arc<Provider>>,
}

/// Coordinates provider turns, durable state, plan review, goals, and interaction checkpoints.
pub struct Session {
    source_locations: SourceLocations,
    runtime: Arc<WorkspaceRuntime>,
    question_model: Option<crate::settings::AskModel>,
    question_discussion: bool,
    pub(crate) question_events: Option<crate::session::QuestionEvents>,
    pub(crate) tasks: Arc<crate::session::tasks::SessionTasks>,
    /// Measures the context each root turn adds while it reports context.
    context_growth: forge_exchange::metrics::context::ContextGrowth,
    compactions: compaction_history::Compactions,
    checkpoint: Option<GitCheckpoint>,
    /// Keep the active exchange's committed baseline for its closing comparison.
    workspace_baseline: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    reported_edits: Option<reported_edits::RootEdits>,
    /// Retain native children under their original provider generation across root turns.
    child_routes: agent_events::ChildRoutes,
    /// Keep the current Goal observation or Implement baseline across its exchanges.
    task_checkpoint: Option<Arc<crate::session::checkpoints::CheckpointRecord>>,
    /// Keep the acknowledged Stop until its child work and workspace boundary settle.
    stopped_exchange: Option<Box<Exchange>>,
    recorded_plan_approval: Option<Box<plan_review::RecordedPlanApproval>>,
    /// Cumulative usage inherited by the next root exchange, keyed by its predecessor.
    following_usage: Option<(String, Vec<crate::session::ThreadUsageBaseline>)>,
    fork_checkpoint: Option<forge_history::fork::ForkCheckpoint>,
    cold_check_setup: Option<(crate::session::checks::CheckSetupState, i64)>,
    observer: Arc<observation::SessionObserver>,
    store: HistoryStore,
    pub(crate) submission_store: Arc<crate::session::provider::submission::SubmissionStore>,
    check_setup: bool,
    /// The session is a chat forked to another provider, so its turns ask storage whether the
    /// source conversation's `<handoff>` is still owed.
    provider_fork: bool,
    /// An uncommitted editor destination, including whether to seed a workspace default.
    provisional: Option<ProvisionalSession>,
    /// Source checkout to mention on the first foreground turn after a move.
    previous_workspace: Option<String>,
    /// ID of the empty exchange hidden by Stop. A missing history row alone cannot confirm cancellation.
    removed_exchange_id: Option<forge_provider_api::ExchangeId>,
    /// Shares admitted review documents between view requests and serialized question turns.
    pub(crate) plan_review: Arc<crate::session::planning::review_document::PlanReviewStore>,
    client_id: String,
    provider_runtime: Arc<ProviderRuntime>,
    info: SessionInfo,
    capability: ProviderCapability,
    latest_manifest: Option<forge_provider_api::CapabilityManifest>,
    last_settings_change: Option<crate::session::provider::SettingsChange>,
    pub(crate) goal_max_turns: u32,
    event_sink: Option<updates::SessionUpdateSink>,
    /// Shared with the session timeline, which renders running elapsed labels from it.
    clock: Arc<dyn Clock>,
    exchange_runtime: Option<ExchangeRuntime>,
    pub(in crate::session) turn_settlement: turn_settlement::TurnSettlement,
    mcp_notice: HashMap<String, String>,
    reported_skill_overrides: HashSet<String>,
    resource_selection: provider_settings::ResourceSelection,
    new_session_model_verified: bool,
    /// Each configuration snapshot holds a receiver until its authority expires.
    configuration_readers: tokio::sync::watch::Sender<()>,
    pub(in crate::session) session_updates: Option<updates::SessionUpdateSink>,
    pub(crate) history_writer: crate::history::writer::HistoryWriter,
    submitted_attachments: Vec<crate::attachment::InputAttachment>,
    pub(crate) parent_input: crate::session::provider::SteeringLane,
    turn_cancellation: Arc<TurnCancellation>,
    pub(crate) startup_timing: SessionStartupTiming,
}

impl Session {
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
            self.store.commit_fork(
                fork.pending.record.clone(),
                fork.pending.creation.clone(),
                &self.info,
                &self.client_id,
            )?;
            SessionTimeline::lock(&self.observer.timeline)?
                .commit_fork_lineage();
        } else {
            self.store
                .insert_session(&self.info, &self.client_id)?;
        }
        let seed_preference = creation.seed_preference;
        self.provisional = None;
        self.observer.creation_committed()?;
        if seed_preference {
            self.provider_runtime.provider.seed_startup_preference(
                &self.info,
                &preference_for_session(&self.info, None),
            )?;
        }
        Ok(())
    }

    /// Set the fixture provider and route its events to the session queue.
    #[cfg(test)]
    pub(crate) fn set_provider_for_test(&mut self, provider: Arc<Provider>) {
        let runtime = ProviderRuntime::new(provider, self.runtime.trace.clone());
        runtime.install_test_event_queue(
            &provider::SessionId::from(self.info.id.as_str()),
            self.observer.session_events(),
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
    pub(crate) fn provider_threads(
        &self,
    ) -> Arc<crate::session::provider::ProviderRuntime> {
        Arc::clone(&self.provider_runtime)
    }

    /// Initialize the session state and acquire one writable session lease.
    pub fn initialize(
        providers: forge_provider_api::registry::ProviderCatalog,
        request: InitializeRequest,
    ) -> Result<Self> {
        Self::initialize_with_clock(providers, request, Box::new(SystemClock))
    }

    /// Initialize the session state with an injected clock for deterministic lease tests.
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
        let runtime = WorkspaceRuntime::initialize(
            providers,
            &request,
            workspace_kind,
            repositories,
            diff,
            syntax,
            Arc::new(crate::session::checks::LocalCheckCommands),
        )?;
        open::open(request, runtime, Arc::from(clock), SessionOpening::Resume)
    }

    /// Initialize a session using the shared provider runtime.
    pub(crate) fn initialize_with_runtime(
        request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
    ) -> Result<Self> {
        open::open(
            request,
            runtime,
            Arc::new(SystemClock),
            SessionOpening::Resume,
        )
    }

    pub(crate) fn initialize_interactive(
        request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
    ) -> Result<Self> {
        open::open(
            request,
            runtime,
            Arc::new(SystemClock),
            SessionOpening::Interactive,
        )
    }

    /// Resolve references from other sessions without moving their execution workspace.
    pub(crate) fn initialize_local(
        request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
    ) -> Result<Self> {
        open::open(
            request,
            runtime,
            Arc::new(SystemClock),
            SessionOpening::Local,
        )
    }

    /// Resume Background work in the presentation retained by the same host.
    pub(crate) fn initialize_background(
        request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
        timeline: Arc<std::sync::Mutex<SessionTimeline>>,
    ) -> Result<Self> {
        let session_id = request
            .session_id
            .as_deref()
            .filter(|_| request.background)
            .context("retained Background timeline requires an existing Background session")?;
        let clock = SessionTimeline::lock(&timeline)?
            .session_clock(session_id)?;
        open::open(
            request,
            runtime,
            clock,
            SessionOpening::Background(timeline),
        )
    }

    /// Create a root with an optional verified model and fresh permissions.
    ///
    /// A continuation carries the source transcript as a first-turn handoff without sharing the
    /// source provider's conversation.
    pub(crate) fn initialize_new_session(
        request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
        opening: NewSessionOpening<'_>,
        model: Option<NewSessionModel>,
    ) -> Result<Self> {
        open::open(
            request,
            runtime,
            Arc::new(SystemClock),
            SessionOpening::New { opening, model },
        )
    }

    /// Create a read-only discussion using the host's configured provider.
    pub(crate) fn initialize_inline_discussion(
        mut request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
        id: Uuid,
        name: String,
        reservation: &crate::history::thread::Reservation,
    ) -> Result<Self> {
        request.session_id = None;
        request.new_session_name = Some(name);
        request.background = false;
        open::open(
            request,
            runtime,
            Arc::new(SystemClock),
            SessionOpening::InlineDiscussion { id, reservation },
        )
    }

    /// Reserve the fork and its queue. Save the session only after the copy succeeds.
    pub(crate) fn initialize_native_fork(
        mut request: InitializeRequest,
        runtime: Arc<WorkspaceRuntime>,
        pending: fork::PendingFork,
        source_provider: Option<Arc<Provider>>,
    ) -> Result<Self> {
        request.session_id = None;
        request.new_session_name = Some(pending.child.name.clone());
        request.provider = runtime.provider_launch(&pending.child.provider)?;
        request.background = false;
        open::open(
            request,
            runtime,
            Arc::new(SystemClock),
            SessionOpening::NativeFork(Box::new(ProvisionalFork {
                pending,
                source_provider,
            })),
        )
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
        (!self.info.background
            && (self.info.purpose == crate::session::SessionPurpose::Chat
                || self
                    .provisional
                    .as_ref()
                    .is_some_and(|creation| creation.fork.is_some())))
        .then(|| self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat))
        .transpose()
    }

    /// Build the initial snapshot returned by the initialize response.
    pub fn snapshot(&self) -> Result<LiveSessionSnapshot> {
        self.observer.publish(self)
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
        if session.id == self.observer.session_id() {
            if let Some(name) = self.observer.session_metadata.published_name() {
                session.name = name;
            }
            session.active_task = self.tasks.current()?;
        }
        Ok(session)
    }

    /// Generate one tool-free Background exchange on its provider thread.
    pub(crate) async fn generate_background(
        &mut self,
        input: String,
        selection: crate::settings::ValidatedModelSelection,
        sink: updates::SessionUpdateSink,
    ) -> Result<String> {
        crate::error::ensure!(
            self.info.background,
            "Background request requires a Background session"
        );
        selection.apply(&mut self.info);
        self.observer
            .record_context_usage(&self.info.id, self.info.context_usage.as_ref())?;
        self.info.access.write_access = crate::session::WriteScope::Off;
        self.checkpoint = None;
        self.save_session()?;
        self.event_sink = Some(sink);
        // Background generation is outside the `<forge>` protocol: its input is plain text.
        let result = self
            .run_local_turn(
                input.clone(),
                PromptMode::Background,
                Some(ExchangeAdmission::chat(input.clone())),
                ProviderInput::kind(forge_provider_api::forge::TurnKind::Background {
                    input: forge_provider_api::PromptInput::Text(input),
                }),
            )
            .await;
        self.event_sink = None;
        let (CommandReply::Prompt(receipt), _) = result? else {
            crate::error::bail!("Background turn did not return a prompt result");
        };
        self.save_session()?;
        let timeline = SessionTimeline::lock(&self.observer.timeline)?;
        let exchange = timeline
            .exchange(&receipt.exchange.id)
            .context("Background exchange is missing")?;
        let text = exchange
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .filter(|message| {
                message.kind() == forge_exchange::turn::MessageKind::Assistant
                    && message.display() == forge_exchange::turn::MessageDisplay::Response
            })
            .map(|message| message.text())
            .collect::<Vec<_>>()
            .join("\n");
        Ok(text)
    }

    /// Shares the read-only session boundary with out-of-band controls.
    pub(crate) fn observer(&self) -> Arc<observation::SessionObserver> {
        Arc::clone(&self.observer)
    }

    /// Merge timeline changes and refresh deadlines after a settled-session operation.
    pub(crate) fn finish_request(
        &mut self,
        id: u64,
        mut outcome: Result<SessionReply>,
    ) -> SessionReply {
        if let Err(error) = self.refresh_input_schedule() {
            outcome = Err(error.context("publish input deadline"));
        }
        let timeline_event = self
            .reconcile_timeline()
            .map_err(|error| Response::failure(id, "timeline_projection_failed", error.to_string()))
            .and_then(|patch| {
                if patch.is_empty() {
                    return Ok(None);
                }
                self.event(
                    forge_protocol::contract::SessionEventName::DocumentChanged,
                    patch.notification(),
                )
                .map(Some)
                .map_err(|error| Response::failure(id, "timeline_patch_failed", error.to_string()))
            });
        match outcome {
            Ok(mut result) => match timeline_event {
                Ok(event) => {
                    result.event.extend(event);
                    result
                }
                Err(response) => SessionReply {
                    response,
                    event: Vec::new(),
                },
            },
            Err(error) => SessionReply {
                response: Response::failure(
                    id,
                    request_failure_code(&error),
                    error.display_message(),
                ),
                event: timeline_event.ok().flatten().into_iter().collect(),
            },
        }
    }

    /// List the session's live and saved native agents without repeating active entries.
    pub(crate) fn agent_history(&mut self) -> Result<AgentSnapshot> {
        self.save_session()?;
        let mut snapshot = self.observer.agent_snapshot(self)?;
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

    fn publish_plan(&mut self, plan: &PlanRecord) -> Result<()> {
        let current = self.tasks.current()?;
        if let Some(task) = current.filter(|task| {
            matches!(&task.workflow,
            crate::session::tasks::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id)
        }) {
            self.tasks.apply(
                &mut self.store,
                &task.permit(),
                crate::session::tasks::TaskEvent::PlanArtifactUpdated(Box::new(plan.clone())),
                self.clock.now_ms(),
            )
        } else {
            self.store.save_plan(plan)
        }
    }

    fn task_prompt_mode(&self) -> Result<PromptMode> {
        let Some(task) = self.tasks.current()? else {
            return Ok(PromptMode::Chat);
        };
        if task.status() == crate::session::tasks::TaskStatus::Paused || !task.entry_accepted() {
            return Ok(PromptMode::Chat);
        }
        Ok(match task.workflow.clone() {
            crate::session::tasks::WorkflowSnapshot::Goal { .. } => PromptMode::GoalContinuation,
            crate::session::tasks::WorkflowSnapshot::Implement { .. } => PromptMode::ExecutePlan,
            crate::session::tasks::WorkflowSnapshot::Plan { plan } => {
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
        Ok(self.execution_record(&task)?.cloned())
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
    ) -> Result<(LiveSessionSnapshot, Vec<SessionEvent>)> {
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

    /// Persist an answer or skip against the active elicitation and publish its update.
    pub(crate) fn answer_question(
        &mut self,
        question_id: String,
        response: PlanQuestionResponse,
    ) -> Result<(LiveSessionSnapshot, Vec<SessionEvent>)> {
        self.save_session()?;
        let choice = QuestionChoice {
            question_id,
            response,
        };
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

    fn active_plan_awaits_input(&self) -> Result<bool> {
        Ok(self
            .observer
            .session_cache
            .runtime()?
            .active_plan()
            .is_some_and(|plan| {
                plan.state == PlanState::AwaitingInput && plan.elicitation.is_some()
            }))
    }

    fn active_plan_has_review_questions(&self) -> Result<bool> {
        Ok(self
            .observer
            .session_cache
            .runtime()?
            .active_plan()
            .is_some_and(|plan| plan.review_questions().is_some()))
    }

    fn active_plan_review(&self) -> Result<PlanRecord> {
        let runtime = self.observer.session_cache.runtime()?;
        let plan = runtime.active_plan().context("no active plan")?;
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
        self.store.pending_exchange(&self.info.id)
    }

    /// Publish the active input's identity and deadline after its state is committed.
    pub(crate) fn refresh_input_schedule(&self) -> Result<()> {
        let runtime = self.observer.session_cache.runtime()?;
        let plan = runtime.active_plan();
        let plan_input = plan
            .filter(|plan| plan.state == PlanState::AwaitingInput)
            .and_then(|plan| {
                plan.elicitation
                    .as_ref()
                    .map(|input| (format!("plan:{}", plan.id), input))
            });
        let interaction = plan_input
            .is_none()
            .then(|| self.observer.questions.latest_interaction())
            .flatten();
        let input = plan_input.or_else(|| {
            interaction
                .as_ref()
                .map(|(id, input)| (format!("exchange:{id}"), input))
        });
        let next = crate::session::InputSchedule {
            identity: input
                .as_ref()
                .map(|(source, input)| format!("{source}:{}", input.question_set.id)),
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

    /// Check whether the session can send approval timeout feedback for this schedule revision.
    pub(crate) fn approval_timeout_ready(&mut self, revision: u64) -> Result<bool> {
        self.refresh_input_schedule()?;
        let current = self.observer.input_schedule.borrow();
        if current.revision != revision
            || !current.approval_allowed
            || self.turn_cancellation.is_requested()
        {
            return Ok(false);
        }
        let root_thread = crate::session::provider::ThreadIdentity::root(&self.info.id);
        Ok(!self.active_plan_has_review_questions()?
            && self.observer.approvals.has_timeout_feedback(&root_thread)?)
    }

    fn active_elicitation_plan(&self) -> Result<PlanRecord> {
        let runtime = self.observer.session_cache.runtime()?;
        let plan = runtime.active_plan().context("no active plan")?;
        crate::error::ensure!(
            plan.state == PlanState::AwaitingInput && plan.elicitation.is_some(),
            "active plan is not awaiting planning input"
        );
        Ok(plan.clone())
    }

    #[cfg(test)]
    async fn run_interaction(
        &mut self,
        input: ProviderInput,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let text = input.text();
        let result = self
            .run_local_turn(text, mode, admission, input)
            .await?;
        if mode == PromptMode::Chat && !self.question_discussion {
            self.advance_configured_plan_now(None)?;
        }
        Ok(result)
    }

    /// Revoke question delivery before native cancellation can release its waiting tools.
    pub(crate) fn cancel_and_report_questions(&mut self) -> Result<Vec<String>> {
        let lost = self.cancel_open_questions()?;
        self.report_lost_questions(&lost)
    }

    fn interaction_provider_change_index(&self, interaction: &Exchange) -> ProviderChangeIndex {
        let mut index = ProviderChangeIndex::default();
        index.record(interaction);
        index
    }

    /// Name the session's task as paused while it is paused, for every turn's `<task>` section.
    fn paused_task_instructions(
        task: &crate::session::tasks::Task,
    ) -> Option<crate::session::provider::TaskInstructions> {
        use forge_provider_api::forge::{PausedTask, PausedTaskKind};
        if task.status() != crate::session::tasks::TaskStatus::Paused {
            return None;
        }
        let (kind, objective) = match &task.workflow {
            crate::session::tasks::WorkflowSnapshot::Goal { goal } => {
                (PausedTaskKind::Goal, goal.objective.clone())
            }
            crate::session::tasks::WorkflowSnapshot::Plan { plan } => {
                (PausedTaskKind::Plan, plan.artifact.request.clone())
            }
            crate::session::tasks::WorkflowSnapshot::Implement { execution } => {
                (PausedTaskKind::Execute, execution.title.clone())
            }
        };
        Some(crate::session::provider::TaskInstructions::Paused(
            PausedTask { kind, objective },
        ))
    }

    fn current_goal(&self) -> Result<Option<GoalRecord>> {
        if let Some(task) = self.tasks.current()? {
            let (objective, state, continuation) = match &task.workflow {
                crate::session::tasks::WorkflowSnapshot::Goal { goal } => (
                    goal.objective.clone(),
                    goal.state,
                    goal.continuation.clone(),
                ),
                crate::session::tasks::WorkflowSnapshot::Implement { execution } => (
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
                crate::session::tasks::WorkflowSnapshot::Plan { .. } => return Ok(None),
            };
            return Ok(Some(GoalRecord {
                id: task.id.as_str().into(),
                session_id: self.info.id.clone(),
                objective,
                state,
                continuation,
                created_at_ms: task.created_at_ms,
                updated_at_ms: task.updated_at_ms,
            }));
        }
        Ok(None)
    }

    fn event(
        &self,
        name: forge_protocol::contract::SessionEventName,
        payload: impl Serialize,
    ) -> Result<SessionEvent> {
        Ok(SessionEvent::new(self.info.id.clone(), name, payload)?)
    }

    /// Clear the generated name if the removed prompt was the only exchange.
    fn clear_name_for_removed_prompt(&mut self, removed: &Exchange) -> Result<()> {
        if self.following_usage.is_some()
            || self
                .observer
                .session_cache
                .has_open_exchange(Some(&removed.id))?
        {
            return Ok(());
        }
        self.release_automatic_session_name(&removed.id)
    }

    /// Clear the generated name once the opening exchange is gone.
    fn release_automatic_session_name(&mut self, opening_exchange_id: &str) -> Result<()> {
        if let Some(updated_at_ms) = self.store.release_automatic_session_name(
            &self.info.id,
            &self.client_id,
            opening_exchange_id,
            self.clock.now_ms(),
        )? {
            self.info.name.clear();
            self.info.updated_at_ms = updated_at_ms;
            self.observer.publish_thread_name(None);
        }
        Ok(())
    }

    fn record_context_usage(&mut self, usage: Option<crate::session::ContextUsage>) -> Result<()> {
        // Clearing the meter means the context changed without a measurement, such as a model
        // change or a rewind, so the next turn cannot start from the last one.
        self.observer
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
        self.store.save_resolved_session_model(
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
        let approval_timeout = self
            .observer.approvals
            .approval_timeout(&self.info.id)?;
        let (name, updated_at_ms) = self.store.save_completed_session_metadata(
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
        self.info.approval_timeout = self
            .observer.approvals
            .approval_timeout(&self.info.id)?;
        let now_ms = self.clock.now_ms();
        self.info.acquire_lease(&self.client_id)?;
        self.info.updated_at_ms = now_ms;
        self.store
            .save_leased_session(&self.info, &self.client_id)?;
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

/// Decode advisory fields independently from the in-memory RPC parameters.
fn parameter_hint<'de, D: serde::Deserializer<'de>, T: Deserialize<'de> + Default>(
    input: D,
) -> Result<T, D::Error> {
    Ok(T::deserialize(input).unwrap_or_default())
}

struct QuestionChoice {
    question_id: String,
    response: PlanQuestionResponse,
}

#[derive(Serialize)]
struct SessionChanged<'a> {
    snapshot: &'a LiveSessionSnapshot,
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
        snapshot: Box<LiveSessionSnapshot>,
    },
    Prompt(Box<PromptReceipt>),
}

impl CommandReply {
    fn snapshot(snapshot: LiveSessionSnapshot) -> Self {
        Self::Snapshot {
            snapshot: Box::new(snapshot),
        }
    }
}

#[derive(Debug, Serialize)]
pub(crate) struct PromptReceipt {
    exchange: SettledExchange,
    session: SessionInfo,
    capability: ProviderCapability,
}
#[derive(Debug, Serialize)]
struct SettledExchange {
    id: String,
    state: ExchangeState,
}

#[derive(Serialize)]
struct QuestionAnswered<'a> {
    exchange_id: &'a str,
    question: &'a PlanQuestionSet,
    answer: &'a [PlanQuestionAnswer],
}
#[derive(Serialize)]
struct ProviderErrorEvent {
    kind: &'static str,
    text: String,
}

pub use forge_provider_api::error::TurnCancelledError;

#[cfg(test)]
pub(crate) mod test;
