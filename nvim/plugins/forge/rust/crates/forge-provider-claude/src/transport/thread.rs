//! Keep one native thread and replace its CLI process when required.
//!
//! Rewind and launch-time configuration changes replace the idle process and resume the
//! thread using Claude's original session ID.
//!
//! The CLI writes thread history when its first turn runs, so a session ID that has only
//! ever launched names nothing to resume. `UnstartedThreads` records those ids, and
//! `launch_thread` starts such a thread again when its resume finds nothing. It also
//! records the fork targets that have run no turn, whose copied history ends in the note that
//! materialized them, and `launch_thread` resumes such a target before that note.

use super::context::{ContextAccounting, context_window, decode_context_breakdown};
use super::usage::{ClaudeUsage, unix_now};
use super::wire::control::ControlReply;
use super::wire::control::{
    FlagSettings, Hook, Hooks, InboundControlRequest, Initialize, InitializeResponse,
    McpSetServersResponse, OutboundControl,
};
use super::wire::stdin::UserInput;
use super::wire::stdout::{StdoutFrame, SystemFrame};
use super::{ClaudeTransport, FrameHandler, TransportError};
use crate::process::{ClaudeCommand, ClaudeLauncher, LaunchSpec, McpServer, ThreadLaunch};
use crate::thread_events::{ThreadEvents, wait_for_command};
use async_trait::async_trait;
use forge_provider_api::usage::ProviderUsage;
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderModel,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use tokio::sync::RwLock;
use tokio_util::sync::CancellationToken;

/// How long a `get_context_usage` answer may take before the adapter goes without it.
///
/// The CLI answers from local state in milliseconds when healthy. The figure is a status-line
/// decoration and the instruction sources are optional rows, so a few seconds is generous, and
/// a turn never waits longer than that for either after the CLI has ended it.
const CONTEXT_USAGE_DEADLINE: std::time::Duration = std::time::Duration::from_secs(3);

/// Record the session ids this provider minted under which the CLI has run no turn.
///
/// Harness can resume a thread even before its CLI process runs a turn. The CLI then rejects
/// `--resume` with "No conversation found". A recorded ID may be started again under
/// `--session-id` when its resume fails. Once the CLI ends a turn it started, starting that thread
/// again would replace saved history, so the record is removed.
///
/// A fork target is written by a note the adapter appends without a model call, so its newest
/// entry is that note. Resuming it plainly would hand the model the note followed by the
/// "No response requested." reply the CLI adds after a trailing user entry. A target held here
/// therefore resumes at the entry its fork copied up to, which discards the note when the first
/// prompt is appended. The record lives in the provider, so a target first opened after an editor
/// restart resumes plainly.
#[derive(Clone, Default)]
pub(crate) struct UnstartedThreads {
    session_ids: Arc<std::sync::Mutex<HashSet<String>>>,
    fork_points: Arc<std::sync::Mutex<HashMap<String, String>>>,
}

impl UnstartedThreads {
    /// Record a new native ID before starting the CLI.
    pub(crate) fn mint(&self, session_id: &str) {
        self.session_ids
            .lock_unpoisoned()
            .insert(session_id.to_owned());
    }

    /// Report whether the CLI has run no turn under a session id this provider minted.
    fn holds(&self, session_id: &str) -> bool {
        self.session_ids.lock_unpoisoned().contains(session_id)
    }

    /// Record a fork target whose copied history ends at `fork_point`, before its note.
    pub(crate) fn fork(&self, session_id: &str, fork_point: &str) {
        self.fork_points
            .lock_unpoisoned()
            .insert(session_id.to_owned(), fork_point.to_owned());
    }

    /// Name the entry a fork target that has run no turn resumes at.
    fn fork_point(&self, session_id: &str) -> Option<String> {
        self.fork_points.lock_unpoisoned().get(session_id).cloned()
    }

    /// Forget a native ID once the CLI has written a turn under it.
    fn started(&self, session_id: &str) {
        self.session_ids.lock_unpoisoned().remove(session_id);
        self.fork_points.lock_unpoisoned().remove(session_id);
    }
}

/// Forward frames from one CLI process and report exit after initialization.
///
/// A process that exits before its initialize handshake never served the thread. `launch`
/// returns that failure to its caller, which may launch another process for the same
/// thread, so the exit must not invalidate the binding that carries over to the new process.
struct ProcessFrames {
    skills: Arc<Mutex<Option<Vec<String>>>>,
    usage: Arc<Mutex<ClaudeUsage>>,
    session_id: Option<String>,
    events: Arc<ThreadEvents>,
    serving: AtomicBool,
    /// The errors of a `result` the CLI printed before it served the thread.
    ///
    /// A CLI that refuses its command line, such as a guarded resume whose discarded range holds
    /// entries of another turn, prints its reason in such a `result` and exits; the closed
    /// output alone does not say why.
    startup_errors: std::sync::Mutex<Vec<String>>,
}

impl ProcessFrames {
    /// Join the reasons the CLI gave before it served the thread, if it gave any.
    fn startup_refusal(&self) -> Option<String> {
        let errors = self.startup_errors.lock_unpoisoned();
        (!errors.is_empty()).then(|| errors.join("; "))
    }
}

#[async_trait]
impl FrameHandler for ProcessFrames {
    async fn frame(&self, frame: StdoutFrame) {
        match &frame {
            StdoutFrame::System(SystemFrame::Init(init)) => {
                self.skills.lock_unpoisoned().clone_from(&init.skills);
            }
            StdoutFrame::RateLimit(event) => {
                self.usage
                    .lock_unpoisoned()
                    .record_limits(event, unix_now());
                return;
            }
            StdoutFrame::Result(result) if !self.serving.load(Ordering::Acquire) => {
                self.startup_errors
                    .lock_unpoisoned()
                    .extend(result.failure_message());
            }
            StdoutFrame::Result(result) => {
                if let Some(session_id) = &self.session_id {
                    self.usage
                        .lock_unpoisoned()
                        .record_cost(session_id, result, unix_now());
                }
            }
            _ => {}
        }
        FrameHandler::frame(&*self.events, frame).await;
    }

    async fn control(
        &self,
        request: InboundControlRequest,
        cancelled: CancellationToken,
    ) -> Result<ControlReply, String> {
        FrameHandler::control(&*self.events, request, cancelled).await
    }

    async fn closed(&self, failure: Option<TransportError>) {
        if self.serving.load(Ordering::Acquire) {
            FrameHandler::closed(&*self.events, failure).await;
        }
    }
}

/// Native configuration a thread applies at every launch.
#[derive(Clone)]
pub(crate) struct ThreadOptions {
    pub process_owner: Option<Arc<dyn forge_process::process::ProcessOwner>>,
    pub workspace: String,
    pub system_instructions: String,
    pub mcp_servers: BTreeMap<String, McpServer>,
    pub resources: crate::process::ResourceSettings,
    pub model: Option<String>,
    pub effort: Option<String>,
    pub planning: bool,
}

/// The process currently serving a thread.
struct LiveProcess {
    skills: Arc<Mutex<Option<Vec<String>>>>,
    usage: Arc<Mutex<ClaudeUsage>>,
    transport: Arc<ClaudeTransport>,
    initialized: InitializeResponse,
}

/// Keep the thread's native session ID, launch options, and current process.
pub(crate) struct ClaudeThread {
    session_id: String,
    launcher: Arc<dyn ClaudeLauncher>,
    events: Arc<ThreadEvents>,
    unstarted: UnstartedThreads,
    options: RwLock<ThreadOptions>,
    live: RwLock<LiveProcess>,
}

impl ClaudeThread {
    /// Read the live process's plan and latest quota and cost observations.
    pub(crate) async fn usage_snapshot(&self) -> Option<ProviderUsage> {
        let selected_model = self.events.selected_model().await;
        let live = self.live.read().await;
        if live.transport.is_closed() {
            return None;
        }
        let plan = live.initialized.account.as_ref().and_then(|account| {
            account
                .subscription_type
                .as_deref()
                .filter(|tier| !tier.is_empty())
                .or_else(|| {
                    account
                        .api_key_source
                        .as_deref()
                        .filter(|source| !source.is_empty() && *source != "none")
                        .map(|_| "API key")
                })
                .map(str::to_owned)
        });
        live.usage
            .lock_unpoisoned()
            .snapshot(plan, selected_model.as_deref(), unix_now())
    }

    /// Launch and initialize the CLI process for the thread.
    pub(crate) async fn open(
        launcher: Arc<dyn ClaudeLauncher>,
        events: Arc<ThreadEvents>,
        session_id: String,
        start: ThreadLaunch,
        options: ThreadOptions,
        unstarted: UnstartedThreads,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Self, ProviderError> {
        let live =
            launch_thread(&*launcher, &events, &options, start, &unstarted, cleanup).await?;
        events.initialize_model(options.model.as_deref()).await;
        Ok(Self {
            session_id,
            launcher,
            events,
            unstarted,
            options: RwLock::new(options),
            live: RwLock::new(live),
        })
    }

    /// Get the durable native session id.
    pub(crate) fn id(&self) -> &str {
        &self.session_id
    }

    /// Record that the CLI ended a turn and has saved the thread's history.
    pub(crate) fn mark_history_written(&self) {
        self.unstarted.started(&self.session_id);
    }

    /// Report the CLI version from the initialize handshake.
    pub(crate) async fn version(&self) -> Option<String> {
        self.live
            .read()
            .await
            .initialized
            .claude_code_version
            .clone()
    }

    /// Only the current process can attest to the skills it loaded at turn start.
    pub(crate) async fn skills(&self) -> Option<Vec<String>> {
        self.live.read().await.skills.lock_unpoisoned().clone()
    }

    async fn transport(&self) -> Arc<ClaudeTransport> {
        self.live.read().await.transport.clone()
    }

    /// Write one user input frame.
    pub(crate) async fn write(&self, input: &UserInput) -> Result<(), ProviderError> {
        self.transport()
            .await
            .send(input)
            .await
            .map_err(|error| transport_error(ProviderOperation::TurnStart, error))
    }

    /// A successful frame can still contain an invalid body. Let each operation classify that failure.
    pub(crate) async fn request<T: serde::de::DeserializeOwned + Send + 'static>(
        &self,
        operation: ProviderOperation,
        request: OutboundControl,
    ) -> Result<serde_json::Result<T>, ProviderError> {
        self.transport()
            .await
            .request(request)
            .await
            .map_err(|error| transport_error(operation, error))
    }

    /// Require a successful control reply without reading the response body.
    pub(crate) async fn acknowledge(
        &self,
        operation: ProviderOperation,
        request: OutboundControl,
    ) -> Result<(), ProviderError> {
        self.request::<serde::de::IgnoredAny>(operation, request)
            .await?
            .map(|_| ())
            .map_err(|error| failure(operation, ProviderErrorKind::Protocol).with_source(error))
    }

    /// Interrupt the running turn and discard input queued behind it.
    pub(crate) async fn interrupt(&self) -> Result<(), ProviderError> {
        self.acknowledge(
            ProviderOperation::TurnInterrupt,
            OutboundControl::Interrupt {
                cancel_queued: Some(true),
            },
        )
        .await
    }

    /// Ask the CLI to list the host tools again after the invocation's set changed.
    pub(crate) async fn host_tools_changed(&self) -> Result<(), ProviderError> {
        self.acknowledge(
            ProviderOperation::TurnStart,
            OutboundControl::McpMessage {
                server_name: crate::tools::targets::HOST_TOOL_SERVER.to_owned(),
                message: crate::tools::list_changed(),
            },
        )
        .await
    }

    /// Ask the CLI for its context accounting, giving up when `cancellation` fires or the answer
    /// outlives `CONTEXT_USAGE_DEADLINE`.
    ///
    /// Both readers of `get_context_usage` treat the answer as optional: the window figure only
    /// decorates the status line, and missing instruction sources only omit initial read rows.
    /// The CLI computes the answer itself and has once left it unanswered for ten minutes after
    /// a turn's `result`, which held the finished turn, and every interrupt of it, until the
    /// answer came. An abandoned request leaves its waiter registered, and the late answer then
    /// finds no receiver.
    async fn context_accounting(&self, cancellation: &CancellationToken) -> Option<ContextAccounting> {
        let request = self.request::<ContextAccounting>(
            ProviderOperation::TurnStart,
            OutboundControl::GetContextUsage {},
        );
        let answer = tokio::select! {
            biased;
            _ = cancellation.cancelled() => return None,
            answer = tokio::time::timeout(CONTEXT_USAGE_DEADLINE, request) => answer,
        };
        match answer {
            Ok(Ok(usage)) => usage.ok(),
            Ok(Err(_)) | Err(_) => None,
        }
    }

    /// Read the thread's context-window usage when the CLI supplies it.
    pub(crate) async fn context_usage(
        &self,
        cancellation: &CancellationToken,
    ) -> Option<forge_provider_api::context::ContextUsage> {
        let usage = self.context_accounting(cancellation).await?;
        context_window(&usage)
    }

    /// Read context accounting on the bound process without submitting a user message.
    pub(crate) async fn inspect_context(
        &self,
        context: &forge_provider_api::OperationContext,
    ) -> Result<forge_provider_api::context::ContextBreakdown, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        tokio::select! {
            biased;
            interruption = context.interrupted() => Err(interruption.failure(
                OPERATION,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            )),
            result = async {
                let reply = self.request::<ContextAccounting>(OPERATION, OutboundControl::GetContextUsage {}).await?
                    .map_err(|error| failure(OPERATION, ProviderErrorKind::Protocol).with_source(error))?;
                decode_context_breakdown(reply, &self.workspace().await)
            } => result,
        }
    }

    /// Get the directory the CLI used to resolve instruction paths.
    pub(crate) async fn workspace(&self) -> String {
        self.options.read().await.workspace.clone()
    }

    /// Query files already included before SDK instruction callbacks could be registered, or
    /// none when the CLI does not answer.
    pub(crate) async fn instruction_sources(
        &self,
        cancellation: &CancellationToken,
    ) -> Vec<String> {
        let Some(usage) = self.context_accounting(cancellation).await else {
            return Vec::new();
        };
        usage.instruction_paths()
    }

    /// Apply the model, effort, and permission mode of the next turn.
    pub(crate) async fn configure(
        &self,
        model: Option<&str>,
        effort: Option<&str>,
        planning: bool,
    ) -> Result<(), ProviderError> {
        let operation = ProviderOperation::ThreadConfigure;
        let mut options = self.options.write().await;
        let model = model.map(str::to_owned);
        if options.model != model {
            self.acknowledge(
                operation,
                OutboundControl::SetModel {
                    model: model.clone().filter(|model| model != "default"),
                },
            )
            .await?;
            self.events.set_model(model.as_deref()).await;
            options.model = model;
        }
        let effort = effort.map(str::to_owned);
        if options.effort != effort {
            self.acknowledge(
                operation,
                OutboundControl::ApplyFlagSettings {
                    settings: FlagSettings {
                        effort_level: effort.clone(),
                    },
                },
            )
            .await?;
            options.effort = effort;
        }
        if options.planning != planning {
            self.acknowledge(
                operation,
                OutboundControl::SetPermissionMode {
                    mode: if planning { "plan" } else { "default" }.to_owned(),
                },
            )
            .await?;
            options.planning = planning;
        }
        Ok(())
    }

    /// Replace the launch-time resources and restart the thread's idle process.
    pub(crate) async fn reconfigure(
        &self,
        model: &str,
        effort: Option<String>,
        mcp_servers: BTreeMap<String, McpServer>,
        resources: crate::process::ResourceSettings,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<(), ProviderError> {
        {
            let mut options = self.options.write().await;
            options.model = Some(model.to_owned());
            options.effort = effort;
            options.planning = false;
            options.mcp_servers = mcp_servers;
            options.resources = resources;
        }
        self.restart(
            ThreadLaunch::Resume {
                session_id: self.session_id.clone(),
                resume_at: None,
                drops_turn: None,
            },
            cleanup,
        )
        .await
    }

    /// Apply managed servers on the current process and carry them into subsequent launches.
    pub(crate) async fn configure_mcp(
        &self,
        servers: BTreeMap<String, McpServer>,
    ) -> Result<(), ProviderError> {
        let transport = self.live.read().await.transport.clone();
        let previous = self.options.read().await.mcp_servers.clone();
        set_mcp_servers(
            &transport,
            ProviderOperation::ThreadConfigure,
            &previous,
            &servers,
        )
        .await?;
        self.options.write().await.mcp_servers = servers;
        Ok(())
    }

    /// Replace the idle process and resume the same thread.
    pub(crate) async fn restart(
        &self,
        start: ThreadLaunch,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<(), ProviderError> {
        let mut live = self.live.write().await;
        live.transport.retire().await?;
        let options = self.options.read().await.clone();
        *live = launch_thread(
            &*self.launcher,
            &self.events,
            &options,
            start,
            &self.unstarted,
            cleanup,
        )
        .await?;
        Ok(())
    }

    /// Launch a disposable process that copies this thread's history into a separate native ID.
    pub(crate) async fn fork(
        &self,
        target_id: &str,
        fork_point: Option<String>,
        options: ThreadOptions,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<(), ProviderError> {
        copy_history(
            &*self.launcher,
            &self.unstarted,
            &self.session_id,
            target_id,
            fork_point,
            options,
            cleanup,
        )
        .await
    }

    /// Read the catalog from the process currently serving the binding.
    pub(crate) async fn agents(&self) -> Option<Vec<super::wire::control::AgentInfo>> {
        self.live.read().await.initialized.agents.clone()
    }

    /// Get the models the CLI offers.
    pub(crate) async fn models(&self) -> Vec<ProviderModel> {
        let selected = self.events.selected_model().await;
        provider_models(
            &self.live.read().await.initialized,
            selected.as_deref().unwrap_or("default"),
        )
    }

    /// Read launch metadata with the workspace default, independent of the binding's selection.
    pub(crate) async fn workspace_models(&self) -> Vec<ProviderModel> {
        provider_models(&self.live.read().await.initialized, "default")
    }

    /// Report whether the current process's output has ended.
    pub(crate) async fn is_closed(&self) -> bool {
        self.transport().await.is_closed()
    }
}

/// Launch a process for a retained thread, starting the thread again when the CLI
/// never ran it.
///
/// The resume is attempted first because only the CLI knows whether it wrote the thread: a
/// prompt it received before it froze or was replaced may or may not have reached disk.
async fn launch_thread(
    launcher: &dyn ClaudeLauncher,
    events: &Arc<ThreadEvents>,
    options: &ThreadOptions,
    start: ThreadLaunch,
    unstarted: &UnstartedThreads,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
) -> Result<LiveProcess, ProviderError> {
    let start = match start {
        ThreadLaunch::Resume {
            session_id,
            resume_at: None,
            drops_turn: None,
        } => ThreadLaunch::Resume {
            resume_at: unstarted.fork_point(&session_id),
            session_id,
            drops_turn: None,
        },
        start => start,
    };
    let restart = match &start {
        ThreadLaunch::Resume {
            session_id,
            resume_at: None,
            ..
        } if unstarted.holds(session_id) => Some(ThreadLaunch::Fresh {
            session_id: session_id.clone(),
        }),
        _ => None,
    };
    match (
        launch(launcher, events, options, start, cleanup).await,
        restart,
    ) {
        (Err(error), Some(restart)) if failed_initialization(&error) => {
            launch(launcher, events, options, restart, cleanup).await
        }
        (launched, _) => launched,
    }
}

/// Report whether a launch ended before the CLI completed its initialize handshake, whether or
/// not the CLI stated why.
fn failed_initialization(error: &ProviderError) -> bool {
    match error {
        ProviderError::Failure { failure, .. } => {
            failure.kind() == ProviderErrorKind::Initialization
        }
        _ => false,
    }
}

/// Launch a process and complete its initialize handshake.
async fn launch(
    launcher: &dyn ClaudeLauncher,
    events: &Arc<ThreadEvents>,
    options: &ThreadOptions,
    start: ThreadLaunch,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
) -> Result<LiveProcess, ProviderError> {
    if !cleanup.is_admitting() {
        return Err(failure(
            ProviderOperation::ThreadOpen,
            ProviderErrorKind::BindingClosed,
        ));
    }
    let spec = LaunchSpec {
        start,
        model: options.model.clone().filter(|model| model != "default"),
        effort: options.effort.clone(),
        planning: options.planning,
        resources: options.resources.clone(),
    };
    let io = launcher.launch(ClaudeCommand {
        process_owner: options.process_owner.as_deref(),
        workspace: &options.workspace,
        arguments: spec.arguments(),
    })?;
    let session_id = match &spec.start {
        ThreadLaunch::Fresh { session_id } | ThreadLaunch::Resume { session_id, .. } => {
            Some(session_id.clone())
        }
        ThreadLaunch::Fork { target_id, .. } => Some(target_id.clone()),
        ThreadLaunch::Ephemeral | ThreadLaunch::AgentCatalog => None,
    };
    let usage = Arc::new(Mutex::new(ClaudeUsage::default()));
    let frames = Arc::new(ProcessFrames {
        skills: Arc::default(),
        usage: usage.clone(),
        session_id,
        events: events.clone(),
        serving: AtomicBool::new(false),
        startup_errors: std::sync::Mutex::new(Vec::new()),
    });
    let transport = Arc::new(ClaudeTransport::start(io, frames.clone(), cleanup));
    let initialized = transport
        .request(OutboundControl::Initialize(initialize(
            options,
            &spec.start,
        )))
        .await;
    let initialized = match initialized {
        Ok(initialized) => initialized,
        Err(error) => {
            let cause = initialization_failure(error, frames.startup_refusal());
            let cleanup = transport.shutdown().await;
            // The reader delivers every frame before it reports the closed output, so a reason
            // the CLI printed before it exited is already recorded. The host log keeps an event's
            // `error` text, and the explanation carries it to the user.
            return Err(match cleanup {
                Ok(()) => cause,
                Err(cleanup) => ProviderError::Combined {
                    primary: Box::new(cause),
                    secondary: vec![cleanup],
                },
            });
        }
    };
    let initialized: InitializeResponse = match initialized {
        Ok(initialized) => initialized,
        Err(error) => {
            let cause = failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Initialization,
            )
            .with_source(error);
            return Err(match transport.shutdown().await {
                Ok(()) => cause,
                Err(cleanup) => ProviderError::Combined {
                    primary: Box::new(cause),
                    secondary: vec![cleanup],
                },
            });
        }
    };
    if let Err(error) = crate::process::runtime_requirement(launcher.executable())
        .validate(initialized.claude_code_version.as_deref())
    {
        let cause = ProviderError::from(error);
        return Err(match transport.shutdown().await {
            Ok(()) => cause,
            Err(cleanup) => ProviderError::Combined {
                primary: Box::new(cause),
                secondary: vec![cleanup],
            },
        });
    }
    if !options.mcp_servers.is_empty()
        && let Err(cause) = set_mcp_servers(
            &transport,
            ProviderOperation::ThreadOpen,
            &BTreeMap::new(),
            &options.mcp_servers,
        )
        .await
    {
        return Err(match transport.shutdown().await {
            Ok(()) => cause,
            Err(cleanup) => ProviderError::Combined {
                primary: Box::new(cause),
                secondary: vec![cleanup],
            },
        });
    }
    frames.serving.store(true, Ordering::Release);
    // The reader marks the transport closed before it reports the exit, so an exit that raced the
    // line above and went unreported is still visible here.
    if transport.is_closed() {
        let cause = initialization_failure(TransportError::Closed, frames.startup_refusal());
        return Err(match transport.shutdown().await {
            Ok(()) => cause,
            Err(cleanup) => ProviderError::Combined {
                primary: Box::new(cause),
                secondary: vec![cleanup],
            },
        });
    }
    Ok(LiveProcess {
        skills: frames.skills.clone(),
        usage,
        transport,
        initialized,
    })
}

/// Launch, materialize, and close a fork of `source_id` under `target_id`.
///
/// `fork_point` names the last entry the fork copies; without it the CLI chooses the source's
/// leaf. A named point is also where the target's first launch resumes, before the note.
pub(crate) async fn copy_history(
    launcher: &dyn ClaudeLauncher,
    unstarted: &UnstartedThreads,
    source_id: &str,
    target_id: &str,
    fork_point: Option<String>,
    options: ThreadOptions,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
) -> Result<(), ProviderError> {
    let events = Arc::new(ThreadEvents::new(Arc::new(
        std::sync::atomic::AtomicBool::new(true),
    )));
    let start = ThreadLaunch::Fork {
        source_id: source_id.to_owned(),
        target_id: target_id.to_owned(),
        resume_at: fork_point.clone(),
    };
    let live = launch(launcher, &events, &options, start, cleanup).await?;
    // A fork is written only when an entry is appended; a note appends one without a model call.
    let note = UserInput::note(
        uuid::Uuid::new_v4().to_string(),
        "[Forge: this conversation was forked from an earlier conversation]",
    );
    let note_id = note.uuid.clone();
    let tracked = events.track_command(&note_id, false).await;
    let result = async {
        let mut acknowledgement = tracked?;
        live.transport
            .send(&note)
            .await
            .map_err(|error| transport_error(ProviderOperation::ThreadFork, error))?;
        wait_for_command(
            &mut acknowledgement,
            |state| state == super::wire::stdout::CommandState::Completed,
            ProviderOperation::ThreadFork,
        )
        .await
    }
    .await;
    let collected = live.transport.shutdown().await;
    match (result, collected) {
        (Ok(_), result) => result,
        (Err(primary), Ok(())) => Err(primary),
        (Err(primary), Err(cleanup)) => Err(forge_provider_runtime::error::with_cleanup(
            primary,
            vec![cleanup],
        )),
    }?;
    if let Some(fork_point) = &fork_point {
        unstarted.fork(target_id, fork_point);
    }
    Ok(())
}

async fn set_mcp_servers(
    transport: &ClaudeTransport,
    operation: ProviderOperation,
    previous: &BTreeMap<String, McpServer>,
    desired: &BTreeMap<String, McpServer>,
) -> Result<(), ProviderError> {
    let mut servers = desired.clone();
    let host = crate::tools::targets::HOST_TOOL_SERVER;
    servers.insert(host.to_owned(), McpServer::Sdk { name: host });
    let response: McpSetServersResponse = transport
        .request(OutboundControl::McpSetServers { servers })
        .await
        .map_err(|error| match error {
            // The CLI can include the submitted server configuration in a diagnostic.
            TransportError::Rejected { .. } => failure(operation, ProviderErrorKind::Rejected),
            error => transport_error(operation, error),
        })?
        .map_err(|_| failure(operation, ProviderErrorKind::Protocol))?;
    // A configured server can still be connecting or report an error in the MCP inventory.
    let missing_addition = desired
        .iter()
        .any(|(name, server)| previous.get(name) != Some(server) && !response.added.contains(name));
    let missing_removal = previous
        .keys()
        .any(|name| !desired.contains_key(name) && !response.removed.contains(name));
    if missing_addition || missing_removal {
        return Err(failure(operation, ProviderErrorKind::Protocol));
    }
    Ok(())
}

fn initialize(options: &ThreadOptions, start: &ThreadLaunch) -> Initialize {
    let isolated = matches!(start, ThreadLaunch::Ephemeral | ThreadLaunch::AgentCatalog);
    Initialize {
        hooks: (!isolated).then_some(Hooks {
            pre_tool_use: options.resources.native_agents.then_some([
                super::wire::control::AgentHook {
                    matcher: "^Agent$",
                    hook_callback_ids: ["forge-agent"],
                },
            ]),
            instructions_loaded: [Hook {
                hook_callback_ids: ["forge-instructions"],
            }],
        }),
        sdk_mcp_servers: if isolated {
            Vec::new()
        } else {
            vec![crate::tools::targets::HOST_TOOL_SERVER.to_owned()]
        },
        system_prompt: isolated.then(|| options.system_instructions.clone()),
        append_system_prompt: (!isolated && !options.system_instructions.is_empty())
            .then(|| options.system_instructions.clone()),
        // Render current host instructions on every request, including after resume.
        system_prompt_snapshot: Some(false),
        tool_aliases: BTreeMap::new(),
    }
}

/// Convert the initialize model list to the Harness catalog.
pub(crate) fn provider_models(
    initialized: &InitializeResponse,
    selected: &str,
) -> Vec<ProviderModel> {
    initialized
        .models
        .iter()
        .map(|model| ProviderModel {
            service_tiers: vec![forge_provider_api::ServiceTier::Standard],
            id: model.value.clone(),
            label: model
                .display_name
                .clone()
                .filter(|label| !label.trim().is_empty()),
            reasoning: model.supported_effort_levels.clone(),
            default_reasoning: None,
            selected_reasoning: None,
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: true,
            description: model
                .description
                .clone()
                .filter(|description| !description.trim().is_empty()),
            is_default: model.value == selected,
        })
        .collect()
}

/// Read the native catalogs with a disposable process that writes no transcript.
pub(crate) async fn workspace_catalog(
    launcher: &dyn ClaudeLauncher,
    workspace: &str,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    start: ThreadLaunch,
) -> Result<InitializeResponse, ProviderError> {
    let events = Arc::new(ThreadEvents::new(Arc::new(
        std::sync::atomic::AtomicBool::new(true),
    )));
    let options = ThreadOptions {
        process_owner: None,
        workspace: workspace.to_owned(),
        system_instructions: String::new(),
        mcp_servers: BTreeMap::new(),
        resources: Default::default(),
        model: None,
        effort: None,
        planning: false,
    };
    let live = launch(launcher, &events, &options, start, cleanup).await?;
    live.transport.shutdown().await?;
    Ok(live.initialized)
}

/// Normalize a transport failure at its requesting operation.
pub(crate) fn transport_error(
    operation: ProviderOperation,
    error: TransportError,
) -> ProviderError {
    let (kind, disposition, message) = match &error {
        TransportError::Encode(_) => (
            ProviderErrorKind::Protocol,
            FailureDisposition::Unchanged,
            None,
        ),
        TransportError::Rejected { code, message, .. } => (
            match code.as_deref() {
                Some("not_found") => ProviderErrorKind::SessionMissing,
                Some("restricted_by_org") => ProviderErrorKind::Policy,
                _ => ProviderErrorKind::Rejected,
            },
            FailureDisposition::Unchanged,
            Some(message.clone()),
        ),
        TransportError::Decode(_) => (
            ProviderErrorKind::Protocol,
            FailureDisposition::Uncertain,
            None,
        ),
        TransportError::Closed
        | TransportError::Write(_)
        | TransportError::Read(_)
        | TransportError::Waiter(_) => (
            ProviderErrorKind::Transport,
            FailureDisposition::Uncertain,
            None,
        ),
    };
    ProviderError::from_failure(
        ProviderOperationError::new(operation, kind).at_phase(ProviderPhase::Observation, disposition),
        message,
    )
    .with_source(error)
}

/// Prefer the CLI's startup result over a rejection of the initialize control.
fn initialization_failure(error: TransportError, refusal: Option<String>) -> ProviderError {
    let (kind, message) = match &error {
        TransportError::Rejected { message, .. } => {
            (ProviderErrorKind::Initialization, Some(message.clone()))
        }
        TransportError::Closed
        | TransportError::Write(_)
        | TransportError::Read(_)
        | TransportError::Waiter(_) => (ProviderErrorKind::Initialization, None),
        TransportError::Decode(_) | TransportError::Encode(_) => {
            (ProviderErrorKind::Protocol, None)
        }
    };
    let cause = ProviderError::from_failure(
        ProviderOperationError::new(ProviderOperation::ThreadOpen, kind)
            .at_phase(ProviderPhase::TransportSetup, FailureDisposition::Unchanged),
        refusal.or(message),
    );
    cause.with_source(error)
}

#[cfg(test)]
mod startup_diagnostic_tests {
    use super::*;

    /// Preserve control classification independently of the displayed explanation.
    #[test]
    fn provider_error_message_claude_control() {
        let rejection = TransportError::Rejected {
            subtype: "set_model",
            code: Some("restricted_by_org".into()),
            message: "policy Ω".into(),
        };
        let startup = initialization_failure(
            TransportError::Rejected {
                subtype: "set_model",
                code: Some("restricted_by_org".into()),
                message: "policy Ω".into(),
            },
            Some("startup refusal".into()),
        );
        assert_eq!(startup.message(), Some("startup refusal"));
        assert!(failed_initialization(&startup));
        let control = transport_error(ProviderOperation::ThreadConfigure, rejection);
        assert_eq!(control.message(), Some("policy Ω"));
        let failure = control.primary_failure().unwrap();
        assert_eq!(failure.kind(), ProviderErrorKind::Policy);
        assert_eq!(failure.disposition(), FailureDisposition::Unchanged);
        let decode = transport_error(
            ProviderOperation::ThreadConfigure,
            TransportError::Decode(std::sync::Arc::new(
                super::super::wire::stdout::FrameDecodeError::NotJson(
                    serde_json::from_str::<serde_json::Value>("not-json").unwrap_err(),
                ),
            )),
        );
        assert_eq!(decode.message(), None);
        assert!(!decode.to_string().contains("payload-marker"));
        let mut cause = std::error::Error::source(&decode);
        let mut found_frame_error = false;
        while let Some(error) = cause {
            found_frame_error |= error.is::<super::super::wire::stdout::FrameDecodeError>();
            cause = error.source();
        }
        assert!(found_frame_error);
    }
}
