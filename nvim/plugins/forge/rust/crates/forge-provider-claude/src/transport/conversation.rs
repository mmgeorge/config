//! One live CLI process and the native configuration it was launched with.
//!
//! A conversation keeps its session id across process restarts: rewind and launch-time
//! configuration changes close the idle process and resume the same session in a new one.
//!
//! The CLI writes a conversation to disk when its first turn runs, so a session id that has only
//! ever launched names nothing to resume. `UnstartedSessions` records those ids, and
//! `launch_conversation` starts such a conversation again when its resume finds nothing. It also
//! records the fork targets that have run no turn, whose copied history ends in the note that
//! materialized them, and `launch_conversation` resumes such a target before that note.

use super::wire::content::InputBlock;
use super::wire::control::ControlReply;
use super::wire::control::{
    FlagSettings, Hook, Hooks, InboundControlRequest, Initialize, InitializeResponse,
    McpSetServersResponse, OutboundControl,
};
use super::wire::stdin::UserInput;
use super::wire::stdout::{RateLimit, ResultFrame, StdoutFrame, SystemFrame, Window};
use super::{ClaudeTransport, FrameHandler, TransportFailure};
use crate::process::{ClaudeCommand, ClaudeLauncher, LaunchSpec, McpServer, SessionStart};
use crate::session::ClaudeSessionState;
use async_trait::async_trait;
use forge_provider_api::context::{
    ContextBreakdown, ContextCategory, ContextCategoryKind, ContextEntry, ContextPresence,
    ContextSection, ContextSource, ContextUsage,
};
use forge_provider_api::usage::{
    AdditionalUsage, ProviderUsage, SessionUsageAmount, SessionUsageUnit, UsageGroup, UsageStatus,
    UsageWindow,
};
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderModel,
    ProviderOperation, ProviderPhase,
};
use forge_provider_runtime::error::{LockUnpoisoned, failure};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{SystemTime, UNIX_EPOCH};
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
/// Harness learns a session id when the session opens and resumes it after every provider
/// restart, but the CLI answers `--resume` of an id it never ran a turn under with "No
/// conversation found" and exits. An id held here may therefore be started again under
/// `--session-id` when its resume fails. An id leaves when a turn the CLI started ends, because
/// starting that conversation again would replace history Harness still shows. An id whose
/// session never ran a turn stays for the provider's lifetime.
///
/// A fork target is written by a note the adapter appends without a model call, so its newest
/// entry is that note. Resuming it plainly would hand the model the note followed by the
/// "No response requested." reply the CLI adds after a trailing user entry. A target held here
/// therefore resumes at the entry its fork copied up to, which discards the note when the first
/// prompt is appended. The record lives in the provider, so a target first opened after an editor
/// restart resumes plainly.
#[derive(Clone, Default)]
pub(crate) struct UnstartedSessions {
    session_ids: Arc<std::sync::Mutex<HashSet<String>>>,
    fork_points: Arc<std::sync::Mutex<HashMap<String, String>>>,
}

impl UnstartedSessions {
    /// Record a session id minted for a conversation the CLI has not run.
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

    /// Forget a session id whose conversation the CLI has run a turn under.
    fn started(&self, session_id: &str) {
        self.session_ids.lock_unpoisoned().remove(session_id);
        self.fork_points.lock_unpoisoned().remove(session_id);
    }
}

/// Deliver one process's frames to its conversation, and its exit only once it serves the
/// conversation.
///
/// A process that exits before its initialize handshake never served the conversation. `launch`
/// returns that failure to its caller, which may launch another process for the same
/// conversation, so the exit must not invalidate the session state both processes share.
struct ProcessFrames {
    skills: Arc<Mutex<Option<Vec<String>>>>,
    usage: Arc<Mutex<ClaudeUsage>>,
    session_id: Option<String>,
    state: Arc<ClaudeSessionState>,
    serving: AtomicBool,
    /// The errors of a `result` the CLI printed before it served the conversation.
    ///
    /// A CLI that refuses its command line, such as a guarded resume whose discarded range holds
    /// entries of another turn, prints its reason in such a `result` and exits; the closed
    /// output alone does not say why.
    startup_errors: std::sync::Mutex<Vec<String>>,
}

impl ProcessFrames {
    /// Join the reasons the CLI gave before it served the conversation, if it gave any.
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
                    .observe_limits(event, unix_now());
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
                        .observe_cost(session_id, result, unix_now());
                }
            }
            _ => {}
        }
        FrameHandler::frame(&*self.state, frame).await;
    }

    async fn control(
        &self,
        request: InboundControlRequest,
        cancelled: CancellationToken,
    ) -> Result<ControlReply, String> {
        FrameHandler::control(&*self.state, request, cancelled).await
    }

    async fn closed(&self, failure: Option<TransportFailure>) {
        if self.serving.load(Ordering::Acquire) {
            FrameHandler::closed(&*self.state, failure).await;
        }
    }
}

/// Native configuration a conversation applies at every launch.
#[derive(Clone)]
pub(crate) struct ConversationOptions {
    pub process_owner: Option<Arc<dyn forge_process::process::ProcessOwner>>,
    pub workspace: String,
    pub system_instructions: String,
    pub mcp_servers: BTreeMap<String, McpServer>,
    pub resources: crate::process::ResourceSettings,
    pub model: Option<String>,
    pub effort: Option<String>,
    pub planning: bool,
}

/// The process currently serving a conversation.
struct LiveProcess {
    skills: Arc<Mutex<Option<Vec<String>>>>,
    usage: Arc<Mutex<ClaudeUsage>>,
    transport: Arc<ClaudeTransport>,
    initialized: InitializeResponse,
}

/// Native windows and cumulative cost seen by a single process.
#[derive(Default)]
struct ClaudeUsage {
    windows: HashMap<&'static str, UsageWindow>,
    cost: Option<SessionUsageAmount>,
    limits_observed_at: Option<i64>,
}

/// Decode valid, independently optional fields on a native quota bucket.
#[derive(Default)]
struct LimitFields {
    resets_at: Option<i64>,
    remaining: Option<f64>,
    status: Option<UsageStatus>,
}

impl LimitFields {
    /// Read valid fields independently so unsupported values cannot discard a window.
    fn decode(value: &Window) -> Self {
        Self {
            resets_at: unix_reset(value.resets_at),
            remaining: value
                .utilization
                .filter(|used| (0.0..=1.0).contains(used))
                .map(|used| 1.0 - used),
            status: limit_status(value.status.as_deref()),
        }
    }
}

impl ClaudeUsage {
    /// Merge fields from unified windows and the event's explicit subject.
    fn observe_limits(&mut self, event: &RateLimit, now: i64) {
        let subject = event.rate_limit_type.as_deref();
        for (id, label, duration_minutes) in [
            ("five_hour", "5-hour", Some(300)),
            ("seven_day", "Weekly", Some(10_080)),
            ("seven_day_opus", "Weekly (Opus)", Some(10_080)),
            ("seven_day_sonnet", "Weekly (Sonnet)", Some(10_080)),
            ("overage", "Extra usage", None),
        ] {
            let mut fields = event
                .unified_windows
                .get(id)
                .map(LimitFields::decode)
                .unwrap_or_default();
            if subject == Some(id) {
                let subject = LimitFields::decode(&event.subject);
                if let (Some(subject_reset), Some(unified_reset)) =
                    (subject.resets_at, fields.resets_at)
                    && subject_reset != unified_reset
                {
                    fields = subject;
                } else {
                    fields.resets_at = subject.resets_at.or(fields.resets_at);
                    fields.remaining = subject.remaining.or(fields.remaining);
                    fields.status = subject.status.or(fields.status);
                }
            }
            let mut overage_status = None;
            let mut in_use = None;
            if id == "overage" {
                overage_status = limit_status(event.overage_status.as_deref());
                in_use = event.is_using_overage;
                if let Some(reset) = unix_reset(event.overage_resets_at) {
                    if fields.resets_at.is_some_and(|previous| previous != reset) {
                        fields.remaining = None;
                        fields.status = None;
                    }
                    fields.resets_at = Some(reset);
                }
                fields.status = overage_status.or(fields.status);
            }
            if fields.resets_at.is_none()
                && fields.remaining.is_none()
                && fields.status.is_none()
                && in_use.is_none()
            {
                continue;
            }
            self.limits_observed_at = Some(now);
            let window = self.window_merge(id, label, duration_minutes, fields, now);
            if id == "overage" {
                let additional = window.additional_usage.get_or_insert(AdditionalUsage {
                    allowed: None,
                    in_use: None,
                    balance: None,
                    resets_at: None,
                });
                additional.allowed = overage_status
                    .map(|status| status != UsageStatus::Exhausted)
                    .or(additional.allowed);
                additional.in_use = in_use.or(additional.in_use);
            }
        }
    }

    /// Preserve a prior percentage only while the named window is still current.
    fn window_merge(
        &mut self,
        id: &'static str,
        label: &str,
        duration_minutes: Option<u64>,
        fields: LimitFields,
        now: i64,
    ) -> &mut UsageWindow {
        let window = self.windows.entry(id).or_insert_with(|| UsageWindow {
            id: id.to_owned(),
            label: label.to_owned(),
            duration_minutes,
            remaining_fraction: None,
            balance: None,
            status: None,
            resets_at: None,
            reset_estimated: false,
            observed_at: None,
            additional_usage: None,
        });
        let changed_reset = fields.resets_at.is_some() && fields.resets_at != window.resets_at;
        let elapsed = window.resets_at.is_some_and(|reset| reset <= now);
        if changed_reset || elapsed {
            window.remaining_fraction = None;
            window.status = None;
            window.additional_usage = None;
        }
        window.resets_at = fields.resets_at.or(window.resets_at);
        window.status = fields.status.or(window.status);
        if let Some(remaining) = fields.remaining {
            window.remaining_fraction = Some(remaining);
            window.observed_at = Some(now);
        } else if window.remaining_fraction.is_none() {
            window.observed_at = Some(now);
        }
        window
    }

    /// Retain a valid cumulative estimate from an already serving native conversation.
    fn observe_cost(&mut self, session_id: &str, result: &ResultFrame, now: i64) {
        let Some(cost) = result.total_cost_usd else {
            return;
        };
        if result.session_id.as_deref() != Some(session_id)
            || !cost.is_finite()
            || cost < 0.0
            || (cost == 0.0
                && (result.is_error || result.subtype != "success" || !result.errors.is_empty()))
        {
            return;
        }
        self.cost = Some(SessionUsageAmount {
            amount: cost.to_string(),
            unit: SessionUsageUnit::Usd,
            estimated: true,
            observed_at: Some(now),
        });
    }

    /// Project the latest observation, retaining elapsed reset times for display.
    fn snapshot(
        &self,
        plan: Option<String>,
        selected_model: Option<&str>,
        now: i64,
    ) -> Option<ProviderUsage> {
        if plan.is_none() && self.cost.is_none() && self.windows.is_empty() {
            return None;
        }
        let mut groups = Vec::new();
        for (ids, family) in [
            (&["five_hour", "seven_day", "overage"][..], None),
            (&["seven_day_opus"][..], Some("opus")),
            (&["seven_day_sonnet"][..], Some("sonnet")),
        ] {
            let windows: Vec<_> = ids
                .iter()
                .filter_map(|id| self.windows.get(id).cloned())
                .map(|mut window| {
                    if window.resets_at.is_some_and(|reset| reset <= now) {
                        window.remaining_fraction = None;
                        window.status = None;
                    }
                    window
                })
                .collect();
            if !windows.is_empty() {
                groups.push(UsageGroup {
                    label: None,
                    active: family
                        .zip(selected_model)
                        .is_some_and(|(family, model)| model_matches_family(model, family)),
                    windows,
                });
            }
        }
        Some(ProviderUsage {
            plan,
            session_usage: self.cost.iter().cloned().collect(),
            groups,
            observed_at: self.limits_observed_at,
            ..ProviderUsage::default()
        })
    }
}

/// Match a known model family alias or a family named in a native model id.
pub(crate) fn model_matches_family(model: &str, family: &str) -> bool {
    model == family
        || model
            .strip_prefix("claude-")
            .and_then(|name| name.strip_prefix(family))
            .is_some_and(|suffix| suffix.starts_with('-'))
}

/// Decode the recognized native rate limit states.
fn limit_status(value: Option<&str>) -> Option<UsageStatus> {
    match value? {
        "allowed" => Some(UsageStatus::Available),
        "allowed_warning" => Some(UsageStatus::NearLimit),
        "rejected" => Some(UsageStatus::Exhausted),
        _ => None,
    }
}

/// Decode a provider reset expressed in Unix seconds.
fn unix_reset(value: Option<i64>) -> Option<i64> {
    value.filter(|reset| *reset > 0)
}

/// Get the wall-clock time used to label an observation.
fn unix_now() -> i64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .ok()
        .and_then(|duration| i64::try_from(duration.as_secs()).ok())
        .unwrap_or_default()
}

/// Own the conversation's process and native session id.
pub(crate) struct ClaudeConversation {
    session_id: String,
    launcher: Arc<dyn ClaudeLauncher>,
    state: Arc<ClaudeSessionState>,
    unstarted: UnstartedSessions,
    options: RwLock<ConversationOptions>,
    live: RwLock<LiveProcess>,
}

impl ClaudeConversation {
    /// Read the live process's plan and latest quota and cost observations.
    pub(crate) async fn usage_snapshot(&self) -> Option<ProviderUsage> {
        let selected_model = self.state.selected_model().await;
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

    /// Launch a process for the conversation and initialize it.
    pub(crate) async fn open(
        launcher: Arc<dyn ClaudeLauncher>,
        state: Arc<ClaudeSessionState>,
        session_id: String,
        start: SessionStart,
        options: ConversationOptions,
        unstarted: UnstartedSessions,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Self, ProviderError> {
        let live =
            launch_conversation(&*launcher, &state, &options, start, &unstarted, cleanup).await?;
        state
            .update_catalog(|catalog| {
                if catalog.selected_model.is_none() {
                    catalog.selected_model = options.model.clone().or(Some("default".into()));
                }
            })
            .await;
        Ok(Self {
            session_id,
            launcher,
            state,
            unstarted,
            options: RwLock::new(options),
            live: RwLock::new(live),
        })
    }

    /// Get the durable native session id.
    pub(crate) fn id(&self) -> &str {
        &self.session_id
    }

    /// Record that a turn the CLI started has ended, so the conversation is on disk.
    pub(crate) fn observe_turn(&self) {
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

    /// Setters and interrupts require only successful completion of the control request.
    pub(crate) async fn acknowledge(
        &self,
        operation: ProviderOperation,
        request: OutboundControl,
    ) -> Result<(), ProviderError> {
        self.request::<serde::de::IgnoredAny>(operation, request)
            .await?
            .map(|_| ())
            .map_err(|error| failure(operation, ProviderFailureKind::Protocol).with_source(error))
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
    async fn context_accounting(&self, cancellation: &CancellationToken) -> Option<Accounting> {
        let request = self.request::<Accounting>(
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

    /// Read the conversation's context-window usage, or nothing when the CLI does not answer.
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
                let reply = self.request::<Accounting>(OPERATION, OutboundControl::GetContextUsage {}).await?
                    .map_err(|error| failure(OPERATION, ProviderFailureKind::Protocol).with_source(error))?;
                decode_context_breakdown(reply, &self.workspace().await)
            } => result,
        }
    }

    /// Return the native session's instruction-path base directory.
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
        usage
            .memory_files
            .into_iter()
            .filter_map(|file| file.path)
            .collect()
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
            options.model = model.clone();
            self.state
                .update_catalog(|catalog| {
                    catalog.selected_model = model.clone().or(Some("default".into()));
                })
                .await;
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

    /// Replace the launch-time resources and restart the idle process on the same session.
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
            SessionStart::Resume {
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

    /// Close the idle process and resume the session in a new one.
    pub(crate) async fn restart(
        &self,
        start: SessionStart,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<(), ProviderError> {
        let mut live = self.live.write().await;
        live.transport.retire().await?;
        let options = self.options.read().await.clone();
        *live = launch_conversation(
            &*self.launcher,
            &self.state,
            &options,
            start,
            &self.unstarted,
            cleanup,
        )
        .await?;
        Ok(())
    }

    /// Launch a disposable process that copies this conversation into a new session id.
    pub(crate) async fn fork(
        &self,
        target_id: &str,
        fork_point: Option<String>,
        options: ConversationOptions,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<(), ProviderError> {
        fork_session(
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
        let selected = self.state.selected_model().await;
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

/// Launch a process for a retained conversation, starting the conversation again when the CLI
/// never ran it.
///
/// The resume is attempted first because only the CLI knows whether it wrote the conversation: a
/// prompt it received before it froze or was replaced may or may not have reached disk.
async fn launch_conversation(
    launcher: &dyn ClaudeLauncher,
    state: &Arc<ClaudeSessionState>,
    options: &ConversationOptions,
    start: SessionStart,
    unstarted: &UnstartedSessions,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
) -> Result<LiveProcess, ProviderError> {
    let start = match start {
        SessionStart::Resume {
            session_id,
            resume_at: None,
            drops_turn: None,
        } => SessionStart::Resume {
            resume_at: unstarted.fork_point(&session_id),
            session_id,
            drops_turn: None,
        },
        start => start,
    };
    let restart = match &start {
        SessionStart::Resume {
            session_id,
            resume_at: None,
            ..
        } if unstarted.holds(session_id) => Some(SessionStart::Fresh {
            session_id: session_id.clone(),
        }),
        _ => None,
    };
    match (
        launch(launcher, state, options, start, cleanup).await,
        restart,
    ) {
        (Err(error), Some(restart)) if failed_initialization(&error) => {
            launch(launcher, state, options, restart, cleanup).await
        }
        (launched, _) => launched,
    }
}

/// Report whether a launch ended before the CLI completed its initialize handshake, whether or
/// not the CLI stated why.
fn failed_initialization(error: &ProviderError) -> bool {
    match error {
        ProviderError::Failure { failure, .. } => {
            failure.kind() == ProviderFailureKind::Initialization
        }
        _ => false,
    }
}

/// Launch a process and complete its initialize handshake.
async fn launch(
    launcher: &dyn ClaudeLauncher,
    state: &Arc<ClaudeSessionState>,
    options: &ConversationOptions,
    start: SessionStart,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
) -> Result<LiveProcess, ProviderError> {
    if !cleanup.is_admitting() {
        return Err(failure(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::BindingClosed,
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
        SessionStart::Fresh { session_id } | SessionStart::Resume { session_id, .. } => {
            Some(session_id.clone())
        }
        SessionStart::Fork { target_id, .. } => Some(target_id.clone()),
        SessionStart::Ephemeral | SessionStart::AgentCatalog => None,
    };
    let usage = Arc::new(Mutex::new(ClaudeUsage::default()));
    let frames = Arc::new(ProcessFrames {
        skills: Arc::default(),
        usage: usage.clone(),
        session_id,
        state: state.clone(),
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
                ProviderFailureKind::Initialization,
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
        let cause = initialization_failure(TransportFailure::Closed, frames.startup_refusal());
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
pub(crate) async fn fork_session(
    launcher: &dyn ClaudeLauncher,
    unstarted: &UnstartedSessions,
    source_id: &str,
    target_id: &str,
    fork_point: Option<String>,
    options: ConversationOptions,
    cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
) -> Result<(), ProviderError> {
    let state = Arc::new(ClaudeSessionState::new(Arc::new(
        std::sync::atomic::AtomicBool::new(true),
    )));
    let start = SessionStart::Fork {
        source_id: source_id.to_owned(),
        target_id: target_id.to_owned(),
        resume_at: fork_point.clone(),
    };
    let live = launch(launcher, &state, &options, start, cleanup).await?;
    // A fork is written only when an entry is appended; a note appends one without a model call.
    let note = UserInput::note(
        uuid::Uuid::new_v4().to_string(),
        "[Forge: this conversation was forked from an earlier conversation]",
    );
    let note_id = note.uuid.clone();
    let delivered = state.track_command(&note_id, false).await;
    let result = async {
        let mut delivered = delivered?;
        live.transport
            .send(&note)
            .await
            .map_err(|error| transport_error(ProviderOperation::ThreadFork, error))?;
        wait_command(
            &mut delivered,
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

/// Extract context accounting without making missing categories fatal.
#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct Accounting {
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    total_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    max_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    skills: Option<SkillUsage>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    message_breakdown: Option<MessageUsage>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    categories: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    system_prompt_sections: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    memory_files: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    deferred_builtin_tools: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    system_tools: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    mcp_tools: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    mcp_instructions: Vec<ContextRow>,
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    agents: Vec<ContextRow>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct SkillUsage {
    #[serde(default, deserialize_with = "super::wire::optional_rows")]
    skill_frontmatter: Vec<ContextRow>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct MessageUsage {
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    user_message_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    assistant_message_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    tool_call_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    tool_result_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    attachment_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    redirected_context_tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    unattributed_tokens: Option<u64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct ContextRow {
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    name: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    id: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    kind: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    path: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    server_name: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    agent_type: Option<String>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    tokens: Option<u64>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    is_deferred: Option<bool>,
    #[serde(default, deserialize_with = "super::wire::optional_field")]
    is_loaded: Option<bool>,
}

enum ContextLabel {
    Name,
    Path,
    Server,
    Agent,
}

fn context_window(reply: &Accounting) -> Option<ContextUsage> {
    ContextUsage::reported(reply.total_tokens?, reply.max_tokens?)
}

fn decode_context_breakdown(
    reply: Accounting,
    workspace: &str,
) -> Result<forge_provider_api::context::ContextBreakdown, ProviderError> {
    let usage = context_window(&reply)
        .ok_or_else(|| failure(ProviderOperation::Inspect, ProviderFailureKind::Protocol))?;
    let categories = reply
        .categories
        .iter()
        .filter_map(|row| {
            let label = row.name.as_deref()?;
            let key = row.id.as_deref().unwrap_or(label);
            let section = match key {
                "messages" | "Messages" => ContextSection::Conversation,
                "system_prompt" | "System prompt" => ContextSection::SystemPrompt,
                "memory_files" | "Memory files" => ContextSection::CustomInstructions,
                "system_tools"
                | "system_tools_deferred"
                | "System tools"
                | "Deferred system tools"
                | "System tools (deferred)" => ContextSection::SystemTools,
                "mcp_tools"
                | "mcp_tools_deferred"
                | "MCP tools"
                | "Deferred MCP tools"
                | "MCP tools (deferred)" => ContextSection::McpTools,
                "mcp_instructions" | "MCP instructions" => ContextSection::System,
                "skills" | "Skills" => ContextSection::Skills,
                _ => ContextSection::Other,
            };
            let kind = match row.kind.as_deref() {
                Some("deferred") => ContextCategoryKind::Deferred,
                Some("buffer") => ContextCategoryKind::Reserved,
                Some("free") => ContextCategoryKind::Free,
                Some("used") => ContextCategoryKind::Used,
                _ if row.is_deferred == Some(true)
                    || key.ends_with("_deferred")
                    || key.ends_with(" (deferred)")
                    || key.starts_with("Deferred ") =>
                {
                    ContextCategoryKind::Deferred
                }
                _ => match key {
                    "autocompact_buffer" | "compact_buffer" | "Autocompact buffer"
                    | "Compact buffer" => ContextCategoryKind::Reserved,
                    "free_space" | "Free space" => ContextCategoryKind::Free,
                    "custom_agents" | "Custom agents" => ContextCategoryKind::Used,
                    _ if section != ContextSection::Other => ContextCategoryKind::Used,
                    _ => ContextCategoryKind::Unknown,
                },
            };
            Some(ContextCategory {
                section,
                label: label.to_owned(),
                kind,
                tokens: row.tokens?,
                entries: claude_category_entries(key, kind, &reply, workspace),
            })
        })
        .collect();
    Ok(ContextBreakdown { usage, categories })
}

fn claude_category_entries(
    key: &str,
    kind: ContextCategoryKind,
    reply: &Accounting,
    workspace: &str,
) -> Vec<ContextEntry> {
    use ContextPresence::{Attributed, Deferred, ListingIncluded, Loaded};
    use ContextSource::{Instruction, Other, Skill};

    let (rows, label_key, source, presence) = match key {
        "system_prompt" | "System prompt" => (
            &reply.system_prompt_sections,
            ContextLabel::Name,
            Other,
            Attributed,
        ),
        "memory_files" | "Memory files" => {
            (&reply.memory_files, ContextLabel::Path, Instruction, Loaded)
        }
        "system_tools_deferred" | "Deferred system tools" | "System tools (deferred)" => (
            &reply.deferred_builtin_tools,
            ContextLabel::Name,
            Other,
            Deferred,
        ),
        "system_tools" | "System tools" => (&reply.system_tools, ContextLabel::Name, Other, Loaded),
        "mcp_tools"
        | "mcp_tools_deferred"
        | "MCP tools"
        | "Deferred MCP tools"
        | "MCP tools (deferred)" => {
            return claude_mcp_tool_entries(
                &reply.mcp_tools,
                kind == ContextCategoryKind::Deferred,
            );
        }
        "mcp_instructions" | "MCP instructions" => (
            &reply.mcp_instructions,
            ContextLabel::Server,
            Other,
            Attributed,
        ),
        "custom_agents" | "Custom agents" => {
            (&reply.agents, ContextLabel::Agent, Other, Attributed)
        }
        "skills" | "Skills" => (
            match &reply.skills {
                Some(skills) => &skills.skill_frontmatter,
                None => return Vec::new(),
            },
            ContextLabel::Name,
            Skill,
            ListingIncluded,
        ),
        "messages" | "Messages" => {
            return reply
                .message_breakdown
                .as_ref()
                .map(claude_message_entries)
                .unwrap_or_default();
        }
        _ => return Vec::new(),
    };
    rows.iter()
        .filter_map(|row| {
            let name = match label_key {
                ContextLabel::Name => row.name.as_deref(),
                ContextLabel::Path => row.path.as_deref(),
                ContextLabel::Server => row.server_name.as_deref(),
                ContextLabel::Agent => row.agent_type.as_deref(),
            }?;
            let path = row.path.as_deref().map(|path| {
                Path::new(workspace)
                    .join(path)
                    .to_string_lossy()
                    .into_owned()
            });
            let label = if source == Instruction {
                Path::new(name)
                    .file_name()
                    .and_then(|name| name.to_str())
                    .unwrap_or(name)
            } else {
                name
            };
            let presence = if presence == Deferred && row.is_loaded == Some(true) {
                Loaded
            } else {
                presence
            };
            let source = if matches!(label_key, ContextLabel::Server) {
                ContextSource::McpServer {
                    name: name.to_owned(),
                }
            } else {
                source.clone()
            };
            Some(ContextEntry {
                source,
                label: label.to_owned(),
                path,
                tokens: row.tokens,
                presence,
                entries: Vec::new(),
            })
        })
        .collect()
}

fn claude_mcp_tool_entries(tools: &[ContextRow], deferred: bool) -> Vec<ContextEntry> {
    let mut servers: BTreeMap<&str, Vec<ContextEntry>> = BTreeMap::new();
    for tool in tools {
        let (Some(server), Some(name)) = (tool.server_name.as_deref(), tool.name.as_deref()) else {
            continue;
        };
        let presence = match tool.is_loaded {
            Some(true) => ContextPresence::Loaded,
            Some(false) => ContextPresence::Deferred,
            None => ContextPresence::Unknown,
        };
        if deferred != (presence == ContextPresence::Deferred) {
            continue;
        }
        let name = name
            .strip_prefix("mcp__")
            .and_then(|name| name.strip_prefix(server))
            .and_then(|name| name.strip_prefix("__"))
            .unwrap_or(name);
        servers.entry(server).or_default().push(ContextEntry {
            source: ContextSource::McpTool {
                server: server.to_owned(),
                name: name.to_owned(),
            },
            label: name.to_owned(),
            path: None,
            tokens: tool.tokens,
            presence,
            entries: Vec::new(),
        });
    }
    servers
        .into_iter()
        .map(|(server, entries)| {
            let tokens = entries.iter().try_fold(0u64, |total, entry| {
                if entry.presence == ContextPresence::Unknown {
                    return None;
                }
                total.checked_add(entry.tokens?)
            });
            ContextEntry {
                source: ContextSource::McpServer {
                    name: server.to_owned(),
                },
                label: server.to_owned(),
                path: None,
                tokens,
                presence: if deferred {
                    ContextPresence::Deferred
                } else if tokens.is_some() {
                    ContextPresence::Attributed
                } else {
                    ContextPresence::Unknown
                },
                entries,
            }
        })
        .collect()
}

fn claude_message_entries(breakdown: &MessageUsage) -> Vec<ContextEntry> {
    [
        (breakdown.user_message_tokens, "User messages"),
        (breakdown.assistant_message_tokens, "Assistant messages"),
        (breakdown.tool_call_tokens, "Tool calls"),
        (breakdown.tool_result_tokens, "Tool results"),
        (breakdown.attachment_tokens, "Attachments"),
        (breakdown.redirected_context_tokens, "Redirected context"),
        (breakdown.unattributed_tokens, "Unattributed"),
    ]
    .into_iter()
    .filter_map(|(key, label)| {
        Some(ContextEntry {
            source: ContextSource::Other,
            label: label.to_owned(),
            path: None,
            tokens: Some(key?),
            presence: ContextPresence::Attributed,
            entries: Vec::new(),
        })
    })
    .collect()
}

/// Wait until the CLI reports that a command reached a delivery state.
pub(crate) async fn wait_command(
    observer: &mut tokio::sync::watch::Receiver<super::wire::stdout::CommandState>,
    reached: impl Fn(super::wire::stdout::CommandState) -> bool,
    operation: ProviderOperation,
) -> Result<super::wire::stdout::CommandState, ProviderError> {
    observer
        .wait_for(|state| reached(*state))
        .await
        .map(|state| *state)
        .map_err(|error| failure(operation, ProviderFailureKind::Transport).with_source(error))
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
            TransportFailure::Rejected { .. } => failure(operation, ProviderFailureKind::Rejected),
            error => transport_error(operation, error),
        })?
        .map_err(|_| failure(operation, ProviderFailureKind::Protocol))?;
    // A configured server can still be connecting or report an error in the MCP inventory.
    let missing_addition = desired
        .iter()
        .any(|(name, server)| previous.get(name) != Some(server) && !response.added.contains(name));
    let missing_removal = previous
        .keys()
        .any(|name| !desired.contains_key(name) && !response.removed.contains(name));
    if missing_addition || missing_removal {
        return Err(failure(operation, ProviderFailureKind::Protocol));
    }
    Ok(())
}

fn initialize(options: &ConversationOptions, start: &SessionStart) -> Initialize {
    let isolated = matches!(start, SessionStart::Ephemeral | SessionStart::AgentCatalog);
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
    start: SessionStart,
) -> Result<InitializeResponse, ProviderError> {
    let state = Arc::new(ClaudeSessionState::new(Arc::new(
        std::sync::atomic::AtomicBool::new(true),
    )));
    let options = ConversationOptions {
        process_owner: None,
        workspace: workspace.to_owned(),
        system_instructions: String::new(),
        mcp_servers: BTreeMap::new(),
        resources: Default::default(),
        model: None,
        effort: None,
        planning: false,
    };
    let live = launch(launcher, &state, &options, start, cleanup).await?;
    live.transport.shutdown().await?;
    Ok(live.initialized)
}

/// Normalize a transport failure at its requesting operation.
pub(crate) fn transport_error(
    operation: ProviderOperation,
    error: TransportFailure,
) -> ProviderError {
    let (kind, disposition, message) = match &error {
        TransportFailure::Encode(_) => (
            ProviderFailureKind::Protocol,
            FailureDisposition::Unchanged,
            None,
        ),
        TransportFailure::Rejected { code, message, .. } => (
            match code.as_deref() {
                Some("not_found") => ProviderFailureKind::SessionMissing,
                Some("restricted_by_org") => ProviderFailureKind::Policy,
                _ => ProviderFailureKind::Rejected,
            },
            FailureDisposition::Unchanged,
            Some(message.clone()),
        ),
        TransportFailure::Decode(_) => (
            ProviderFailureKind::Protocol,
            FailureDisposition::Uncertain,
            None,
        ),
        TransportFailure::Closed
        | TransportFailure::Write(_)
        | TransportFailure::Read(_)
        | TransportFailure::Waiter(_) => (
            ProviderFailureKind::Transport,
            FailureDisposition::Uncertain,
            None,
        ),
    };
    ProviderError::from_failure(
        ProviderFailure::new(operation, kind).at_phase(ProviderPhase::Observation, disposition),
        message,
    )
    .with_source(error)
}

/// Prefer the CLI's startup result over a rejection of the initialize control.
fn initialization_failure(error: TransportFailure, refusal: Option<String>) -> ProviderError {
    let (kind, message) = match &error {
        TransportFailure::Rejected { message, .. } => {
            (ProviderFailureKind::Initialization, Some(message.clone()))
        }
        TransportFailure::Closed
        | TransportFailure::Write(_)
        | TransportFailure::Read(_)
        | TransportFailure::Waiter(_) => (ProviderFailureKind::Initialization, None),
        TransportFailure::Decode(_) | TransportFailure::Encode(_) => {
            (ProviderFailureKind::Protocol, None)
        }
    };
    let cause = ProviderError::from_failure(
        ProviderFailure::new(ProviderOperation::ThreadOpen, kind)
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
        let rejection = TransportFailure::Rejected {
            subtype: "set_model",
            code: Some("restricted_by_org".into()),
            message: "policy Ω".into(),
        };
        let startup = initialization_failure(
            TransportFailure::Rejected {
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
        assert_eq!(failure.kind(), ProviderFailureKind::Policy);
        assert_eq!(failure.disposition(), FailureDisposition::Unchanged);
        let decode = transport_error(
            ProviderOperation::ThreadConfigure,
            TransportFailure::Decode(std::sync::Arc::new(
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

/// Encode Harness input text and image attachments as user content blocks.
pub(crate) fn input_blocks(
    texts: Vec<String>,
    attachments: &[forge_provider_api::input::FileAttachment],
) -> Vec<InputBlock> {
    use base64::Engine;
    let mut blocks = Vec::new();
    for attachment in attachments {
        blocks.push(InputBlock::Text {
            text: attachment.context.clone(),
        });
        if let Some(contents) = attachment.image_bytes() {
            blocks.push(InputBlock::Image {
                source: super::wire::content::ImageSource {
                    kind: "base64",
                    media_type: attachment.media_type.clone(),
                    data: base64::engine::general_purpose::STANDARD.encode(contents),
                },
            });
        }
    }
    blocks.extend(
        texts
            .into_iter()
            .filter(|text| !text.is_empty())
            .map(|text| InputBlock::Text { text }),
    );
    blocks
}

#[cfg(test)]
mod quota_tests {
    use super::*;

    fn window(resets_at: i64, utilization: f64) -> Window {
        Window {
            resets_at: Some(resets_at),
            utilization: Some(utilization),
            status: None,
        }
    }

    fn rolling_windows() -> ClaudeUsage {
        let mut usage = ClaudeUsage::default();
        usage.observe_limits(
            &RateLimit {
                overage_status: Some("rejected".into()),
                is_using_overage: Some(false),
                ..RateLimit::default()
            },
            10,
        );
        usage.observe_limits(
            &RateLimit {
                rate_limit_type: Some("five_hour".into()),
                subject: Window {
                    status: Some("allowed".into()),
                    resets_at: Some(100),
                    utilization: None,
                },
                unified_windows: [
                    ("five_hour".into(), window(100, 0.25)),
                    ("seven_day".into(), window(200, 0.5)),
                    ("seven_day_opus".into(), window(200, 0.75)),
                    (
                        "seven_day_sonnet".into(),
                        Window {
                            utilization: Some(-1.0),
                            ..Window::default()
                        },
                    ),
                ]
                .into(),
                ..RateLimit::default()
            },
            20,
        );
        usage
    }

    #[test]
    fn usage_merges_claude_partial_observations_by_window() {
        let mut usage = rolling_windows();
        usage.observe_limits(
            &RateLimit {
                rate_limit_type: Some("five_hour".into()),
                subject: Window {
                    status: Some("allowed_warning".into()),
                    resets_at: Some(100),
                    utilization: None,
                },
                ..RateLimit::default()
            },
            30,
        );
        let reading = usage.snapshot(None, Some("claude-opus-4-6"), 30).unwrap();
        let short = &reading.groups[0].windows[0];
        let weekly = &reading.groups[0].windows[1];
        assert_eq!(short.remaining_fraction, Some(0.75));
        assert_eq!(short.status, Some(UsageStatus::NearLimit));
        assert_eq!(short.observed_at, Some(20));
        assert_eq!(weekly.remaining_fraction, Some(0.5));
        assert_eq!(weekly.observed_at, Some(20));
        assert_eq!(reading.observed_at, Some(30));
        assert_eq!(reading.groups.len(), 2);
        assert!(reading.groups[1].active);
        let overage = reading.groups[0].windows[2]
            .additional_usage
            .as_ref()
            .unwrap();
        assert_eq!(overage.allowed, Some(false));
        assert_eq!(overage.in_use, Some(false));
    }

    #[test]
    fn reset_invalidates_only_the_elapsed_window() {
        let mut usage = rolling_windows();
        let elapsed = usage.snapshot(None, None, 100).unwrap();
        assert_eq!(elapsed.groups[0].windows[0].remaining_fraction, None);
        assert_eq!(elapsed.groups[0].windows[0].resets_at, Some(100));
        assert_eq!(elapsed.groups[0].windows[1].remaining_fraction, Some(0.5));
        usage.observe_limits(
            &RateLimit {
                rate_limit_type: Some("five_hour".into()),
                subject: Window {
                    resets_at: Some(170),
                    ..Window::default()
                },
                ..RateLimit::default()
            },
            110,
        );
        let refreshed = usage.snapshot(None, None, 110).unwrap();
        assert_eq!(refreshed.groups[0].windows[0].remaining_fraction, None);
        assert_eq!(refreshed.groups[0].windows[0].resets_at, Some(170));
    }

    #[test]
    fn usage_keeps_latest_claude_cost_without_summing_results() {
        let mut usage = ClaudeUsage::default();
        for (session, total_cost_usd, is_error, now) in [
            ("active", Some(0.12), false, 10),
            ("active", Some(0.13), false, 20),
            ("other", Some(14.0), false, 30),
            ("active", Some(0.0), true, 40),
            ("active", None, false, 50),
        ] {
            let result = ResultFrame {
                total_cost_usd,
                subtype: if is_error {
                    "error_during_execution"
                } else {
                    "success"
                }
                .into(),
                is_error,
                session_id: Some(session.into()),
                uuid: "fixture".into(),
                errors: Vec::new(),
                result: None,
                stop_reason: None,
                terminal_reason: None,
                num_turns: None,
                duration_ms: None,
                usage: None,
                local_command: None,
                api_error_status: None,
                origin: None,
            };
            usage.observe_cost("active", &result, now);
        }
        let amounts = usage.snapshot(None, None, 60).unwrap().session_usage;
        assert_eq!(
            amounts,
            [SessionUsageAmount {
                amount: "0.13".to_owned(),
                unit: SessionUsageUnit::Usd,
                estimated: true,
                observed_at: Some(20)
            }]
        );
    }
}
