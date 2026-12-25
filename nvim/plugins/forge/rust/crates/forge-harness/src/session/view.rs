//! Read session state and transcript entries for the editor.

use super::*;
use std::borrow::Cow;
use std::collections::{BTreeSet, HashSet};

use crate::session::input::InputReadiness;

use super::timeline::exchange_status::ExchangeStatus;
use super::timeline::snapshot::{TimelineExchanges, compaction_root};

/// Select the facts needed for a session or timeline snapshot.
#[derive(Clone, Copy)]
pub(super) enum SnapshotSource<'exchange> {
    Timeline,
    AttachedTimeline(&'exchange [String]),
    Opening(&'exchange Exchange),
    Live,
    ClientState,
}

impl SnapshotSource<'_> {
    fn uses_opening_settings(self) -> bool {
        matches!(self, Self::Opening(_) | Self::Live)
    }
}

/// Timeline entries and status captured for one reconciliation.
pub(super) struct TimelineSnapshot {
    pub(super) entries: Vec<TimelineEntry>,
    pub(super) status: super::timeline::StatusState,
    pub(super) retired_notices: Option<Arc<BTreeSet<i64>>>,
}

struct SnapshotContents {
    runtime: Arc<crate::history::session_cache::RuntimeSnapshot>,
    questions: Arc<questions::QuestionSnapshot>,
    plan_list: Vec<PlanRecord>,
    entries: Vec<TimelineEntry>,
    retired_notices: Option<Arc<BTreeSet<i64>>>,
    status: phase::SessionPhase,
    check_status: Option<checks::CheckStatus>,
    check_revision: u64,
    children: Vec<Arc<agents::Agent>>,
    approvals: Vec<provider::ApprovalRequestPresentation>,
}

/// Build current session and timeline views without locking the session update loop.
pub(crate) struct SessionView {
    pub(crate) timeline: Arc<std::sync::Mutex<SessionTimeline>>,
    pub(crate) input: Arc<crate::session::input::SessionInputQueue>,
    pub(crate) activity: RwLock<crate::session::ActivitySnapshot>,
    pub(crate) questions: Arc<crate::session::questions::SessionQuestions>,
    pub(crate) session_cache: Arc<crate::history::session_cache::SessionCache>,
    pub(super) lsp: Arc<crate::session::tools::lsp::LspService>,
    pub(crate) status_thoughts: AtomicBool,
    /// An accepted manual compaction waiting for the current work to finish.
    pub(crate) compaction_waiting: AtomicBool,
    pub(crate) check_editing: Arc<AtomicBool>,
    pub(crate) subagent_tools: AtomicBool,
    pub(crate) data_root: PathBuf,
    pub(super) runtime_epoch: String,
    pub(super) snapshot_revision: AtomicU64,
    pub(super) metadata: RwLock<SessionMetadata>,
    pub(super) opening_state: RwLock<Option<Arc<OpeningState>>>,
    pub(super) reserved_session: RwLock<Option<SessionInfo>>,
    pub(crate) plan_file: Arc<PlanFileStore>,
    pub(crate) approvals: Arc<Approvals>,
    pub(crate) check_runner: Arc<crate::session::checks::CheckSupervisor>,
}

impl SessionView {
    pub(super) fn creation_committed(&self) -> Result<()> {
        self.reserved_session
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("reserved session lock poisoned"))?
            .take();
        Ok(())
    }

    /// Read the session's most recent context measurement.
    pub(crate) fn context_usage(&self) -> Result<Option<crate::session::ContextUsage>> {
        let metadata = self
            .metadata
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?;
        Ok(metadata.context_usage.clone())
    }

    /// Publish context without acquiring the storage writer or rebuilding the timeline.
    pub(super) fn record_context_usage(
        &self,
        session_id: &str,
        usage: Option<&crate::session::ContextUsage>,
    ) -> Result<()> {
        if self.session_id() != session_id {
            return Ok(());
        }
        let mut metadata = self
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?;
        metadata.context_usage = usage.cloned();
        Ok(())
    }

    /// Publish the current standalone root compaction clock to live status readers.
    pub(super) fn record_compaction_start(
        &self,
        session_id: &str,
        started_at_ms: Option<i64>,
    ) -> Result<()> {
        if self.session_id() != session_id {
            return Ok(());
        }
        let mut metadata = self
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?;
        metadata.compaction_started_at_ms = started_at_ms;
        Ok(())
    }

    /// Read negotiated native steering support without querying or configuring a provider.
    ///
    /// Steering is a provider fact; Harness admits steering of an active task of any kind
    /// whenever the provider reports native steering.
    pub(crate) fn native_steer_supported(&self) -> Result<bool> {
        let metadata = self
            .metadata
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?;
        Ok(metadata.capability.native_steer)
    }

    pub(crate) fn input_readiness(&self) -> Result<InputReadiness> {
        let has_elicitation = self.session_cache.has_elicitation()?;
        let mut has_approval = false;
        for id in self.approvals.pending_exchange_ids()? {
            has_approval |= self.session_cache.owns_exchange(&id)?;
        }
        Ok(InputReadiness {
            has_elicitation,
            has_approval,
            checks_running: self.check_runner.active()?.is_some(),
        })
    }

    /// Keep the status row open between a settled turn and its successor.
    ///
    /// An idle event here would close the status split and reveal the prior exchange.
    /// The next turn publishes its own clock, including any time the exchange already ran.
    /// A session that cannot run another turn must be allowed to become idle.
    pub(crate) fn hand_off_phase(
        &self,
        task: Option<&crate::task::Task>,
        status: crate::session::phase::SessionPhase,
    ) -> Result<crate::session::phase::SessionPhase> {
        use crate::session::phase::{SessionPhase, WorkflowActivity};
        let hand_off = || SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: None,
            activity: WorkflowActivity::HandingOff,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        // A reviewer's recorded execution decision is the hand-off to implementation.
        if matches!(status, SessionPhase::AwaitingPlanReview { .. })
            && let Some(task) = task
            && crate::session::tasks::command::SessionCommand::recorded_acceptance(task).is_some()
        {
            return Ok(hand_off());
        }
        if status != SessionPhase::Idle {
            return Ok(status);
        }
        let unavailable = self
            .activity
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .phase
            == crate::session::ActivityPhase::Unavailable;
        if unavailable {
            return Ok(status);
        }
        if self.compaction_waiting.load(Ordering::Acquire) {
            return Ok(hand_off());
        }
        let input = self.input.snapshot()?;
        if input.messages.is_empty() && task.is_none() {
            return Ok(status);
        }
        // The input queue reports readiness errors. No turn has started, so keep the idle status.
        let Ok(gates) = self.input_readiness() else {
            return Ok(status);
        };
        let task_successor = crate::session::input::task_successor_pending(
            task,
            &input,
            &self.questions,
            gates,
            |turn| self.session_cache.task_source_complete(turn),
        )?;
        if task_successor
            || crate::session::input::successor_turn_pending(input, &self.questions, gates)?
        {
            return Ok(hand_off());
        }
        Ok(status)
    }
    pub(crate) fn session_id(&self) -> &str {
        self.session_cache.session_id()
    }
    /// Toggle the session's persisted tui-test setting.
    pub(crate) fn toggle_tui_test(&self) -> Result<bool> {
        let session = crate::history::ReadStore::current(&self.data_root)?
            .load_session(self.session_id())?
            .context("session is missing")?;
        let mut settings = crate::settings::SettingsStore::open(&self.data_root)?;
        let enabled = !settings
            .get(&session.workspace, &session.id, &session.provider)?
            .desired
            .tui_test
            .unwrap_or(false);
        settings.patch(
            crate::settings::SettingTarget {
                scope: crate::settings::SettingScope::Session,
                workspace: &session.workspace,
                session: &session.id,
            },
            &crate::settings::PortableSettings {
                tui_test: Some(enabled),
                ..Default::default()
            },
        )?;
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        let mut state = self
            .opening_state
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("opening state lock poisoned"))?;
        if let Some(state) = state.as_mut() {
            let state = Arc::make_mut(state);
            state.revision = revision;
            state.settings.tui_test = Some(enabled);
        }
        Ok(enabled)
    }

    /// Read saved state with the latest cached session metadata.
    pub(crate) fn snapshot(&self) -> Result<LiveSessionSnapshot> {
        self.read_snapshot(SnapshotSource::Timeline)
    }

    /// Read client state while the execution session state may be busy.
    pub(crate) fn client_snapshot(&self) -> Result<LiveSessionSnapshot> {
        self.read_snapshot(SnapshotSource::ClientState)
    }

    pub(crate) fn runtime_epoch(&self) -> &str {
        &self.runtime_epoch
    }

    /// Refresh the local exchanges already attached to the live timeline.
    pub(super) fn reconcile(
        &self,
        store: &HistoryStore,
        session: &SessionInfo,
        metadata: SessionMetadata,
        retained: &[String],
    ) -> Result<TimelineSnapshot> {
        let status_thoughts = self.status_thoughts.load(Ordering::Relaxed);
        let (settings, ask_model) = self.snapshot_settings(session, None)?;
        let contents = self.snapshot_contents(
            store,
            &session.id,
            &metadata,
            SnapshotSource::AttachedTimeline(retained),
        )?;
        let artifacts = contents.plan_list.iter().filter_map(PlanRecord::artifact_summary).collect();
        self.cache_opening_settings(metadata.revision, || OpeningState {
            revision: metadata.revision,
            settings: settings.into_owned(),
            ask_model,
            artifacts,
        })?;
        self.cache_metadata(metadata)?;
        Ok(TimelineSnapshot {
            entries: contents.entries,
            status: super::timeline::StatusState {
                id: format!("{}:status", session.id),
                status: contents.status,
                status_thoughts,
                agents: super::timeline::running_agents(
                    contents.children.iter().map(Arc::as_ref),
                    status_thoughts,
                ),
                checks: contents.check_status,
            },
            retired_notices: contents.retired_notices,
        })
    }

    /// Read the unfinished exchange ID and state from the live timeline.
    pub(crate) fn live_thread_exchange(
        &self,
    ) -> Result<Option<(String, crate::session::ExchangeState)>> {
        let timeline = SessionTimeline::lock(&self.timeline)?;
        Ok(timeline
            .unfinished_exchange()
            .map(|exchange| (exchange.id.clone(), exchange.state())))
    }

    /// Read inline status directly from the live timeline.
    pub(crate) fn inline_thread_status(
        &self,
        width: &forge_buffer::width::WidthProfile,
    ) -> Result<Option<crate::protocol::thread::InlineThreadStatus>> {
        SessionTimeline::lock(&self.timeline)?
            .inline_thread_status(width)
    }

    /// Read the last exchange ID used to capture rollback authority.
    pub(crate) fn latest_rollback_exchange_id(&self) -> Result<String> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        store.read_snapshot(|| {
            store.load_session(self.session_id())?.context("session context does not exist")?;
            store.latest_exchange_id(self.session_id())?.context("exchange history is empty")
        })
    }

    /// Borrow the files and identifiers used by plan operations.
    pub(crate) fn plans(&self) -> super::plan_review::SessionPlans<'_> {
        super::plan_review::SessionPlans::new(self.session_id(), &self.data_root, &self.plan_file)
    }

    /// Read the approval choices that are currently supported by the provider.
    pub(crate) fn execution_approval_modes(&self) -> Result<Vec<ApprovalMode>> {
        let metadata = self
            .metadata
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?;
        Ok(metadata.capability.approval_mode_list.clone())
    }

    fn read_snapshot(&self, source: SnapshotSource<'_>) -> Result<LiveSessionSnapshot> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        let reserved = self
            .reserved_session
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("reserved session lock poisoned"))?
            .clone();
        if let Some(session) = reserved {
            let metadata = self
                .metadata
                .read()
                .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?
                .clone();
            return self.build_snapshot(&store, session, &metadata, revision, SnapshotSource::Live);
        }
        store.read_snapshot(|| {
            let mut session = store
                .load_session(self.session_id())?
                .context("session is missing")?;
            let metadata = self
                .metadata
                .read()
                .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?
                .clone();
            session.context_usage = metadata.context_usage.clone();
            self.build_snapshot(&store, session, &metadata, revision, source)
        })
    }

    /// Keep the newest snapshot's metadata when readers finish out of order.
    pub(super) fn cache_metadata(&self, metadata: SessionMetadata) -> Result<()> {
        let mut current = self
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("session metadata lock poisoned"))?;
        if metadata.revision >= current.revision {
            *current = metadata;
        }
        Ok(())
    }

    /// Build the editor response for the selected source at the requested revision.
    pub(super) fn build_snapshot(
        &self,
        store: &HistoryStore,
        mut session: SessionInfo,
        metadata: &SessionMetadata,
        revision: u64,
        source: SnapshotSource<'_>,
    ) -> Result<LiveSessionSnapshot> {
        let opening_state = self.opening_settings(source)?;
        let status_thoughts = self.status_thoughts.load(Ordering::Relaxed);
        let (settings, ask_model) = self.snapshot_settings(&session, opening_state.as_deref())?;
        session.approval_timeout = self.approvals.approval_timeout(&session.id)?;
        let SnapshotContents {
            runtime,
            questions,
            plan_list,
            entries,
            retired_notices: _,
            status,
            check_status,
            check_revision,
            children,
            approvals,
        } = self.snapshot_contents(store, &session.id, metadata, source)?;
        session.active_task.clone_from(&runtime.active_task);
        let active_plan = runtime.active_plan().cloned();
        drop(runtime);
        let active_elicitation = self.snapshot_elicitation(&session, active_plan.as_ref());
        let artifact = self.snapshot_artifacts(opening_state.as_deref(), &plan_list)?;
        if opening_state.is_none() {
            self.cache_opening_settings(revision, || OpeningState {
                revision,
                settings: settings.as_ref().clone(),
                ask_model: ask_model.clone(),
                artifacts: artifact.clone(),
            })?;
        }
        let active_check_run = check_status
            .as_ref()
            .and_then(crate::session::checks::CheckStatus::first_running)
            .map(|run| run.run_id.clone());
        let permission_state = metadata.permission_state(
            &session,
            &settings,
            self.subagent_tools.load(Ordering::Relaxed),
            self.lsp.enabled(&session.id),
        );
        Ok(LiveSessionSnapshot {
            activity: self
                .activity
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone(),
            questions,
            ask_model,
            access_preference: crate::session::AccessPolicy {
                sandbox: settings.sandbox_override.unwrap_or(session.access.sandbox),
                ..session.access.clone()
            },
            sandbox_override: settings.sandbox_override,
            access_abbreviation: session.access.abbreviation().into(),
            permission_state,
            status_thoughts,
            show_token_usage: settings.show_token_usage,
            show_context_growth: settings.show_context_growth,
            show_transcript_guides: settings.show_transcript_guides.unwrap_or(true),
            show_exchange_timestamps: settings.show_exchange_timestamps.unwrap_or(true),
            show_sticky_prompt: settings.show_sticky_prompt.unwrap_or(true),
            auto_scroll_timeline: settings.auto_scroll_timeline.unwrap_or(true),
            check_editing: self.check_editing.load(Ordering::Acquire),
            tui_test: settings.tui_test.unwrap_or(false),
            runtime_epoch: self.runtime_epoch.clone(),
            snapshot_revision: revision,
            checks_running: active_check_run.is_some(),
            check_timing: settings.check_timing.unwrap_or_default(),
            automatic_checks: settings.automatic_checks_enabled(),
            checks_deferred: false,
            active_check_run,
            capability: metadata.capability.clone(),
            no_checkpoint: metadata.no_checkpoint,
            // A restore still running owns its incomplete journal; only a stopped one needs recovery.
            restore_recovery: crate::session::checkpoints::RestoreJournal::interrupted(
                &store.objects,
                &session.id,
            )?
            .map(|progress| InterruptedRestore {
                applied: progress.applied,
                files: progress.files,
            }),
            active_plan,
            active_elicitation,
            artifact,
            timeline: entries,
            check_status,
            status,
            timeline_revision: check_revision,
            prompt_recall: true,
            agent: AgentSnapshot {
                children: children.iter().map(|agent| agent.destination()).collect(),
                revision,
                runtime_epoch: self.runtime_epoch.clone(),
            },
            approval: approvals,
            children,
            session,
        })
    }

    fn snapshot_contents(
        &self,
        store: &HistoryStore,
        session_id: &str,
        metadata: &SessionMetadata,
        source: SnapshotSource<'_>,
    ) -> Result<SnapshotContents> {
        // A replacement session can pause a saved task before its next durable change.
        let runtime = self.session_cache.runtime()?;
        let task = runtime.active_task.as_ref();
        let active_plan = runtime.active_plan();
        let questions = self.questions.snapshot();

        let retained = match source {
            SnapshotSource::Timeline => Some(&[][..]),
            SnapshotSource::AttachedTimeline(retained) => Some(retained),
            _ => None,
        };
        let checks = self.check_runner.snapshot(retained.is_some())?;
        let timeline = retained
            .map(|ids| TimelineExchanges::read(store, session_id, ids, &self.timeline, &questions))
            .transpose()?;
        let exchanges = timeline.as_ref().map_or(&[][..], TimelineExchanges::exchanges);
        let client_state = matches!(source, SnapshotSource::ClientState);
        let client_root = if client_state {
            compaction_root(store, session_id)?
        } else {
            None
        };
        let opening = source.uses_opening_settings();
        let plan_list = if opening { Vec::new() } else { store.list_plan(session_id)? };
        let opening_exchange = match source {
            SnapshotSource::Opening(exchange) => Some(exchange),
            _ => None,
        };
        let (exchange_status, client_exchange_id) = ExchangeStatus::read(
            &self.timeline, store, active_plan, exchanges, client_root.as_deref(), opening_exchange,
            matches!(source, SnapshotSource::Live),
        )?;
        let phase = exchange_status.phase(
            &self.check_runner,
            task,
            metadata.compaction_started_at_ms,
            active_plan,
            &questions,
        )?;
        let status = self.hand_off_phase(task, phase)?.blocked_by(task);
        let exchange_ids = exchanges
            .iter()
            .map(|exchange| exchange.id.as_str())
            .chain(client_exchange_id);
        let (task_notices, approvals) = if matches!(source, SnapshotSource::AttachedTimeline(_)) {
            (Some(self.session_cache.task_notices(exchange_ids)?), Vec::new())
        } else {
            let approvals = self.snapshot_approvals(store, session_id, &exchange_ids.collect(), opening)?;
            (None, approvals)
        };
        let children = self.snapshot_children(timeline.is_some() || client_state)?;
        let (entries, retired_notices) = if let Some(timeline) = timeline {
            timeline.into_entries(
                &self.plan_file, &plan_list, checks.history, task_notices, &children,
            )?
        } else {
            (Vec::new(), None)
        };
        Ok(SnapshotContents {
            runtime,
            questions,
            plan_list,
            entries,
            retired_notices,
            status,
            check_status: checks.status,
            check_revision: checks.revision,
            children,
            approvals,
        })
    }

    fn opening_settings(&self, source: SnapshotSource<'_>) -> Result<Option<Arc<OpeningState>>> {
        if !source.uses_opening_settings() {
            return Ok(None);
        }
        let cached = self
            .opening_state
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("opening state lock poisoned"))?;
        Ok(Some(
            cached.clone().context("session opening state has not been initialized")?,
        ))
    }

    fn snapshot_settings<'a>(
        &self,
        session: &SessionInfo,
        opening: Option<&'a OpeningState>,
    ) -> Result<(Cow<'a, crate::settings::PortableSettings>, crate::settings::AskModel)> {
        if let Some(state) = opening {
            return Ok((Cow::Borrowed(&state.settings), state.ask_model.clone()));
        }
        let store = crate::settings::SettingsStore::read_only(&self.data_root)?;
        let snapshot = store.get(&session.workspace, &session.id, &session.provider)?;
        let ask_model = snapshot.ask_model()?;
        Ok((Cow::Owned(snapshot.desired), ask_model))
    }

    fn snapshot_elicitation(
        &self,
        session: &SessionInfo,
        plan: Option<&PlanRecord>,
    ) -> Option<ActiveElicitation> {
        use crate::task::TaskStatus;

        let task_paused = session
            .active_task
            .as_ref()
            .is_some_and(|task| task.status() == TaskStatus::Paused);
        if let Some(plan) = plan.filter(|_| !task_paused)
            && let Some((source, elicitation)) = plan
                .review_questions()
                .map(|questions| (PlanQuestionSource::PlanReview, questions))
                .or_else(|| {
                    plan.elicitation
                        .as_ref()
                        .map(|questions| (PlanQuestionSource::Plan, questions))
                })
        {
            return Some(ActiveElicitation {
                source,
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
                elicitation: elicitation.clone(),
            });
        }
        self.questions
            .latest_interaction()
            .map(|(exchange_id, elicitation)| ActiveElicitation {
                source: PlanQuestionSource::Interaction,
                plan_id: plan.map(|plan| plan.id.clone()),
                exchange_id: Some(exchange_id),
                elicitation,
            })
    }

    fn snapshot_approvals(
        &self,
        store: &HistoryStore,
        session_id: &str,
        exchange_ids: &HashSet<&str>,
        opening: bool,
    ) -> Result<Vec<crate::session::provider::ApprovalRequestPresentation>> {
        let pending = self.approvals.pending_presentations()?;
        let mut approvals = Vec::new();
        for request in pending {
            let Some(id) = request.exchange_id.as_deref() else {
                continue;
            };
            if exchange_ids.contains(id)
                || (opening && request.thread.session_id().as_str() == session_id)
                || (!opening && store.is_root_exchange(session_id, id)?)
            {
                approvals.push(request);
            }
        }
        Ok(approvals)
    }

    fn snapshot_children(&self, include: bool) -> Result<Vec<Arc<crate::session::agents::Agent>>> {
        if !include {
            return Ok(Vec::new());
        }
        let mut children: Vec<_> = SessionTimeline::lock(&self.timeline)?
            .agent_records()
            .values()
            .cloned()
            .collect();
        children.sort_by_cached_key(|agent| (agent.created_at_ms(), agent.storage_id()));
        Ok(children)
    }

    fn snapshot_artifacts(
        &self,
        opening: Option<&OpeningState>,
        plans: &[PlanRecord],
    ) -> Result<Vec<ArtifactSummary>> {
        if let Some(state) = opening {
            let mut artifacts = state.artifacts.clone();
            self.session_cache.include_plan_artifacts(&mut artifacts)?;
            return Ok(artifacts);
        }
        Ok(plans.iter().filter_map(PlanRecord::artifact_summary).collect())
    }

    fn cache_opening_settings(
        &self,
        revision: u64,
        capture: impl FnOnce() -> OpeningState,
    ) -> Result<()> {
        let mut state = self
            .opening_state
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("opening state lock poisoned"))?;
        if state.as_ref().is_none_or(|current| current.revision < revision) {
            *state = Some(Arc::new(capture()));
        }
        Ok(())
    }

}

#[derive(Clone)]
pub(super) struct SessionMetadata {
    pub revision: u64,
    pub capability: ProviderCapability,
    pub manifest: Option<forge_provider_api::CapabilityManifest>,
    pub no_checkpoint: bool,
    pub context_usage: Option<crate::session::ContextUsage>,
    pub compaction_started_at_ms: Option<i64>,
}

impl SessionMetadata {
    fn permission_state(
        &self,
        session: &SessionInfo,
        saved: &crate::settings::PortableSettings,
        subagent_tools: bool,
        lsp_tools: bool,
    ) -> crate::protocol::session::PermissionState {
        use crate::protocol::session::{PermissionState, PermissionStatus};
        let status = |saved, running, reason: Option<&str>| PermissionStatus {
            running,
            saved,
            disabled_reason: reason.map(String::from),
            pending_restart: None,
        };
        let delegation = self.capability.integration.native_delegation;
        let startup = super::provider_settings::delegation_requires_startup(
            &self.capability,
            self.manifest.as_ref(),
        );
        let reason = if !delegation {
            Some("Provider does not support delegation")
        } else {
            startup.then_some("Delegation is fixed at provider startup")
        };
        let mut agents = status(
            saved.subagent_tools.unwrap_or(true),
            delegation && subagent_tools,
            reason,
        );
        if delegation && startup && agents.saved != agents.running {
            agents.pending_restart = Some("Restart the provider to apply".into());
        }
        PermissionState {
            sandbox: status(
                saved.initial_permissions().access.sandbox,
                session.access.sandbox,
                (!self.capability.supports_sandbox())
                    .then_some("Provider does not support sandboxing"),
            ),
            subagent_tools: agents,
            lsp_tools: status(saved.lsp_tools.unwrap_or(true), lsp_tools, None),
            session_tools: status(
                saved.session_tools.unwrap_or(true),
                session.session_tools_enabled(saved.session_tools),
                session
                    .aside
                    .is_some()
                    .then_some("Asides require access to the origin session"),
            ),
        }
    }
}

/// Retain the settings and artifacts carried by a live opening's execution state.
#[derive(Clone)]
pub(super) struct OpeningState {
    revision: u64,
    settings: crate::settings::PortableSettings,
    ask_model: crate::settings::AskModel,
    artifacts: Vec<ArtifactSummary>,
}

impl OpeningState {
    pub(super) fn fresh(
        settings: crate::settings::PortableSettings,
        ask_model: crate::settings::AskModel,
    ) -> Self {
        Self {
            revision: 0,
            settings,
            ask_model,
            artifacts: Vec::new(),
        }
    }
}
