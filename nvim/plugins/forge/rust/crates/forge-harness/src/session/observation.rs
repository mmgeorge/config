use super::*;
use std::borrow::Cow;
use std::collections::HashSet;
use forge_protocol::message::Request;

use crate::session::input::InputReadiness;

pub(crate) mod saved;
mod implementation_review;
mod status;
mod timeline;

pub(crate) use saved::saved_request;
use status::ExchangeStatus;
use timeline::TimelineExchanges;

/// Typed replies from session reads and metadata requests.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum ObservationReply {
    Saved(Box<saved::SavedReply>),
    State(Box<LiveSessionSnapshot>),
    Task(Option<crate::session::tasks::Task>),
    Renamed(Box<SessionInfo>),
    Preview(crate::protocol::rollback::RestorePreview),
    Recovery(Option<crate::protocol::rollback::RestoreProgress>),
    Recorded(crate::protocol::session::RecordedPrompt),
}

#[derive(Clone, Copy)]
enum SnapshotSource<'exchange> {
    Timeline,
    AttachedTimeline(&'exchange [String]),
    Opening(&'exchange Exchange),
    Live,
    ClientState,
}

/// Serve history queries and live snapshots without acquiring the provider turn lock.
pub(crate) struct SessionObserver {
    pub(crate) providers: forge_provider_api::registry::ProviderCatalog,
    pub(crate) timeline: Arc<std::sync::Mutex<SessionTimeline>>,
    pub(crate) input: Arc<crate::session::input::SessionInputQueue>,
    pub(crate) activity: RwLock<crate::session::ActivitySnapshot>,
    pub(crate) questions: Arc<crate::session::questions::SessionQuestions>,
    pub(crate) session_cache: Arc<crate::history::session_cache::SessionCache>,
    pub(crate) input_schedule: tokio::sync::watch::Sender<crate::session::InputSchedule>,
    pub(super) lsp: Arc<crate::session::tools::lsp::LspService>,
    pub(crate) status_thoughts: AtomicBool,
    /// An accepted manual compaction waiting for the current work to finish.
    pub(crate) compaction_waiting: AtomicBool,
    pub(crate) check_editing: Arc<AtomicBool>,
    pub(crate) subagent_tools: AtomicBool,
    pub(crate) session_events: RwLock<Arc<crate::session::provider::threads::EventQueue>>,
    pub(crate) data_root: PathBuf,
    pub(super) session_id: String,
    pub(super) session_metadata: crate::history::session_lease::SessionMetadataWriter,
    pub(super) name_target: std::sync::Mutex<Option<ThreadNameBinding>>,
    pub(super) runtime_epoch: String,
    pub(super) snapshot_revision: AtomicU64,
    pub(super) metadata: RwLock<ObservationMetadata>,
    pub(super) opening_state: RwLock<Option<Arc<OpeningState>>>,
    pub(super) reserved_session: RwLock<Option<SessionInfo>>,
    pub(crate) plan_file: Arc<PlanFileStore>,
    pub(crate) approvals: Arc<Approvals>,
    pub(crate) check_runner: Arc<crate::session::checks::CheckSupervisor>,
}

impl SessionObserver {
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
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        Ok(metadata.context_usage.clone())
    }

    /// Publish context without acquiring the storage writer or rebuilding the timeline.
    pub(super) fn record_context_usage(
        &self,
        session_id: &str,
        usage: Option<&crate::session::ContextUsage>,
    ) -> Result<()> {
        if self.session_id != session_id {
            return Ok(());
        }
        let mut metadata = self
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        metadata.context_usage = usage.cloned();
        Ok(())
    }

    /// Publish the current standalone root compaction clock to live status readers.
    pub(super) fn record_compaction_start(
        &self,
        session_id: &str,
        started_at_ms: Option<i64>,
    ) -> Result<()> {
        if self.session_id != session_id {
            return Ok(());
        }
        let mut metadata = self
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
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
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        Ok(metadata.capability.native_steer)
    }

    /// Get the current provider event queue.
    pub(crate) fn session_events(
        &self,
    ) -> Arc<crate::session::provider::threads::EventQueue> {
        self.session_events
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Replace the queue after the previous provider event queue drains.
    pub(crate) fn replace_session_events(
        &self,
        events: Arc<crate::session::provider::threads::EventQueue>,
    ) {
        *self
            .session_events
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = events;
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
        task: Option<&crate::session::tasks::Task>,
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
        &self.session_id
    }
    /// Serialize binding changes and name publication. Reading the committed name
    /// inside the lock prevents a late caller from forwarding an older title.
    pub(super) fn publish_thread_name(
        &self,
        opened: Option<(&Arc<Provider>, &forge_provider_api::BindingId)>,
    ) {
        let mut target = self
            .name_target
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some((provider, binding)) = opened {
            if target
                .as_ref()
                .is_some_and(|current| current.binding == *binding)
            {
                return;
            }
            *target = Some(ThreadNameBinding {
                provider: Arc::downgrade(provider),
                binding: binding.clone(),
            });
        }
        if let Some(target) = target.as_ref()
            && let Some(provider) = target.provider.upgrade()
            && let Some(name) = self.session_metadata.published_name()
            && (opened.is_none() || !name.is_empty())
        {
            provider.thread_rename(
                &crate::session::provider::ThreadIdentity::root(&self.session_id),
                &target.binding,
                &name,
            );
        }
    }

    /// Renames the owning session without waiting for the provider turn.
    pub(super) fn rename_session(
        &self,
        request: crate::protocol::session::RenameSession,
    ) -> Result<SessionInfo> {
        crate::error::ensure!(
            request.session_id == self.session_id,
            "session rename must target the owning session"
        );
        let session = self.session_metadata.rename(
            request.name.trim(),
            request.expected_name.as_deref(),
            request.opening_exchange_id.as_deref(),
            SystemClock.now_ms(),
        )?;
        self.publish_thread_name(None);
        Ok(session)
    }

    /// Toggle the session's persisted tui-test setting.
    pub(crate) fn toggle_tui_test(&self) -> Result<bool> {
        let session = crate::history::ReadStore::current(&self.data_root)?
            .load_session(&self.session_id)?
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

    /// Reads current durable state together with the last published runtime metadata.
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

    /// Read live child destinations without reconstructing the root session timeline.
    pub(super) fn agent_snapshot(&self, live: &Session) -> Result<AgentSnapshot> {
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        Ok(AgentSnapshot {
            children: live.child_destinations()?,
            revision,
            runtime_epoch: self.runtime_epoch.clone(),
        })
    }

    pub(super) fn publish(&self, live: &Session) -> Result<LiveSessionSnapshot> {
        self.publish_snapshot(live, SnapshotSource::Timeline)
    }

    /// Publish the session state's current metadata and build the client state response.
    pub(crate) fn publish_client_snapshot(
        &self,
        live: &Session,
    ) -> Result<LiveSessionSnapshot> {
        self.publish_snapshot(live, SnapshotSource::ClientState)
    }

    /// Publish session state after inserting a new exchange in the timeline.
    pub(super) fn publish_opening_state(
        &self,
        live: &Session,
        opening: &Exchange,
    ) -> Result<LiveSessionSnapshot> {
        self.publish_snapshot(live, SnapshotSource::Opening(opening))
    }

    /// Publish committed session state during a live execution transition.
    pub(crate) fn publish_live(
        &self,
        live: &Session,
    ) -> Result<LiveSessionSnapshot> {
        self.publish_snapshot(live, SnapshotSource::Live)
    }

    /// Refresh the local exchanges already attached to the live timeline.
    pub(super) fn reconcile(
        &self,
        live: &Session,
        retained: &[String],
    ) -> Result<LiveSessionSnapshot> {
        self.publish_snapshot(live, SnapshotSource::AttachedTimeline(retained))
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
    ) -> Result<Option<crate::session::timeline::InlineThreadStatus>> {
        SessionTimeline::lock(&self.timeline)?
            .inline_thread_status(width)
    }

    /// Read the last exchange ID used to capture rollback authority.
    pub(crate) fn latest_rollback_exchange_id(&self) -> Result<String> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        store.read_snapshot(|| {
            store.load_session(&self.session_id)?.context("session context does not exist")?;
            store.latest_exchange_id(&self.session_id)?.context("exchange history is empty")
        })
    }

    /// Handle session queries and metadata writes without acquiring the provider turn lock.
    pub(crate) fn query(
        &self,
        method: RuntimeMethod,
        request: &Request,
    ) -> Result<Option<ObservationReply>> {
        if saved::handles(method) {
            let active = if method == RuntimeMethod::ThreadExchangeList {
                self.live_thread_exchange()?
            } else {
                None
            };
            let reply = saved::read(
                self.providers,
                &self.data_root,
                None,
                Some(&self.session_id),
                saved_request(method, request)?,
                active.as_ref().map(|(id, state)| (id.as_str(), *state)),
            )?;
            return Ok(Some(ObservationReply::Saved(Box::new(reply))));
        }
        let result = match method {
            RuntimeMethod::SessionStateGet => {
                ObservationReply::State(Box::new(self.client_snapshot()?))
            }
            RuntimeMethod::SessionTaskGet => {
                let runtime = self.session_cache.runtime()?;
                ObservationReply::Task(runtime.active_task.clone())
            }
            RuntimeMethod::SessionRename => {
                ObservationReply::Renamed(Box::new(self.rename_session(request.decode_params()?)?))
            }
            RuntimeMethod::SessionExchangeRollbackPreview => {
                let store = crate::history::ReadStore::current(&self.data_root)?;
                #[derive(Deserialize)]
                struct PreviewPage {
                    preview_id: String,
                    #[serde(default, deserialize_with = "parameter_hint")]
                    offset: u64,
                }
                let PreviewPage {
                    preview_id: id,
                    offset,
                } = request.decode_params()?;
                let preview = crate::session::checkpoints::RestorePreview::load(
                    &store.objects,
                    &self.session_id,
                    &id,
                )?;
                let offset = offset as usize;
                ObservationReply::Preview(crate::protocol::rollback::RestorePreview::page(
                    &preview.id,
                    preview.path.len(),
                    &preview.warning,
                    offset,
                ))
            }
            // Continue and undo go through the session queue. Only status is read-only.
            RuntimeMethod::SessionExchangeRecovery => {
                #[derive(Default, Deserialize)]
                struct Recovery {
                    action: Option<String>,
                }
                match request
                    .decode_params::<Recovery>()
                    .unwrap_or_default()
                    .action
                    .as_deref()
                {
                    None | Some("status") => ObservationReply::Recovery(
                        crate::session::checkpoints::RestoreJournal::status(
                            &crate::history::ReadStore::current(&self.data_root)?.objects,
                            &self.session_id,
                        )?,
                    ),
                    Some("continue" | "undo") => return Ok(None),
                    Some(_) => crate::error::bail!("unknown restore recovery action"),
                }
            }
            RuntimeMethod::SessionPromptHistoryRecord => {
                ObservationReply::Recorded(self.record_prompt_history(request.decode_params()?)?)
            }
            _ => return Ok(None),
        };
        Ok(Some(result))
    }

    pub(crate) fn capture_plan_review(
        &self,
        plan_id: &str,
        expected_digest: &str,
    ) -> Result<crate::session::planning::review_source::PlanReviewSource> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        crate::error::ensure!(
            !plan_id.is_empty() && plan_id.len() <= 256,
            "invalid plan identity"
        );
        if crate::session::planning::implementation_report::report_exchange(plan_id).is_some() {
            let source = self
                .plan_file
                .capture_report(&store, &self.session_id, plan_id)?;
            crate::error::ensure!(
                source.saved_digest == expected_digest,
                "execution report changed"
            );
            return Ok(source);
        }
        let plan = store
            .load_plan(plan_id)?
            .context("plan review record is missing")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            plan.review_digest.as_deref() == Some(expected_digest),
            "plan review digest changed"
        );
        let mut source = self.plan_file.capture_review_source(
            &self.session_id,
            &plan.id,
            (plan.submitted_version == Some(plan.document_version)).then_some(
                if plan.state == PlanState::Accepted {
                    plan.accepted_revision.unwrap_or(plan.model_revision)
                } else {
                    plan.model_revision
                },
            ),
            expected_digest,
        )?;
        source.execution_review = self.execution_review(plan_id)?;
        Ok(source)
    }

    pub(crate) fn capture_plan_revision(
        &self,
        plan_id: &str,
        revision: u32,
    ) -> Result<crate::session::planning::review_source::PlanReviewSource> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let plan = store
            .load_plan(plan_id)?
            .context("plan artifact not found")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            revision > 0 && revision <= plan.model_revision,
            "plan revision is unavailable"
        );
        let mut source =
            self.plan_file
                .capture_revision_source(&self.session_id, &plan.id, revision)?;
        source.execution_review = self.execution_review(plan_id)?;
        Ok(source)
    }

    pub(super) fn execution_review(&self, plan_id: &str) -> Result<Option<String>> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let Some(execution) = store
            .list_plan_execution(&self.session_id)?
            .into_iter()
            .find(|execution| execution.plan_id == plan_id)
        else {
            return Ok(None);
        };
        implementation_review::render(&self.plan_file, &self.session_id, plan_id, &execution)
            .map(Some)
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
                .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?
                .clone();
            return self.build_snapshot(&store, session, &metadata, revision, SnapshotSource::Live);
        }
        store.read_snapshot(|| {
            let mut session = store
                .load_session(&self.session_id)?
                .context("session is missing")?;
            let metadata = self
                .metadata
                .read()
                .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?
                .clone();
            session.context_usage = metadata.context_usage.clone();
            self.build_snapshot(&store, session, &metadata, revision, source)
        })
    }

    fn publish_snapshot(
        &self,
        live: &Session,
        source: SnapshotSource<'_>,
    ) -> Result<LiveSessionSnapshot> {
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        let metadata = ObservationMetadata {
            revision,
            capability: live.capability.clone(),
            manifest: live.latest_manifest.clone(),
            no_checkpoint: !live.info.git_checkpoints_enabled()
                || matches!(live.runtime.workspace_kind, WorkspaceKind::Untracked(_)),
            context_usage: live.info.context_usage.clone(),
            compaction_started_at_ms: live.standalone_compaction_start(),
        };
        let mut session = live.info.clone();
        if let Some(name) = self.session_metadata.published_name() {
            session.name = name;
        }
        let mut result = self.build_snapshot(&live.store, session, &metadata, revision, source)?;
        // Opening and live snapshots omit transcript bodies but retain child destinations.
        if result.agent.children.is_empty() {
            result.agent.children = live.child_destinations()?;
        }
        let mut published = self
            .metadata
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        if metadata.revision >= published.revision {
            *published = metadata;
        }
        Ok(result)
    }
    fn build_snapshot(
        &self,
        store: &HistoryStore,
        mut session: SessionInfo,
        metadata: &ObservationMetadata,
        revision: u64,
        source: SnapshotSource<'_>,
    ) -> Result<LiveSessionSnapshot> {
        let opening_state = self.opening_settings(source)?;
        let status_thoughts = self.status_thoughts.load(Ordering::Relaxed);
        let (settings, ask_model) = self.snapshot_settings(&session, opening_state.as_deref())?;
        session.approval_timeout = self.approvals.approval_timeout(&session.id)?;
        // A replacement session can pause a saved task before its next durable change.
        let runtime = self.session_cache.runtime()?;
        session.active_task.clone_from(&runtime.active_task);
        let active_plan = runtime.active_plan().cloned();
        drop(runtime);
        let questions = self.questions.snapshot();

        let retained = match source {
            SnapshotSource::Timeline => Some(&[][..]),
            SnapshotSource::AttachedTimeline(retained) => Some(retained),
            _ => None,
        };
        let check_snapshot = self.check_runner.snapshot(retained.is_some())?;
        let timeline = retained
            .map(|retained| {
                TimelineExchanges::read(
                    store,
                    &session.id,
                    retained,
                    &self.timeline,
                    &questions,
                )
            })
            .transpose()?;
        let exchanges = timeline.as_ref().map_or(&[][..], TimelineExchanges::exchanges);
        let client_root = if matches!(source, SnapshotSource::ClientState) {
            compaction_root(store, &session.id)?
        } else {
            None
        };
        let active_elicitation = self.snapshot_elicitation(&session, active_plan.as_ref());
        let plan_list = if opening_state.is_some() {
            Vec::new()
        } else {
            store.list_plan(&session.id)?
        };
        let (exchange_status, client_exchange_id) = ExchangeStatus::read(
            &self.timeline,
            store,
            active_plan.as_ref(),
            exchanges,
            client_root.as_deref(),
            source,
        )?;
        let task = session.active_task.as_ref();
        let phase = exchange_status.phase(
            &self.check_runner,
            task,
            metadata.compaction_started_at_ms,
            active_plan.as_ref(),
            &questions,
        )?;
        let status = self.hand_off_phase(task, phase)?.blocked_by(task);
        let exchange_ids: HashSet<_> = exchanges
            .iter()
            .map(|exchange| exchange.id.as_str())
            .chain(client_exchange_id)
            .collect();
        let task_notices = if matches!(source, SnapshotSource::AttachedTimeline(_)) {
            Some(self.session_cache.task_notices(exchange_ids.iter().copied())?)
        } else {
            None
        };
        let approval = self.snapshot_approvals(
            store,
            &session.id,
            &exchange_ids,
            opening_state.is_some(),
        )?;
        let children = self.snapshot_children(
            timeline.is_some() || matches!(source, SnapshotSource::ClientState),
        )?;
        let (timeline, retired_task_notices) = if let Some(timeline) = timeline {
            timeline.into_entries(
                &self.plan_file,
                &plan_list,
                check_snapshot.history,
                task_notices,
                &children,
            )?
        } else {
            (Vec::new(), None)
        };
        let artifact = self.snapshot_artifacts(opening_state.as_deref(), &plan_list)?;
        if opening_state.is_none() {
            self.cache_opening_settings(revision, &settings, &ask_model, &artifact)?;
        }
        let active_check_run = check_snapshot
            .status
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
            timeline,
            check_status: check_snapshot.status,
            retired_task_notices,
            status,
            timeline_revision: check_snapshot.revision,
            prompt_recall: true,
            agent: AgentSnapshot {
                children: children.iter().map(|agent| agent.destination()).collect(),
                revision,
                runtime_epoch: self.runtime_epoch.clone(),
            },
            approval,
            children,
            session,
        })
    }

    fn opening_settings(&self, source: SnapshotSource<'_>) -> Result<Option<Arc<OpeningState>>> {
        if !matches!(source, SnapshotSource::Opening(_) | SnapshotSource::Live) {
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
        use crate::session::tasks::TaskStatus;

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
        settings: &crate::settings::PortableSettings,
        ask_model: &crate::settings::AskModel,
        artifacts: &[ArtifactSummary],
    ) -> Result<()> {
        let mut state = self
            .opening_state
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("opening state lock poisoned"))?;
        if state.as_ref().is_none_or(|current| current.revision < revision) {
            *state = Some(Arc::new(OpeningState {
                revision,
                settings: settings.clone(),
                ask_model: ask_model.clone(),
                artifacts: artifacts.to_vec(),
            }));
        }
        Ok(())
    }

    /// Retain an authored draft and acknowledge it after the history transaction commits.
    fn record_prompt_history(
        &self,
        crate::protocol::session::RecordPrompt(draft): crate::protocol::session::RecordPrompt,
    ) -> Result<crate::protocol::session::RecordedPrompt> {
        let mut store = crate::history::writer::HistoryWriter::lease_for(&self.data_root)?;
        store.record_prompt_history(&self.session_id, self.input.workspace(), &draft)?;
        Ok(crate::protocol::session::RecordedPrompt { recorded: true })
    }
}

/// Root binding that receives committed names for this session.
pub(super) struct ThreadNameBinding {
    provider: std::sync::Weak<Provider>,
    binding: forge_provider_api::BindingId,
}

#[derive(Clone)]
pub(super) struct ObservationMetadata {
    pub revision: u64,
    pub capability: ProviderCapability,
    pub manifest: Option<forge_provider_api::CapabilityManifest>,
    pub no_checkpoint: bool,
    pub context_usage: Option<crate::session::ContextUsage>,
    pub compaction_started_at_ms: Option<i64>,
}

impl ObservationMetadata {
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

fn current_exchange<'a>(timeline: &'a SessionTimeline, id: &str) -> Option<&'a Exchange> {
    timeline.exchange(id).filter(|exchange| {
        !exchange.is_finished()
            || (exchange.cancellation_requested && exchange.state() == ExchangeState::Cancelled)
    })
}

fn compaction_root(store: &HistoryStore, session_id: &str) -> Result<Option<String>> {
    Ok(store
        .compaction_status_root(session_id)?
        .filter(|(_, state)| matches!(state, ExchangeState::Running | ExchangeState::Finalizing))
        .map(|(id, _)| id))
}
