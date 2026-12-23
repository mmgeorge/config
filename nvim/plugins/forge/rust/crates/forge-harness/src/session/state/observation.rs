use super::*;
use forge_protocol::message::Request;

pub(crate) mod saved;

/// Select the saved read before acquiring a history snapshot.
pub(crate) fn saved_request(
    method: RuntimeMethod,
    request: &Request,
) -> Result<saved::SavedRequest> {
    use saved::{SavedRequest, SessionRead};
    let session = match method {
        RuntimeMethod::SessionPromptHistoryRecall => {
            return Ok(SavedRequest::Prompt(request.decode_params()?));
        }
        RuntimeMethod::ThreadList => {
            return Ok(SavedRequest::Threads(request.decode_params()?));
        }
        RuntimeMethod::StatusChangeList => {
            return Ok(SavedRequest::StatusChanges(request.decode_params()?));
        }
        RuntimeMethod::SessionExchangeList => {
            crate::error::ensure!(
                request.params.is_object(),
                "expected an empty parameter object"
            );
            request
                .decode_params::<crate::protocol::history::ListExchanges>()
                .context("expected an empty parameter object")?;
            SessionRead::Exchanges
        }
        RuntimeMethod::SessionForkTurnList => {
            crate::error::ensure!(
                request.params.is_object(),
                "expected an empty parameter object"
            );
            request
                .decode_params::<crate::protocol::session::ListForkTurns>()
                .context("expected an empty parameter object")?;
            SessionRead::ForkTurns
        }
        RuntimeMethod::SessionExchangeAnswerGet => {
            #[derive(Deserialize)]
            struct ExchangeAnswerRequest {
                input_id: String,
            }
            let ExchangeAnswerRequest { input_id } = request.decode_params()?;
            SessionRead::Answer { input_id }
        }
        RuntimeMethod::ThreadExchangeList => SessionRead::ThreadExchanges(request.decode_params()?),
        RuntimeMethod::SessionPlanGet => {
            #[derive(Deserialize)]
            struct PlanRequest {
                plan_id: String,
            }
            #[derive(Deserialize)]
            struct RevisionSelection {
                revision: Option<u32>,
            }
            let PlanRequest { plan_id } = request.decode_params::<PlanRequest>()?;
            if crate::session::planning::implementation_report::report_exchange(&plan_id).is_some()
            {
                SessionRead::ExecutionReport { plan_id }
            } else {
                SessionRead::Plan {
                    plan_id,
                    revision: request.decode_params::<RevisionSelection>()?.revision,
                }
            }
        }
        RuntimeMethod::SessionPlanList => SessionRead::Plans,
        RuntimeMethod::SessionPlanDeclarationGet => {
            SessionRead::Declaration(request.decode_params()?)
        }
        RuntimeMethod::SessionUsageTokensGet => SessionRead::Tokens,
        _ => crate::error::bail!("request is not a saved read"),
    };
    Ok(SavedRequest::Session(session))
}

/// Return each observation in its domain type until transport publication.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum ObservationReply {
    Saved(Box<saved::SavedReply>),
    State(Box<BrokerSnapshot>),
    Task(Option<Box<crate::session::tasks::Task>>),
    Sessions(Vec<crate::history::ListedSession>),
    Renamed(Box<HarnessSession>),
    Deleted(crate::protocol::session::DeletedSession),
    Preview(crate::protocol::rollback::RestorePreview),
    Recovery(Option<crate::protocol::rollback::RestoreProgress>),
    Recorded(crate::protocol::session::RecordedPrompt),
    Permission(crate::protocol::settings::PermissionDocument),
}

pub(crate) struct InputReadiness {
    pub session: crate::history::admission::AdmissionSession,
    pub has_elicitation: bool,
    pub has_approval: bool,
    pub checks_running: bool,
    pub native_steer: bool,
}

impl InputReadiness {
    /// Get the facts that hold a queued message back from starting a turn of its own.
    pub(crate) fn turn_offer_gates(&self) -> crate::session::input::TurnOfferGates {
        crate::session::input::TurnOfferGates {
            checks_running: self.checks_running,
            has_approval: self.has_approval,
            has_elicitation: self.has_elicitation,
        }
    }
}

/// Shares durable queries and published transient state without acquiring the execution owner.
pub(crate) struct BrokerObserver {
    pub(crate) providers: forge_provider_api::registry::ProviderCatalog,
    pub(super) presentation: Arc<std::sync::Mutex<SessionPresentation>>,
    pub(crate) input: Arc<crate::session::input::SessionInputQueue>,
    pub(crate) pending: Arc<crate::history::pending_messages::PendingInbox>,
    pub(crate) activity: RwLock<crate::session::ActivitySnapshot>,
    pub(crate) questions: Arc<crate::session::questions::QuestionController>,
    pub(crate) admission: Arc<crate::history::admission::SessionAdmission>,
    pub(crate) input_schedule: tokio::sync::watch::Sender<crate::session::InputSchedule>,
    pub(super) lsp: Arc<crate::session::tools::lsp::LspService>,
    pub(crate) status_thoughts: AtomicBool,
    /// A caller's compaction is accepted and has not started its attempt. The session owner
    /// keeps this current; the idle status reads as a hand-off while it holds.
    pub(crate) compaction_waiting: AtomicBool,
    pub(crate) check_editing: Arc<AtomicBool>,
    pub(crate) subagent_tools: AtomicBool,
    pub(crate) completion_queue: crate::session::checks::CompletionQueue,
    pub(crate) session_events: RwLock<Arc<crate::session::provider::session_execution::EventQueue>>,
    pub(super) data_root: PathBuf,
    pub(super) session_id: String,
    pub(super) session_metadata: crate::history::lifecycle::SessionMetadataWriter,
    pub(super) name_target: std::sync::Mutex<Option<ThreadNameTarget>>,
    pub(super) runtime_epoch: String,
    pub(super) snapshot_revision: AtomicU64,
    pub(super) metadata: RwLock<ObservationMetadata>,
    pub(super) opening_projection: RwLock<Option<Arc<OpeningProjection>>>,
    pub(super) reserved_session: RwLock<Option<HarnessSession>>,
    pub(crate) plan_file: Arc<PlanFileStore>,
    pub(super) permission_coordinator: Arc<PermissionCoordinator>,
    pub(super) permission_store: Arc<RwLock<PermissionStore>>,
    pub(super) check_runner: Arc<crate::session::checks::CheckSupervisor>,
}

/// Root binding that receives committed names for this session.
pub(super) struct ThreadNameTarget {
    provider: std::sync::Weak<Provider>,
    binding: forge_provider_api::BindingId,
}

#[derive(Clone)]
pub(super) struct ObservationMetadata {
    pub revision: u64,
    pub capability: ProviderCapability,
    pub manifest: Option<forge_provider_api::CapabilityManifest>,
    pub active_wait: Option<ActiveWait>,
    pub no_checkpoint: bool,
    pub context_usage: Option<crate::session::ContextUsage>,
    pub compaction_started_at_ms: Option<i64>,
}

/// Retain the catalogs and preferences carried by a live opening's execution state.
#[derive(Clone)]
pub(super) struct OpeningProjection {
    revision: u64,
    agent_revision: u64,
    settings: crate::settings::PortableSettings,
    ask_model: crate::settings::AskModel,
    artifacts: Vec<ArtifactSummary>,
    agent_summary: std::collections::HashMap<String, AgentSummary>,
}

impl OpeningProjection {
    pub(super) fn fresh(
        settings: crate::settings::PortableSettings,
        ask_model: crate::settings::AskModel,
    ) -> Self {
        Self {
            revision: 0,
            agent_revision: 0,
            settings,
            ask_model,
            artifacts: Vec::new(),
            agent_summary: Default::default(),
        }
    }
}

enum SnapshotSource<'exchange> {
    Timeline { retained: &'exchange [String] },
    OwnedTimeline { retained: &'exchange [String] },
    Opening(&'exchange Exchange),
    Resident,
    ClientState,
}

impl ObservationMetadata {
    fn permission_state(
        &self,
        session: &HarnessSession,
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
        let startup = super::configuration::delegation_requires_startup(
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

impl BrokerObserver {
    pub(super) fn creation_committed(&self) -> Result<()> {
        self.reserved_session
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("reserved session lock poisoned"))?
            .take();
        Ok(())
    }

    /// Read the portable choices carried by this session's execution state.
    pub(super) fn resident_settings(&self) -> Result<crate::settings::PortableSettings> {
        self.opening_projection
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("opening projection lock poisoned"))?
            .as_ref()
            .map(|projection| projection.settings.clone())
            .context("session opening projection has not been initialized")
    }

    /// Read the most recent context measurement published by this runtime owner.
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

    /// Get the bounded internal check route installed by the session exchange owner.
    pub(crate) fn check_owner_sender(
        &self,
    ) -> Result<crate::session::checks::owner::CheckOwnerSender> {
        self.check_runner.owner_sender()
    }

    /// Get the current owner observation generation.
    pub(crate) fn session_events(
        &self,
    ) -> Arc<crate::session::provider::session_execution::EventQueue> {
        self.session_events
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Install a replacement only after the previous observer has drained.
    pub(crate) fn replace_session_events(
        &self,
        inbox: Arc<crate::session::provider::session_execution::EventQueue>,
    ) {
        *self
            .session_events
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = inbox;
    }
    pub(crate) fn input_readiness(&self) -> Result<InputReadiness> {
        let state = self.admission.snapshot()?;
        let metadata = self
            .metadata
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?
            .clone();
        let native_steer = metadata.capability.native_steer;
        let mut has_approval = false;
        for approval in self.permission_coordinator.pending_list()? {
            if let Some(id) = approval.exchange_id {
                has_approval |= self.admission.owns_exchange(&id)?;
            }
        }
        Ok(InputReadiness {
            session: state.session.clone(),
            has_elicitation: state.has_elicitation,
            has_approval,
            checks_running: self.check_runner.active()?.is_some(),
            native_steer,
        })
    }
    /// Keep an idle phase working while the next turn or check run is about to start.
    ///
    /// The finished exchange resolves to idle a few owner steps before the next queued message
    /// is claimed and admitted or the owner starts a successor directly from task state.
    /// Publishing that idle phase closed the status row and
    /// reopened it at every hand-off. The substitute carries no running clock, so it reads
    /// `Working` without one: the successor may continue an open exchange whose clock already
    /// stands well past zero, and publishes that clock itself once admitted. Its `HandingOff`
    /// activity tells the editor that the settled exchange is followed by another turn, so the
    /// editor does not reveal the finished exchange a moment before the successor replaces it at
    /// the tail. Pending verification checks read `Working · 0s` instead, and only over an idle
    /// phase: no exchange replaces the finished one, and once the run is recorded its own
    /// check progress and the run clock follow. A `/compact` that waits for session control,
    /// such as one requested while a task's checks run, is a hand-off too: the work it waits for
    /// settles to idle before the compaction starts and publishes its own `Compacting` phase. An
    /// owner that cannot execute is excluded, because it would never start the work and the row
    /// would never clear.
    pub(crate) fn hand_off_phase(
        &self,
        task: Option<&crate::session::tasks::Task>,
        status: crate::session::state_machine::SessionPhase,
    ) -> Result<crate::session::state_machine::SessionPhase> {
        use crate::session::state_machine::{SessionPhase, WorkflowActivity};
        // A reviewer's recorded execution decision is the hand-off to implementation.
        if matches!(status, SessionPhase::AwaitingPlanReview { .. })
            && let Some(task) = task
            && crate::session::tasks::command::SessionCommand::recorded_acceptance(task).is_some()
        {
            return Ok(SessionPhase::Working {
                duration_ms: 0,
                started_at_ms: None,
                activity: WorkflowActivity::HandingOff,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            });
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
        let hand_off = |activity| SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: None,
            activity,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        if self.compaction_waiting.load(Ordering::Acquire) {
            return Ok(hand_off(WorkflowActivity::HandingOff));
        }
        let input = self.input.snapshot()?;
        if input.messages.is_empty() && task.is_none() {
            return Ok(status);
        }
        // Unreadable admission state fails the owner's own offer, which reports it; no turn
        // starts, so the idle phase stands.
        let Ok(readiness) = self.input_readiness() else {
            return Ok(status);
        };
        let gates = readiness.turn_offer_gates();
        let task_successor = crate::session::input::task_successor_pending(
            task,
            &input,
            &self.questions,
            gates,
            |turn| self.admission.task_source_complete(turn),
        )?;
        let activity = match task_successor {
            Some(crate::session::input::TaskSuccessor::Turn) => WorkflowActivity::HandingOff,
            None if crate::session::input::successor_turn_pending(
                input,
                &self.questions,
                gates,
            )? =>
            {
                WorkflowActivity::HandingOff
            }
            None => return Ok(status),
        };
        Ok(hand_off(activity))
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
            *target = Some(ThreadNameTarget {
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
                &crate::session::provider::ThreadOwner::root(&self.session_id),
                &target.binding,
                &name,
            );
        }
    }

    /// Renames the owning session without waiting for the provider turn.
    pub(super) fn rename_session(
        &self,
        request: crate::protocol::session::RenameSession,
    ) -> Result<HarnessSession> {
        crate::error::ensure!(
            request.session_id == self.session_id,
            "session rename must target the owning broker"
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

    /// Deletes an inactive session while retaining its ownership lock through cleanup.
    fn delete_session(
        &self,
        request: crate::protocol::session::DeleteSession,
    ) -> Result<crate::protocol::session::DeletedSession> {
        let session_id = request.session_id;
        crate::error::ensure!(
            session_id != self.session_id,
            "cannot delete the active session"
        );
        let mut store = crate::history::writer::HistoryWriter::lease_for(&self.data_root)?;
        store.delete_session(&session_id)?;
        Ok(crate::protocol::session::DeletedSession {
            deleted: session_id,
            provider_session_preserved: true,
        })
    }

    /// Reverse the persisted tui-test setting using the session owner's current selection.
    pub(crate) fn toggle_tui_test(&self) -> Result<bool> {
        let session = crate::history::HistoryReader::current(&self.data_root)?
            .load_session(&self.session_id)?
            .context("observed session is missing")?;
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
        let mut projection = self
            .opening_projection
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("opening projection lock poisoned"))?;
        if let Some(projection) = projection.as_mut() {
            let projection = Arc::make_mut(projection);
            projection.revision = revision;
            projection.settings.tui_test = Some(enabled);
        }
        Ok(enabled)
    }

    /// Reads current durable state together with the last published runtime metadata.
    pub(crate) fn snapshot(&self) -> Result<BrokerSnapshot> {
        self.read_snapshot(SnapshotSource::Timeline { retained: &[] })
    }

    /// Read client state while the execution broker may be busy.
    pub(crate) fn client_snapshot(&self) -> Result<BrokerSnapshot> {
        self.read_snapshot(SnapshotSource::ClientState)
    }

    fn read_snapshot(&self, source: SnapshotSource<'_>) -> Result<BrokerSnapshot> {
        let store = crate::history::HistoryReader::current(&self.data_root)?;
        self.read_snapshot_from(&store, source)
    }

    fn read_snapshot_from(
        &self,
        store: &SqliteStore,
        source: SnapshotSource<'_>,
    ) -> Result<BrokerSnapshot> {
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
            return self.build(
                store,
                &session,
                &metadata,
                Vec::new(),
                Some(Default::default()),
                revision,
                SnapshotSource::Resident,
            );
        }
        store.read_snapshot(|| {
            let mut session = store
                .load_session(&self.session_id)?
                .context("observed session is missing")?;
            let metadata = self
                .metadata
                .read()
                .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?
                .clone();
            session.context_usage = metadata.context_usage.clone();
            let agents = Vec::new();
            self.build(store, &session, &metadata, agents, None, revision, source)
        })
    }

    pub(crate) fn runtime_epoch(&self) -> &str {
        &self.runtime_epoch
    }

    /// Read the complete agent catalog without reconstructing the root session timeline.
    pub(super) fn agent_snapshot(&self, broker: &HarnessBroker) -> Result<AgentSnapshot> {
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        let run = broker.agent_registry.list();
        let summary = broker.saved_agent_summary.clone();
        let mut projection = self
            .opening_projection
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("opening projection lock poisoned"))?;
        if let Some(projection) = projection.as_mut()
            && projection.agent_revision < revision
        {
            let projection = Arc::make_mut(projection);
            projection.agent_revision = revision;
            projection.agent_summary.clone_from(&summary);
        }
        Ok(AgentSnapshot {
            observed: broker.observed_children.timelines(),
            revision,
            runtime_epoch: self.runtime_epoch.clone(),
            summary,
            run,
        })
    }

    pub(super) fn publish(&self, broker: &HarnessBroker) -> Result<BrokerSnapshot> {
        self.publish_snapshot(broker, SnapshotSource::Timeline { retained: &[] })
    }

    /// Publish the broker's current metadata and build the client state response.
    pub(crate) fn publish_client_snapshot(&self, broker: &HarnessBroker) -> Result<BrokerSnapshot> {
        self.publish_snapshot(broker, SnapshotSource::ClientState)
    }

    /// Publish the execution state after a fresh root opening is already in the timeline.
    pub(super) fn publish_opening_state(
        &self,
        broker: &HarnessBroker,
        opening: &Exchange,
    ) -> Result<BrokerSnapshot> {
        self.publish_snapshot(broker, SnapshotSource::Opening(opening))
    }

    /// Publish committed session state during a resident execution transition.
    pub(crate) fn publish_resident(&self, broker: &HarnessBroker) -> Result<BrokerSnapshot> {
        self.publish_snapshot(broker, SnapshotSource::Resident)
    }

    /// Refresh the local exchanges already attached to the live timeline.
    pub(super) fn reconcile(
        &self,
        broker: &HarnessBroker,
        retained: &[String],
    ) -> Result<BrokerSnapshot> {
        self.publish_snapshot(broker, SnapshotSource::OwnedTimeline { retained })
    }

    fn publish_snapshot(
        &self,
        broker: &HarnessBroker,
        source: SnapshotSource<'_>,
    ) -> Result<BrokerSnapshot> {
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        let metadata = ObservationMetadata {
            revision,
            capability: broker.capability.clone(),
            manifest: broker.latest_manifest.clone(),
            active_wait: broker.active_wait_projection.clone(),
            no_checkpoint: !broker.session.git_checkpoints_enabled()
                || matches!(broker.workspace_kind, WorkspaceKind::Untracked(_)),
            context_usage: broker.session.context_usage.clone(),
            compaction_started_at_ms: broker.standalone_compaction_start(),
        };
        let session = if matches!(
            source,
            SnapshotSource::Opening(_) | SnapshotSource::Resident
        ) {
            broker.resident_session_view()?
        } else {
            broker.session_view()?
        };
        let agents = broker.agent_registry.list();
        let summary =
            (broker.session.id == self.session_id).then(|| broker.saved_agent_summary.clone());
        let mut result = self.build(
            &broker.store,
            &session,
            &metadata,
            agents,
            summary,
            revision,
            source,
        )?;
        if broker.session.id == self.session_id {
            // Opening and resident snapshots omit transcript bodies but must
            // preserve the same navigable destinations as an agent update.
            if result.agent.observed.is_empty() {
                result
                    .agent
                    .observed
                    .extend(broker.observed_children.timelines());
            }
            let mut published = self
                .metadata
                .write()
                .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
            if metadata.revision >= published.revision {
                *published = metadata;
            }
        }
        Ok(result)
    }
    #[expect(
        clippy::too_many_arguments,
        reason = "One snapshot combines a shared session source, exact revision, and independently captured agent state."
    )]
    fn build(
        &self,
        store: &SqliteStore,
        source_session: &HarnessSession,
        metadata: &ObservationMetadata,
        agent_run_list: Vec<Agent>,
        resident_agent_summary: Option<std::collections::HashMap<String, AgentSummary>>,
        revision: u64,
        source: SnapshotSource<'_>,
    ) -> Result<BrokerSnapshot> {
        let (opening, retained, include_timeline, owned_timeline) = match source {
            SnapshotSource::Timeline { retained } => (None, retained, true, false),
            SnapshotSource::OwnedTimeline { retained } => (None, retained, true, true),
            SnapshotSource::Opening(opening) => (Some(opening), &[][..], false, false),
            SnapshotSource::Resident | SnapshotSource::ClientState => (None, &[][..], false, false),
        };
        let resident = if matches!(
            source,
            SnapshotSource::Opening(_) | SnapshotSource::Resident
        ) {
            Some(
                self.opening_projection
                    .read()
                    .map_err(|_| crate::HarnessError::Poisoned("opening projection lock poisoned"))?
                    .clone()
                    .context("session opening projection has not been initialized")?,
            )
        } else {
            None
        };
        let status_thoughts = self.status_thoughts.load(Ordering::Relaxed);
        let mut session = source_session.clone();
        let (settings, ask_model) = if let Some(projection) = &resident {
            (projection.settings.clone(), projection.ask_model.clone())
        } else {
            let store = crate::settings::SettingsStore::read_only(&self.data_root)?;
            let snapshot = store.get(&session.workspace, &session.id, &session.provider)?;
            let ask_model = snapshot.ask_model()?;
            (snapshot.desired, ask_model)
        };
        let check_timing = settings.check_timing.unwrap_or_default();
        let automatic_checks = settings.automatic_checks_enabled();
        session.approval_timeout = self.permission_coordinator.approval_timeout(&session.id)?;
        let task = source_session.active_task.as_ref();
        let active_plan = match task.map(|task| &task.workflow) {
            Some(crate::session::tasks::WorkflowSnapshot::Plan { plan }) => {
                Some(plan.artifact.clone())
            }
            Some(crate::session::tasks::WorkflowSnapshot::Implement { .. })
                if source_session.id == self.session_id =>
            {
                self.admission.runtime()?.active_plan.as_deref().cloned()
            }
            Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) => {
                store.load_plan(&execution.record.plan_id)?
            }
            _ => None,
        };
        let questions = self.questions.snapshot()?;
        let check_snapshot = self.check_runner.snapshot()?;
        let mut check_history = check_snapshot.history;
        let checks = check_snapshot.status;
        let active_check_run = checks
            .as_ref()
            .and_then(crate::session::checks::CheckStatus::first_running)
            .map(|run| run.run_id.clone());
        let mut interaction = Vec::new();
        if resident.is_none() {
            let acknowledged_stop = |id: &str| -> Result<Option<Exchange>> {
                if source_session.id != self.session_id {
                    return Ok(None);
                }
                Ok(self
                    .presentation
                    .lock()
                    .map_err(|_| {
                        crate::HarnessError::Poisoned("session presentation lock poisoned")
                    })?
                    .resident_exchange(id)
                    .filter(|exchange| {
                        exchange.cancellation_requested
                            && exchange.state() == ExchangeState::Cancelled
                    })
                    .cloned())
            };
            {
                // Rebuild active owners. A settled root is represented by its durable summary.
                for id in retained {
                    if store.is_root_exchange(&source_session.id, id)?
                        && !store.has_exchange_summary(&source_session.id, id)?
                    {
                        // Child publication can run between Stop acknowledgement and the closing checkpoint.
                        let exchange = match acknowledged_stop(id)? {
                            Some(exchange) => Some(exchange),
                            None => store.load_event_exchange_with_message_nodes(id)?,
                        };
                        interaction.extend(exchange);
                    }
                }
                if let Some((id, ExchangeState::Running | ExchangeState::Finalizing)) =
                    store.compaction_status_root(&source_session.id)?
                    && !interaction.iter().any(|exchange| exchange.id == id)
                {
                    let exchange = match acknowledged_stop(&id)? {
                        Some(exchange) => Some(exchange),
                        None if include_timeline => {
                            store.load_event_exchange_with_message_nodes(&id)?
                        }
                        None => store.load_exchange_metadata(&id)?,
                    };
                    if let Some(exchange) = exchange {
                        interaction.push(exchange);
                        interaction.sort_unstable_by_key(|exchange| exchange.ordinal);
                    }
                }
            }
            crate::session::questions::project(&mut interaction, &questions)?;
        }
        let plan_input = active_plan.as_ref().filter(|_| {
            !task
                .as_ref()
                .is_some_and(|task| task.status() == crate::session::tasks::TaskStatus::Paused)
        });
        let mut active_elicitation = plan_input
            .and_then(|plan| {
                plan.review_questions().map(|questions| ActiveElicitation {
                    owner: ElicitationOwner::PlanReview,
                    plan_id: Some(plan.id.clone()),
                    exchange_id: None,
                    elicitation: questions.clone(),
                })
            })
            .or_else(|| {
                plan_input.and_then(|plan| {
                    plan.elicitation
                        .clone()
                        .map(|elicitation| ActiveElicitation {
                            owner: ElicitationOwner::Plan,
                            plan_id: Some(plan.id.clone()),
                            exchange_id: None,
                            elicitation,
                        })
                })
            });
        if active_elicitation.is_none() {
            let interaction = if source_session.id == self.session_id {
                self.questions.latest_interaction()
            } else {
                store.latest_exchange_elicitation(&source_session.id)?
            };
            active_elicitation = interaction.map(|(exchange_id, elicitation)| ActiveElicitation {
                owner: ElicitationOwner::Interaction,
                plan_id: active_plan.as_ref().map(|plan| plan.id.clone()),
                exchange_id: Some(exchange_id),
                elicitation,
            });
        }
        let plan_list = if resident.is_some() {
            Vec::new()
        } else {
            store.list_plan(&source_session.id)?
        };
        let goal_execution = match task.map(|task| &task.workflow) {
            Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) => {
                Some(execution.record.clone())
            }
            _ => None,
        };
        let active_wait = metadata.active_wait.clone();
        let mut session_event_list = if include_timeline && !owned_timeline {
            store.list_session_event(&source_session.id)?
        } else {
            Vec::new()
        };
        // Queued exchanges can be newer than the exchange that owns execution. Match the
        // live-update path so a full refresh cannot briefly replace Working with Idle.
        let current = if matches!(source, SnapshotSource::Resident) {
            self.presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .unfinished_exchange()
                .cloned()
        } else {
            None
        };
        let status_exchange = opening.or(current.as_ref()).or_else(|| {
            interaction
                .iter()
                .rev()
                .find(|exchange| exchange.state() == crate::session::ExchangeState::Running)
                .or_else(|| {
                    interaction.iter().rev().find(|exchange| {
                        exchange.state() == crate::session::ExchangeState::Finalizing
                    })
                })
                .or_else(|| interaction.last())
        });
        let mut status = {
            // Use the owner's live clock for the selected exchange. A resident projection
            // that has yet to observe a committed close must not override that close.
            let presentation = if opening.is_none()
                && status_exchange.is_some()
                && source_session.id == self.session_id
            {
                Some(self.presentation.lock().map_err(|_| {
                    crate::HarnessError::Poisoned("session presentation lock poisoned")
                })?)
            } else {
                None
            };
            let exchange = status_exchange.map(|saved| {
                presentation
                    .as_ref()
                    .and_then(|projection| projection.live_exchange(&saved.id))
                    .filter(|live| live.state() == saved.state())
                    .unwrap_or(saved)
            });
            crate::session::state_machine::SessionPhase::resolve(
                active_plan.as_ref(),
                active_wait.as_ref(),
                exchange,
            )
        };
        let waiting = if matches!(
            status,
            crate::session::state_machine::SessionPhase::Idle
                | crate::session::state_machine::SessionPhase::Paused { .. }
        ) && let Some(exchange) = status_exchange
            .filter(|exchange| exchange.is_waiting() && !exchange.cancellation_requested)
        {
            super::continuation_policy::outstanding_deliverables(
                &self.check_runner,
                &self.pending,
                &exchange.id,
            )?
        } else {
            false
        };
        if waiting {
            status =
                crate::session::state_machine::SessionPhase::working_between_turns(status_exchange);
        }
        if task
            .as_ref()
            .is_some_and(|task| task.status() == crate::session::tasks::TaskStatus::Paused)
        {
            status = status.paused();
        }
        if let Some(execution) = goal_execution.as_ref() {
            status.apply_execution(execution);
        }
        let compaction_started_at = if source_session.id == self.session_id {
            metadata.compaction_started_at_ms
        } else {
            store.latest_session_compaction_start(&source_session.id)?
        };
        if let Some(started_at_ms) = compaction_started_at {
            status = crate::session::state_machine::SessionPhase::Compacting {
                started_at_ms,
                turn_waiting: status_exchange.is_some_and(|exchange| !exchange.is_finished()),
            };
        }
        if questions.required_pending()
            && !matches!(
                status,
                crate::session::state_machine::SessionPhase::Paused { .. }
            )
            && !status_exchange
                .is_some_and(|exchange| exchange.state() == crate::session::ExchangeState::Running)
        {
            status = crate::session::state_machine::SessionPhase::AwaitingInput {
                owner: ElicitationOwner::Interaction,
                plan_id: active_plan.as_ref().map(|plan| plan.id.clone()),
                exchange_id: questions
                    .questions
                    .iter()
                    .find(|question| {
                        question.pending()
                            && question.requirement
                                == crate::session::questions::QuestionRequirement::Required
                    })
                    .map(|question| question.exchange_id.clone()),
            };
        }
        let status = self.hand_off_phase(task, status)?.blocked_by(task);

        let agent_exchange_list = Vec::new();
        {
            session_event_list.retain(|event| {
                event.owner.exchange_id().is_none_or(|owner| {
                    interaction
                        .iter()
                        .chain(&agent_exchange_list)
                        .any(|exchange| exchange.id == owner)
                })
            });
        }
        let agent_summary = resident_agent_summary.unwrap_or_else(|| {
            let mut summary = agent_summaries(&agent_run_list, &agent_exchange_list);
            if let Some(projection) = &resident {
                for (id, facts) in &mut summary {
                    if let Some(previous) = projection.agent_summary.get(id) {
                        facts.clone_from(previous);
                    }
                }
            }
            summary
        });
        let exchange_id: std::collections::HashSet<_> = interaction
            .iter()
            .chain(&agent_exchange_list)
            .map(|exchange| exchange.id.as_str())
            .collect();
        let mut retired_task_notices = Vec::new();
        if owned_timeline {
            session_event_list = self.admission.task_notices(&exchange_id)?;
            retired_task_notices = self.admission.retired_task_notices()?;
        }
        let pending_approval = self.permission_coordinator.pending_presentations()?;
        let mut approval = Vec::new();
        for candidate in pending_approval {
            let Some(id) = candidate.exchange_id.as_deref() else {
                continue;
            };
            if exchange_id.contains(id)
                || (resident.is_some()
                    && candidate.execution_owner.session_id().as_str() == source_session.id)
                || (resident.is_none() && store.is_root_exchange(&source_session.id, id)?)
            {
                approval.push(candidate);
            }
        }
        let checks_running = active_check_run.is_some();
        let observed_agents = if source_session.id == self.session_id
            && (include_timeline || matches!(source, SnapshotSource::ClientState))
        {
            self.presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .observed_children()
        } else {
            Vec::new()
        };
        let status_state = if include_timeline {
            let agents = crate::session::updates::running_agents(&observed_agents, status_thoughts);
            Some(crate::session::updates::StatusState {
                id: format!("{}:status", source_session.id),
                status: status.clone(),
                status_thoughts,
                agents,
                checks,
            })
        } else {
            None
        };
        let timeline = if include_timeline {
            {
                // Indexed history pages project checks outside the exchanges retained here.
                check_history.retain(|run| {
                    run.owner
                        .exchange_id()
                        .is_none_or(|owner| exchange_id.contains(owner))
                });
            }
            let retired = TimelineProjector::retired_exchange_ids(
                interaction.iter().chain(&agent_exchange_list),
            );
            let timeline = TimelineProjector::build(TimelineProjection {
                interaction_list: interaction,
                plan_list: &plan_list,
                lifecycle_list: store.list_plan_lifecycle(&source_session.id)?,
                execution_list: store.list_plan_execution(&source_session.id)?,
                deviation_list: store.list_plan_deviation(&source_session.id)?,
                audit_list: store.list_plan_audit(&source_session.id)?,
                resolution_list: store.list_plan_resolution(&source_session.id)?,
                session_event_list,
                plan_file: &self.plan_file,
            })?;
            let mut timeline = TimelineProjector::with_history(timeline, check_history, &retired)?;
            for agent in &observed_agents {
                if let Some(TimelineEntry::Exchange {
                    agent_summaries, ..
                }) = timeline.iter_mut().find(|entry| {
                    matches!(entry, TimelineEntry::Exchange { exchange, .. }
                        if exchange.id == agent.parent_scope().exchange_id.as_str())
                }) {
                    let summary = crate::session::agents::summary::ChildSummary::observed(agent);
                    if let Some(existing) = agent_summaries
                        .iter_mut()
                        .find(|existing| existing.key == summary.key)
                    {
                        *existing = summary;
                    } else {
                        agent_summaries.push(summary);
                    }
                    agent_summaries.sort_by(|left, right| {
                        (left.started, &left.key).cmp(&(right.started, &right.key))
                    });
                }
            }
            timeline
        } else {
            Vec::new()
        };
        let prompt_recall = true;
        // Cancelled and rejected plans remain accessible from their transcript rows.
        let artifact: Vec<_> = if let Some(projection) = &resident {
            let mut artifacts = projection.artifacts.clone();
            self.admission.project_plan_artifacts(&mut artifacts)?;
            artifacts
        } else {
            plan_list
                .iter()
                .filter(|plan| {
                    !plan.working_path.is_empty()
                        && !matches!(plan.state, PlanState::Cancelled | PlanState::Rejected)
                })
                .map(ArtifactSummary::from)
                .collect()
        };
        if resident.is_none() && source_session.id == self.session_id {
            let mut projection = self
                .opening_projection
                .write()
                .map_err(|_| crate::HarnessError::Poisoned("opening projection lock poisoned"))?;
            if projection
                .as_ref()
                .is_none_or(|current| current.revision < revision)
            {
                let agent_revision = projection
                    .as_ref()
                    .map_or(revision, |current| current.agent_revision.max(revision));
                let summary = projection
                    .as_ref()
                    .filter(|current| current.agent_revision > revision)
                    .map_or_else(
                        || agent_summary.clone(),
                        |current| current.agent_summary.clone(),
                    );
                *projection = Some(Arc::new(OpeningProjection {
                    revision,
                    agent_revision,
                    settings: settings.clone(),
                    ask_model: ask_model.clone(),
                    artifacts: artifact.clone(),
                    agent_summary: summary,
                }));
            }
        }
        let permission_state = metadata.permission_state(
            &session,
            &settings,
            self.subagent_tools.load(Ordering::Relaxed),
            self.lsp.enabled(&source_session.id),
        );
        Ok(BrokerSnapshot {
            activity: self
                .activity
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone(),
            questions: self.questions.snapshot()?,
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
            checks_running,
            check_timing,
            automatic_checks,
            checks_deferred: self.completion_queue.deferred()?,
            active_check_run,
            session,
            capability: metadata.capability.clone(),
            no_checkpoint: metadata.no_checkpoint,
            // A restore still running owns its incomplete journal; only a stopped one needs recovery.
            restore_recovery: crate::session::checkpoints::RestoreJournal::interrupted(
                &store.objects,
                &source_session.id,
            )?
            .map(|progress| InterruptedRestore {
                applied: progress.applied,
                files: progress.files,
            }),
            active_plan,
            active_elicitation,
            artifact,
            timeline,
            status_state,
            retired_task_notices,
            status,
            timeline_revision: check_snapshot.revision,
            active_wait,
            prompt_recall,
            agent: AgentSnapshot {
                observed: observed_agents
                    .iter()
                    .map(super::ObservedTimeline::from)
                    .collect(),
                revision,
                runtime_epoch: self.runtime_epoch.clone(),
                summary: agent_summary,
                run: agent_run_list,
            },
            approval,
            observed_agents,
        })
    }

    /// Sample the unfinished exchange published by this owner.
    pub(crate) fn live_thread_exchange(
        &self,
    ) -> Result<Option<(String, crate::session::ExchangeState)>> {
        let presentation = self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        Ok(presentation
            .unfinished_exchange()
            .map(|exchange| (exchange.id.clone(), exchange.state())))
    }

    /// Sample status from this owner without opening a transcript or reading history.
    pub(crate) fn inline_thread_status(
        &self,
        width: &forge_buffer::width::WidthProfile,
    ) -> Result<Option<crate::session::presentation::session::InlineThreadStatus>> {
        self.presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .inline_thread_status(width)
    }

    pub(crate) fn latest_rollback_exchange(&self) -> Result<String> {
        let reply = saved::read(
            self.providers,
            &self.data_root,
            None,
            Some(&self.session_id),
            saved::SavedRequest::Session(saved::SessionRead::Exchanges),
            None,
        )?;
        let saved::SavedReply::Exchanges(mut exchanges) = reply else {
            crate::error::bail!("exchange history is unavailable")
        };
        Ok(exchanges
            .pop()
            .context("exchange history is empty")?
            .exchange
            .id)
    }

    /// Handles session queries and independent metadata writes without a provider turn lock.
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
                let store = crate::history::HistoryReader::current(&self.data_root)?;
                let task = store.read_snapshot(|| {
                    let session = store
                        .load_session(&self.session_id)?
                        .context("observed session is missing")?;
                    Ok(session.active_task)
                })?;
                ObservationReply::Task(task.map(Box::new))
            }
            RuntimeMethod::SessionList => ObservationReply::Sessions(
                self.list_session(
                    request
                        .decode_params::<Option<crate::protocol::session::ListSessions>>()?
                        .unwrap_or_default(),
                )?,
            ),
            RuntimeMethod::SessionRename => {
                ObservationReply::Renamed(Box::new(self.rename_session(request.decode_params()?)?))
            }
            RuntimeMethod::SessionDelete => ObservationReply::Deleted(
                self.delete_session(request.decode_params().context("session_id is required")?)?,
            ),
            RuntimeMethod::SessionExchangeRollbackPreview => {
                let store = crate::history::HistoryReader::current(&self.data_root)?;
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
            // Only the status read is a query; `continue` and `undo` run as owner commands.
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
                            &crate::history::HistoryReader::current(&self.data_root)?.objects,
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
            RuntimeMethod::PermissionsDocumentOpen => {
                ObservationReply::Permission(self.open_permission_document()?)
            }
            RuntimeMethod::PermissionsDocumentSave => {
                #[derive(Deserialize)]
                struct PermissionSource {
                    source: String,
                }
                let PermissionSource { source } = request.decode_params()?;
                ObservationReply::Permission(self.save_permission_document(&source)?)
            }
            _ => return Ok(None),
        };
        Ok(Some(result))
    }

    fn list_session(
        &self,
        params: crate::protocol::session::ListSessions,
    ) -> Result<Vec<crate::history::ListedSession>> {
        let store = crate::history::HistoryReader::current(&self.data_root)?;
        let session = store
            .load_session(&self.session_id)?
            .context("observed session is missing")?;

        store.list_user_session(
            params.scope,
            params
                .workspace
                .as_deref()
                .unwrap_or_else(|| std::path::Path::new(&session.workspace)),
        )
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

    fn open_permission_document(&self) -> Result<crate::protocol::settings::PermissionDocument> {
        let (path, source) = self
            .permission_store
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
            .open();
        Ok(crate::protocol::settings::PermissionDocument {
            path: path.into(),
            source,
        })
    }

    fn save_permission_document(
        &self,
        source: &str,
    ) -> Result<crate::protocol::settings::PermissionDocument> {
        self.permission_store
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
            .save(source)?;
        self.open_permission_document()
    }

    pub(crate) fn capture_plan_review(
        &self,
        plan_id: &str,
        expected_digest: &str,
    ) -> Result<crate::session::planning::review_source::PlanReviewSource> {
        let store = crate::history::HistoryReader::current(&self.data_root)?;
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
        let store = crate::history::HistoryReader::current(&self.data_root)?;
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
        let store = crate::history::HistoryReader::current(&self.data_root)?;
        let Some(execution) = store
            .list_plan_execution(&self.session_id)?
            .into_iter()
            .find(|execution| execution.plan_id == plan_id)
        else {
            return Ok(None);
        };
        let mut report = format!(
            "## {}: {:?}\n\nOriginal approved revision: {}. Current accepted revision: {}.\n\n### Semantic comparison\n\n",
            "Implement", execution.state, execution.original_revision, execution.revision
        );
        for (label, paths) in [
            ("Matched", &execution.progress.matched),
            ("Missing", &execution.progress.missing),
            ("Different", &execution.progress.different),
            ("Unverified", &execution.progress.unverified),
            ("Analyzer warning", &execution.progress.warning),
        ] {
            for path in paths {
                report.push_str(&format!("- {label}: {path}\n"));
            }
        }
        if !execution.findings.is_empty() {
            report.push_str("\n### Unresolved findings\n\n");
            for finding in &execution.findings {
                report.push_str(&format!("- {finding}\n"));
            }
        }
        report.push_str("\n### Revision history\n\n");
        for revision in &execution.revision_history {
            report.push_str(&format!(
                "- Revision {} · {} approval: {}\n",
                revision.revision, revision.approval, revision.reason
            ));
        }
        if let Some(reason) = &execution.pending_revision_reason {
            report.push_str(&format!("- Awaiting review: {reason}\n"));
        }
        let original = self.plan_file.read_submitted_document(
            &self.session_id,
            plan_id,
            execution.original_revision,
        )?;
        let current = self.plan_file.read_submitted_document(
            &self.session_id,
            plan_id,
            execution.revision,
        )?;
        let design = current
            .design
            .as_ref()
            .context("accepted execution plan has no declaration design")?;
        let delta =
            crate::session::planning::revision::DeclarationDelta::between(Some(&original), design)?;
        report.push_str("\n### Original approved to current accepted revision\n\n");
        if delta.document.is_empty() && delta.files.is_empty() {
            report.push_str("No revisions to the approved design.\n");
        } else {
            report.push_str(&format!(
                "```diff\n{}{}\n```\n",
                delta.document, delta.files
            ));
        }
        Ok(Some(report))
    }
}
