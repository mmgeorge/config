use super::*;

pub(crate) struct InputReadiness {
    pub session: crate::storage::admission::AdmissionSession,
    pub has_elicitation: bool,
    pub has_approval: bool,
    pub checks_running: bool,
    pub native_steer: bool,
}

impl InputReadiness {
    /// Get the facts that hold a queued message back from starting a turn of its own.
    pub(crate) fn turn_offer_gates(&self) -> crate::exchange::TurnOfferGates {
        crate::exchange::TurnOfferGates {
            checks_running: self.checks_running,
            has_approval: self.has_approval,
            has_elicitation: self.has_elicitation,
        }
    }
}

/// Shares durable queries and published transient state without acquiring the execution owner.
pub(crate) struct BrokerObserver {
    pub(super) presentation: Arc<std::sync::Mutex<SessionPresentation>>,
    pub(crate) input: Arc<crate::input::SessionInputQueue>,
    pub(crate) pending: Arc<crate::storage::pending_messages::PendingInbox>,
    pub(crate) activity: RwLock<crate::exchange::ActivitySnapshot>,
    pub(crate) questions: Arc<crate::question::QuestionController>,
    pub(crate) admission: Arc<crate::storage::admission::SessionAdmission>,
    pub(crate) input_schedule: tokio::sync::watch::Sender<crate::session::InputSchedule>,
    pub(super) lsp: Arc<crate::tools::lsp::LspService>,
    pub(crate) status_thoughts: AtomicBool,
    /// A caller's compaction is accepted and has not started its attempt. The session owner
    /// keeps this current; the idle status reads as a hand-off while it holds.
    pub(crate) compaction_waiting: AtomicBool,
    pub(crate) check_editing: Arc<AtomicBool>,
    pub(crate) completion_queue: crate::checks::CompletionQueue,
    pub(crate) session_events:
        RwLock<Arc<crate::provider::session_execution::SessionObservationInbox>>,
    pub(super) data_root: PathBuf,
    pub(super) session_id: String,
    pub(super) session_metadata: crate::storage::lifecycle::SessionMetadataWriter,
    pub(super) runtime_epoch: String,
    pub(super) snapshot_revision: AtomicU64,
    pub(super) metadata: RwLock<ObservationMetadata>,
    pub(super) opening_projection: RwLock<Option<Arc<OpeningProjection>>>,
    pub(crate) plan_file: Arc<PlanFileStore>,
    pub(super) permission_coordinator: Arc<PermissionCoordinator>,
    pub(super) permission_store: Arc<RwLock<PermissionStore>>,
    pub(super) agent_coordinator: Arc<crate::agent::AgentCoordinator>,
    pub(super) check_runner: Arc<crate::checks::CheckSupervisor>,
    pub(super) trace: Arc<TraceStore>,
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
    access_preference: Option<crate::session::AccessPolicy>,
    artifacts: Vec<ArtifactSummary>,
    agent_summary: std::collections::HashMap<String, Value>,
}

enum SnapshotSource<'exchange> {
    Timeline { retained: &'exchange [String] },
    OwnedTimeline { retained: &'exchange [String] },
    Opening(&'exchange Exchange),
    Resident,
    ClientState,
}

impl BrokerObserver {
    /// Read the portable choices carried by this session's execution state.
    pub(super) fn resident_settings(&self) -> Result<crate::settings::PortableSettings> {
        self.opening_projection
            .read()
            .map_err(|_| anyhow::anyhow!("opening projection lock poisoned"))?
            .as_ref()
            .map(|projection| projection.settings.clone())
            .context("session opening projection has not been initialized")
    }

    /// Read the most recent context measurement published by this runtime owner.
    pub(crate) fn context_usage(&self) -> Result<Option<crate::session::ContextUsage>> {
        let metadata = self
            .metadata
            .read()
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?;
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
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?;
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
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?;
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
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?;
        Ok(metadata.capability.native_steer)
    }

    /// Get the bounded internal check route installed by the session exchange owner.
    pub(crate) fn check_owner_sender(&self) -> Result<crate::checks::owner::CheckOwnerSender> {
        self.check_runner.owner_sender()
    }

    /// Get the current owner observation generation.
    pub(crate) fn session_events(
        &self,
    ) -> Arc<crate::provider::session_execution::SessionObservationInbox> {
        self.session_events
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Install a replacement only after the previous observer has drained.
    pub(crate) fn replace_session_events(
        &self,
        inbox: Arc<crate::provider::session_execution::SessionObservationInbox>,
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
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?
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
        task: Option<&crate::task::Task>,
        status: crate::session::state_machine::SessionPhase,
    ) -> Result<crate::session::state_machine::SessionPhase> {
        use crate::session::state_machine::{SessionPhase, WorkflowActivity};
        // A reviewer's recorded execution decision is the hand-off to implementation.
        if matches!(status, SessionPhase::AwaitingPlanReview { .. })
            && let Some(task) = task
            && crate::task::command::SessionCommand::recorded_acceptance(task).is_some()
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
            == crate::exchange::ActivityPhase::Unavailable;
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
        let task_successor = crate::exchange::task_successor_pending(
            task,
            &input,
            &self.questions,
            gates,
            |turn| self.admission.task_source_complete(turn),
        )?;
        let activity = match task_successor {
            Some(crate::exchange::TaskSuccessor::Turn) => WorkflowActivity::HandingOff,
            None if crate::exchange::successor_turn_pending(input, &self.questions, gates)? => {
                WorkflowActivity::HandingOff
            }
            None => return Ok(status),
        };
        Ok(hand_off(activity))
    }
    pub(crate) fn session_id(&self) -> &str {
        &self.session_id
    }
    /// Renames the owning session without waiting for the provider turn.
    pub(super) fn rename_session(&self, params: Value) -> Result<(Value, Vec<SessionEvent>)> {
        let session_id = required_text(&params, "session_id")?;
        anyhow::ensure!(
            session_id == self.session_id,
            "session rename must target the owning broker"
        );
        let name = required_text(&params, "name")?.trim().to_owned();
        let session = self.session_metadata.rename(
            &name,
            params.get("expected_name").and_then(Value::as_str),
            SystemClock.now_ms(),
        )?;
        Ok((serde_json::to_value(session)?, Vec::new()))
    }

    /// Deletes an inactive session while retaining its ownership lock through cleanup.
    pub(super) fn delete_session(&self, params: Value) -> Result<(Value, Vec<SessionEvent>)> {
        let session_id = required_text(&params, "session_id")?;
        anyhow::ensure!(
            session_id != self.session_id,
            "cannot delete the active session"
        );
        let mut store = crate::storage::writer::HistoryWriter::lease_for(&self.data_root)?;
        let session =
            super::SessionNotFound::require(store.load_session(&session_id)?, &session_id)?;
        store.delete_session_with(&session_id, || self.plan_file.delete_session(&session.id))?;
        Ok((
            json!({ "deleted": session_id, "provider_session_preserved": true }),
            Vec::new(),
        ))
    }

    /// Reads an immutable submitted declaration without acquiring execution ownership.
    pub(super) fn read_plan_declaration(
        &self,
        params: Value,
    ) -> Result<(Value, Vec<SessionEvent>)> {
        let plan_id = required_text(&params, "plan_id")?;
        let path = required_text(&params, "path")?;
        let revision: u32 =
            serde_json::from_value(params.get("revision").context("missing revision")?.clone())?;
        let baseline = params
            .get("baseline")
            .and_then(Value::as_bool)
            .unwrap_or(false);
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let plan = store
            .load_plan(&plan_id)?
            .context("plan artifact not found")?;
        anyhow::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        let document =
            self.plan_file
                .read_submitted_document(&self.session_id, &plan_id, revision)?;
        let design = document
            .design
            .context("plan has no declaration snapshot")?;
        let text = if params
            .get("document")
            .and_then(Value::as_bool)
            .unwrap_or(false)
        {
            design
                .document
                .sections()
                .into_iter()
                .find(|section| section.title == path)
                .context("unknown plan overview section")?
                .text
        } else if baseline {
            crate::plan::calls::present(
                &path,
                &design
                    .baseline
                    .get(&path)
                    .context("declaration baseline not found")?
                    .text,
                design
                    .baseline_calls
                    .get(&path)
                    .map(Vec::as_slice)
                    .unwrap_or_default(),
            )?
            .declaration
            .text
            .clone()
        } else {
            let parsed = design.parsed()?;
            crate::plan::calls::present(
                &path,
                parsed
                    .proposed
                    .get(&path)
                    .context("proposed declaration not found")?,
                parsed
                    .proposed_calls
                    .get(&path)
                    .map(Vec::as_slice)
                    .unwrap_or_default(),
            )?
            .declaration
            .text
            .clone()
        };
        Ok((
            json!({ "text": text, "path": path, "revision": revision, "baseline": baseline }),
            Vec::new(),
        ))
    }

    /// Persists conversation-scoped check editing without starting or interrupting a turn.
    pub(crate) fn set_check_editing(&self, enabled: bool) -> Result<Value> {
        let session = crate::storage::HistoryReader::current(&self.data_root)?
            .load_session(&self.session_id)?
            .context("observed session is missing")?;
        let mut settings = crate::settings::SettingsStore::open(&self.data_root)?;
        settings.patch(
            crate::settings::SettingTarget {
                scope: crate::settings::SettingScope::Session,
                workspace: &session.workspace,
                session: &session.id,
            },
            &crate::settings::PortableSettings {
                check_editing: Some(enabled),
                ..Default::default()
            },
        )?;
        self.check_editing.store(enabled, Ordering::Release);
        Ok(json!({"check_editing": enabled}))
    }

    /// Reverse the persisted tui-test setting using the session owner's current selection.
    pub(crate) fn toggle_tui_test(&self) -> Result<bool> {
        let session = crate::storage::HistoryReader::current(&self.data_root)?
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
            .map_err(|_| anyhow::anyhow!("opening projection lock poisoned"))?;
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
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        self.read_snapshot_from(&store, source)
    }

    fn read_snapshot_from(
        &self,
        store: &SqliteStore,
        source: SnapshotSource<'_>,
    ) -> Result<BrokerSnapshot> {
        let revision = self.snapshot_revision.fetch_add(1, Ordering::Relaxed) + 1;
        store.read_snapshot(|| {
            let mut session = store
                .load_session(&self.session_id)?
                .context("observed session is missing")?;
            let metadata = self
                .metadata
                .read()
                .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?
                .clone();
            session.context_usage = metadata.context_usage.clone();
            let agents = load_agent_registry(store, &session.id)?.list();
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
        let summary = broker
            .agent_exchange_catalog
            .summaries(&run, &broker.child_exchange_runtime_by_agent);
        let mut projection = self
            .opening_projection
            .write()
            .map_err(|_| anyhow::anyhow!("opening projection lock poisoned"))?;
        if let Some(projection) = projection.as_mut()
            && projection.agent_revision < revision
        {
            let projection = Arc::make_mut(projection);
            projection.agent_revision = revision;
            projection.agent_summary.clone_from(&summary);
        }
        Ok(AgentSnapshot {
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
        let summary = (broker.session.id == self.session_id).then(|| {
            broker
                .agent_exchange_catalog
                .summaries(&agents, &broker.child_exchange_runtime_by_agent)
        });
        let result = self.build(
            &broker.store,
            &session,
            &metadata,
            agents,
            summary,
            revision,
            source,
        )?;
        if broker.session.id == self.session_id {
            let mut published = self
                .metadata
                .write()
                .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?;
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
        resident_agent_summary: Option<std::collections::HashMap<String, Value>>,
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
                    .map_err(|_| anyhow::anyhow!("opening projection lock poisoned"))?
                    .clone()
                    .context("session opening projection has not been initialized")?,
            )
        } else {
            None
        };
        let status_thoughts = self.status_thoughts.load(Ordering::Relaxed);
        let mut session = source_session.clone();
        let (settings, ask_model, access_preference) = if let Some(projection) = &resident {
            (
                projection.settings.clone(),
                projection.ask_model.clone(),
                projection.access_preference.clone(),
            )
        } else {
            let store = crate::settings::SettingsStore::read_only(&self.data_root)?;
            let snapshot = store.get(&session.workspace, &session.id, &session.provider)?;
            let ask_model = snapshot.ask_model()?;
            // The Permissions tab shows the session's own choice or the access it opened with.
            let access = store
                .layer_settings(
                    crate::settings::SettingScope::Session,
                    &session.workspace,
                    &session.id,
                )?
                .access;
            (snapshot.desired, ask_model, access)
        };
        let check_timing = settings.check_timing.unwrap_or_default();
        let automatic_checks = settings.automatic_checks_enabled();
        session.approval_timeout = self.permission_coordinator.approval_timeout(&session.id)?;
        let task = source_session.active_task.as_ref();
        let active_plan = match task.map(|task| &task.workflow) {
            Some(crate::task::WorkflowSnapshot::Plan { plan }) => Some(plan.artifact.clone()),
            Some(crate::task::WorkflowSnapshot::Implement { .. })
                if source_session.id == self.session_id =>
            {
                self.admission.runtime()?.active_plan.as_deref().cloned()
            }
            Some(crate::task::WorkflowSnapshot::Implement { execution }) => {
                store.load_plan(&execution.record.plan_id)?
            }
            _ => None,
        };
        if let Some(plan) = active_plan.as_ref() {
            self.trace.record(
                &source_session.id,
                "snapshot_plan_state",
                plan_trace_fields(plan),
            );
        }
        let questions = self.questions.snapshot()?;
        let check_snapshot = self.check_runner.snapshot()?;
        let mut check_history = check_snapshot.history;
        let checks = check_snapshot.status;
        let active_check_run = checks
            .as_ref()
            .and_then(crate::checks::CheckStatus::first_running)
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
                    .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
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
            crate::question::project(&mut interaction, &questions)?;
        }
        let plan_input = active_plan.as_ref().filter(|_| {
            !task
                .as_ref()
                .is_some_and(|task| task.status() == crate::task::TaskStatus::Paused)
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
            Some(crate::task::WorkflowSnapshot::Implement { execution }) => {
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
                .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
                .unfinished_exchange()
                .cloned()
        } else {
            None
        };
        let status_exchange = opening.or(current.as_ref()).or_else(|| {
            interaction
                .iter()
                .rev()
                .find(|exchange| exchange.state() == crate::exchange::ExchangeState::Running)
                .or_else(|| {
                    interaction.iter().rev().find(|exchange| {
                        exchange.state() == crate::exchange::ExchangeState::Finalizing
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
                Some(
                    self.presentation
                        .lock()
                        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?,
                )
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
        let running_children = self.agent_coordinator.visible_active_count();
        let waiting = if matches!(
            status,
            crate::session::state_machine::SessionPhase::Idle
                | crate::session::state_machine::SessionPhase::Paused { .. }
        ) && let Some(exchange) = status_exchange
            .filter(|exchange| exchange.is_waiting() && !exchange.cancellation_requested)
        {
            super::continuation_policy::outstanding_deliverables(
                &self.agent_coordinator,
                &self.check_runner,
                &self.pending,
                &exchange.id,
            )?
        } else {
            false
        };
        if waiting
            || (status == crate::session::state_machine::SessionPhase::Idle
                && running_children > 0
                && !status_exchange.is_some_and(|exchange| {
                    exchange.is_finished() && exchange.cancellation_requested
                }))
        {
            status =
                crate::session::state_machine::SessionPhase::working_between_turns(status_exchange);
        }
        // Children that still run keep the session from reading Paused, as in the live status,
        // which also applies the pause after it names the running agents.
        if task
            .as_ref()
            .is_some_and(|task| task.status() == crate::task::TaskStatus::Paused)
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
                .is_some_and(|exchange| exchange.state() == crate::exchange::ExchangeState::Running)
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
                                == crate::question::QuestionRequirement::Required
                    })
                    .map(|question| question.exchange_id.clone()),
            };
        }
        let status = self
            .hand_off_phase(task, status)?
            .blocked_by(task)
            .preparing_fork(&source_session.provider_fork_state);
        self.trace.record(
            &source_session.id,
            "status_projected",
            json!({ "session_id": source_session.id, "status": status }),
        );

        let agent_exchange_list = if resident.is_some() {
            Vec::new()
        } else {
            store.list_session_agent_exchange_metadata(&source_session.id, &agent_run_list)?
        };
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
                agent_run_list: agent_run_list.clone(),
                agent_exchange_list,
                session_event_list,
                plan_file: &self.plan_file,
            })?;
            let mut timeline = TimelineProjector::with_history(timeline, check_history, &retired)?;
            let agents = crate::timeline::running_agents(&timeline, status_thoughts);
            timeline.push(TimelineEntry::Status {
                checks,
                agents,
                status_thoughts,
                id: format!("{}:status", source_session.id),
                created_at_ms: 0,
                status: status.clone(),
            });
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
                .map_err(|_| anyhow::anyhow!("opening projection lock poisoned"))?;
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
                    access_preference: access_preference.clone(),
                    artifacts: artifact.clone(),
                    agent_summary: summary,
                }));
            }
        }
        Ok(BrokerSnapshot {
            activity: self
                .activity
                .read()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone(),
            questions: self.questions.snapshot()?,
            ask_model,
            access_preference: access_preference.unwrap_or_else(|| session.access.clone()),
            access_abbreviation: session.access.abbreviation().into(),
            subagent_tools: self.agent_coordinator.enabled(),
            subagent_limit: self.agent_coordinator.subagent_limit(),
            lsp_tools: self.lsp.enabled(&source_session.id),
            session_tools: settings.session_tools.unwrap_or(true),
            status_thoughts,
            show_token_usage: settings.show_token_usage,
            show_transcript_guides: settings.show_transcript_guides.unwrap_or(true),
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
            restore_recovery: crate::checkpoint::RestoreJournal::interrupted(
                &store.objects,
                &source_session.id,
            )?
            .map(|progress| json!({"applied":progress.applied,"files":progress.files})),
            active_plan,
            active_elicitation,
            artifact,
            timeline,
            retired_task_notices,
            status,
            timeline_revision: check_snapshot.revision,
            active_wait,
            prompt_recall,
            agent: AgentSnapshot {
                revision,
                runtime_epoch: self.runtime_epoch.clone(),
                summary: agent_summary,
                run: agent_run_list,
            },
            approval,
            observed_agents: Vec::new(),
        })
    }

    /// Handles session queries and independent metadata writes without a provider turn lock.
    pub(crate) fn query(&self, method: RuntimeMethod, params: Value) -> Result<Option<Value>> {
        let result = match method {
            RuntimeMethod::SessionStateGet => serde_json::to_value(self.client_snapshot()?)?,
            RuntimeMethod::SessionTaskGet => {
                let store = crate::storage::HistoryReader::current(&self.data_root)?;
                let task = store.read_snapshot(|| {
                    let session = store
                        .load_session(&self.session_id)?
                        .context("observed session is missing")?;
                    Ok(session.active_task)
                })?;
                serde_json::to_value(task)?
            }
            RuntimeMethod::SessionList => self.list_session(params)?.0,
            RuntimeMethod::SessionRename => self.rename_session(params)?.0,
            RuntimeMethod::SessionDelete => self.delete_session(params)?.0,
            RuntimeMethod::SessionExchangeRollbackPreview => {
                let store = crate::storage::HistoryReader::current(&self.data_root)?;
                let id = required_text(&params, "preview_id")?;
                crate::checkpoint::RestorePreview::load(&store.objects, &self.session_id, &id)?
                    .summary(params.get("offset").and_then(Value::as_u64).unwrap_or(0) as usize)
            }
            // Only the status read is a query; `continue` and `undo` run as owner commands.
            RuntimeMethod::SessionExchangeRecovery => {
                match params.get("action").and_then(Value::as_str) {
                    None | Some("status") => crate::checkpoint::RestoreJournal::status(
                        &crate::storage::HistoryReader::current(&self.data_root)?.objects,
                        &self.session_id,
                    )?,
                    Some("continue" | "undo") => return Ok(None),
                    Some(_) => anyhow::bail!("unknown restore recovery action"),
                }
            }
            RuntimeMethod::SessionPlanDeclarationGet => self.read_plan_declaration(params)?.0,
            RuntimeMethod::SessionPlanList => self.list_replanning_choices()?.0,
            RuntimeMethod::SessionPlanGet => self.plan(params)?,
            RuntimeMethod::SessionExchangeList => self.list_exchange_review(&params)?,
            RuntimeMethod::SessionExchangeAnswerGet => self.exchange_answer(&params)?,
            RuntimeMethod::SessionStatusQuestionList => self.status_question_list(params)?,
            RuntimeMethod::SessionStatusQuestionSave => self.status_question_save(params)?,
            RuntimeMethod::SessionPromptHistoryRecord => self.record_prompt_history(params)?.0,
            RuntimeMethod::SessionPromptHistoryRecall => self.recall_prompt_history(params)?,
            RuntimeMethod::PermissionsDocumentOpen => self.open_permission_document()?.0,
            RuntimeMethod::PermissionsDocumentSave => self.save_permission_document(params)?.0,
            _ => return Ok(None),
        };
        Ok(Some(result))
    }

    /// Reads a submitted plan without selecting or resuming its owning task.
    pub(super) fn plan(&self, params: Value) -> Result<Value> {
        let plan_id = required_text(&params, "plan_id")?;
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let plan = store
            .load_plan(&plan_id)?
            .context("plan artifact not found")?;
        anyhow::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        anyhow::ensure!(plan.review_digest.is_some(), "plan has no submitted review");
        if let Some(revision) = params.get("revision").filter(|value| !value.is_null()) {
            let revision: u32 = serde_json::from_value(revision.clone())?;
            let stranded = plan.state == PlanState::Accepted
                && !store
                    .list_plan_execution(&self.session_id)?
                    .iter()
                    .any(|execution| execution.plan_id == plan.id);
            if revision != plan.model_revision
                || (plan.state != PlanState::AwaitingReview && !stranded)
            {
                let source = self.capture_plan_revision(&plan.id, revision)?;
                let mut historical = serde_json::to_value(&plan)?;
                historical["title"] = json!(source.document.title);
                historical["working_path"] = json!(source.path);
                historical["document_version"] = json!(source.document.version);
                historical["model_revision"] = json!(revision);
                historical["historical_revision"] = json!(revision);
                historical["review_digest"] =
                    json!(crate::plan::digest(&serde_json::to_vec(&source.document)?));
                return Ok(historical);
            }
        }
        Ok(serde_json::to_value(plan)?)
    }

    pub(super) fn list_session(&self, params: Value) -> Result<(Value, Vec<SessionEvent>)> {
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let session = store
            .load_session(&self.session_id)?
            .context("observed session is missing")?;
        let scope = params
            .get("scope")
            .and_then(Value::as_str)
            .unwrap_or("repo");
        let session = if scope == "all" {
            store.list_user_session(None)?
        } else {
            let workspace = params
                .get("workspace")
                .and_then(Value::as_str)
                .map(Path::new)
                .map(crate::workspace::resolve)
                .transpose()?
                .map(|kind| match kind {
                    WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => {
                        path.to_string_lossy().into_owned()
                    }
                })
                .unwrap_or_else(|| session.workspace.clone());
            store.list_user_session(Some(&workspace))?
        };
        Ok((serde_json::to_value(session)?, Vec::new()))
    }

    /// Read inline links for one worktree and base.
    pub(super) fn status_question_list(&self, params: Value) -> Result<Value> {
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        Ok(serde_json::to_value(store.status_question_list(
            &self.session_id,
            serde_json::from_value(params)?,
        )?)?)
    }

    /// Save a link in the current session.
    pub(super) fn status_question_save(&self, params: Value) -> Result<Value> {
        let store = crate::storage::writer::HistoryWriter::lease_for(&self.data_root)?;
        store.status_question_save(
            &self.session_id,
            serde_json::from_value(params)?,
            SystemClock.now_ms(),
        )?;
        Ok(json!({ "saved": true }))
    }

    /// Read the answer and progress of the exchange opened by one queued input.
    pub(super) fn exchange_answer(&self, params: &Value) -> Result<Value> {
        use crate::turn::{MessageDelivery, MessageKind, MessageState};

        let input_id = required_text(params, "input_id")?;
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let Some(exchange) = store.load_input_exchange(&self.session_id, &input_id)? else {
            return Ok(Value::Null);
        };
        let session = store
            .load_session(&self.session_id)?
            .context("observed session is missing")?;
        let model = exchange
            .turn
            .iter()
            .rev()
            .find_map(|turn| turn.resolved_model())
            .map_or(session.model.as_str(), |model| model.model_id.as_str());
        let state = exchange.state();
        let answer = (state == crate::exchange::ExchangeState::Complete).then(|| {
            exchange
                .turn
                .iter()
                .flat_map(|turn| turn.messages())
                .filter(|message| {
                    message.kind() == MessageKind::Assistant
                        && message.delivery() == MessageDelivery::Final
                        && message.state() == MessageState::Completed
                        && !message.text().trim().is_empty()
                })
                .map(|message| message.text())
                .collect::<Vec<_>>()
                .join("\n\n")
        });
        let failure = exchange.finalization_error.clone().or_else(|| {
            exchange
                .turn
                .iter()
                .rev()
                .find_map(|turn| turn.errors().last())
                .map(ToString::to_string)
        });
        let thought = super::review_question::answer_thought(
            &exchange.id,
            self.status_thoughts
                .load(Ordering::Relaxed)
                .then(|| exchange.latest_reasoning_summary())
                .flatten(),
        )?;
        Ok(json!({
            "exchange_id": exchange.id, "state": state,
            "model": model, "model_label": session.model_label.filter(|_| model == session.model),
            "effort": session.effort, "service_tier": session.service_tier,
            "thought": thought,
            "activity": super::review_question::CommentAnswerActivity::from_exchange(&exchange),
            "answer": answer, "failure": failure,
        }))
    }

    /// List exchange boundaries for Undo or settled turn boundaries for Fork.
    pub(super) fn list_exchange_review(&self, params: &Value) -> Result<Value> {
        let fork_picker = match params.get("picker") {
            None => false,
            Some(picker) if picker == "fork" => true,
            Some(_) => anyhow::bail!("unrecognized session.exchange.list picker"),
        };
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let session = store
            .load_session(&self.session_id)?
            .context("observed session is missing")?;
        let interaction_list = store.list_exchange_metadata(&session.id)?;
        let capability = self
            .metadata
            .read()
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?
            .capability
            .clone();
        let provider = crate::exchange::rollback::RewindProvider {
            label: &session.provider_label,
            capability: &capability,
            native_history: session.provider_session_id.is_some(),
            newest_session_compaction_ms: store.newest_session_compaction(&session.id)?,
        };
        if fork_picker {
            let mut choices = Vec::new();
            for exchange in &interaction_list {
                if exchange.disposition() != crate::exchange::HistoryDisposition::Current {
                    continue;
                }
                for (index, turn) in exchange.turn.iter().enumerate() {
                    if turn.completed_at_ms().is_none() {
                        continue;
                    }
                    let turn_id = turn.provider().scope.turn_id.as_str();
                    let unavailable =
                        provider.fork_turn_unavailable(&interaction_list, exchange, turn);
                    choices.push(crate::exchange::rollback::ForkTurnReview {
                        id: &exchange.id,
                        ordinal: exchange.ordinal,
                        turn_id,
                        turn_ordinal: index + 1,
                        opening: &exchange.opening,
                        prompt: &exchange.prompt,
                        elapsed_ms: turn.duration_ms(),
                        fork_unavailable: unavailable,
                    });
                }
            }
            return Ok(serde_json::to_value(choices)?);
        }
        Ok(serde_json::to_value(
            crate::exchange::rollback::ExchangeRollbackReview::list(
                SystemClock.now_ms(),
                interaction_list,
                &store.list_plan(&session.id)?,
                &provider,
            ),
        )?)
    }

    /// Retain an authored draft and acknowledge it after the history transaction commits.
    pub(super) fn record_prompt_history(
        &self,
        params: Value,
    ) -> Result<(Value, Vec<SessionEvent>)> {
        let mut store = crate::storage::writer::HistoryWriter::lease_for(&self.data_root)?;
        let draft: crate::attachment::PromptDraft = serde_json::from_value(params)?;
        store.record_prompt_history(&self.session_id, self.input.workspace(), &draft)?;
        let result = { json!({ "recorded": true }) };
        Ok((result, Vec::new()))
    }

    /// Read the latest draft older than the supplied cursor, regardless of its owning session.
    pub(super) fn recall_prompt_history(&self, params: Value) -> Result<Value> {
        #[derive(serde::Deserialize)]
        struct RecallRequest {
            before: Option<String>,
        }
        let request: RecallRequest = serde_json::from_value(params)?;
        let before = request
            .before
            .as_deref()
            .map(|value| -> Result<i64> {
                let order = value
                    .parse::<i64>()
                    .context("invalid prompt recall cursor")?;
                anyhow::ensure!(
                    order > 0 && order.to_string() == value,
                    "invalid prompt recall cursor"
                );
                Ok(order)
            })
            .transpose()?;
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let entry = store
            .recall_event_prompt(before)?
            .map(|(order, draft)| json!({ "cursor": order.to_string(), "draft": draft }));
        Ok(json!({ "entry": entry }))
    }

    pub(super) fn open_permission_document(&self) -> Result<(Value, Vec<SessionEvent>)> {
        let (path, source) = self
            .permission_store
            .read()
            .map_err(|_| anyhow::anyhow!("permission store lock poisoned"))?
            .open();
        Ok((json!({ "path": path, "source": source }), Vec::new()))
    }

    pub(super) fn save_permission_document(
        &self,
        params: Value,
    ) -> Result<(Value, Vec<SessionEvent>)> {
        let source = required_text(&params, "source")?;
        self.permission_store
            .write()
            .map_err(|_| anyhow::anyhow!("permission store lock poisoned"))?
            .save(&source)?;
        self.open_permission_document()
    }

    pub(super) fn list_replanning_choices(&self) -> Result<(Value, Vec<SessionEvent>)> {
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let session = store
            .load_session(&self.session_id)?
            .context("observed session is missing")?;
        let mut choices = Vec::new();
        for session in [&session] {
            let execution = store.list_plan_execution(&session.id)?;
            for plan in store.list_plan(&session.id)? {
                if plan.model_revision == 0
                    && !self.plan_file.authoring_has_draft(&session.id, &plan.id)?
                {
                    continue;
                }
                choices.push(PlanChoice {
                    implemented: execution.iter().any(|record| {
                        record.plan_id == plan.id && record.state == PlanExecutionState::Complete
                    }),
                    digest: plan.review_digest.clone(),
                    id: plan.id,
                    created_at_ms: plan.created_at_ms,
                    title: plan.title,
                    session_name: session.name.clone(),
                    revision_count: plan.model_revision,
                    state: plan.state,
                });
            }
        }
        Ok((serde_json::to_value(choices)?, Vec::new()))
    }

    pub(crate) fn capture_plan_review(
        &self,
        plan_id: &str,
        expected_digest: &str,
    ) -> Result<crate::plan::review_source::PlanReviewSource> {
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        anyhow::ensure!(
            !plan_id.is_empty() && plan_id.len() <= 256,
            "invalid plan identity"
        );
        let plan = store
            .load_plan(plan_id)?
            .context("plan review record is missing")?;
        anyhow::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        anyhow::ensure!(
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
    ) -> Result<crate::plan::review_source::PlanReviewSource> {
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let plan = store
            .load_plan(plan_id)?
            .context("plan artifact not found")?;
        anyhow::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        anyhow::ensure!(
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
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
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
        let delta = crate::plan::revision::DeclarationDelta::between(Some(&original), design)?;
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

#[derive(Serialize)]
struct PlanChoice {
    id: String,
    created_at_ms: i64,
    title: String,
    session_name: String,
    revision_count: u32,
    implemented: bool,
    state: PlanState,
    digest: Option<String>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::state_machine::SessionPhase;

    #[test]
    fn client_snapshot_keeps_live_status_and_recall_without_indexed_timeline() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let mut broker =
            crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
        let (mut exchange, _, _, _) =
            broker.stage_interaction_for_turn("Working prompt", "Fixture", true, 100, None)?;

        {
            broker
                .store
                .save_allocated_exchange_opening(&mut exchange, None, None)?;
        }
        let notice = SessionEventRecord {
            id: "prior-task-progress".to_owned(),
            session_id: broker.session.id.clone(),
            owner: crate::timeline::TimelineOwner::session(&broker.session.id),
            created_at_ms: 10,
            detail: SessionEventKind::TaskAdvancement {
                message: "Prior task progress".into(),
            },
        };
        broker.store.save_session_event(&notice)?;
        broker.store.record_prompt_history(
            &broker.session.id,
            std::path::Path::new(&broker.session.workspace),
            &crate::attachment::PromptDraft {
                text: "Recalled prompt".into(),
                attachments: Vec::new(),
            },
        )?;

        let full = broker.observer.snapshot()?;
        assert!(full.timeline.iter().any(|entry| entry.id() == notice.id));
        assert!(matches!(full.status, SessionPhase::Working { .. }));
        let full_published = broker.snapshot()?;
        let client = broker.observer.client_snapshot()?;
        let published = broker.observer.publish_client_snapshot(&broker)?;
        assert!(client.timeline.is_empty());
        assert!(published.timeline.is_empty());
        let full = serde_json::to_value(full)?;
        let client = serde_json::to_value(client)?;
        let published = serde_json::to_value(published)?;
        let full_published = serde_json::to_value(full_published)?;
        for response in [&client, &published] {
            assert_eq!(response["status"], full["status"]);
        }
        assert_eq!(client["session"], full["session"]);
        assert_eq!(published["session"], full_published["session"]);
        {
            for snapshot in [full, client, published] {
                assert_eq!(snapshot["prompt_recall"], true);
                assert!(snapshot.get("prompt_history").is_none());
            }
        }
        Ok(())
    }
}
