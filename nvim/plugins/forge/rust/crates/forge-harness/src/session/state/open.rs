//! Open one session and install its provider, permissions, history and presentation.

use super::*;
use forge_history::session::row::SessionConfiguration;

/// Select how to create a conversation, including when its initial history becomes durable.
pub(crate) enum NewSessionOpening<'source> {
    /// Reserve the conversation until the interactive native binding can acquire it.
    Attached(Option<&'source HarnessSession>),
    /// Insert the conversation immediately, inheriting settings from the optional source.
    Immediate(Option<&'source HarnessSession>),
    /// Begin on a different provider with fresh permissions and the source transcript handoff.
    Continue(&'source HarnessSession),
}

pub(super) enum SessionOpening<'source> {
    Local,
    Resume,
    Interactive,
    New {
        opening: NewSessionOpening<'source>,
        model: Option<NewSessionModel>,
    },
    InlineDiscussion {
        id: Uuid,
        reservation: &'source crate::history::thread::Reservation,
    },
    NativeFork(Box<ProvisionalFork>),
    Background(Arc<std::sync::Mutex<SessionPresentation>>),
}

/// Acquire the session lease and create the state the runner needs.
pub(super) fn open(
    mut request: InitializeRequest,
    runtime: Arc<SessionRuntime>,
    clock: Arc<dyn Clock>,
    mut opening: SessionOpening<'_>,
) -> Result<SessionState> {
    let interactive = matches!(
        opening,
        SessionOpening::Interactive
            | SessionOpening::NativeFork(_)
            | SessionOpening::New {
                opening: NewSessionOpening::Attached(_),
                ..
            }
    );
    let explicit_resume = matches!(
        opening,
        SessionOpening::Resume | SessionOpening::Interactive
    ) && request.session_id.is_some()
        && !request.background;
    let (source, new_session_model) = match &mut opening {
        SessionOpening::New {
            opening: NewSessionOpening::Attached(source) | NewSessionOpening::Immediate(source),
            model,
        } => (*source, model.take()),
        SessionOpening::New { model, .. } => (None, model.take()),
        _ => (None, None),
    };
    let inherited = source.filter(|source| request.provider.kind.as_str() == source.provider);
    let (discussion, continuation) = match &opening {
        SessionOpening::New {
            opening: NewSessionOpening::Continue(source),
            ..
        } => (None, Some(*source)),
        SessionOpening::InlineDiscussion { id, reservation } => (Some((*id, *reservation)), None),
        _ => (None, None),
    };
    let native_fork = match &opening {
        SessionOpening::NativeFork(fork) => Some(fork),
        _ => None,
    };
    // One clock measures both the exchange's pauses and the labels the presentation renders,
    // so a label can never be measured on a different timeline than the duration it shows.
    let startup_started = std::time::Instant::now();
    let mut startup_timing = SessionStartupTiming::default();
    let data_root = PathBuf::from(&request.data_root);
    #[expect(
        clippy::disallowed_methods,
        reason = "the session owns its store and SqliteStore orders access behind its writer"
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
    let permission_coordinator = Arc::new(PermissionCoordinator::new(permission_store.clone()));
    let requested_new_session_name = request.new_session_name.as_deref().map(str::trim);
    let force_new_session = requested_new_session_name.is_some();
    let selected =
        if let Some(session_id) = request.session_id.as_deref().filter(|_| !force_new_session) {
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
                fork.pending.child.clone(),
                fork.pending.record.child.settings.overrides(),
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
                                access: Default::default(),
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
        SessionState::check_restore_journal(&store, &session.id)?;
        destination_repository = forge_history::session::row::repository_id(&workspace)?;
        let source_repository = store.session_repository(&session.id)?;
        if destination_repository.is_none() || source_repository != destination_repository {
            // The plan history remains readable, but its execution authority is local.
            session.active_task = None;
        }
        session.workspace.clone_from(&workspace);
        let preference = workspace_settings.choice.as_ref();
        session.shell = preference
            .as_ref()
            .map(|value| value.shell)
            .unwrap_or_default();
    }
    if session.provider_label.is_empty() {
        session.provider_label = provider_descriptor.label.clone();
    }
    session.updated_at_ms = now_ms;
    let mut shared = workspace_settings.catalog.settings.clone();
    if moved {
        overrides = store.destination_overrides(&session.id)?;
    }
    shared.desired.apply_session(
        &mut session,
        &provider_descriptor.capability,
        overrides,
        if created_session || moved {
            crate::settings::SessionOrigin::Fresh
        } else {
            crate::settings::SessionOrigin::Resume
        },
    )?;
    if created_session && native_fork.is_none() && !request.background {
        shared.apply_provider_defaults(&mut session, workspace_settings.choice.as_ref())?;
    }
    let new_session_model_verified = new_session_model.is_some();
    if let Some(model) = new_session_model {
        model.apply(&mut session);
    }
    let new_discussion =
        created_session && session.purpose == crate::session::SessionPurpose::InlineDiscussion;
    if request.background || new_discussion {
        session.access.write_access = crate::session::WriteScope::Off;
    }
    if session.purpose == crate::session::SessionPurpose::InlineDiscussion
        && session.access.write_access == crate::session::WriteScope::Off
    {
        session.access.writable_directory.clear();
    }
    if new_discussion {
        provider_descriptor
            .capability
            .validate_access(&session.access)
            .context("provider cannot enforce read-only discussion access")?;
    }
    permission_coordinator.configure_timeout(&session.id, session.approval_timeout)?;
    startup_timing.settings_applied_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
    store.lock_session(&session.id, &request.client_id)?;
    let submission_store = crate::session::provider::submission::SubmissionStore::open(&data_root)?;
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
    // Opening saved sessions must not turn their models into workspace defaults.
    let seed_preference = created_session
        && native_fork.is_none()
        && !new_session_model_verified
        && workspace_settings.choice.is_none()
        && !request.background
        && session.purpose == crate::session::SessionPurpose::Conversation;
    if seed_preference && !provisional {
        crate::history::preferences::seed_preference(
            &data_root,
            &session.workspace,
            &session.provider,
            &preference_for_session(&session, None),
        )?;
    }
    let provider_runtime = runtime.provider_runtime(&request.provider, &session.id, None)?;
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
        Some(crate::session::tasks::WorkflowSnapshot::Goal { goal }) => {
            goal.observed_checkpoint.as_ref()
        }
        Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) => {
            execution.record.baseline_checkpoint.as_ref()
        }
        Some(crate::session::tasks::WorkflowSnapshot::Plan { .. }) | None => None,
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
            store.follow_up_check_setup(&session.id)?,
        )
    };
    let agent_registry = AgentRegistry::from_run_list(Vec::new());
    let runs = agent_registry.list();
    let saved_agent_summary = agent_summaries(&runs, &[]);
    permission_coordinator.apply_write_scope(&session.id, session.access.write_access);
    startup_timing.permissions_loaded_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
    runtime
        .lsp
        .set_enabled(&session.id, shared.desired.lsp_tools.unwrap_or(true));
    let presentation = if let SessionOpening::Background(presentation) = &opening {
        Arc::clone(presentation)
    } else {
        Arc::new(std::sync::Mutex::new(SessionPresentation::with_clock(
            session.id.clone(),
            Arc::clone(&clock),
        )))
    };
    if let Some(lineage) = native_fork
        .as_ref()
        .and_then(|fork| fork.pending.record.lineage(fork.pending.notice.clone()))
    {
        presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .stage_fork_lineage(lineage);
    }
    let heading_display = shared.desired.heading_display();
    let check_runner = crate::session::checks::CheckSupervisor::open(
        crate::session::checks::CheckSupervisorContext {
            executor: runtime.check_commands.clone(),
            session_id: session.id.clone(),
            data_root: data_root.clone(),
            workspace: PathBuf::from(&session.workspace),
            root: crate::history::state::directory(&data_root)
                .join(&session.id)
                .join("checks"),
        },
        Arc::clone(&presentation),
    )?;
    let mut plan_file = PlanFileStore::new(&data_root, &session.workspace)?;
    plan_file.analysis = Arc::new(crate::session::planning::analysis::PlanAnalysisCache::new(
        Some(runtime.syntax.clone()),
    ));
    let plan_file = Arc::new(plan_file);
    let questions = Arc::new(crate::session::questions::QuestionController::open_session(
        runtime.providers,
        &data_root,
        &session.id,
        Path::new(&session.workspace),
        created_session,
        Some(question_revision),
    )?);
    let input = Arc::new(crate::session::input::SessionInputQueue::open(
        &data_root,
        &session.id,
        session.purpose == crate::session::SessionPurpose::InlineDiscussion,
        &submission_store,
        Path::new(&session.workspace),
    )?);
    let history_writer = crate::history::writer::HistoryWriter::for_root(&data_root)?;
    let pending = history_writer.attach_pending(&session.id, input.changed.clone())?;
    check_runner.attach_delivery(Arc::clone(&pending));
    questions.attach_delivery(Arc::clone(&pending));
    let observer = Arc::new(observation::SessionObserver {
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
        subagent_tools: AtomicBool::new(shared.desired.subagent_tools.unwrap_or(true)),
        compaction_waiting: AtomicBool::new(false),
        check_editing: Arc::new(AtomicBool::new(
            shared.desired.check_editing.unwrap_or(false),
        )),
        completion_queue: crate::session::checks::CompletionQueue::new(input),
        session_events: RwLock::new(
            provider_runtime
                .execution
                .observer(crate::session::provider::ThreadOwner::root(&session.id))?,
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
    let mut session_state = SessionState {
        source_locations: request.source_locations,
        runtime: runtime.clone(),
        providers: runtime.providers,
        provider_fork,
        provisional: provisional.then_some(ProvisionalSession {
            seed_preference,
            fork: match opening {
                SessionOpening::NativeFork(fork) => Some(fork),
                _ => None,
            },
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
        task_controller: Arc::new(crate::session::tasks::SessionTaskController::new(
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
        check_runner,
        check_setup: false,
        retracted_exchange_id: None,
        workspace_kind,
        data_root,
        client_id: request.client_id,
        provider_runtime,
        session,
        capability,
        latest_manifest: None,
        configuration_identity: None,
        goal_max_turns: request.goal_max_turns,
        permission_store,
        permission_coordinator,
        trace,
        plan_review: Arc::new(
            crate::session::planning::review_document::PlanReviewStore::default(),
        ),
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
        agent_registry,
        saved_agent_summary,
        mcp_notice: HashMap::new(),
        reported_skill_overrides: HashSet::new(),
        resource_selection: configuration::ResourceSelection::from(&shared.desired),
        new_session_model_verified,
        configuration_readers: tokio::sync::watch::channel(()).0,
        presentation,
        prompt_admission: None,
        input_submission: None,
        input_purpose: crate::session::input::InputPurpose::User,
        input_wakeup: None,
        history_writer,
        pending,
        active_wait_projection: None,
        parent_input: Default::default(),
        submitted_attachments: Vec::new(),
        turn_cancellation: Arc::new(TurnCancellation::new()),
        startup_timing,
    };
    session_state.refresh_input_schedule()?;
    let initial_snapshot = if created_session && (root_history || session_state.is_provisional()) {
        session_state.observer.publish_resident(&session_state)?
    } else {
        session_state.observer.reconcile(&session_state, &[])?
    };
    let initial_timeline = initial_snapshot.timeline;
    let initial_status = initial_snapshot.status_state;
    session_state.startup_timing.timeline_loaded_ms =
        startup_started.elapsed().as_secs_f64() * 1000.0;
    {
        let mut presentation = session_state
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
        if root_history {
            presentation.mark_root_history();
        }
        if created_session && root_history {
            presentation.stage_empty_history(session_state.data_root.clone());
        }
        presentation.set_heading_display(heading_display)?;
        if presentation.revision() == 0 {
            presentation.initialize_with_status(initial_timeline, initial_status)?;
        } else {
            presentation.reconcile_with_status(initial_timeline, initial_status)?;
        }
    }
    session_state.startup_timing.presentation_initialized_ms =
        startup_started.elapsed().as_secs_f64() * 1000.0;
    let timing = &session_state.startup_timing;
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
            session_id = session_state.observer.session_id(),
            phase,
            elapsed_ms,
            duration_ms = elapsed_ms - previous
        );
        previous = elapsed_ms;
    }
    Ok(session_state)
}
