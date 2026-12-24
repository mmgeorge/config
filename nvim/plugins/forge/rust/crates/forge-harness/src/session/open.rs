//! Open one session and install its provider, permissions, history and timeline.

use super::*;
use crate::history::SessionMetadata;
use forge_history::session::row::SessionConfiguration;

/// Select how to create a conversation, including when its initial history becomes durable.
pub(crate) enum NewSessionOpening<'source> {
    /// Reserve the conversation until the interactive native binding can acquire it.
    Attached(Option<&'source SessionInfo>),
    /// Insert the conversation immediately, inheriting settings from the optional source.
    Immediate(Option<&'source SessionInfo>),
    /// Begin on a different provider with fresh permissions and the source transcript handoff.
    Continue(&'source SessionInfo),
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
    Background(Arc<std::sync::Mutex<SessionTimeline>>),
}

/// Acquire the session lease and create the state the runner needs.
pub(super) fn open(
    mut request: InitializeRequest,
    runtime: Arc<WorkspaceRuntime>,
    clock: Arc<dyn Clock>,
    mut opening: SessionOpening<'_>,
) -> Result<Session> {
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
    // One clock measures both the exchange's pauses and the elapsed labels in the transcript,
    // so a label can never be measured on a different timeline than the duration it shows.
    let startup_started = std::time::Instant::now();
    let mut startup_timing = SessionStartupTiming::default();
    let data_root = PathBuf::from(&request.data_root);
    #[expect(
        clippy::disallowed_methods,
        reason = "the session owns its store and HistoryStore orders access behind its writer"
    )]
    let mut store = HistoryStore::open(&data_root)?;
    startup_timing.database_open_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
    let workspace_kind = runtime.workspace_kind.clone();
    let workspace = match &workspace_kind {
        WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => {
            path.to_string_lossy().into_owned()
        }
    };
    let now_ms = clock.now_ms();
    let approvals = Arc::new(Approvals::new(Arc::clone(
        &runtime.permission_store,
    )));
    let requested_new_session_name = request.new_session_name.as_deref().map(str::trim);
    let force_new_session = requested_new_session_name.is_some();
    let selected =
        if let Some(session_id) = request.session_id.as_deref().filter(|_| !force_new_session) {
            let selected = store.acquire_session_settings(session_id, &request.client_id)?;
            crate::error::ensure!(
                selected.session.background == request.background,
                "Background and interactive sessions cannot share a provider conversation"
            );
            if request.background {
                crate::error::ensure!(
                    selected.session.provider == request.provider.kind.as_str(),
                    "session uses a different configured provider"
                );
            }
            request.provider = runtime.provider_launch(&selected.session.provider)?;
            Some(selected)
        } else {
            None
        };
    let provider_descriptor = runtime
        .providers
        .resolve(&request.provider.kind)?
        .descriptor();
    let mut workspace_settings = runtime
        .settings_cache
        .workspace(&workspace, request.provider.kind.as_str())?;
    let mut created_session = false;
    let mut selected = if let Some(fork) = native_fork {
        created_session = true;
        SessionMetadata::new(
            fork.pending.child.clone(),
            fork.pending.record.child.settings.overrides(),
            false,
        )
    } else if let Some(selected) = selected {
        selected
    } else if let Some(source) = inherited {
        created_session = true;
        let child = new_session::from_source(
            source.clone(),
            workspace_settings.choice.as_ref(),
            &request.client_id,
            requested_new_session_name,
            now_ms,
            provider_descriptor.capability.native_compact,
        );
        SessionMetadata::new(child, None, true)
    } else {
        let latest_session = if force_new_session {
            None
        } else {
            store.acquire_latest_session(
                &workspace,
                request.provider.kind.as_str(),
                &request.client_id,
            )?
        };
        if let Some(selected) = latest_session {
            crate::error::ensure!(
                !selected.session.background
                    && selected.session.provider == request.provider.kind.as_str()
                    && selected.session.purpose
                        == crate::session::SessionPurpose::Chat,
                "selected conversation changed before acquisition"
            );
            selected
        } else {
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
            let mut session = SessionInfo {
                aside: None,
                git_checkpoints_disabled: false,
                purpose: if discussion.is_some() {
                    crate::session::SessionPurpose::InlineDiscussion
                } else {
                    crate::session::SessionPurpose::Chat
                },
                primary_agent_id: forge_thread_identity::primary_agent_id(&session_id),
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
            };
            session.acquire_lease(&request.client_id)?;
            SessionMetadata::new(session, None, continuation.is_none())
        }
    };
    startup_timing.session_selected_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
    if selected.pending_configuration && store.recover_configuration_intent(&selected.session.id)? {
        selected = store.acquire_session_settings(&selected.session.id, &request.client_id)?;
        workspace_settings = runtime
            .settings_cache
            .workspace(&workspace, &selected.session.provider)?;
    }
    let SessionMetadata {
        mut session,
        mut overrides,
        repository_id,
        root_history,
        pending_configuration: _,
        question_revision,
    } = selected;
    let moved = !crate::workspace::same(&session.workspace, &workspace);
    let mut destination_repository = None;
    let previous = session.workspace.clone();
    if moved {
        crate::error::ensure!(
            explicit_resume && session.purpose == crate::session::SessionPurpose::Chat,
            "session uses a different workspace"
        );
        Session::check_restore_journal(&store, &session.id)?;
        destination_repository = forge_history::session::row::repository_id(&workspace)?;
        if destination_repository.is_none() || repository_id != destination_repository {
            // The plan history remains readable, but its execution authority is local.
            session.active_task = None;
        }
        session.workspace.clone_from(&workspace);
        let preference = workspace_settings.choice.as_ref();
        session.shell = preference
            .as_ref()
            .map(|value| value.shell)
            .unwrap_or_default();
        overrides = overrides
            .map(|settings| crate::settings::SessionOverrides::read(settings).for_destination());
    }
    if session.provider_label.is_empty() {
        session.provider_label = provider_descriptor.label.clone();
    }
    session.updated_at_ms = now_ms;
    let mut shared = workspace_settings.catalog.settings.clone();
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
    approvals.configure_timeout(&session.id, session.approval_timeout)?;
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
        store.create_standalone_discussion(&session, reservation)?;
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
        && session.purpose == crate::session::SessionPurpose::Chat;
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
            goal.workspace_checkpoint.as_ref()
        }
        Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) => {
            execution.record.baseline_checkpoint.as_ref()
        }
        Some(crate::session::tasks::WorkflowSnapshot::Plan { .. }) | None => None,
    };
    let task_checkpoint = task_checkpoint
        .map(|id| -> Result<_> {
            let mut checkpoint = store
                .load_checkpoint(id)?
                .with_context(|| format!("workspace checkpoint {id} is missing"))?;
            checkpoint.id.clone_from(id);
            Ok(Arc::new(checkpoint))
        })
        .transpose()?;
    session.active_task = None;
    let (following_usage, cold_check_setup) = if created_session {
        (None, None)
    } else {
        (
            store.following_session_metrics(&session.id)?,
            store.follow_up_check_setup(&session.id)?,
        )
    };
    approvals.apply_write_scope(&session.id, session.access.write_access);
    startup_timing.permissions_loaded_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
    runtime
        .lsp
        .set_enabled(&session.id, shared.desired.lsp_tools.unwrap_or(true));
    let timeline = if let SessionOpening::Background(timeline) = &opening {
        Arc::clone(timeline)
    } else {
        Arc::new(std::sync::Mutex::new(SessionTimeline::with_clock(
            session.id.clone(),
            Arc::clone(&clock),
        )))
    };
    if let Some(lineage) = native_fork
        .as_ref()
        .and_then(|fork| fork.pending.record.lineage(fork.pending.notice.clone()))
    {
        SessionTimeline::lock(&timeline)?.stage_fork_lineage(lineage);
    }
    let heading_display = shared.desired.heading_display();
    let commands = crate::session::command_records::CommandRecords::default();
    let history_writer = crate::history::writer::HistoryWriter::for_root(&data_root)?;
    let input = Arc::new(crate::session::input::SessionInputQueue::open(
        history_writer.clone(),
        &session.id,
        session.purpose == crate::session::SessionPurpose::InlineDiscussion,
        &submission_store,
        Path::new(&session.workspace),
        commands.clone(),
    )?);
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
        Arc::clone(&timeline),
        Some(Arc::clone(&input.pending)),
    )?;
    let mut plan_file = PlanFileStore::new(&data_root, &session.workspace)?;
    plan_file.analysis = Arc::new(crate::session::planning::analysis::PlanAnalysisCache::new(
        Some(runtime.syntax.clone()),
    ));
    let plan_file = Arc::new(plan_file);
    let questions = Arc::new(crate::session::questions::SessionQuestions::open_session(
        runtime.providers,
        &data_root,
        &session.id,
        Path::new(&session.workspace),
        created_session,
        Some(question_revision),
        commands.clone(),
        history_writer.clone(),
        Arc::clone(&input.pending),
    )?);
    history_writer.attach_pending(&session.id, &input.pending)?;
    let observer = Arc::new(observation::SessionObserver {
        providers: runtime.providers,
        timeline,
        input,
        activity: RwLock::new(Default::default()),
        questions,
        session_cache: if created_session {
            store.new_session_cache(&session.id)?
        } else {
            store.session_cache(&session.id)?
        },
        input_schedule: tokio::sync::watch::channel(Default::default()).0,
        lsp: runtime.lsp.clone(),
        status_thoughts: AtomicBool::new(shared.desired.status_thoughts.unwrap_or(true)),
        subagent_tools: AtomicBool::new(shared.desired.subagent_tools.unwrap_or(true)),
        compaction_waiting: AtomicBool::new(false),
        check_editing: Arc::new(AtomicBool::new(
            shared.desired.check_editing.unwrap_or(false),
        )),
        session_events: RwLock::new(
            provider_runtime.event_queue(&provider::SessionId::from(session.id.as_str()))?,
        ),
        data_root,
        session_id: session.id.clone(),
        runtime_epoch: Uuid::new_v4().to_string(),
        session_metadata: store.session_metadata_writer(&session.id, &request.client_id)?,
        name_target: std::sync::Mutex::new(None),
        snapshot_revision: AtomicU64::new(0),
        opening_state: RwLock::new(if created_session && (root_history || provisional) {
            Some(Arc::new(observation::OpeningState::fresh(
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
            no_checkpoint: !session.git_checkpoints_enabled()
                || matches!(workspace_kind, WorkspaceKind::Untracked(_)),
            context_usage: session.context_usage.clone(),
            compaction_started_at_ms: None,
        }),
        plan_file,
        approvals,
        check_runner,
    });
    startup_timing.services_created_ms = startup_started.elapsed().as_secs_f64() * 1000.0;
    // Decided once: only a chat forked to another provider ever owes a handoff, so other
    // sessions never read history while preparing a turn.
    let provider_fork = if root_history {
        false
    } else if created_session {
        continuation.is_some()
    } else {
        store.is_continuation(&session.id)?
    };
    let mut live = Session {
        source_locations: request.source_locations,
        runtime,
        provider_fork,
        provisional: provisional.then_some(ProvisionalSession {
            seed_preference,
            fork: match opening {
                SessionOpening::NativeFork(fork) => Some(fork),
                _ => None,
            },
        }),
        previous_workspace: if created_session {
            store.cache_new_exchange_origin(&session)?;
            None
        } else {
            store.load_exchange_origin(&session.id)?
        },
        question_model: None,
        question_discussion: false,
        question_events: None,
        tasks: Arc::new(crate::session::tasks::SessionTasks::new(
            observer.session_cache.clone(),
            commands,
        )?),
        submission_store,
        context_growth: Default::default(),
        compactions: Default::default(),
        observer,
        checkpoint: match &workspace_kind {
            WorkspaceKind::Git(workspace) if session.git_checkpoints_enabled() => {
                Some(GitCheckpoint::new(workspace))
            }
            _ => None,
        },
        store,
        check_setup: false,
        removed_exchange_id: None,
        client_id: request.client_id,
        provider_runtime,
        info: session,
        capability,
        latest_manifest: None,
        last_settings_change: None,
        goal_max_turns: request.goal_max_turns,
        plan_review: Arc::new(
            crate::session::planning::review_document::PlanReviewStore::default(),
        ),
        event_sink: None,
        clock,
        exchange_runtime: None,
        workspace_baseline: None,
        reported_edits: None,
        child_routes: Default::default(),
        task_checkpoint,
        stopped_exchange: None,
        recorded_plan_approval: None,
        following_usage,
        fork_checkpoint: None,
        cold_check_setup,
        turn_settlement: Default::default(),
        mcp_notice: HashMap::new(),
        reported_skill_overrides: HashSet::new(),
        resource_selection: provider_settings::ResourceSelection::from(&shared.desired),
        new_session_model_verified,
        configuration_readers: tokio::sync::watch::channel(()).0,
        session_updates: None,
        history_writer,
        parent_input: Default::default(),
        submitted_attachments: Vec::new(),
        turn_cancellation: Arc::new(TurnCancellation::new()),
        startup_timing,
    };
    live.refresh_input_schedule()?;
    let (initial_timeline, initial_status) = if created_session && (root_history || live.is_provisional()) {
        live.observer.publish_live(&live)?;
        (Vec::new(), None)
    } else {
        let (entries, status) = live.observer.reconcile(&live, &[])?.into_timeline();
        (entries, Some(status))
    };
    live.startup_timing.timeline_loaded_ms =
        startup_started.elapsed().as_secs_f64() * 1000.0;
    {
        let mut timeline = SessionTimeline::lock_for_display(
            &live.observer.timeline, heading_display, None,
        )?;
        if root_history {
            timeline.mark_root_history();
        }
        if created_session && root_history {
            timeline.stage_empty_history(live.observer.data_root.clone());
        }
        if timeline.revision() == 0 {
            timeline.initialize_with_status(initial_timeline, initial_status)?;
        } else {
            timeline.reconcile(initial_timeline, initial_status)?;
        }
    }
    live.startup_timing.presentation_initialized_ms =
        startup_started.elapsed().as_secs_f64() * 1000.0;
    let timing = &live.startup_timing;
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
            session_id = live.observer.session_id(),
            phase,
            elapsed_ms,
            duration_ms = elapsed_ms - previous
        );
        previous = elapsed_ms;
    }
    Ok(live)
}
