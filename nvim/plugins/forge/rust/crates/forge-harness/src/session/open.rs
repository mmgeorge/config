//! Open one session and install its provider, permissions, history and
//! timeline.

use {
  super::{
    *,
    checks::{CheckSupervisor, CheckSupervisorContext},
    command_records::CommandRecords,
    input::SessionInputQueue,
    output::SessionOutput,
    provider::submission::SubmissionStore,
    questions::SessionQuestions,
    timeline::SharedTimeline,
    tools::lsp::LspSelection,
  },
  crate::{
    history::{
      SessionMetadata, pending::PendingInputs,
      session::repository as session_history, writer::HistoryWriter,
    },
    plan::review_document::PlanReviewStore,
  },
  forge_history::session::row::SessionConfiguration,
};

/// Which conversation to open, and how it starts.
pub(crate) enum SessionOpening<'source> {
  /// Resolve a reference from another session without moving this one's
  /// workspace.
  Local,
  Resume,
  /// Resume for an attached editor, which starts the provider thread at once.
  Interactive,
  New {
    /// Inherit this session's settings if it uses the same provider.
    source: Option<&'source SessionDetails>,
    model: Option<NewSessionModel>,
    /// Save the session only once an attached editor has its provider thread.
    attached: bool,
  },
  /// Continue on another provider. The first turn carries the source
  /// transcript.
  Continue {
    source: &'source SessionDetails,
    model: Option<NewSessionModel>,
  },
  /// Discuss a line read-only, with the host's configured provider.
  InlineDiscussion {
    id: Uuid,
    name: String,
    reservation: &'source crate::history::thread::Reservation,
  },
  /// Reserve a fork and its queue. The copy decides whether it is saved.
  NativeFork(Box<ProvisionalFork>),
}

/// Open the session for `request`, then install its provider, permissions,
/// history and timeline.
///
/// One clock measures both the exchange's pauses and the elapsed labels in the
/// transcript, so a label can never be measured on a different timeline than
/// the duration it shows.
pub(super) fn open_with_clock(
  mut request: InitializeRequest,
  runtime: Arc<WorkspaceRuntime>,
  clock: Arc<dyn Clock>,
  mut opening: SessionOpening<'_>,
) -> Result<Execution> {
  edit_request(&mut request, &mut opening, &runtime)?;
  let interactive = matches!(
    opening,
    SessionOpening::Interactive
      | SessionOpening::NativeFork(_)
      | SessionOpening::New { attached: true, .. }
  );
  let explicit_resume = matches!(opening, SessionOpening::Resume | SessionOpening::Interactive)
    && request.session_id.is_some();
  let (inherited, previous_session, new_session_model) = match &mut opening {
    SessionOpening::New { source, model, .. } => (*source, None, model.take()),
    SessionOpening::Continue { source, model } => (None, Some(*source), model.take()),
    _ => (None, None, None),
  };
  let inherited = inherited.filter(|source| request.provider.kind.as_str() == source.provider);
  let discussion = match &opening {
    SessionOpening::InlineDiscussion {
      id, reservation, ..
    } => Some((*id, *reservation)),
    _ => None,
  };
  let native_fork = match &opening {
    SessionOpening::NativeFork(fork) => Some(fork),
    _ => None,
  };
  let data_root = PathBuf::from(&request.data_root);
  #[expect(
    clippy::disallowed_methods,
    reason = "the session owns its store and HistoryStore orders access behind its writer"
  )]
  let mut store = HistoryStore::open(&data_root)?;
  let workspace_kind = runtime.workspace_kind.clone();
  let workspace = match &workspace_kind {
    WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => {
      path.to_string_lossy().into_owned()
    },
  };
  let now_ms = clock.now_ms();
  let requested_new_session_name = request.new_session_name.as_deref().map(str::trim);
  let force_new_session = requested_new_session_name.is_some();
  let selected =
    if let Some(session_id) = request.session_id.as_deref().filter(|_| !force_new_session) {
      let selected =
        session_history::acquire_session_settings(&mut store, session_id, &request.client_id)?;
      request.provider = runtime.provider_launch(&selected.session.details.provider)?;
      Some(selected)
    }
    else {
      None
    };
  let provider_descriptor = runtime
    .providers
    .resolve(&request.provider.kind)?
    .descriptor();
  let workspace_settings = runtime
    .settings_cache
    .workspace(&workspace, request.provider.kind.as_str())?;
  let mut created_session = false;
  let selected = if let Some(fork) = native_fork {
    created_session = true;
    SessionMetadata::new(
      fork.pending.child.clone().with_task(None),
      fork.pending.record.child.settings.overrides(),
      false,
    )
  }
  else if let Some(selected) = selected {
    selected
  }
  else if let Some(source) = inherited {
    created_session = true;
    let child = new_session::from_source(
      source.clone(),
      workspace_settings.choice.as_ref(),
      &request.client_id,
      requested_new_session_name,
      now_ms,
      provider_descriptor.capability.native_compact,
    );
    SessionMetadata::new(child.with_task(None), None, true)
  }
  else {
    let latest_session = if force_new_session {
      None
    }
    else {
      session_history::acquire_latest_session(
        &mut store,
        &workspace,
        request.provider.kind.as_str(),
        &request.client_id,
      )?
    };
    if let Some(selected) = latest_session {
      crate::error::ensure!(
        selected.session.details.provider == request.provider.kind.as_str()
          && selected.session.details.purpose == crate::session::SessionPurpose::Chat,
        "selected conversation changed before acquisition"
      );
      selected
    }
    else {
      created_session = true;
      let preference = workspace_settings.choice.as_ref();
      let selection =
        crate::settings::InitialModel::inherit(request.model, request.effort, preference);
      let session_id = discussion
        .as_ref()
        .map_or_else(Uuid::new_v4, |(id, _)| *id)
        .to_string();
      let mut session = SessionDetails {
        aside: None,
        purpose: if discussion.is_some() {
          crate::session::SessionPurpose::InlineDiscussion
        }
        else {
          crate::session::SessionPurpose::Chat
        },
        primary_agent_id: forge_provider_api::identity::primary_agent_id(&session_id),
        id: session_id,
        name: requested_new_session_name.unwrap_or_default().to_owned(),
        workspace: workspace.clone(),
        provider: request.provider.kind.to_string(),
        provider_session_id: None,
        provider_checkpoint_id: None,
        settings: crate::session::EffectiveSettings {
          git_checkpoints_disabled: false,
          model: selection.model,
          model_label: selection.model_label,
          provider_label: provider_descriptor.label.clone(),
          resolved_model: None,
          effort: selection.effort,
          plan_executor: preference
            .as_ref()
            .map_or_else(Default::default, |value| value.plan_executor.clone()),
          approval_timeout: Default::default(),
          tool_timeout: Default::default(),
          context_window: selection.context_window,
          service_tier: selection.service_tier,
          access: Default::default(),
          shell: preference
            .as_ref()
            .map_or(Default::default(), |preference| preference.shell),
          approval_mode: ApprovalMode::Ask,
          native_fork: false,
          native_compact: provider_descriptor.capability.native_compact,
        },
        created_at_ms: now_ms,
        updated_at_ms: now_ms,
        lease_owner: None,
        context_usage: None,
      };
      session.acquire_lease(&request.client_id)?;
      SessionMetadata::new(session.with_task(None), None, previous_session.is_none())
    }
  };
  let SessionMetadata {
    session: SessionRecord { details: mut session, mut active_task },
    mut task_payload,
    mut overrides,
    repository_id,
    root_history,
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
    super::rollback_job::check_restore_journal(&store, &session.id)?;
    destination_repository = forge_history::session::row::repository_id(&workspace)?;
    if destination_repository.is_none() || repository_id != destination_repository {
      // The plan history remains readable, but its execution authority is
      // local.
      active_task = None;
      task_payload = None;
    }
    session.workspace.clone_from(&workspace);
    let preference = workspace_settings.choice.as_ref();
    session.settings.shell = preference
      .as_ref()
      .map(|value| value.shell)
      .unwrap_or_default();
    overrides =
      overrides.map(|settings| crate::settings::SessionOverrides::read(settings).for_destination());
  }
  if session.settings.provider_label.is_empty() {
    session.settings.provider_label = provider_descriptor.label.clone();
  }
  session.updated_at_ms = now_ms;
  let mut shared = workspace_settings.settings.clone();
  shared.desired.apply_session(
    &mut session.settings,
    &provider_descriptor.capability,
    overrides,
    if created_session || moved {
      crate::settings::SessionOrigin::Fresh
    }
    else {
      crate::settings::SessionOrigin::Resume
    },
  )?;
  if created_session && native_fork.is_none() {
    shared.apply_provider_defaults(&mut session.settings)?;
  }
  let new_session_model_verified = new_session_model.is_some();
  if let Some(model) = new_session_model {
    model.apply(&mut session);
  }
  let new_discussion =
    created_session && session.purpose == crate::session::SessionPurpose::InlineDiscussion;
  if new_discussion {
    session.settings.access.write_access = crate::session::WriteScope::Off;
  }
  if session.purpose == crate::session::SessionPurpose::InlineDiscussion
    && session.settings.access.write_access == crate::session::WriteScope::Off
  {
    session.settings.access.writable_directory.clear();
  }
  if new_discussion {
    provider_descriptor
      .capability
      .validate_access(&session.settings.access)
      .context("provider cannot enforce read-only discussion access")?;
  }
  let output = Arc::new(SessionOutput::new(&session.id)?);
  let approvals = Arc::new(Approvals::new(runtime.permission_store.clone()));
  approvals.configure_timeout(session.settings.approval_timeout)?;
  store.lock_session(&session.id, &request.client_id)?;
  let submission_store = SubmissionStore::open(&data_root)?;
  let provisional = interactive && created_session;
  if moved {
    session_history::resume_workspace(
      &mut store,
      &session,
      &request.client_id,
      &previous,
      destination_repository.as_deref(),
      active_task.is_none(),
    )?;
  }
  else if let Some((_, reservation)) = discussion {
    session_history::create_standalone_discussion(&mut store, &session, reservation)?;
  }
  else if let Some(source) = previous_session {
    // One transaction refuses a busy source and records the source as the fork
    // parent; the owned save that follows publishes the new session like any
    // other.
    session_history::create_cross_provider_fork(&mut store, &source.id, &session)?;
    store.save_session_details(&session)?;
  }
  else if created_session && !provisional {
    store.save_session_details(&session)?;
  }
  // Opening saved sessions must not turn their models into workspace defaults.
  let seed_preference = created_session
    && native_fork.is_none()
    && !new_session_model_verified
    && workspace_settings.choice.is_none()
    && session.purpose == crate::session::SessionPurpose::Chat;
  if seed_preference && !provisional {
    crate::history::preferences::seed_preference(
      &data_root,
      &session.workspace,
      &session.provider,
      &preference_for_session(&session.settings, None),
    )?;
  }
  let provider_runtime = runtime.provider_runtime(&request.provider, &session.id, None)?;
  let provider = provider_runtime.provider.clone();
  // Only an attached editor starts its binding immediately. Deferred owners
  // resolve resources at first use, after any intervening configuration
  // changes.
  if interactive {
    provider.seed_startup_resources(
      &session,
      runtime.settings_cache.clone(),
      workspace_settings,
      shared.desired.clone(),
    );
  }
  let mut capability = provider_descriptor.capability.clone();
  capability.native_fork = session.settings.native_fork || capability.native_fork;
  capability.native_compact = session.settings.native_compact || capability.native_compact;
  let task_checkpoint = match active_task.as_ref().map(|task| &task.workflow) {
    Some(crate::task::WorkflowSnapshot::Goal { goal }) => goal.workspace_checkpoint.as_ref(),
    Some(crate::task::WorkflowSnapshot::Implement { execution }) => {
      execution.record.baseline_checkpoint.as_ref()
    },
    Some(crate::task::WorkflowSnapshot::Plan { .. }) | None => None,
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
  let (following_usage, cold_check_setup) = if created_session {
    (None, None)
  }
  else {
    (
      crate::history::usage::following_session_metrics(&store, &session.id)?,
      store.follow_up_check_setup(&session.id)?,
    )
  };
  approvals.apply_write_scope(session.settings.access.write_access);
  let lsp = LspSelection::new(shared.desired.lsp_tools.unwrap_or(true));
  let timeline = Arc::new(SharedTimeline::new(SessionTimeline::with_clock(
    session.id.clone(),
    Arc::clone(&clock),
  )));
  if let Some(lineage) = native_fork
    .as_ref()
    .and_then(|fork| fork.pending.record.lineage(fork.pending.notice.clone()))
  {
    timeline.update(|timeline| {
      timeline.stage_fork_lineage(lineage);
      Ok(())
    })?;
  }
  let heading_display = shared.desired.heading_display();
  let workspace = Path::new(&session.workspace);
  let commands = Arc::new(CommandRecords::default());
  let history_writer = HistoryWriter::for_root(&data_root)?;
  let pending = Arc::new(PendingInputs::default());
  let inputs = Arc::new(SessionInputQueue::open(
    history_writer.clone(),
    &session.id,
    session.purpose == crate::session::SessionPurpose::InlineDiscussion,
    &submission_store,
    workspace,
    commands.clone(),
    pending.clone(),
  )?);
  let checks = CheckSupervisor::open(
    CheckSupervisorContext {
      executor: runtime.check_commands.clone(),
      session_id: session.id.clone(),
      data_root: data_root.clone(),
      workspace: workspace.to_path_buf(),
    },
    timeline.clone(),
    pending.clone(),
    output.clone(),
  )?;
  let files = Arc::new(PlanFileStore::with_syntax(&data_root, workspace, runtime.syntax.clone())?);
  let questions = Arc::new(SessionQuestions::open_session(
    &session.id,
    workspace,
    Some(question_revision),
    history_writer.clone(),
    pending.clone(),
  )?);
  history_writer.attach_pending(&session.id, &pending)?;
  let metadata = crate::history::session_lease::session_metadata_writer(
    &store,
    &session.id,
    &request.client_id,
  )?;
  let name = name::SessionName::new(metadata);
  let binding = Arc::new(provider::SessionProvider::new(provider_runtime, &session)?);
  let live_session = store.open_session(&session.id, active_task, task_payload)?;
  live_session.task_state()?;
  let state = Arc::new(SessionState {
    committed: live_session,
    approvals,
    submissions: submission_store,
    lsp,
    timeline,
    commands,
    history: history_writer,
    inputs,
    checks,
    files,
    questions,
    name,
    provider: binding,
    reviews: PlanReviewStore::default(),
    output,
    cancellation: Arc::new(TurnCancellation::new()),
    provider_slot: Arc::new(provider_slot::ProviderSlot::new()),
    command_lock: Arc::new(tokio::sync::Semaphore::new(1)),
    shutdown_failure: tokio::sync::watch::Sender::new(None),
    activity: RwLock::new(Default::default()),
    status_thoughts: AtomicBool::new(shared.desired.status_thoughts.unwrap_or(true)),
    subagent_tools: AtomicBool::new(shared.desired.subagent_tools.unwrap_or(true)),
    compaction_waiting: AtomicBool::new(false),
    check_editing: Arc::new(AtomicBool::new(shared.desired.check_editing.unwrap_or(false))),
    data_root,
    runtime_epoch: Uuid::new_v4().to_string(),
    snapshot_revision: AtomicU64::new(0),
    opening_state: RwLock::new(if created_session && (root_history || provisional) {
      Some(Arc::new(state::OpeningState::fresh(shared.desired.clone(), shared.ask_model()?)))
    }
    else {
      None
    }),
    reserved_session: RwLock::new(provisional.then(|| session.clone())),
    metadata: RwLock::new(state::SessionMetadata {
      revision: 0,
      capability: capability.clone(),
      manifest: None,
      no_checkpoint: !session.git_checkpoints_enabled()
        || matches!(workspace_kind, WorkspaceKind::Untracked(_)),
      context_usage: session.context_usage.clone(),
      compaction_started_at_ms: None,
    }),
  });
  // Decided once: only a chat forked to another provider ever owes a handoff,
  // so other sessions never read history while preparing a turn.
  let provider_fork = if root_history {
    false
  }
  else if created_session {
    previous_session.is_some()
  }
  else {
    crate::history::fork_handoff::is_cross_provider_fork(&store, &session.id)?
  };
  let live = Execution {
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
      session_history::cache_new_exchange_origin(&mut store, &session)?;
      None
    }
    else {
      session_history::load_exchange_origin(&mut store, &session.id)?
    },
    question_model: None,
    question_events: None,
    context_growth: Default::default(),
    compactions: Default::default(),
    state,
    checkpoint: match &workspace_kind {
      WorkspaceKind::Git(workspace) if session.git_checkpoints_enabled() => {
        Some(GitCheckpoint::new(workspace))
      },
      _ => None,
    },
    store,
    removed_exchange_id: None,
    client_id: request.client_id,
    info: session,
    capability,
    latest_manifest: None,
    last_settings_change: None,
    applied_settings_revision: None,
    goal_max_turns: request.goal_max_turns,
    event_sink: None,
    clock,
    exchange: None,
    edits: None,
    child_routes: Default::default(),
    task_checkpoint,
    planned_sources: HashMap::new(),
    recorded_plan_approval: None,
    following_usage,
    fork_checkpoint: None,
    cold_check_setup,
    resource_selection: provider_settings::ResourceSelection::from(&shared.desired),
    new_session_model_verified,
    configuration_readers: tokio::sync::watch::channel(()).0,
    session_updates: None,
    parent_input: Default::default(),
    submitted_attachments: Vec::new(),
  };
  let (initial_timeline, initial_status) =
    if created_session && (root_history || live.is_provisional()) {
      live.live_snapshot()?;
      (Vec::new(), None)
    }
    else {
      let snapshot = live.state.reconcile(
        &live.store,
        &live.info,
        super::exchange::timeline_updates::snapshot_metadata(&live),
        &[],
      )?;
      (snapshot.entries, Some(snapshot.status))
    };
  {
    live.state.timeline.with_display(heading_display, None, |timeline| {
      if root_history {
        timeline.mark_root_history();
      }
      if created_session && root_history {
        timeline.stage_empty_history(live.state.data_root.clone());
      }
      timeline.initialize_with_status(initial_timeline, initial_status)
    })?;
  }
  Ok(live)
}

/// Change the request to match a discussion or fork, which always creates its
/// own session.
fn edit_request(
  request: &mut InitializeRequest,
  opening: &mut SessionOpening<'_>,
  runtime: &WorkspaceRuntime,
) -> Result<()> {
  match opening {
    SessionOpening::InlineDiscussion { name, .. } => {
      request.session_id = None;
      request.new_session_name = Some(std::mem::take(name));
    },
    SessionOpening::NativeFork(fork) => {
      let child = &fork.pending.child;
      request.session_id = None;
      request.new_session_name = Some(child.name.clone());
      request.provider = runtime.provider_launch(&child.provider)?;
    },
    _ => {},
  }
  Ok(())
}
