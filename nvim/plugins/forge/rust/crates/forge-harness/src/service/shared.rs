use super::*;
use crate::broker::observation::saved;
use crate::protocol::thread::{ArchiveThread, GetThreadStatus, OpenThread, OpenedThread};
use forge_provider_api::capability::CapabilityId;

use crate::protocol::session::{
    ArchiveSession, ForkSession, ListSessions, PinSession, SessionArchive, SessionListEntry,
    SessionPin,
};

/// Results of shared operations, projected before releasing admission or recording command completion.
pub enum SharedReport {
    ProviderPreference(Option<String>),
    Sessions(Vec<SessionListEntry>),
    Usage(Box<usage_breakdown::Report>),
    Performance(Vec<forge_harness_storage::performance::ModelPerformance>),
    ProviderFeatures {
        revision: u64,
        features: Vec<crate::protocol::settings::ProviderFeature>,
    },
    SavedSettings {
        revision: u64,
        operation: Option<String>,
    },
}

pub(super) fn handles(method: RuntimeMethod) -> bool {
    saved::handles(method)
        || matches!(
            method,
            RuntimeMethod::ThreadOpen
                | RuntimeMethod::ReviewThreadList
                | RuntimeMethod::ReviewThreadUpdate
                | RuntimeMethod::ThreadStatusGet
                | RuntimeMethod::ThreadArchive
                | RuntimeMethod::SettingsGet
                | RuntimeMethod::SettingsProviderSet
                | RuntimeMethod::SettingsUpdate
                | RuntimeMethod::SettingsImportPreview
                | RuntimeMethod::SettingsImportApply
                | RuntimeMethod::SettingsSkillSetEnabled
                | RuntimeMethod::SettingsMcpSetEnabled
                | RuntimeMethod::AgentProfileGet
                | RuntimeMethod::AgentProfileSave
                | RuntimeMethod::ProviderModelPinList
                | RuntimeMethod::ProviderModelJumplistGet
                | RuntimeMethod::ProviderModelJumplistSet
                | RuntimeMethod::ProviderModelPinSet
                | RuntimeMethod::HostTraceStatus
                | RuntimeMethod::HostTraceConfigure
                | RuntimeMethod::SessionTraceClear
                | RuntimeMethod::PermissionsDocumentOpen
                | RuntimeMethod::PermissionsDocumentSave
                | RuntimeMethod::SessionList
                | RuntimeMethod::SessionPerformanceGet
                | RuntimeMethod::SessionUsageBreakdownGet
                | RuntimeMethod::SessionPinSet
                | RuntimeMethod::SessionArchiveSet
                | RuntimeMethod::SessionNew
        )
}

pub(super) async fn dispatch(
    runtime: &SessionRuntime,
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
    report: ReportResponse,
) -> Result<()> {
    let method = RuntimeMethod::decode(&request.method)?;
    if matches!(
        method,
        RuntimeMethod::ReviewThreadList | RuntimeMethod::ReviewThreadUpdate
    ) {
        let root = PathBuf::from(&registry.initialize.data_root);
        let response = tokio::task::spawn_blocking(move || -> Result<Response> {
            if method == RuntimeMethod::ReviewThreadList {
                let threads = super::review_thread::list(&root, request.decode_params()?)?;
                Ok(Response::success(request.id, threads)?)
            } else {
                let thread = super::review_thread::update(&root, request.decode_params()?)?;
                Ok(Response::success(request.id, thread)?)
            }
        })
        .await??;
        message_sink.send_response(response).await?;
        return Ok(());
    }
    if method == RuntimeMethod::ThreadOpen {
        return Box::pin(open_thread(registry, session_id, request, message_sink)).await;
    }
    if method == RuntimeMethod::ThreadArchive {
        let id = session_id.context("thread archive requires a session ID")?;
        let result = archive_thread(&registry, id, request.decode_params()?, message_sink).await?;
        message_sink
            .send_response(Response::success(request.id, result)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::ThreadStatusGet {
        let params: GetThreadStatus = request.decode_params()?;
        let id = session_id.context("discussion status requires a fork ID")?;
        let controller = registry.controller_by_id.read().await.get(&id).cloned();
        let status = match controller {
            Some(controller) => controller.observer.inline_thread_status(&params.width)?,
            None => None,
        };
        message_sink
            .send_response(Response::success(request.id, status)?)
            .await?;
        return Ok(());
    }
    if saved::handles(method) {
        let active = if method == RuntimeMethod::ThreadExchangeList
            && let Some(id) = session_id.as_deref()
            && let Some(controller) = registry.controller_by_id.read().await.get(id).cloned()
        {
            controller.observer.live_thread_exchange()?
        } else {
            None
        };
        let root = PathBuf::from(&registry.initialize.data_root);
        let workspace = match registry.runtime.workspace_kind() {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => path.clone(),
        };
        let request_id = request.id;
        let providers = registry.runtime.providers;
        let result = tokio::task::spawn_blocking(move || {
            saved::read(
                providers,
                &root,
                Some(&workspace),
                session_id.as_deref(),
                crate::broker::observation::saved_request(method, &request)?,
                active.as_ref().map(|(id, state)| (id.as_str(), *state)),
            )
        })
        .await??;
        message_sink
            .send_response(Response::success(request_id, result)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SessionUsageBreakdownGet {
        let session_id = session_id.context("usage breakdown requires a session")?;
        registry.saved_root(&session_id)?;
        let root = PathBuf::from(&registry.initialize.data_root);
        let usage = usage_breakdown::saved(root, session_id, request.decode_params()?).await?;
        message_sink
            .send_response(report(request.id, SharedReport::Usage(Box::new(usage)))?)
            .await?;
        return Ok(());
    }
    if let Some(id) = &session_id {
        ensure!(
            crate::storage::HistoryReader::current(
                PathBuf::from(&registry.initialize.data_root).as_path()
            )?
            .load_session(id)?
            .is_some(),
            "session context does not exist"
        );
    }
    match method {
        RuntimeMethod::SettingsProviderSet => {
            let root = PathBuf::from(&registry.initialize.data_root);
            let provider = runtime.provider_preference(&root, Some(request.decode_params()?))?;
            message_sink
                .send_response(report(
                    request.id,
                    SharedReport::ProviderPreference(provider),
                )?)
                .await?;
            Ok(())
        }
        RuntimeMethod::SettingsGet
        | RuntimeMethod::SettingsUpdate
        | RuntimeMethod::SettingsImportPreview
        | RuntimeMethod::SettingsImportApply
        | RuntimeMethod::SettingsSkillSetEnabled
        | RuntimeMethod::SettingsMcpSetEnabled => {
            settings(registry, session_id, request, message_sink, report).await
        }
        RuntimeMethod::AgentProfileGet | RuntimeMethod::AgentProfileSave => {
            profiles(registry, session_id, request, message_sink).await
        }
        RuntimeMethod::ProviderModelPinList | RuntimeMethod::ProviderModelPinSet => {
            pins(registry, request, message_sink).await
        }
        RuntimeMethod::ProviderModelJumplistGet | RuntimeMethod::ProviderModelJumplistSet => {
            let root = PathBuf::from(&registry.initialize.data_root);
            let id = request.id;
            let entries = tokio::task::spawn_blocking(move || {
                let ProviderSelection { provider } =
                    ProviderSelection::deserialize(&request.params)
                        .context("model jumplist requires provider")?;
                let list = crate::storage::model_jumplist::ModelJumplist::new(&root, provider)?;
                if method == RuntimeMethod::ProviderModelJumplistGet {
                    list.load()
                } else {
                    list.replace(request.decode_params()?)
                }
            })
            .await
            .context("model jumplist storage task failed")??;
            message_sink
                .send_response(Response::success(id, entries)?)
                .await?;
            Ok(())
        }
        RuntimeMethod::HostTraceStatus
        | RuntimeMethod::HostTraceConfigure
        | RuntimeMethod::SessionTraceClear => {
            trace(registry, session_id, request, message_sink).await
        }
        RuntimeMethod::PermissionsDocumentOpen | RuntimeMethod::PermissionsDocumentSave => {
            permissions(registry, request, message_sink).await
        }
        RuntimeMethod::SessionList => {
            let id = request.id;
            let sessions = list_sessions(registry, request).await?;
            message_sink
                .send_response(report(id, SharedReport::Sessions(sessions))?)
                .await?;
            Ok(())
        }
        RuntimeMethod::SessionPerformanceGet => {
            let session_id = session_id.context("performance requires a session")?;
            let root = PathBuf::from(&registry.initialize.data_root);
            let result = tokio::task::spawn_blocking(move || {
                let now_ms = crate::broker::Clock::now_ms(&crate::broker::SystemClock);
                crate::storage::HistoryReader::current(&root)?
                    .model_performance(&session_id, now_ms)
            })
            .await??;
            message_sink
                .send_response(report(request.id, SharedReport::Performance(result))?)
                .await?;
            Ok(())
        }
        RuntimeMethod::SessionPinSet | RuntimeMethod::SessionArchiveSet => {
            use crate::storage::preferences::SessionListPreference;

            let root = PathBuf::from(&registry.initialize.data_root);
            let result = tokio::task::spawn_blocking(move || {
                let (preference, session_id, included, operation, response) =
                    if method == RuntimeMethod::SessionPinSet {
                        let PinSession { session_id, pinned } = request.decode_params()?;
                        (
                            SessionListPreference::Pinned,
                            session_id,
                            pinned,
                            "pin",
                            Response::success(request.id, SessionPin { pinned })?,
                        )
                    } else {
                        let ArchiveSession {
                            session_id,
                            archived,
                        } = request.decode_params()?;
                        (
                            SessionListPreference::Archived,
                            session_id,
                            archived,
                            "archive",
                            Response::success(request.id, SessionArchive { archived })?,
                        )
                    };
                let store = crate::storage::HistoryReader::current(&root)?;
                let eligible = match store.load_session(&session_id)? {
                    Some(session) if !session.background => match session.purpose {
                        crate::session::SessionPurpose::Conversation => true,
                        crate::session::SessionPurpose::InlineDiscussion => {
                            method == RuntimeMethod::SessionArchiveSet
                                && store.thread_has_opening(&session_id)?
                        }
                    },
                    _ => false,
                };
                ensure!(
                    eligible,
                    "session to {operation} does not exist or is not a conversation"
                );
                preference.set(&root, &session_id, included)?;
                Ok::<_, crate::error::HarnessError>(response)
            })
            .await
            .context("session picker preference task failed")??;
            message_sink.send_response(result).await?;
            Ok(())
        }
        RuntimeMethod::SessionNew => {
            create_session(registry, session_id, request, message_sink).await
        }
        _ => crate::error::bail!("request is not owned by shared services"),
    }
}

/// Archive an existing card without opening its session or following a link to another owner.
async fn archive_thread(
    registry: &SessionControllerRegistry,
    id: String,
    target: ArchiveThread,
    messages: &MessageSender,
) -> Result<SessionArchive> {
    use crate::storage::preferences::SessionListPreference;

    let root = PathBuf::from(&registry.initialize.data_root);
    let input = match target {
        ArchiveThread::Discussion {} => None,
        ArchiveThread::ChangeRequest { input_id } => Some(input_id),
    };
    let controller = registry.controller_by_id.read().await.get(&id).cloned();
    let foreground = match &controller {
        Some(controller) => cancellation::thread_foreground(controller, input.as_deref())?,
        None => None,
    };
    let (root, id) = tokio::task::spawn_blocking(move || {
        crate::storage::HistoryReader::current(&root)?
            .validate_thread_archive(&id, input.as_deref())?;
        Ok::<_, crate::HarnessError>((root, id))
    })
    .await??;
    if let (Some(controller), Some(foreground)) = (controller, foreground) {
        cancellation::stop_thread(&controller, foreground, messages).await?;
    }
    tokio::task::spawn_blocking(move || SessionListPreference::Archived.set(&root, &id, true))
        .await??;
    Ok(SessionArchive { archived: true })
}

impl InitializeRequest {
    fn model_defaults(&self, provider: &str) -> (String, String) {
        if provider == self.provider.kind.as_str() {
            (self.model.clone(), self.effort.clone())
        } else {
            ("default".into(), "default".into())
        }
    }
}

/// Apply the same provider and model defaults to fresh chats and standalone discussions.
fn new_session_request(
    registry: &SessionControllerRegistry,
    provider: Option<&str>,
    workspace: Option<&str>,
) -> Result<InitializeRequest> {
    let mut initialize = registry.initialize.clone();
    initialize.session_id = None;
    if let Some(workspace) = workspace {
        initialize.workspace = workspace.to_owned();
    }
    if let Some(provider) = provider {
        let launch = registry.runtime.provider_launch(provider)?;
        ensure!(
            registry.runtime.providers.resolve(&launch.kind)?.selectable,
            "provider is not selectable"
        );
        (initialize.model, initialize.effort) = initialize.model_defaults(launch.kind.as_str());
        initialize.provider = launch;
    }
    Ok(initialize)
}

/// Reserve a discussion or reopen the owner of the matching persisted reservation.
async fn open_thread(
    registry: Arc<SessionControllerRegistry>,
    origin_session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let opening: OpenThread = request.decode_params()?;
    ensure!(
        origin_session_id.is_none() || opening.provider.is_none(),
        "a discussion fork inherits its source provider"
    );
    ensure!(
        !opening.source_label.trim().is_empty(),
        "missing discussion source label"
    );
    let fork_session_id = opening.fork_session_id.to_string();
    let root = PathBuf::from(&registry.initialize.data_root);
    let range = opening.reservation.anchor.range();
    let admission = registry.thread_open.lock().await;
    let existing = {
        let store = crate::storage::HistoryReader::current(&root)?;
        let existing = store.load_session(&fork_session_id)?;
        if let Some(child) = &existing {
            ensure!(
                child.purpose == crate::session::SessionPurpose::InlineDiscussion
                    && opening
                        .provider
                        .as_ref()
                        .is_none_or(|provider| provider == &child.provider)
                    && store.thread_matches_reservation(
                        &fork_session_id,
                        origin_session_id.as_deref(),
                        &opening.reservation
                    )?,
                "discussion opening conflicts with the existing fork reservation"
            );
        }
        existing.is_some()
    };

    if existing {
        drop(admission);
        registry.resolve_reopening(&fork_session_id, false).await?;
    } else if let Some(origin_session_id) = origin_session_id {
        super::start_session_fork(
            Arc::clone(&registry),
            origin_session_id,
            ForkSession {
                name: Some(opening.source_label),
                ..ForkSession::default()
            },
            None,
            None,
            crate::broker::ForkTarget::InlineDiscussion {
                id: opening.fork_session_id,
                reservation: opening.reservation,
            },
            message_sink,
        )
        .await?;
        drop(admission);
    } else {
        let workspace = match &opening.reservation.scope {
            crate::protocol::thread::SourceScope::Status { workspace, .. } => {
                Some(workspace.as_str())
            }
            _ => None,
        };
        let initialize = new_session_request(&registry, opening.provider.as_deref(), workspace)?;
        let runtime = Arc::clone(&registry.runtime);
        let broker = tokio::task::spawn_blocking(move || {
            HarnessBroker::initialize_inline_discussion(
                initialize,
                runtime,
                opening.fork_session_id,
                opening.source_label,
                &opening.reservation,
            )
        })
        .await
        .context("standalone discussion initialization worker failed")??;
        let child = SessionController::new(broker).await?;
        registry
            .controller_by_id
            .write()
            .await
            .insert(fork_session_id.clone(), Arc::clone(&child));
        drop(admission);
        message_sink
            .send_event(SessionEvent::new(
                fork_session_id.clone(),
                forge_protocol::contract::SessionEventName::SessionCreated,
                child.observer.snapshot()?.session,
            )?)
            .await?;
        child.start_provider(message_sink).await;
    }
    if let Some(range) = range {
        let id = fork_session_id.clone();
        tokio::task::spawn_blocking(move || {
            crate::storage::thread::save_header_range(&root, &id, range)
        })
        .await??;
    }
    message_sink
        .send_response(Response::success(
            request.id,
            OpenedThread { fork_session_id },
        )?)
        .await?;
    Ok(())
}

#[derive(serde::Serialize)]
struct CatalogResponse<'a> {
    #[serde(flatten)]
    settings: crate::settings::SettingsSnapshot,
    selected_provider: &'a str,
    catalog: Resources,
    layers: crate::protocol::settings::Layers,
    resolved: crate::protocol::settings::Layers,
    application: crate::settings::SettingsApplication,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_catalog: Option<crate::protocol::settings::ModelCatalog>,
    #[serde(skip_serializing_if = "Option::is_none")]
    skill_catalog: Option<Vec<crate::provider::SkillDefinition>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    mcp_catalog: Option<Vec<crate::provider::McpDefinition>>,
}

#[derive(serde::Serialize)]
struct Resources {
    mcp: Vec<crate::settings::ServerResource>,
    skill: Vec<crate::settings::SkillResource>,
}

async fn settings(
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
    report: ReportResponse,
) -> Result<()> {
    use crate::protocol::settings::{
        ApplyImport, Change, GetSettings, PreviewImport, ResourceSelection, UpdateSettings,
    };
    use crate::settings::SettingScope;
    use serde::Deserialize;

    enum Edit {
        Portable(Box<crate::settings::PortableSettings>),
        Resource(ResourceSelection),
        Import(ApplyImport),
    }
    let query = GetSettings::deserialize(&request.params).unwrap_or_default();
    let method = RuntimeMethod::decode(&request.method)?;
    let controller = match &session_id {
        Some(id) => Some(registry.owner(id).await?),
        None => None,
    };
    let workspace = if let Some(controller) = &controller {
        controller.catalog_request.read().await.workspace.clone()
    } else {
        let path = query
            .target
            .workspace
            .as_deref()
            .unwrap_or_else(|| Path::new(&registry.initialize.workspace));
        match crate::workspace::resolve(path)? {
            crate::workspace::WorkspaceKind::Git(path)
            | crate::workspace::WorkspaceKind::Untracked(path) => {
                path.to_string_lossy().into_owned()
            }
        }
    };
    // The empty storage key selects no session layer and never resolves a session.
    let session_key = session_id.as_deref().unwrap_or_default();
    let session_provider = controller
        .as_ref()
        .map(|controller| controller.provider_handle().descriptor().kind.clone());
    let provider = query
        .target
        .provider
        .as_deref()
        .or_else(|| session_provider.as_ref().map(|provider| provider.as_str()))
        .unwrap_or(registry.initialize.provider.kind.as_str());
    let provider_id = registry.runtime.providers.select(provider)?;
    let provider = provider_id.as_str();
    let mut settings = crate::settings::SettingsStore::open(
        PathBuf::from(&registry.initialize.data_root).as_path(),
    )?;
    if method == RuntimeMethod::SettingsGet {
        if query.provider_features_only {
            let (revision, saved) = crate::settings::ProviderFeatures::read_workspace(
                Path::new(&registry.initialize.data_root),
                &workspace,
            )?;
            let features = saved.rows(
                registry.runtime.providers,
                &registry.runtime.provider_features,
            );
            message_sink
                .send_response(report(
                    request.id,
                    SharedReport::ProviderFeatures { revision, features },
                )?)
                .await?;
            return Ok(());
        }
        let snapshot = settings.workspace_settings(&workspace, provider, session_id.as_deref())?;
        let mut value = CatalogResponse {
            settings: snapshot.catalog.settings,
            selected_provider: provider,
            catalog: Resources {
                mcp: snapshot.catalog.server,
                skill: snapshot.catalog.skill,
            },
            resolved: crate::settings::resolved_defaults(&snapshot.layers),
            layers: snapshot.layers,
            application: settings.application(session_key)?,
            model_catalog: None,
            skill_catalog: None,
            mcp_catalog: None,
        };
        if query.include_models {
            ensure!(
                session_id.is_none(),
                "defaults catalog does not accept a session"
            );
            let (model, effort) = registry.initialize.model_defaults(provider);
            let initial = value
                .settings
                .initial_model(snapshot.choice.as_ref(), model, effort)?;
            value.model_catalog =
                Some(settings_defaults::catalog(&registry, provider, &workspace, initial).await?);
        }
        if query.include_mcp {
            ensure!(
                session_id.is_none(),
                "workspace MCP catalog does not accept a session"
            );
            value.mcp_catalog = Some(
                query_catalog(
                    &registry,
                    None,
                    provider,
                    &workspace,
                    |adapter, query| async move {
                        crate::provider::mcp::snapshot(&adapter, query, None, None).await
                    },
                )
                .await?,
            );
        }
        if query.include_skills {
            ensure!(
                session_id.is_none(),
                "workspace skill catalog does not accept a session"
            );
            value.skill_catalog =
                Some(settings_defaults::skills(&registry, provider, &workspace).await?);
        }
        message_sink
            .send_response(Response::success(request.id, value)?)
            .await?;
        return Ok(());
    }
    let (scope, revision, operation_id, edit) = match method {
        RuntimeMethod::SettingsUpdate => {
            let update = UpdateSettings::deserialize(&request.params)?;
            let desired = match update.change {
                Change::ProviderSettings(mut defaults) => {
                    ensure!(
                        session_id.is_none(),
                        "provider defaults do not accept a session"
                    );
                    ensure!(
                        !matches!(update.scope, SettingScope::Session),
                        "provider defaults require a configuration file scope"
                    );
                    ensure!(
                        defaults.model.is_none()
                            && defaults.effort.is_none()
                            && defaults.context_window.is_none()
                            && defaults.service_tier.is_none(),
                        "use /model to change the main model, reasoning, speed, or context"
                    );
                    if defaults
                        .ask_model
                        .as_ref()
                        .is_some_and(|selection| selection.model.is_some())
                    {
                        let snapshot = registry
                            .runtime
                            .settings_cache
                            .workspace(&workspace, provider)?;
                        let (model, effort) = registry.initialize.model_defaults(provider);
                        let initial = snapshot.catalog.settings.initial_model(
                            snapshot.choice.as_ref(),
                            model,
                            effort,
                        )?;
                        settings_defaults::resolve(
                            &registry,
                            provider,
                            &workspace,
                            initial,
                            &mut defaults,
                        )
                        .await?;
                    }
                    settings_defaults::save(
                        registry.runtime.providers,
                        &mut settings,
                        update.expected_revision,
                        update.scope,
                        &workspace,
                        provider,
                        &defaults,
                    )?;
                    let snapshot = settings.get(&workspace, session_key, provider)?;
                    message_sink
                        .send_response(report(
                            request.id,
                            SharedReport::SavedSettings {
                                revision: snapshot.revision,
                                operation: None,
                            },
                        )?)
                        .await?;
                    return Ok(());
                }
                Change::Desired(desired) => {
                    if matches!(update.scope, SettingScope::Session) {
                        ensure!(
                            desired.subagent_tools.is_none()
                                && desired.lsp_tools.is_none()
                                && desired.session_tools.is_none()
                                && desired.approval_timeout.is_none()
                                && desired.tool_timeout.is_none()
                                && desired.access.is_none(),
                            "tool settings, timeouts and directory defaults require a file scope"
                        );
                    }
                    desired
                }
            };
            (
                update.scope,
                Some(update.expected_revision),
                update.operation_id,
                Edit::Portable(Box::new(desired)),
            )
        }
        RuntimeMethod::SettingsImportPreview => {
            let selection = PreviewImport::deserialize(&request.params)?;
            let (_, preview) = preview_native_import(
                registry.runtime.providers,
                settings,
                selection,
                &workspace,
                session_key,
                provider,
            )
            .await?;
            message_sink
                .send_response(Response::success(request.id, preview)?)
                .await?;
            return Ok(());
        }
        RuntimeMethod::SettingsImportApply => {
            let mut apply = ApplyImport::deserialize(&request.params)?;
            (
                apply.preview.scope,
                Some(apply.expected_revision),
                apply.operation_id.take(),
                Edit::Import(apply),
            )
        }
        RuntimeMethod::SettingsSkillSetEnabled | RuntimeMethod::SettingsMcpSetEnabled => {
            let mut resource = ResourceSelection::deserialize(&request.params)?;
            (
                resource.scope,
                resource.expected_revision,
                resource.operation_id.take(),
                Edit::Resource(resource),
            )
        }
        _ => crate::error::bail!("unsupported settings method"),
    };
    let operation_id = operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
    let receipt = crate::settings::SettingsRequest::capture(method, &request)?;
    let mutation = if let Some(mutation) =
        settings.operation(session_key, &operation_id, &receipt)?
    {
        mutation
    } else {
        let revision = match revision {
            Some(revision) => revision,
            None => settings.get(&workspace, session_key, provider)?.revision,
        };
        ensure!(
            session_id.is_some() || !matches!(scope, crate::settings::SettingScope::Session),
            "session settings require an explicit session_id"
        );
        if let Edit::Import(apply) = edit {
            let (restored, preview) = preview_native_import(
                registry.runtime.providers,
                settings,
                apply.preview,
                &workspace,
                session_key,
                provider,
            )
            .await?;
            settings = restored;
            let resource = preview.select(&apply.fingerprint, &apply.selected)?;
            commit_resource_settings(
                controller.as_deref(),
                resource
                    .iter()
                    .map(|resource| match resource {
                        crate::settings::ImportedResource::Skill { .. } => {
                            CapabilityId::SkillMutation
                        }
                        crate::settings::ImportedResource::Mcp { .. } => CapabilityId::McpMutation,
                    })
                    .collect(),
                || {
                    settings.import_operation(
                        revision,
                        crate::settings::SettingTarget {
                            scope,
                            workspace: &workspace,
                            session: session_key,
                        },
                        &resource,
                        &operation_id,
                        &receipt,
                    )
                },
            )
            .await?
        } else {
            let previous = settings.layer_settings(scope, &workspace, session_key)?;
            let desired = match edit {
                Edit::Resource(selection) => {
                    let name = selection.name.as_str();
                    let requested_id = selection.resource_id.as_deref();
                    let enabled = selection.enabled;
                    let native_id = format!("native:{provider}:{name}");
                    let id = if requested_id.is_none() || requested_id == Some(native_id.as_str()) {
                        let workspace_read_only = method == RuntimeMethod::SettingsMcpSetEnabled
                            && registry
                                .runtime
                                .providers
                                .native_sources(provider, Path::new(&workspace), None)
                                .workspace_mcp_read_only;
                        query_catalog(
                            &registry,
                            controller.as_deref(),
                            provider,
                            &workspace,
                            |adapter, context| async move {
                                if method == RuntimeMethod::SettingsSkillSetEnabled {
                                    let skills = adapter.reported_skills(context).await?;
                                    ensure!(
                                        skills.iter().any(|skill| skill.name == name),
                                        "Skill {name:?} is no longer reported by {provider}"
                                    );
                                } else {
                                    let servers = adapter
                                        .mcp_list(forge_provider_api::catalog::McpQuery::Configured(context))
                                        .await?;
                                    let server = servers.iter().find(|server| server.name == name)
                                        .with_context(|| format!(
                                            "MCP server {name:?} cannot be toggled in Forge. The provider does not list it as configured."
                                        ))?;
                                    ensure!(
                                        !workspace_read_only
                                            || server.scope == Some(crate::provider::ResourceScope::Global)
                                            || server.enabled == enabled,
                                        "The provider must report a global source to toggle {name}"
                                    );
                                }
                                Ok(())
                            },
                        ).await?;
                        native_id
                    } else {
                        // Explicit import IDs refer to saved launch preferences, never to
                        // the set of resources the provider currently reports.
                        let id = requested_id.context("missing import identity")?;
                        let present = if method == RuntimeMethod::SettingsSkillSetEnabled {
                            settings
                                .skills(registry.runtime.providers, &workspace, provider)?
                                .iter()
                                .any(|entry| entry.id == id && entry.name == name)
                        } else {
                            settings
                                .servers(registry.runtime.providers, &workspace, provider)?
                                .iter()
                                .any(|entry| entry.id == id && entry.name == name)
                        };
                        ensure!(
                            present,
                            "Select one resource from the current provider catalog"
                        );
                        id.to_owned()
                    };
                    let mut desired = previous.clone();
                    if method == RuntimeMethod::SettingsSkillSetEnabled {
                        desired.skill.insert(id, enabled);
                    } else {
                        desired.mcp.insert(id, enabled);
                    }
                    desired
                }
                Edit::Portable(desired) => *desired,
                Edit::Import(_) => unreachable!("import handled separately"),
            };
            commit_resource_settings(
                controller.as_deref(),
                [
                    (previous.skill != desired.skill).then_some(CapabilityId::SkillMutation),
                    (previous.mcp != desired.mcp).then_some(CapabilityId::McpMutation),
                ]
                .into_iter()
                .flatten()
                .collect(),
                || {
                    settings.update_operation(
                        revision,
                        crate::settings::SettingTarget {
                            scope,
                            workspace: &workspace,
                            session: session_key,
                        },
                        &desired,
                        &operation_id,
                        &receipt,
                    )
                },
            )
            .await?
        }
    };
    drop(settings);
    if let Some(controller) = controller {
        #[derive(serde::Serialize)]
        #[serde(tag = "action", rename_all = "snake_case")]
        enum Command {
            Configure {
                operation_id: String,
                config: SavedChange,
            },
        }
        #[derive(serde::Serialize)]
        struct SavedChange {
            settings_revision: u64,
            setting_fields: Vec<String>,
        }
        let request = Request::new(
            request.id,
            "session.active.command.apply",
            Command::Configure {
                operation_id,
                config: SavedChange {
                    settings_revision: mutation.revision,
                    setting_fields: mutation.field,
                },
            },
        )?;
        native_settings::apply(&controller, &request, message_sink).await?;
        return Ok(());
    }
    message_sink
        .send_response(report(
            request.id,
            SharedReport::SavedSettings {
                revision: mutation.revision,
                operation: Some(operation_id),
            },
        )?)
        .await?;
    Ok(())
}

/// Protect a session edit before saving. Detached requests save defaults for future opens.
async fn commit_resource_settings<T>(
    controller: Option<&SessionController>,
    changes: Vec<CapabilityId>,
    commit: impl FnOnce() -> Result<T>,
) -> Result<T> {
    if let Some(controller) = controller.filter(|_| !changes.is_empty()) {
        let request = controller.catalog_request.read().await.clone();
        return controller
            .provider_handle()
            .commit_resource_settings(request, &changes, commit)
            .await;
    }
    commit()
}

/// Keep workspace probes disposable and reject replies from a replaced binding.
pub(super) async fn query_catalog<T, F>(
    registry: &SessionControllerRegistry,
    controller: Option<&SessionController>,
    provider: &str,
    workspace: &str,
    read: impl FnOnce(Arc<crate::provider::Provider>, forge_provider_api::QueryContext) -> F,
) -> Result<T>
where
    F: std::future::Future<Output = Result<T>>,
{
    let (adapter, query) = if let Some(controller) = controller {
        let adapter = controller.provider_handle();
        ensure!(
            adapter.descriptor().kind.as_str() == provider,
            "session provider changed"
        );
        let request = controller.catalog_request.read().await.clone();
        let query = adapter.query_context(&request).await?;
        (adapter, query)
    } else {
        (
            settings_defaults::workspace_adapter(registry, provider, workspace)?,
            settings_defaults::workspace_context(workspace),
        )
    };
    let result = tokio::time::timeout(
        Duration::from_secs(30),
        read(adapter.clone(), query.clone()),
    )
    .await
    .context("provider discovery exceeded 30 seconds");
    if let Some(controller) = controller {
        let request = controller.catalog_request.read().await.clone();
        ensure!(
            Arc::ptr_eq(&adapter, &controller.provider_handle())
                && adapter.query_context(&request).await? == query,
            "provider changed during discovery"
        );
    } else {
        tokio::time::timeout(Duration::from_secs(30), adapter.shutdown())
            .await
            .context("provider discovery cleanup exceeded 30 seconds")??;
    }
    result?
}

async fn profiles(
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let method = RuntimeMethod::decode(&request.method)?;
    let controller = match &session_id {
        Some(id) => Some(registry.owner(id).await?),
        None => None,
    };
    let provider = controller
        .as_ref()
        .map(|owner| owner.provider_handle().descriptor().kind.clone())
        .unwrap_or_else(|| registry.initialize.provider.kind.clone());
    let workspace = match &controller {
        Some(owner) => owner.catalog_request.read().await.workspace.clone(),
        None => registry.initialize.workspace.clone(),
    };
    let change = (method == RuntimeMethod::AgentProfileSave)
        .then(|| request.decode_params::<crate::agent::preferences::Change>())
        .transpose()?;
    let needs_models = change.as_ref().is_some_and(|edit| edit.needs_models());
    let (mut roles, models) = query_catalog(
        &registry,
        controller.as_deref(),
        provider.as_str(),
        &workspace,
        |adapter, query| async move {
            let roles = adapter.agent_definition_list(query.clone()).await?;
            let models = if needs_models {
                adapter.model_list(query).await?
            } else {
                Vec::new()
            };
            Ok((roles, models))
        },
    )
    .await?;
    if !registry
        .runtime
        .providers
        .resolve(&provider)?
        .capability
        .integration
        .native_delegation
    {
        for role in roles.iter_mut().flatten() {
            role.controls = Default::default();
        }
    }
    let parent_model = if needs_models && let Some(owner) = &controller {
        let session = owner.observer.client_snapshot()?.session;
        Some(session.resolved_model.unwrap_or(session.model))
    } else {
        None
    };
    let catalog = crate::agent::preferences::catalog(
        Path::new(&registry.initialize.data_root),
        &workspace,
        provider.as_str(),
        roles,
        change,
        &models,
        parent_model.as_deref(),
    )?;
    message_sink
        .send_response(Response::success(request.id, catalog)?)
        .await?;
    Ok(())
}

async fn pins(
    registry: Arc<SessionControllerRegistry>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let method = RuntimeMethod::decode(&request.method)?;
    let data_root = PathBuf::from(&registry.initialize.data_root);
    let parameter = request.params;
    let identifier_list = tokio::task::spawn_blocking(move || -> Result<Vec<String>> {
        let ProviderSelection { provider } = ProviderSelection::deserialize(&parameter)
            .context("model pin request requires provider")?;
        let mut store = crate::storage::model_pin::ModelPinStore::open(&data_root)?;
        if method == RuntimeMethod::ProviderModelPinList {
            Ok(store.load(provider)?)
        } else {
            #[derive(Deserialize)]
            struct Pin<'a> {
                model: &'a str,
                pinned: bool,
            }
            let Pin { model, pinned } = Pin::deserialize(&parameter)?;
            Ok(store.set(provider, model, pinned)?)
        }
    })
    .await
    .context("model pin storage task failed")??;
    message_sink
        .send_response(Response::success(request.id, identifier_list)?)
        .await?;
    Ok(())
}

async fn trace(
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let method = RuntimeMethod::decode(&request.method)?;
    let trace = registry.runtime.trace();
    match method {
        RuntimeMethod::HostTraceConfigure => {
            #[derive(Deserialize)]
            struct TraceConfiguration {
                level: forge_trace::LogLevel,
            }
            let TraceConfiguration { level } = TraceConfiguration::deserialize(&request.params)
                .context("logging level is required")?;
            trace.configure(level)?;
        }
        RuntimeMethod::SessionTraceClear => {
            trace.clear_session(
                session_id
                    .as_deref()
                    .context("trace clear requires session_id")?,
            )?;
        }
        _ => {}
    }
    let snapshot_trace = trace.clone();
    tokio::task::spawn_blocking(move || snapshot_trace.flush())
        .await
        .context("collect trace snapshot barrier")??;
    let status = match session_id.as_deref() {
        Some(session_id) => trace.session_status(session_id),
        None => trace.status(),
    };
    message_sink
        .send_response(Response::success(request.id, status)?)
        .await?;
    Ok(())
}

async fn preview_native_import(
    providers: forge_provider_api::registry::ProviderCatalog,
    settings: crate::settings::SettingsStore,
    selection: crate::protocol::settings::PreviewImport,
    workspace: &str,
    session_id: &str,
    provider: &str,
) -> Result<(
    crate::settings::SettingsStore,
    crate::settings::NativeImport,
)> {
    let crate::protocol::settings::PreviewImport {
        kind,
        source,
        scope,
        target: _,
    } = selection;
    let workspace = workspace.to_owned();
    let session_id = session_id.to_owned();
    let provider = provider.to_owned();
    tokio::task::spawn_blocking(move || {
        let preview = settings.preview_import(
            providers,
            kind,
            &source,
            scope,
            &workspace,
            &session_id,
            &provider,
        )?;
        Ok((settings, preview))
    })
    .await
    .context("native import source inspection failed")?
}

async fn permissions(
    registry: Arc<SessionControllerRegistry>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let value = {
        if request.method == "permissions.document.save" {
            #[derive(Deserialize)]
            struct PermissionSource<'a> {
                source: &'a str,
            }
            let PermissionSource { source } = PermissionSource::deserialize(&request.params)
                .context("permission source is required")?;
            registry
                .runtime
                .permission_store
                .write()
                .map_err(|_| {
                    crate::error::HarnessError::Poisoned("permission store lock poisoned")
                })?
                .save(source)?;
        }
        let (path, source) = registry
            .runtime
            .permission_store
            .read()
            .map_err(|_| crate::error::HarnessError::Poisoned("permission store lock poisoned"))?
            .open();
        crate::protocol::settings::PermissionDocument {
            path: path.into(),
            source,
        }
    };
    message_sink
        .send_response(Response::success(request.id, value)?)
        .await?;
    Ok(())
}

async fn list_sessions(
    registry: Arc<SessionControllerRegistry>,
    request: Request,
) -> Result<Vec<SessionListEntry>> {
    let params = request
        .decode_params::<Option<ListSessions>>()?
        .unwrap_or_default();
    let workspace = params
        .workspace
        .as_deref()
        .unwrap_or_else(|| Path::new(&registry.initialize.workspace));
    let store = crate::storage::HistoryReader::current(
        PathBuf::from(&registry.initialize.data_root).as_path(),
    )?;
    let live_queue_by_session = registry
        .controller_by_id
        .read()
        .await
        .iter()
        .map(|(session_id, controller)| {
            let queue = controller.coordinator.submissions.snapshot()?;
            Ok((session_id.clone(), !queue.messages.is_empty()))
        })
        .collect::<Result<std::collections::HashMap<_, _>>>()?;
    let sessions = store
        .list_user_session(params.scope, workspace)?
        .into_iter()
        .map(|mut listed| {
            let queued = live_queue_by_session.get(&listed.session.id);
            listed.has_conversation |= queued.copied().unwrap_or(false);
            SessionListEntry {
                active: queued.is_some(),
                listed,
            }
        })
        .collect::<Vec<_>>();
    Ok(sessions)
}

/// Refuse to fork a source chat that is doing anything, and hold its idle permit.
///
/// A resident source must have no running turn (its execution permit is free), no queued or
/// suspended input, and no pending or running check. For a closed source, the storage
/// transaction checks its saved exchanges and checks. The returned permit keeps a turn
/// from starting until creation commits.
async fn require_idle_source(
    registry: &SessionControllerRegistry,
    source_id: &str,
) -> Result<Option<crate::command::ExecutionPermit>> {
    let Some(controller) = registry
        .controller_by_id
        .read()
        .await
        .get(source_id)
        .cloned()
    else {
        return Ok(None);
    };
    let permit = controller.coordinator.execution.try_acquire().map_err(|_| {
        crate::error::HarnessError::Rejected("cannot fork to another provider while the chat is working; wait for it to finish or stop it".to_string())
    })?;
    ensure!(
        !controller.coordinator.submissions.has_pending()?.1,
        "cannot fork to another provider while the chat has queued input; send or clear it first"
    );
    ensure!(
        controller.checks.active()?.is_none(),
        "cannot fork to another provider while checks are running; wait for them to finish or cancel them"
    );
    Ok(Some(permit))
}

/// Create a chat under the selected provider or inherit the source chat's provider.
///
/// With `fork: true`, the new chat forks the source chat onto the selected provider: it requires
/// a source and a different provider, refuses unless the source is completely idle, and receives
/// the source's conversation as a one-time `<handoff>`. Without it, a new chat on another provider
/// opens while the source keeps running, as before.
///
/// An explicit model and optional reasoning effort must match the destination catalog before
/// creation. The selection belongs to the new conversation, not its workspace defaults.
pub(super) async fn create_session(
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let params = request
        .decode_params::<Option<crate::protocol::session::NewSessionRequest>>()?
        .unwrap_or_default();
    let source = params.source_session_id.as_deref();
    if let (Some(source), Some(context)) = (source, &session_id) {
        ensure!(source == context, "session source and context disagree");
    }
    let selected = params.provider.as_deref();
    let source = source
        .or(session_id.as_deref())
        .map(|source| registry.saved_root(source))
        .transpose()?;
    let workspace = params.workspace.as_deref();
    ensure!(
        source.is_none() || workspace.is_none(),
        "an inherited session uses its source workspace"
    );
    let forking = params.fork;
    if forking {
        let (Some(source), Some(selected)) = (&source, selected) else {
            crate::error::bail!(
                "forking a chat to another provider requires its source and a provider"
            );
        };
        ensure!(
            selected != source.provider,
            "a chat forks to another provider only when the provider differs"
        );
    }
    let inherited = source
        .as_ref()
        .filter(|source| selected.is_none_or(|provider| provider == source.provider));
    let mut initialize = new_session_request(
        &registry,
        selected.filter(|_| inherited.is_none()),
        workspace,
    )?;
    // Validate before allocating a session or holding the source's idle permit.
    let provider = selected
        .or_else(|| source.as_ref().map(|source| source.provider.as_str()))
        .unwrap_or(registry.initialize.provider.kind.as_str());
    let catalog_workspace = match registry.runtime.workspace_kind() {
        crate::workspace::WorkspaceKind::Git(path)
        | crate::workspace::WorkspaceKind::Untracked(path) => path.to_string_lossy(),
    };
    let model = crate::broker::NewSessionModel::resolve(
        || registry.runtime.discovery_provider(provider, &catalog_workspace),
        &catalog_workspace,
        &params,
    )
    .await?;
    if let Some(source) = inherited {
        initialize.provider = registry.runtime.provider_launch(&source.provider)?;
    }
    initialize.new_session_name = Some(params.name.unwrap_or_default());
    // Hold the source's idle permit through creation so no turn can start in between.
    let idle = match (&source, forking) {
        (Some(source), true) => require_idle_source(&registry, &source.id).await?,
        _ => None,
    };
    let runtime = registry.runtime.clone();
    let interactive = request.params.get("attachment").is_some();
    let broker = tokio::task::spawn_blocking(move || {
        HarnessBroker::initialize_new_session(
            initialize,
            runtime,
            source.as_ref(),
            forking,
            model,
            interactive,
        )
    })
    .await
    .context("new session initialization worker failed")??;
    drop(idle);
    let controller = SessionController::new(broker).await?;
    let session_id = controller.observer.session_id().to_owned();
    registry
        .controller_by_id
        .write()
        .await
        .insert(session_id, controller.clone());
    let publication = controller.publications.live_boundary();
    let snapshot = controller.attachment_snapshot()?;
    let session = snapshot.session.clone();
    let attachment = request.params.get("attachment");
    controller
        .send_attached(request.id, publication, snapshot, attachment, message_sink)
        .await?;
    if attachment.is_none() {
        controller.start_provider(message_sink).await;
    }
    message_sink
        .send_event(SessionEvent::new(
            session.id.clone(),
            forge_protocol::contract::SessionEventName::SessionCreated,
            session,
        )?)
        .await?;
    Ok(())
}
