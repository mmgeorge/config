use super::*;
use crate::broker::observation::saved;
use forge_provider_api::capability::CapabilityId;

/// Describe saved history together with its live ownership in this host.
#[derive(serde::Serialize)]
pub struct SessionListEntry {
    #[serde(flatten)]
    listed: crate::storage::ListedSession,
    active: bool,
}

/// Results of shared operations, projected before releasing admission or recording command completion.
pub enum SharedReport {
    ProviderPreference(Option<String>),
    Sessions(Vec<SessionListEntry>),
    Usage(Box<usage_breakdown::Report>),
    Performance(Vec<forge_harness_storage::performance::ModelPerformance>),
    ProviderFeatures {
        revision: u64,
        features: Value,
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
                | RuntimeMethod::ThreadStatusGet
                | RuntimeMethod::SettingsGet
                | RuntimeMethod::SettingsProviderGet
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
    if method == RuntimeMethod::ThreadOpen {
        return Box::pin(open_thread(registry, session_id, request, message_sink)).await;
    }
    if method == RuntimeMethod::ThreadStatusGet {
        #[derive(serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct StatusRequest {
            width: forge_buffer::width::WidthProfile,
        }
        let params: StatusRequest = serde_json::from_value(request.params)?;
        let id = session_id.context("discussion status requires a fork ID")?;
        let controller = registry.controller_by_id.read().await.get(&id).cloned();
        let status = match controller {
            Some(controller) => controller.observer.inline_thread_status(&params.width)?,
            None => None,
        };
        message_sink
            .send_response(Response::success(
                request.id,
                serde_json::to_value(status)?,
            )?)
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
                method,
                request.params,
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
        let usage = usage_breakdown::saved(root, session_id, request.params).await?;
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
        RuntimeMethod::SettingsProviderGet | RuntimeMethod::SettingsProviderSet => {
            let root = PathBuf::from(&registry.initialize.data_root);
            let provider = runtime.provider_preference(&root, method, &request.params)?;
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
            let entries = tokio::task::spawn_blocking(move || {
                let provider = request.params["provider"]
                    .as_str()
                    .context("model jumplist requires provider")?;
                let list = crate::storage::model_jumplist::ModelJumplist::new(&root, provider)?;
                if method == RuntimeMethod::ProviderModelJumplistGet {
                    list.load()
                } else {
                    list.replace(serde_json::from_value(request.params)?)
                }
            })
            .await
            .context("model jumplist storage task failed")??;
            message_sink
                .send_response(Response::success(request.id, entries)?)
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
                #[derive(serde::Deserialize)]
                #[serde(deny_unknown_fields)]
                struct PinRequest {
                    session_id: String,
                    pinned: bool,
                }
                #[derive(serde::Deserialize)]
                #[serde(deny_unknown_fields)]
                struct ArchiveRequest {
                    session_id: String,
                    archived: bool,
                }
                let (preference, session_id, included, operation, response) = if method
                    == RuntimeMethod::SessionPinSet
                {
                    let PinRequest { session_id, pinned } = serde_json::from_value(request.params)?;
                    (
                        SessionListPreference::Pinned,
                        session_id,
                        pinned,
                        "pin",
                        json!({ "pinned": pinned }),
                    )
                } else {
                    let ArchiveRequest {
                        session_id,
                        archived,
                    } = serde_json::from_value(request.params)?;
                    (
                        SessionListPreference::Archived,
                        session_id,
                        archived,
                        "archive",
                        json!({ "archived": archived }),
                    )
                };
                let store = crate::storage::HistoryReader::current(&root)?;
                ensure!(
                    store.load_session(&session_id)?.is_some_and(|session| {
                        !session.background
                            && session.purpose == crate::session::SessionPurpose::Conversation
                    }),
                    "session to {operation} does not exist or is not a conversation"
                );
                preference.set(&root, &session_id, included)?;
                Ok::<_, anyhow::Error>(response)
            })
            .await
            .context("session picker preference task failed")??;
            message_sink
                .send_response(Response::success(request.id, result)?)
                .await?;
            Ok(())
        }
        RuntimeMethod::SessionNew => {
            create_session(registry, session_id, request, message_sink).await
        }
        _ => anyhow::bail!("request is not owned by shared services"),
    }
}

/// Reserve a discussion or reopen the owner of the matching persisted reservation.
async fn open_thread(
    registry: Arc<SessionControllerRegistry>,
    origin_session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Opening {
        fork_session_id: uuid::Uuid,
        source_label: String,
        reservation: crate::storage::thread::Reservation,
    }

    let opening: Opening = serde_json::from_value(request.params)?;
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
        let child = registry.resolve_reopening(&fork_session_id).await?;
        registry
            .await_provider_fork(&fork_session_id, &child, message_sink)
            .await?;
    } else if let Some(origin_session_id) = origin_session_id {
        let (_, gate) = super::start_session_fork(
            Arc::clone(&registry),
            origin_session_id,
            json!({"name": opening.source_label}),
            None,
            crate::broker::ForkTarget::InlineDiscussion {
                id: opening.fork_session_id,
                reservation: opening.reservation,
            },
            message_sink,
        )
        .await?;
        drop(admission);
        gate.wait().await?;
    } else {
        let initialize = registry.initialize.clone();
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
            .send_event(SessionEvent {
                session_id: fork_session_id.clone(),
                event: "session_created".into(),
                payload: serde_json::to_value(child.observer.snapshot()?.session)?,
            })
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
            json!({
                "fork_session_id": fork_session_id,
            }),
        )?)
        .await?;
    Ok(())
}

async fn settings(
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
    report: ReportResponse,
) -> Result<()> {
    let method = RuntimeMethod::decode(&request.method)?;
    let controller = match &session_id {
        Some(id) => Some(registry.owner(id).await?),
        None => None,
    };
    let workspace = if let Some(controller) = &controller {
        controller.catalog_request.read().await.workspace.clone()
    } else {
        let path = request
            .params
            .get("workspace")
            .and_then(Value::as_str)
            .unwrap_or(&registry.initialize.workspace);
        match crate::workspace::resolve(std::path::Path::new(path))? {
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
    let provider = request
        .params
        .get("provider")
        .and_then(Value::as_str)
        .or_else(|| session_provider.as_ref().map(|provider| provider.as_str()))
        .unwrap_or(registry.initialize.provider.kind.as_str());
    registry.runtime.providers.select(provider)?;
    let mut settings = crate::settings::SettingsStore::open(
        PathBuf::from(&registry.initialize.data_root).as_path(),
    )?;
    if method == RuntimeMethod::SettingsGet {
        if request.params["provider_features_only"] == true {
            let (revision, saved) = settings.provider_features()?;
            let features = saved.rows(
                registry.runtime.providers,
                &registry.runtime.provider_features,
            );
            message_sink
                .send_response(report(
                    request.id,
                    SharedReport::ProviderFeatures {
                        revision,
                        features: serde_json::to_value(features)?,
                    },
                )?)
                .await?;
            return Ok(());
        }
        let snapshot = settings.catalog(&workspace, session_key, provider)?;
        let mut value = serde_json::to_value(snapshot.settings)?;
        value["selected_provider"] = json!(provider);
        value["catalog"] = json!({"mcp":snapshot.server,"skill":snapshot.skill});
        value["layers"] = json!({
            "global":settings.layer_settings(crate::settings::SettingScope::Global,&workspace,session_key)?,
            "workspace":settings.layer_settings(crate::settings::SettingScope::Workspace,&workspace,session_key)?,
            "session":settings.layer_settings(crate::settings::SettingScope::Session,&workspace,session_key)?,
        });
        value["application"] = serde_json::to_value(settings.application(session_key)?)?;
        if request.params["include_models"] == true {
            ensure!(
                session_id.is_none(),
                "defaults catalog does not accept a session"
            );
            value["model_catalog"] =
                settings_defaults::catalog(&registry, provider, &workspace).await?;
        }
        if request.params["include_skills"] == true {
            ensure!(
                session_id.is_none(),
                "workspace skill catalog does not accept a session"
            );
            value["skill_catalog"] =
                settings_defaults::skills(&registry, provider, &workspace).await?;
        }
        message_sink
            .send_response(Response::success(request.id, value)?)
            .await?;
        return Ok(());
    }
    if method == RuntimeMethod::SettingsUpdate && request.params.get("provider_settings").is_some()
    {
        ensure!(
            session_id.is_none(),
            "provider defaults do not accept a session"
        );
        ensure!(
            request.params.get("desired").is_none(),
            "provider and portable defaults require separate updates"
        );
        ensure!(
            request
                .params
                .get("scope")
                .is_none_or(|scope| scope == "global"),
            "provider defaults require global scope"
        );
        let revision = request.params["expected_revision"]
            .as_u64()
            .context("settings require expected_revision")?;
        settings_defaults::save(
            registry.runtime.providers,
            &mut settings,
            revision,
            provider,
            &request.params["provider_settings"],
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
    if method == RuntimeMethod::SettingsImportPreview {
        let (_, preview) =
            preview_native_import(settings, &request.params, &workspace, session_key, provider)
                .await?;
        let result = serde_json::to_value(preview)?;
        message_sink
            .send_response(Response::success(request.id, result)?)
            .await?;
        return Ok(());
    }
    let operation_id = request
        .params
        .get("operation_id")
        .and_then(Value::as_str)
        .map(str::to_owned)
        .unwrap_or_else(|| uuid::Uuid::new_v4().to_string());
    let receipt = json!({"method":request.method,"params":request.params});
    let mutation = if let Some(mutation) =
        settings.operation(session_key, &operation_id, &receipt)?
    {
        mutation
    } else {
        let resource_mutation = matches!(
            method,
            RuntimeMethod::SettingsSkillSetEnabled | RuntimeMethod::SettingsMcpSetEnabled
        );
        let revision = match request.params["expected_revision"].as_u64() {
            Some(revision) => revision,
            None if resource_mutation => settings.get(&workspace, session_key, provider)?.revision,
            None => anyhow::bail!("settings require expected_revision"),
        };
        let default_scope = if method == RuntimeMethod::SettingsImportApply {
            "workspace"
        } else {
            "global"
        };
        let scope: crate::settings::SettingScope = serde_json::from_value(
            request
                .params
                .get("scope")
                .cloned()
                .unwrap_or(json!(default_scope)),
        )?;
        ensure!(
            session_id.is_some() || !matches!(scope, crate::settings::SettingScope::Session),
            "session settings require an explicit session_id"
        );
        if method == RuntimeMethod::SettingsImportApply {
            let fingerprint = request.params["fingerprint"]
                .as_str()
                .context("native import preview fingerprint is required")?;
            let selected: Vec<String> = serde_json::from_value(request.params["selected"].clone())?;
            let (restored, preview) =
                preview_native_import(settings, &request.params, &workspace, session_key, provider)
                    .await?;
            settings = restored;
            let resource = preview.select(fingerprint, &selected)?;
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
            let desired = if resource_mutation {
                let name = request.params["name"]
                    .as_str()
                    .context("resource selection requires name")?;
                let requested_id = request.params["resource_id"].as_str();
                let enabled = request.params["enabled"]
                    .as_bool()
                    .context("resource selection requires enabled")?;
                let source = if method == RuntimeMethod::SettingsSkillSetEnabled {
                    settings
                        .skills(&workspace)?
                        .into_iter()
                        .map(|entry| (entry.id, entry.name))
                        .collect::<Vec<_>>()
                } else {
                    settings
                        .servers(&workspace)?
                        .into_iter()
                        .map(|entry| (entry.id, entry.name))
                        .collect::<Vec<_>>()
                };
                let matching: Vec<_> = source
                    .into_iter()
                    .filter(|(id, candidate)| {
                        requested_id.map_or(candidate == name, |requested| requested == id)
                    })
                    .collect();
                let [(id, _)] = matching.as_slice() else {
                    anyhow::bail!(
                        "Resource selection requires one canonical source. Import native configuration explicitly or select a resource ID"
                    );
                };
                let id = id.clone();
                let mut desired = previous.clone();
                if method == RuntimeMethod::SettingsSkillSetEnabled {
                    desired.skill.insert(id, enabled);
                } else {
                    desired.mcp.insert(id, enabled);
                }
                desired
            } else {
                serde_json::from_value(request.params["desired"].clone())?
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
        let request = Request {
            id: request.id,
            method: "session.active.command.apply".into(),
            params: json!({"operation_id":operation_id,"action":"configure","config":{"settings_revision":mutation.revision,"setting_fields":mutation.field}}),
        };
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

async fn profiles(
    registry: Arc<SessionControllerRegistry>,
    session_id: Option<String>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let method = RuntimeMethod::decode(&request.method)?;
    let data_root = PathBuf::from(&registry.initialize.data_root);
    let (workspace, provider) = if let Some(id) = session_id {
        let session = crate::storage::HistoryReader::current(&data_root)?
            .load_session(&id)?
            .context("session context does not exist")?;
        (
            PathBuf::from(session.workspace),
            registry.runtime.providers.select(&session.provider)?,
        )
    } else {
        (
            PathBuf::from(&registry.initialize.workspace),
            registry.initialize.provider.kind.clone(),
        )
    };
    let profiles = crate::agent::AgentProfileStore::new(
        registry.runtime.providers,
        data_root,
        workspace,
        provider,
    );
    let snapshot = if method == RuntimeMethod::AgentProfileSave {
        profiles.save(request.params)?
    } else {
        profiles.snapshot()?
    };
    message_sink
        .send_response(Response::success(request.id, snapshot)?)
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
        let provider = parameter
            .get("provider")
            .and_then(Value::as_str)
            .context("model pin request requires provider")?;
        let mut store = crate::storage::model_pin::ModelPinStore::open(&data_root)?;
        if method == RuntimeMethod::ProviderModelPinList {
            store.load(provider)
        } else {
            let model = parameter
                .get("model")
                .and_then(Value::as_str)
                .context("provider.model_pin requires model")?;
            let pinned = parameter
                .get("pinned")
                .and_then(Value::as_bool)
                .context("provider.model_pin requires pinned")?;
            store.set(provider, model, pinned)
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
            let level = serde_json::from_value(
                request
                    .params
                    .get("level")
                    .cloned()
                    .context("logging level is required")?,
            )?;
            if request.params.get("default_only").and_then(Value::as_bool) == Some(true) {
                trace.configure_default(level)?;
            } else {
                trace.configure(level)?;
            }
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
        .send_response(Response::success(
            request.id,
            serde_json::to_value(status)?,
        )?)
        .await?;
    Ok(())
}

async fn preview_native_import(
    settings: crate::settings::SettingsStore,
    params: &Value,
    workspace: &str,
    session_id: &str,
    provider: &str,
) -> Result<(
    crate::settings::SettingsStore,
    crate::settings::NativeImport,
)> {
    let kind = serde_json::from_value(params["kind"].clone())?;
    let source = PathBuf::from(
        params["source"]
            .as_str()
            .context("native import source is required")?,
    );
    let scope = serde_json::from_value(params.get("scope").cloned().unwrap_or(json!("workspace")))?;
    let workspace = workspace.to_owned();
    let session_id = session_id.to_owned();
    let provider = provider.to_owned();
    tokio::task::spawn_blocking(move || {
        let preview =
            settings.preview_import(kind, &source, scope, &workspace, &session_id, &provider)?;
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
            let source = request.params["source"]
                .as_str()
                .context("permission source is required")?;
            registry
                .runtime
                .permission_store
                .write()
                .map_err(|_| anyhow::anyhow!("permission store lock poisoned"))?
                .save(source)?;
        }
        let (path, source) = registry
            .runtime
            .permission_store
            .read()
            .map_err(|_| anyhow::anyhow!("permission store lock poisoned"))?
            .open();
        json!({"path":path,"source":source})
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
    let workspace = request
        .params
        .get("workspace")
        .and_then(Value::as_str)
        .unwrap_or(&registry.initialize.workspace);
    let workspace = crate::workspace::resolve(std::path::Path::new(workspace))?;
    let workspace = match workspace {
        crate::workspace::WorkspaceKind::Git(path)
        | crate::workspace::WorkspaceKind::Untracked(path) => path.to_string_lossy().into_owned(),
    };
    let scope = request
        .params
        .get("scope")
        .and_then(Value::as_str)
        .unwrap_or("repo");
    ensure!(
        matches!(scope, "repo" | "all"),
        "unknown session list scope"
    );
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
        .list_user_session((scope != "all").then_some(workspace.as_str()))?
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
/// suspended input, no pending or running check, and no active child agent. A source no editor
/// has open has none of those live, and the storage transaction checks its saved exchanges and
/// checks. The returned permit keeps a turn from starting until creation commits.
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
        anyhow::anyhow!(
            "cannot fork to another provider while the chat is working; wait for it to finish or stop it"
        )
    })?;
    ensure!(
        !controller.coordinator.submissions.has_pending()?.1,
        "cannot fork to another provider while the chat has queued input; send or clear it first"
    );
    ensure!(
        controller.checks.active()?.is_none(),
        "cannot fork to another provider while checks are running; wait for them to finish or cancel them"
    );
    ensure!(
        controller.agent_coordinator.active_count() == 0,
        "cannot fork to another provider while child agents are running; wait for them to finish or interrupt them"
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
    let source = request
        .params
        .get("source_session_id")
        .and_then(Value::as_str);
    if let (Some(source), Some(context)) = (source, &session_id) {
        ensure!(source == context, "session source and context disagree");
    }
    let selected = request
        .params
        .get("provider")
        .map(|provider| provider.as_str().context("provider must be a provider ID"))
        .transpose()?;
    let source = source
        .or(session_id.as_deref())
        .map(|source| registry.saved_root(source))
        .transpose()?;
    let workspace = request
        .params
        .get("workspace")
        .map(|value| value.as_str().context("workspace must be a path"))
        .transpose()?;
    ensure!(
        source.is_none() || workspace.is_none(),
        "an inherited session uses its source workspace"
    );
    let forking = request.params.get("fork").and_then(Value::as_bool) == Some(true);
    if forking {
        let (Some(source), Some(selected)) = (&source, selected) else {
            anyhow::bail!("forking a chat to another provider requires its source and a provider");
        };
        ensure!(
            selected != source.provider,
            "a chat forks to another provider only when the provider differs"
        );
    }
    let inherited = source
        .as_ref()
        .filter(|source| selected.is_none_or(|provider| provider == source.provider));
    let launch = selected
        .filter(|_| inherited.is_none())
        .map(|provider| {
            let launch = registry.runtime.provider_launch(provider)?;
            ensure!(
                registry.runtime.providers.resolve(&launch.kind)?.selectable,
                "provider is not selectable"
            );
            Ok(launch)
        })
        .transpose()?;
    // Validate before allocating a session or holding the source's idle permit.
    let provider = selected
        .or_else(|| source.as_ref().map(|source| source.provider.as_str()))
        .unwrap_or(registry.initialize.provider.kind.as_str());
    let adapter = registry.runtime.provider_handle(provider)?;
    let catalog_workspace = match registry.runtime.workspace_kind() {
        crate::workspace::WorkspaceKind::Git(path)
        | crate::workspace::WorkspaceKind::Untracked(path) => path.to_string_lossy(),
    };
    let model =
        crate::broker::NewSessionModel::resolve(&adapter, &catalog_workspace, &request.params)
            .await?;
    if let Some(source) = inherited {
        return route_new_session(
            registry,
            source.id.clone(),
            &source.provider,
            model,
            request,
            message_sink,
        )
        .await;
    }
    let mut initialize = registry.initialize.clone();
    if let Some(workspace) = workspace {
        initialize.workspace = workspace.to_owned();
    }
    if let Some(launch) = launch {
        if launch.kind != initialize.provider.kind {
            initialize.model = "default".into();
            initialize.effort = "default".into();
        }
        initialize.provider = launch;
    }
    initialize.session_id = None;
    initialize.new_session_name = Some(
        request
            .params
            .get("name")
            .and_then(Value::as_str)
            .unwrap_or_default()
            .to_owned(),
    );
    // Hold the source's idle permit through creation so no turn can start in between.
    let idle = match (&source, forking) {
        (Some(source), true) => require_idle_source(&registry, &source.id).await?,
        _ => None,
    };
    let runtime = registry.runtime.clone();
    let broker = tokio::task::spawn_blocking(move || {
        HarnessBroker::initialize_new_session(initialize, runtime, source.as_ref(), forking, model)
    })
    .await
    .context("new session initialization worker failed")??;
    drop(idle);
    let controller = SessionController::new(broker).await?;
    let started = std::time::Instant::now();
    let session_id = controller.observer.session_id().to_owned();
    registry
        .controller_by_id
        .write()
        .await
        .insert(session_id, controller.clone());
    if request.params["wait_for_provider"] == true {
        controller.wait_for_provider(message_sink).await?;
    }
    let snapshot = controller.observer.snapshot()?;
    let session = snapshot.session.clone();
    tracing::info!(target: "forge::harness", event_name = "session.startup.phase",
        session_id = session.id, phase = "response_snapshot",
        elapsed_ms = started.elapsed().as_secs_f64() * 1000.0);
    message_sink
        .send_response(Response::success(request.id, snapshot)?)
        .await?;
    message_sink
        .send_event(SessionEvent {
            session_id: session.id.clone(),
            event: "session_created".into(),
            payload: serde_json::to_value(session)?,
        })
        .await?;
    Ok(())
}
