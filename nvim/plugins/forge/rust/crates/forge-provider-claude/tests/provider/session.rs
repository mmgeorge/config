use super::*;
use forge_provider_api::{
    ProviderLaunch,
    capability::{ProviderFeature, UnsupportedCapability},
};
use forge_provider_claude::REGISTRATION;

/// Report unsupported sandbox authority before attempting to launch a missing CLI.
#[tokio::test]
async fn unsupported_options_reject_before_launch() {
    let directory = tempfile::tempdir().unwrap();
    let launch = ProviderLaunch {
        kind: REGISTRATION.identity(),
        command: vec![
            directory
                .path()
                .join("missing-claude")
                .to_str()
                .unwrap()
                .into(),
        ],
    };
    let provider =
        (REGISTRATION.create)(launch, directory.path().join("runtime"), Default::default())
            .unwrap()
            .adapter;
    let mut request = session_request(directory.path());
    request.configuration.access.sandbox = true;
    assert!(matches!(
        provider.thread_open(unbounded_context(), request).await,
        Err(ProviderError::Unsupported(UnsupportedCapability(
            ProviderFeature::OsSandbox
        )))
    ));
    provider.shutdown(unbounded_context()).await.unwrap();
}

/// Send a host-selected title over the live control channel without submitting input.
#[tokio::test]
async fn thread_rename_uses_claude_control() {
    let directory = tempfile::tempdir().unwrap();
    let received = Arc::new(tokio::sync::Notify::new());
    let signal = received.clone();
    let launcher = PeerLauncher::new(move || {
        let signal = signal.clone();
        Box::new(move |frame| {
            if frame.request.subtype == "rename_session" {
                signal.notify_one();
            }
            None
        })
    });
    let (provider, opened) = open(launcher.clone(), directory.path()).await;
    provider.thread_rename(&opened.binding.id, "Release notes");
    received.notified().await;
    let frames = launcher.frames("control_request");
    let rename = &frames.last().unwrap().request;
    assert_eq!(rename.subtype, "rename_session");
    assert_eq!(rename.title, "Release notes");
    assert_eq!(rename.source, "host");
    assert!(launcher.frames("user").is_empty());
    provider.shutdown(operation_context()).await.unwrap();
}

/// Workspace model discovery runs a process that persists no transcript.
#[tokio::test]
async fn workspace_models_use_an_unpersisted_process() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| Box::new(|_| None));
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let models = provider
        .model_list(
            operation_context(),
            forge_provider_api::QueryContext::Workspace(forge_provider_api::WorkspaceContext {
                workspace: directory.path().to_string_lossy().into_owned(),
            }),
        )
        .await
        .unwrap();

    let ids: Vec<_> = models.iter().map(|model| model.id.as_str()).collect();
    assert_eq!(ids, ["default", "haiku"]);
    let launches = launcher.record.lock().unwrap().launches.clone();
    assert!(launches[0].iter().any(|arg| arg == "--strict-mcp-config"));
    assert!(
        launches[0]
            .iter()
            .any(|argument| argument == "--no-session-persistence")
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Reuse the model list from CLI initialization for subsequent workspace discovery.
#[tokio::test]
async fn opened_session_supplies_workspace_models() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| Box::new(|_| None));
    let (provider, _opened) = open(launcher.clone(), directory.path()).await;
    let query = forge_provider_api::QueryContext::Workspace(forge_provider_api::WorkspaceContext {
        workspace: directory.path().to_string_lossy().into_owned(),
    });
    let models = provider
        .model_list(operation_context(), query)
        .await
        .unwrap();
    assert!(
        models
            .iter()
            .any(|model| model.id == "default" && model.is_default)
    );
    assert_eq!(launcher.record.lock().unwrap().launches.len(), 1);
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn agent_catalog_distinguishes_missing_empty_and_reported_initialization() {
    use forge_provider_api::catalog::{AgentDefinition, QueryContext, WorkspaceContext};
    for count in [None, Some(0), Some(1), Some(2)] {
        let directory = tempfile::tempdir().unwrap();
        let launcher = PeerLauncher::new(move || {
            Box::new(move |frame| {
                let count = count?;
                (frame.request.subtype == "initialize").then(|| {
                    vec![success(
                        frame.request_id.clone(),
                        ControlResult::Agents {
                            models: peer::catalog_models(),
                            agents: vec![
                                peer::Agent {
                                    name: "painter",
                                    description: "Mix pigments",
                                    model: "small",
                                };
                                count
                            ],
                            claude_code_version: "2.1.317",
                        },
                    )]
                })
            })
        });
        let provider =
            ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
        let expected = count.map(|count| {
            vec![
                AgentDefinition {
                    name: "painter".into(),
                    description: Some("Mix pigments".into()),
                    model: Some("small".into()),
                    controls: forge_provider_api::catalog::AgentControls {
                        model_ids: (count == 1)
                            .then_some(&["sonnet", "opus", "haiku", "fable"][..]),
                        model: count == 1,
                        effort: count == 1,
                        enablement: count == 1,
                    },
                    ..Default::default()
                };
                count
            ]
        });
        let workspace = QueryContext::Workspace(WorkspaceContext {
            workspace: directory.path().to_string_lossy().into_owned(),
        });
        assert_eq!(
            provider
                .agent_definition_list(operation_context(), workspace)
                .await
                .unwrap(),
            expected
        );
        let launches = launcher.record.lock().unwrap().launches.clone();
        assert_eq!(launches.len(), 1);
        assert!(
            launches[0]
                .iter()
                .any(|arg| arg == "--no-session-persistence")
        );
        assert!(launches[0].iter().any(|arg| arg == "--strict-mcp-config"));
        assert!(
            !launches[0]
                .iter()
                .any(|arg| arg == "--safe-mode" || arg.starts_with("--setting-sources"))
        );
        let opened = provider
            .thread_open(operation_context(), session_request(directory.path()))
            .await
            .unwrap();
        let binding = QueryContext::Binding(opened.binding.id);
        assert_eq!(
            provider
                .agent_definition_list(operation_context(), binding)
                .await
                .unwrap(),
            expected
        );
        assert_eq!(launcher.record.lock().unwrap().launches.len(), 2);
        assert!(launcher.frames("user").is_empty());
        provider.shutdown(operation_context()).await.unwrap();
    }
}

async fn open_mcp(
    launcher: Arc<PeerLauncher>,
    workspace: &std::path::Path,
    authorization: Option<&str>,
) -> (ClaudeProvider, forge_provider_api::OpenedSession) {
    let provider = ClaudeProvider::with_launcher(launcher, workspace.join("runtime"));
    let mut request = session_request(workspace);
    request
        .configuration
        .resources
        .mcp
        .push(forge_provider_api::McpLaunch {
            name: "sample".into(),
            transport: forge_provider_api::McpTransport::Http {
                url: "https://mcp.example.invalid".into(),
                headers: authorization
                    .into_iter()
                    .map(|value| ("Authorization".to_owned(), value.to_owned()))
                    .collect(),
            },
            timeout: None,
            working_directory: None,
            tools: None,
        });
    let opened = provider
        .thread_open(operation_context(), request)
        .await
        .unwrap();
    (provider, opened)
}

/// Read each status reply before the first prompt, without substituting a cached init frame.
#[tokio::test]
async fn mcp_status_reads_the_native_reply_on_each_refresh() {
    use forge_provider_api::catalog::{McpQuery, McpStatus, QueryContext};
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut pending = true;
        Box::new(move |frame| {
            if frame.request.subtype != "mcp_status" {
                return None;
            }
            let status = if std::mem::take(&mut pending) {
                "pending"
            } else {
                "connected"
            };
            Some(vec![success(
                frame.request_id.clone(),
                ControlResult::servers(status),
            )])
        })
    });
    let (provider, opened) = open_mcp(launcher.clone(), directory.path(), None).await;
    let context = QueryContext::Binding(opened.binding.id.clone());
    for expected in [McpStatus::Loading, McpStatus::Connected] {
        let rows = provider
            .mcp_list(operation_context(), McpQuery::Observed(context.clone()))
            .await
            .unwrap();
        assert_eq!(rows.len(), 2);
        assert_eq!(rows[0].name, "inherited");
        assert_eq!(rows[0].status, McpStatus::Connected);
        assert_eq!(rows[1].name, "sample");
        assert_eq!(rows[1].status, expected);
        assert!(rows.iter().all(|row| row.tools.is_empty()));
    }
    let rows = provider
        .mcp_list(
            operation_context(),
            McpQuery::Details {
                context,
                name: "sample".into(),
            },
        )
        .await
        .unwrap();
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].tools[0].name, "search");
    assert!(launcher.frames("user").is_empty());
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn configured_server_without_a_native_status_row_is_absent() {
    use forge_provider_api::catalog::{McpQuery, QueryContext};
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(|frame| {
            (frame.request.subtype == "mcp_status").then(|| {
                vec![success(
                    frame.request_id.clone(),
                    ControlResult::Servers {
                        mcp_servers: vec![],
                    },
                )]
            })
        })
    });
    let (provider, opened) = open_mcp(launcher, directory.path(), None).await;
    let query = McpQuery::Observed(QueryContext::Binding(opened.binding.id));
    assert!(
        provider
            .mcp_list(operation_context(), query)
            .await
            .unwrap()
            .is_empty()
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Only a provider report admits a skill, including one injected by the caller.
#[tokio::test]
async fn native_skill_discovery_requires_provider_confirmation() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut peer = answering_peer(&["ready"]);
        Box::new(move |frame| {
            let mut replies = peer(frame)?;
            let init = Reply::System {
                uuid: uuid::Uuid::new_v4(),
                update: peer::System::Init {
                    session_id: "skills",
                    skills: ["archive"],
                },
            };
            replies.insert(0, init);
            Some(replies)
        })
    });
    let provider = ClaudeProvider::with_launcher(launcher, directory.path().join("runtime"));
    let mut request = session_request(directory.path());
    request
        .configuration
        .resources
        .skill_overrides
        .insert("report".into(), false);
    request
        .configuration
        .resources
        .skills
        .push(forge_provider_api::catalog::SkillDefinition {
            name: "curate".into(),
            description: "Prepare an exhibition".into(),
            enabled: true,
            user_invocable: true,
            resource_id: None,
            scope: None,
            path: None,
            source: None,
            argument_hint: None,
        });
    let mut opened = provider
        .thread_open(operation_context(), request)
        .await
        .unwrap();
    assert!(matches!(
        provider
            .skill_list(
                operation_context(),
                forge_provider_api::QueryContext::Binding(opened.binding.id.clone()),
            )
            .await,
        Err(ProviderError::Unsupported(UnsupportedCapability(
            ProviderFeature::SkillCatalog
        )))
    ));
    start_prompt(&provider, &opened.binding.id, "turn-1").await;
    let _ = until_completed(&mut opened.events).await;
    let skills = provider
        .skill_list(
            operation_context(),
            forge_provider_api::QueryContext::Binding(opened.binding.id.clone()),
        )
        .await
        .unwrap();
    assert!(
        skills
            .iter()
            .any(|skill| skill.name == "archive" && skill.enabled)
    );
    assert_eq!(skills.len(), 1);
    provider.shutdown(operation_context()).await.unwrap();
}

/// Only explicit overrides accompany Claude's own skills and configured servers.
#[tokio::test]
async fn resource_overrides_apply_to_the_process_and_clear_on_reconfigure() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| Box::new(|_| None));
    let provider =
        ClaudeProvider::with_launcher(launcher.clone(), directory.path().join("runtime"));
    let mut request = session_request(directory.path());
    let defaults = request.configuration.clone();
    let resources = &mut request.configuration.resources;
    resources.skill_overrides.insert("audit".into(), false);
    resources.skill_overrides.insert("release".into(), true);
    resources.mcp_overrides.insert("reports".into(), false);
    let opened = provider
        .thread_open(operation_context(), request)
        .await
        .unwrap();
    provider
        .thread_configure(operation_context(), &opened.binding.id, defaults)
        .await
        .unwrap();
    let settings = launcher.record.lock().unwrap().native_settings();
    assert_eq!(settings.len(), 2);
    assert_eq!(settings[0].skill_overrides["audit"], "off");
    assert_eq!(settings[0].skill_overrides["release"], "on");
    assert_eq!(settings[0].denied_mcp_servers[0].server_name, "reports");
    assert!(settings[1].skill_overrides.is_empty());
    assert!(settings[1].denied_mcp_servers.is_empty());
    assert_eq!(settings[1].permissions.ask, ["*"]);
    provider.shutdown(operation_context()).await.unwrap();
}

/// Keep managed MCP credentials off the command line and update the live session.
#[tokio::test]
async fn managed_mcp_changes_preserve_the_process_and_host_server() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| Box::new(|_| None));
    let (provider, opened) = open_mcp(
        launcher.clone(),
        directory.path(),
        Some("Bearer synthetic-token"),
    )
    .await;
    provider
        .thread_configure(
            operation_context(),
            &opened.binding.id,
            session_request(directory.path()).configuration,
        )
        .await
        .unwrap();
    let updates: Vec<_> = launcher
        .frames("control_request")
        .into_iter()
        .filter(|frame| frame.request.subtype == "mcp_set_servers")
        .collect();
    let launches = launcher.record.lock().unwrap().launches.clone();
    assert_eq!(launches.len(), 1);
    assert!(
        launches[0]
            .iter()
            .all(|argument| !argument.contains("synthetic-token"))
    );
    assert_eq!(updates.len(), 2);
    let servers = &updates[0].request.servers;
    assert_eq!(
        servers["sample"].headers["Authorization"],
        "Bearer synthetic-token"
    );
    assert!(servers.contains_key("forge-harness-control"));
    assert_eq!(
        updates[1]
            .request
            .servers
            .keys()
            .map(String::as_str)
            .collect::<Vec<_>>(),
        ["forge-harness-control"]
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Reject an incomplete dynamic update and fence the affected binding.
#[tokio::test]
async fn unconfirmed_managed_mcp_update_invalidates_the_binding() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(|frame| {
            (frame.request.subtype == "mcp_set_servers" && frame.request.servers.len() == 1).then(
                || {
                    vec![success(
                        frame.request_id.clone(),
                        ControlResult::ServersUpdated {
                            added: Vec::new(),
                            removed: Vec::new(),
                            errors: Default::default(),
                        },
                    )]
                },
            )
        })
    });
    let (provider, opened) = open_mcp(launcher, directory.path(), None).await;
    let defaults = session_request(directory.path()).configuration;
    let rejected = provider
        .thread_configure(operation_context(), &opened.binding.id, defaults.clone())
        .await
        .unwrap_err();
    assert!(matches!(
        rejected,
        ProviderError::Failure { failure, .. }
            if failure.disposition() == forge_provider_api::FailureDisposition::Invalidated
    ));
    assert!(
        provider
            .thread_configure(operation_context(), &opened.binding.id, defaults)
            .await
            .is_err()
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Preserve the conversation while a configured server reports a connection failure.
#[tokio::test]
async fn managed_mcp_connection_failure_keeps_the_binding_available() {
    use forge_provider_api::catalog::{McpQuery, McpStatus, QueryContext};

    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(|frame| {
            let response = match frame.request.subtype.as_str() {
                "mcp_set_servers" => ControlResult::ServersUpdated {
                    added: vec!["sample".into()],
                    removed: Vec::new(),
                    errors: [("sample".into(), "Connection closed".into())].into(),
                },
                "mcp_status" => ControlResult::servers("failed"),
                _ => return None,
            };
            Some(vec![success(frame.request_id.clone(), response)])
        })
    });
    let (provider, opened) = open_mcp(launcher, directory.path(), None).await;
    let query = McpQuery::Observed(QueryContext::Binding(opened.binding.id));
    let status = provider.mcp_list(operation_context(), query).await.unwrap();
    let sample = status.iter().find(|row| row.name == "sample").unwrap();
    assert_eq!(sample.status, McpStatus::Failed);
    provider.shutdown(operation_context()).await.unwrap();
}

/// Launch peers as a CLI that holds no transcript, so every resume exits before its handshake.
///
/// The real CLI writes a conversation when its first turn runs. Resuming a session id that has
/// only ever launched prints "No conversation found" and exits.
struct TranscriptlessLauncher {
    peers: Arc<PeerLauncher>,
}

#[async_trait]
impl ClaudeLauncher for TranscriptlessLauncher {
    fn available(&self) -> bool {
        self.peers.available()
    }

    fn executable(&self) -> std::path::PathBuf {
        self.peers.executable()
    }

    async fn version(
        &self,
        context: &forge_provider_api::OperationContext,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<String, ProviderError> {
        self.peers.version(context, cleanup).await
    }

    fn launch(&self, invocation: ClaudeCommand<'_>) -> Result<ProcessIo, ProviderError> {
        if !invocation
            .arguments
            .iter()
            .any(|argument| argument.starts_with("--resume="))
            || invocation
                .arguments
                .iter()
                .any(|argument| argument == "--fork-session")
        {
            return self.peers.launch(invocation);
        }
        self.peers
            .record
            .lock()
            .unwrap()
            .launches
            .push(invocation.arguments);
        Ok(ProcessIo {
            stdout: Box::new(tokio::io::empty()),
            stdin: Box::new(tokio::io::sink()),
            process: None,
        })
    }
}

/// Expose a fixture transcript directory through the same boundary as the installed CLI.
struct RecoveryLauncher {
    peer: Arc<PeerLauncher>,
    projects: std::path::PathBuf,
}

#[async_trait]
impl ClaudeLauncher for RecoveryLauncher {
    fn available(&self) -> bool {
        self.peer.available()
    }

    fn executable(&self) -> std::path::PathBuf {
        self.peer.executable()
    }

    async fn version(
        &self,
        context: &forge_provider_api::OperationContext,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<String, ProviderError> {
        self.peer.version(context, cleanup).await
    }

    fn transcript_projects(&self) -> Option<std::path::PathBuf> {
        Some(self.projects.clone())
    }

    fn launch(&self, invocation: ClaudeCommand<'_>) -> Result<ProcessIo, ProviderError> {
        self.peer.launch(invocation)
    }
}

struct SavedBranch {
    provider: ClaudeProvider,
    peer: Arc<PeerLauncher>,
    opened: forge_provider_api::OpenedSession,
    request: forge_provider_api::SessionRequest,
    history: forge_provider_api::ProviderSessionId,
    inherited: forge_provider_api::CheckpointId,
    discarded: forge_provider_api::CheckpointId,
    transcript: std::path::PathBuf,
    entries: String,
    initial: uuid::Uuid,
    latest: uuid::Uuid,
}

#[derive(serde::Serialize)]
#[serde(
    tag = "type",
    rename_all = "kebab-case",
    rename_all_fields = "camelCase"
)]
enum Entry {
    Assistant {
        uuid: uuid::Uuid,
        #[serde(skip_serializing_if = "Option::is_none")]
        parent_uuid: Option<uuid::Uuid>,
    },
    User {
        uuid: uuid::Uuid,
        parent_uuid: uuid::Uuid,
    },
    LastPrompt {
        leaf_uuid: uuid::Uuid,
    },
    #[serde(rename = "last-prompt")]
    Cut {
        leaf_uuid: uuid::Uuid,
        rewound: bool,
        cut_uuid: uuid::Uuid,
    },
}

fn transcript_lines(entries: &[Entry]) -> Result<String, Box<dyn std::error::Error>> {
    Ok(entries
        .iter()
        .map(serde_json::to_string)
        .collect::<Result<Vec<_>, _>>()?
        .join("\n"))
}

impl SavedBranch {
    fn publish(&self, leaf: uuid::Uuid) -> Result<(), Box<dyn std::error::Error>> {
        let marker = serde_json::to_string(&Entry::LastPrompt { leaf_uuid: leaf })?;
        std::fs::write(&self.transcript, format!("{}\n{marker}\n", self.entries))?;
        Ok(())
    }
}

async fn saved_branch(root: &tempfile::TempDir) -> Result<SavedBranch, Box<dyn std::error::Error>> {
    use forge_provider_api::{CheckpointId, ProviderSessionId};
    let projects = root.path().join("projects");
    let project = projects.join("workspace");
    std::fs::create_dir_all(&project)?;
    let native_session = uuid::Uuid::new_v4();
    let initial = uuid::Uuid::new_v4();
    let inherited = uuid::Uuid::new_v4();
    let latest = uuid::Uuid::new_v4();
    let discarded = uuid::Uuid::new_v4();
    let transcript = project.join(format!("{native_session}.jsonl"));
    let entries = transcript_lines(&[
        Entry::Assistant {
            uuid: initial,
            parent_uuid: None,
        },
        Entry::Assistant {
            uuid: inherited,
            parent_uuid: Some(initial),
        },
        Entry::Assistant {
            uuid: latest,
            parent_uuid: Some(inherited),
        },
        Entry::Assistant {
            uuid: discarded,
            parent_uuid: Some(initial),
        },
    ])?;
    let marker = serde_json::to_string(&Entry::LastPrompt { leaf_uuid: latest })?;
    std::fs::write(&transcript, format!("{entries}\n{marker}\n"))?;
    let peer = PeerLauncher::new(noting_peer);
    let provider = ClaudeProvider::with_launcher(
        Arc::new(RecoveryLauncher {
            peer: peer.clone(),
            projects,
        }),
        root.path().join("runtime"),
    );
    let mut request = session_request(root.path());
    let history: ProviderSessionId = native_session.to_string().try_into()?;
    request.history = forge_provider_api::SessionHistory::Durable {
        resume: Some(history.clone()),
    };
    let opened = provider
        .thread_open(operation_context(), request.clone())
        .await?;

    Ok(SavedBranch {
        provider,
        peer,
        request,
        opened,
        history,
        transcript,
        entries,
        initial,
        latest,
        inherited: CheckpointId::new(inherited.to_string())?,
        discarded: CheckpointId::new(discarded.to_string())?,
    })
}

#[tokio::test]
async fn inherited_checkpoint_membership_follows_the_selected_claude_branch()
-> Result<(), Box<dyn std::error::Error>> {
    use forge_provider_api::ProviderSessionId;
    let root = tempfile::tempdir()?;
    let branch = saved_branch(&root).await?;
    let foreign: ProviderSessionId = uuid::Uuid::new_v4().to_string().try_into()?;
    for (history, checkpoint, expected) in [
        (&foreign, &branch.inherited, false),
        (&branch.history, &branch.discarded, false),
        (&branch.history, &branch.inherited, true),
    ] {
        let found = branch
            .provider
            .thread_contains_checkpoint(
                operation_context(),
                &branch.opened.binding.id,
                history,
                checkpoint,
            )
            .await?;
        assert_eq!(found, expected);
    }
    branch.provider.shutdown(operation_context()).await?;
    Ok(())
}

#[tokio::test]
async fn fork_rechecks_the_checkpoint_against_the_current_transcript_leaf()
-> Result<(), Box<dyn std::error::Error>> {
    use forge_provider_api::{ForkSource, ForkTarget, SessionForkRequest};
    let root = tempfile::tempdir()?;
    let branch = saved_branch(&root).await?;
    let provider = &branch.provider;
    let request = &branch.request;
    let peer = &branch.peer;
    let binding = &branch.opened.binding.id;
    let fork = SessionForkRequest {
        source: ForkSource::BindingCheckpoint {
            binding: binding.clone(),
            provider_session_id: branch.history.clone(),
            checkpoint: branch.inherited.clone(),
        },
        target: ForkTarget {
            thread_id: forge_provider_api::testing::root_thread("claude-inherited-fork"),
            workspace: request.workspace.clone(),
            configuration: request.configuration.clone(),
            system_instructions: request.system_instructions.clone(),
        },
    };
    branch.publish(branch.initial)?;
    assert!(
        provider
            .thread_fork(operation_context(), fork.clone())
            .await
            .is_err()
    );
    assert_eq!(peer.record.lock().unwrap().launches.len(), 1);

    branch.publish(branch.latest)?;
    provider.thread_fork(operation_context(), fork).await?;
    {
        let record = peer.record.lock().unwrap();
        assert_eq!(record.launches.len(), 2);
        assert!(record.launches[1].contains(&format!("--resume={}", branch.history.as_str())));
        assert!(record.launches[1].contains(&format!(
            "--resume-session-at={}",
            branch.inherited.as_str()
        )));
        assert!(
            record.launches[1]
                .iter()
                .any(|argument| argument == "--fork-session")
        );
    }
    provider.shutdown(operation_context()).await?;
    Ok(())
}

/// Finish durable recovery before publishing the reopened binding or admitting a new prompt.
#[tokio::test]
async fn reopened_binding_repairs_a_pending_stop_before_admission()
-> Result<(), Box<dyn std::error::Error>> {
    let root = tempfile::tempdir()?;
    let runtime = root.path().join("runtime");
    let projects = root.path().join("projects");
    let workspace = projects.join("workspace");
    std::fs::create_dir_all(&workspace)?;
    let session = uuid::Uuid::new_v4();
    let retained = uuid::Uuid::new_v4();
    let stopped = uuid::Uuid::new_v4();
    let transcript = workspace.join(format!("{session}.jsonl"));
    let saved = transcript_lines(&[
        Entry::Assistant {
            uuid: retained,
            parent_uuid: None,
        },
        Entry::User {
            uuid: stopped,
            parent_uuid: retained,
        },
        Entry::LastPrompt { leaf_uuid: stopped },
    ])?;
    std::fs::write(&transcript, format!("{saved}\n"))?;
    let mut request = session_request(root.path());
    let directory = runtime.join("claude-repair");
    std::fs::create_dir_all(&directory)?;
    let journal = directory.join(format!("{session}.json"));
    #[derive(serde::Serialize)]
    struct RepairIntent {
        scope: forge_provider_api::InvocationScope,
        inputs: [uuid::Uuid; 1],
        retained: uuid::Uuid,
        unanswered: bool,
    }
    let intent = RepairIntent {
        scope: forge_provider_api::InvocationScope::new(request.thread_id.clone(), "cancelled"),
        inputs: [stopped],
        retained,
        unanswered: true,
    };
    std::fs::write(&journal, serde_json::to_vec(&intent)?)?;
    let native = PeerLauncher::new(move || {
        let mut answer = answering_peer(&["ready"]);
        let transcript = transcript.clone();
        let saved = saved.clone();
        Box::new(move |frame| {
            if frame.request.subtype == "rewind_conversation" {
                assert_eq!(frame.request.target_message_uuid, stopped.to_string());
                let marker = serde_json::to_string(&Entry::Cut {
                    leaf_uuid: retained,
                    rewound: true,
                    cut_uuid: stopped,
                })
                .unwrap();
                std::fs::write(&transcript, format!("{saved}\n{marker}\n")).unwrap();
                return Some(vec![success(
                    frame.request_id.clone(),
                    ControlResult::Rewound {
                        rewound: true,
                        target_message_uuid: stopped.to_string(),
                    },
                )]);
            }
            answer(frame)
        })
    });
    let provider = ClaudeProvider::with_launcher(
        Arc::new(RecoveryLauncher {
            peer: native,
            projects,
        }),
        runtime,
    );
    request.history = forge_provider_api::SessionHistory::Durable {
        resume: Some(session.to_string().try_into()?),
    };
    let mut opened = provider.thread_open(operation_context(), request).await?;
    assert!(!journal.try_exists()?);
    let answer = run_turn(&provider, &mut opened, "next", false).await;
    assert!(matches!(
        answer.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed { .. }
    ));
    provider.shutdown(operation_context()).await?;
    Ok(())
}

/// Name how each recorded launch opened its conversation.
fn session_starts(launcher: &PeerLauncher) -> Vec<String> {
    launcher
        .record
        .lock()
        .unwrap()
        .launches
        .iter()
        .flat_map(|launch| {
            launch
                .iter()
                .filter(|argument| {
                    argument.starts_with("--session-id=") || argument.starts_with("--resume=")
                })
                .cloned()
        })
        .collect()
}

/// Restart a missing conversation only until its first turn has produced durable history.
#[tokio::test]
async fn a_missing_conversation_can_restart_only_before_the_first_turn() {
    let directory = tempfile::tempdir().unwrap();
    let peers = PeerLauncher::new(|| answering_peer(&["hel", "lo"]));
    let provider = ClaudeProvider::with_launcher(
        Arc::new(TranscriptlessLauncher {
            peers: peers.clone(),
        }),
        directory.path().join("runtime"),
    );
    let first = provider
        .thread_open(operation_context(), session_request(directory.path()))
        .await
        .unwrap();
    let session_id = first.binding.provider_session_id.clone().unwrap();

    let mut request = session_request(directory.path());
    request.history = forge_provider_api::SessionHistory::Durable {
        resume: Some(session_id.clone()),
    };
    let mut reopened = provider
        .thread_open(operation_context(), request.clone())
        .await
        .expect("the conversation the CLI never ran reopens");

    assert_eq!(
        reopened.binding.provider_session_id.as_ref(),
        Some(&session_id)
    );
    start_prompt(&provider, &reopened.binding.id, "turn-1").await;
    let (events, _) = until_completed(&mut reopened.events).await;
    assert_eq!(streamed_text(&events), "hello");

    let failed = provider.thread_open(operation_context(), request).await;
    assert!(matches!(
        failed,
        Err(ProviderError::Failure { failure, .. })
            if failure.kind() == forge_provider_api::ProviderFailureKind::Initialization
    ));
    let fresh = format!("--session-id={}", session_id.as_str());
    let resume = format!("--resume={}", session_id.as_str());
    assert_eq!(
        session_starts(&peers),
        [fresh.clone(), resume.clone(), fresh, resume]
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// A resource change restarts the process on the same session. Before the first turn the CLI
/// holds no conversation to resume, and the restart must still keep the binding.
#[tokio::test]
async fn a_resource_change_before_the_first_turn_keeps_the_binding() {
    let directory = tempfile::tempdir().unwrap();
    let peers = PeerLauncher::new(|| answering_peer(&["hel", "lo"]));
    let provider = ClaudeProvider::with_launcher(
        Arc::new(TranscriptlessLauncher {
            peers: peers.clone(),
        }),
        directory.path().join("runtime"),
    );
    let mut opened = provider
        .thread_open(operation_context(), session_request(directory.path()))
        .await
        .unwrap();
    let launches_before = peers.record.lock().unwrap().launches.len();
    let mut configuration = session_request(directory.path()).configuration;
    configuration.model.model = Some("default".into());
    provider
        .thread_configure(
            operation_context(),
            &opened.binding.id,
            configuration.clone(),
        )
        .await
        .unwrap();
    assert_eq!(peers.record.lock().unwrap().launches.len(), launches_before);

    configuration
        .resources
        .skill_overrides
        .insert("orchard-review".into(), false);

    provider
        .thread_configure(operation_context(), &opened.binding.id, configuration)
        .await
        .expect("the resource change restarts a conversation the CLI never ran");

    assert!(peers.record.lock().unwrap().launches.len() > launches_before);
    start_prompt(&provider, &opened.binding.id, "turn-1").await;
    let (events, _) = until_completed(&mut opened.events).await;
    assert_eq!(streamed_text(&events), "hello");
    provider.shutdown(operation_context()).await.unwrap();
}

/// Carry the initialize rejection through launch when no result frame arrives.
#[tokio::test]
async fn startup_diagnostic_claude_control_rejection() {
    for message in ["Working directory does not exist", "unexpected Ω", "  "] {
        let launcher = PeerLauncher::new(move || {
            Box::new(move |frame| {
                (frame.request.subtype == "initialize").then(|| {
                    vec![Reply::ControlResponse {
                        response: peer::Control::Error {
                            request_id: frame.request_id.clone(),
                            error: message.into(),
                            data: "payload-marker",
                        },
                    }]
                })
            })
        });
        let root = tempfile::tempdir().unwrap();
        let provider = ClaudeProvider::with_launcher(launcher, root.path().join("runtime"));
        let error = provider
            .thread_open(operation_context(), session_request(root.path()))
            .await
            .err()
            .expect("initialize was refused");
        assert_eq!(
            error.message(),
            (!message.trim().is_empty()).then_some(message)
        );
        assert!(!error.to_string().contains("payload-marker"));
        assert!(matches!(
            error,
            ProviderError::Failure { failure, .. }
                if failure.kind() == forge_provider_api::ProviderFailureKind::Initialization
        ));
        provider.shutdown(operation_context()).await.unwrap();
    }
}
