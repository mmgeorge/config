use super::{Client, initialize, service};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::configuration::{ConfigurationState, PermissionChange, SetPermission};
use forge_harness::protocol::settings::{
    FeatureReport, FeatureValue, GetSettings, ProviderDefaults, SettingsTarget,
};
use forge_harness::settings::{PortableSettings, SettingScope};
use forge_harness::{
    protocol::session::{NewSessionRequest, ResumeSession},
    session::{AccessPolicy, ApprovalMode, DirectoryScope, WriteScope},
};
use forge_protocol::timeout::{InputTimeout, TimeoutUnit};
use forge_test::protocol::session::all_sessions;
use forge_test::protocol::settings::{ConfigureSession, SettingsView, UpdateSettings};
use std::time::Duration;

/// A workspace feature edit is visible immediately and applies on the next host launch.
#[tokio::test]
async fn provider_features_are_validated_and_frozen_until_restart() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let enable = |provider, feature: &str| {
        let mut update = UpdateSettings::provider(
            provider,
            0,
            ProviderDefaults {
                features: Some([(feature.to_owned(), true)].into()),
                ..ProviderDefaults::default()
            },
        );
        update.scope = SettingScope::Workspace;
        update
    };
    for restarted in [false, true] {
        let host = service();
        forge_test::initialize_services(&host, initialize(&fixture)?).await?;
        let mut client = Client::new(&host);
        if !restarted {
            for (provider, feature) in [("copilot", "async_compaction"), ("codex", "goals")] {
                let error = client
                    .rpc(None, enable(provider, feature))
                    .await
                    .unwrap_err();
                assert!(
                    format!("{error:#}").contains("unknown or managed feature"),
                    "{error:#}"
                );
            }
            client
                .rpc(None, enable("codex", "async_compaction"))
                .await?;
        }
        let query = GetSettings {
            provider_features_only: true,
            ..GetSettings::default()
        };
        let settings = client.rpc_as::<FeatureReport>(None, query).await?;
        assert_eq!(settings.revision, 1);
        let feature = settings
            .provider_features
            .iter()
            .find(|row| row.provider == "codex" && row.feature.id == "async_compaction")
            .context("missing compaction feature")?;
        assert!(matches!(feature.saved, FeatureValue::Switch(true)));
        assert!(matches!(feature.running, FeatureValue::Switch(enabled) if enabled == restarted));
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

#[tokio::test]
async fn provider_preferences_survive_a_settings_update_and_reject_its_retry() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let before = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    let preference = ProviderDefaults {
        features: Some([("async_compaction".into(), true)].into()),
        ..ProviderDefaults::default()
    };
    let update = || {
        UpdateSettings::portable(
            SettingScope::Global,
            before.revision,
            PortableSettings {
                branch_prefix: Some("orchard/".into()),
                provider_settings: [("codex".into(), (&preference).into())].into(),
                ..before.layers.global.clone()
            },
        )
    };
    let saved = test.client.rpc(None, update()).await?;
    let error = test.client.rpc(None, update()).await.unwrap_err();
    assert!(
        format!("{error:#}").contains("settings revision conflict"),
        "{error:#}"
    );
    let after = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    assert_eq!(saved.revision, Some(after.revision));
    assert_eq!(
        after.layers.global.branch_prefix.as_deref(),
        Some("orchard/")
    );
    assert_eq!(
        after.layers.global.provider_settings["codex"],
        (&preference).into()
    );
    test.shutdown().await
}

#[tokio::test]
async fn codex_context_window_tracks_saved_and_running_scopes() -> Result<()> {
    use forge_harness::protocol::settings::ContextWindow::{Auto, Tokens};

    let fixture = tempfile::tempdir()?;
    let request = initialize(&fixture)?;
    let root = std::path::Path::new(&request.data_root);
    forge_history::layout::prepare(root)?;
    std::fs::create_dir_all(root.join("user"))?;
    let section = "[settings.provider_settings.codex]";
    std::fs::write(
        root.join("config.toml"),
        format!("{section}\nmodel_context_window = 42000\n"),
    )?;
    std::fs::write(
        root.join("user/config.toml"),
        format!("{section}\nmodel_context_window = 'Auto'\n"),
    )?;
    let host = service();
    forge_test::initialize_services(&host, request).await?;
    let mut client = Client::new(&host);
    let before = client.rpc_as::<SettingsView>(None, mock_defaults()).await?;
    let update = UpdateSettings::portable(
        SettingScope::Workspace,
        before.revision,
        before.layers.global,
    );
    client.rpc(None, update).await?;
    let query = GetSettings {
        provider_features_only: true,
        ..GetSettings::default()
    };
    let report = client.rpc_as::<FeatureReport>(None, query).await?;
    let window = report
        .provider_features
        .iter()
        .find(|row| row.provider == "codex" && row.feature.id == "model_context_window")
        .context("missing Codex context window")?;
    assert_eq!(window.running, FeatureValue::ContextWindow(Auto));
    assert_eq!(window.saved, FeatureValue::ContextWindow(Tokens(42000)));
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[derive(serde::Serialize)]
struct TraceStatusQuery {}

#[derive(serde::Deserialize)]
struct TraceStatus {
    level: String,
}

impl forge_protocol::RpcRequest for TraceStatusQuery {
    const METHOD: &'static str = "host.trace.status";
    type Response = TraceStatus;
}

/// Workspace logging takes precedence when opening the host's trace writer.
#[tokio::test]
async fn trace_uses_the_workspaces_logging_preference() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let request = initialize(&fixture)?;
    let root = std::path::Path::new(&request.data_root);
    forge_history::layout::prepare(root)?;
    std::fs::create_dir_all(root.join("user"))?;
    std::fs::create_dir(fixture.path().join(".forge"))?;
    std::fs::write(root.join("config.toml"), "[settings]\nlogging = 'error'\n")?;
    std::fs::write(
        root.join("user/config.toml"),
        "[settings]\nlogging = 'none'\n",
    )?;
    std::fs::write(
        fixture.path().join(".forge/config.toml"),
        "[settings]\nlogging = 'warn'\n",
    )?;
    let host = service();
    forge_test::initialize_services(&host, request).await?;
    let status = Client::new(&host).rpc(None, TraceStatusQuery {}).await?;
    assert_eq!(status.level, "warn");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

fn mock_defaults() -> GetSettings {
    GetSettings {
        target: SettingsTarget {
            provider: Some("mock".into()),
            workspace: None,
        },
        ..GetSettings::default()
    }
}

fn mock_models() -> GetSettings {
    GetSettings {
        include_models: true,
        ..mock_defaults()
    }
}

#[tokio::test]
async fn antigravity_effort_is_selectable_before_the_first_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let providers = crate::MockProvider::default();
    let _turns = providers.record_turns("antigravity", "mock-model")?;
    let host = crate::service_with(&providers);
    let mut client = Client::new(&host);
    let mut request = initialize(&root)?;
    request.provider.kind = forge_test::provider::catalog().select("antigravity")?;
    request.model = "mock-model".into();
    let opened = forge_test::open_session(&host, request).await?;
    let snapshot: forge_harness::protocol::session::SessionSnapshot = opened
        .decode_result()?
        .context("Antigravity failed to open")?;
    let id = snapshot.session.id.as_str();
    client
        .rpc(Some(id), ConfigureSession::default().effort("high"))
        .await?;
    assert!(
        client
            .rpc(Some(id), ConfigureSession::default().effort("xhigh"))
            .await
            .is_err()
    );
    let state = client.state(id).await?;
    assert_eq!(state.session.effort, "high");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn repeated_settings_reads_reuse_workspace_discovery() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut starts = providers.session_controls();
    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    forge_test::initialize_services(&host, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    for _ in 0..2 {
        let mut query = mock_models();
        query.target.provider = Some("codex".into());
        let reply = client.rpc_as::<SettingsView>(None, query).await?;
        assert!(reply.model_catalog.is_some());
    }
    assert!(starts.try_recv().is_ok());
    assert!(starts.try_recv().is_err());
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn routing_only_catalog_reports_no_concrete_model() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (peer, _) = forge_test::provider::recording_provider(crate::descriptor());
    providers.session(peer.with_models(vec![
        forge_test::model("auto"),
        forge_test::model("default"),
    ]));
    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    forge_test::initialize_services(&host, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    let error = client
        .rpc_as::<SettingsView>(None, mock_models())
        .await
        .expect_err("accepted a routing-only catalog");
    assert!(
        format!("{error:#}").contains("no concrete model"),
        "{error:#}"
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn main_model_is_remembered_by_the_session_command() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let revision = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?
        .revision;
    let patch = ProviderDefaults {
        model: Some("default".into()),
        effort: Some("default".into()),
        ..ProviderDefaults::default()
    };
    let failure = test
        .client
        .rpc(None, UpdateSettings::provider("mock", revision, patch))
        .await
        .expect_err("accepted main model settings into config");
    assert!(format!("{failure:#}").contains("use /model"));
    let change = ConfigureSession::default()
        .model("default")
        .effort("default");
    test.client.rpc(Some(&test.session), change).await?;
    let session = test
        .store
        .load_session(&test.session)?
        .context("missing session")?;
    let choice = test
        .store
        .load_preference(&session.workspace, "mock")?
        .context("missing workspace choice")?;
    assert_eq!(choice.model, "mock-model");
    assert_eq!(choice.effort, "medium");
    test.shutdown().await
}

#[tokio::test]
async fn defaults_configured_before_opening_apply_to_the_first_session() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    // Catalog discovery resolves the "default" alias after the opening snapshot.
    let mut launch = initialize(&fixture)?;
    launch.model = "mock-model".into();
    let root = std::path::Path::new(&launch.data_root);
    forge_history::layout::prepare(root)?;
    std::fs::write(
        root.join("config.toml"),
        "[settings]\napproval_mode = 'deny'\naccess = { sandbox = true, read_access = 'full', write_access = 'off', writable_directory = [] }\n",
    )?;
    forge_test::initialize_services(&host, launch.clone()).await?;
    let mut client = Client::new(&host);
    let defaults = client.rpc_as::<SettingsView>(None, mock_defaults()).await?;
    client
        .rpc(
            None,
            UpdateSettings::portable(
                SettingScope::Global,
                defaults.revision,
                PortableSettings {
                    show_token_usage: Some(false),
                    show_sticky_prompt: Some(false),
                    auto_scroll_timeline: Some(false),
                    ..defaults.layers.global
                },
            ),
        )
        .await?;
    assert!(!std::fs::read_to_string(root.join("config.toml"))?.contains("read_access"));
    let preview = client
        .rpc_as::<SettingsView>(None, mock_models())
        .await?
        .model_catalog
        .context("missing provider catalog")?
        .initial_model;
    let sessions = client.rpc(None, all_sessions()).await?;
    assert!(sessions.is_empty());
    let opened = forge_test::open_session(&host, launch).await?;
    let initial: forge_harness::protocol::session::SessionSnapshot = opened
        .decode_result()?
        .context("missing initial snapshot")?;
    assert_eq!(initial.show_token_usage, Some(false));
    assert!(!initial.show_sticky_prompt);
    assert!(!initial.auto_scroll_timeline);
    assert_eq!(initial.session.approval_mode, ApprovalMode::Deny);
    assert_eq!(
        initial.session.access.read_access,
        DirectoryScope::Workspace
    );
    assert_eq!(initial.session.access.write_access, WriteScope::Off);
    assert_eq!(initial.session.model, "mock-model");
    assert_eq!(initial.session.model, preview.model);
    assert_eq!(initial.session.effort, preview.effort);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn file_settings_reject_session_permission_elevation() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let snapshot = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    let edit = PortableSettings {
        access: Some(AccessPolicy {
            write_access: WriteScope::Full,
            ..AccessPolicy::default()
        }),
        ..PortableSettings::default()
    };
    let failed = test
        .client
        .rpc(
            None,
            UpdateSettings::portable(SettingScope::Global, snapshot.revision, edit),
        )
        .await
        .unwrap_err();
    assert!(format!("{failed:#}").contains("change read and write scope through /permissions"));
    assert_eq!(
        test.client
            .rpc_as::<SettingsView>(None, mock_defaults())
            .await?
            .revision,
        snapshot.revision
    );
    test.shutdown().await
}

#[tokio::test]
async fn session_edits_cannot_pin_file_settings() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = Some(test.session.as_str());
    let before = test
        .client
        .rpc_as::<SettingsView>(session, GetSettings::default())
        .await?;
    for edit in [
        PortableSettings {
            subagent_tools: Some(false),
            ..Default::default()
        },
        PortableSettings {
            lsp_tools: Some(false),
            ..Default::default()
        },
        PortableSettings {
            session_tools: Some(false),
            ..Default::default()
        },
        PortableSettings {
            access: Some(AccessPolicy::default()),
            ..Default::default()
        },
        PortableSettings {
            approval_timeout: Some(InputTimeout::default()),
            ..Default::default()
        },
        PortableSettings {
            tool_timeout: Some(InputTimeout::default()),
            ..Default::default()
        },
    ] {
        let request = UpdateSettings::portable(SettingScope::Session, before.revision, edit);
        let error = test.client.rpc(session, request).await.unwrap_err();
        assert!(format!("{error:#}").contains("require a file scope"));
    }
    let after = test
        .client
        .rpc_as::<SettingsView>(session, GetSettings::default())
        .await?;
    assert_eq!(after.revision, before.revision);
    assert_eq!(after.layers.session, before.layers.session);
    test.shutdown().await
}

#[tokio::test]
async fn scopes_resolve_each_field_and_unsetting_restores_inheritance() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let mut revision = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?
        .revision;
    for (scope, display) in [
        (
            SettingScope::Global,
            PortableSettings {
                show_token_usage: Some(true),
                show_sticky_prompt: Some(true),
                ..PortableSettings::default()
            },
        ),
        (
            SettingScope::User,
            PortableSettings {
                show_sticky_prompt: Some(false),
                ..PortableSettings::default()
            },
        ),
        (
            SettingScope::Workspace,
            PortableSettings {
                show_token_usage: Some(false),
                ..PortableSettings::default()
            },
        ),
    ] {
        revision = test
            .client
            .rpc(None, UpdateSettings::portable(scope, revision, display))
            .await?
            .revision
            .context("missing settings revision")?;
    }
    let snapshot = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    assert_eq!(snapshot.desired.show_token_usage, Some(false));
    assert_eq!(snapshot.desired.show_sticky_prompt, Some(false));
    assert_eq!(snapshot.layers.workspace.show_sticky_prompt, None);
    assert_eq!(snapshot.layers.user.show_token_usage, None);
    assert_eq!(snapshot.resolved.global.show_sticky_prompt, Some(true));
    assert_eq!(snapshot.resolved.user.show_token_usage, Some(true));
    assert_eq!(snapshot.resolved.user.show_sticky_prompt, Some(false));
    assert_eq!(snapshot.resolved.workspace.show_token_usage, Some(false));
    assert_eq!(snapshot.resolved.workspace.show_sticky_prompt, Some(false));

    test.client
        .rpc(
            None,
            UpdateSettings::portable(
                SettingScope::Workspace,
                snapshot.revision,
                PortableSettings::default(),
            ),
        )
        .await?;
    let snapshot = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    assert_eq!(snapshot.desired.show_token_usage, Some(true));
    assert_eq!(snapshot.desired.show_sticky_prompt, Some(false));
    let next = test
        .client
        .rpc(Some(&test.session), NewSessionRequest::default())
        .await?;
    assert!(next.permission_state.lsp_tools.running);

    test.client
        .rpc(
            None,
            UpdateSettings::portable(
                SettingScope::User,
                snapshot.revision,
                PortableSettings {
                    lsp_tools: Some(false),
                    subagent_tools: Some(false),
                    ..snapshot.layers.user
                },
            ),
        )
        .await?;
    let disabled = test
        .client
        .rpc(Some(&test.session), NewSessionRequest::default())
        .await?;
    assert!(!disabled.permission_state.lsp_tools.running);
    let snapshot = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    assert_eq!(snapshot.desired.subagent_tools, Some(false));
    test.shutdown().await
}

#[tokio::test]
async fn auto_scroll_defaults_to_enabled_and_accepts_a_session_override() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = Some(test.session.as_str());
    let resume = ResumeSession {
        session_id: test.session.as_str().into(),
    };
    let initial = test.client.rpc(session, resume.clone()).await?;
    assert!(initial.auto_scroll_timeline);

    test.client
        .rpc(
            session,
            ConfigureSession::default().auto_scroll_timeline(false),
        )
        .await?;
    let updated = test.client.rpc(session, resume).await?;
    assert!(!updated.auto_scroll_timeline);
    let settings = test
        .client
        .rpc_as::<SettingsView>(session, GetSettings::default())
        .await?;
    assert_eq!(settings.layers.session.auto_scroll_timeline, Some(false));
    let sibling = test
        .client
        .rpc(session, NewSessionRequest::default())
        .await?;
    assert!(sibling.auto_scroll_timeline);
    test.shutdown().await
}

#[tokio::test]
async fn changing_providers_inherits_persistent_tool_settings() -> Result<()> {
    let providers = forge_test::provider::MockProvider::default();
    providers.record_turns("claude", "alternate-model")?;
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.chat("Sort the fruit labels").await?;
    test.wait_idle().await?;
    let settings = test
        .client
        .rpc_as::<SettingsView>(None, mock_defaults())
        .await?;
    test.client
        .rpc(
            Some(&test.session),
            UpdateSettings::portable(
                SettingScope::User,
                settings.revision,
                PortableSettings {
                    lsp_tools: Some(false),
                    session_tools: Some(false),
                    ..settings.layers.user
                },
            ),
        )
        .await?;
    let child = test.fork_to("claude").await?;
    let snapshot = test
        .client
        .rpc(
            Some(&child),
            ResumeSession {
                session_id: child.clone(),
            },
        )
        .await?;
    assert!(!snapshot.permission_state.lsp_tools.running);
    assert!(!snapshot.permission_state.session_tools.running);
    test.shutdown().await
}

/// Mix configuration and permission edits while preserving their respective scopes.
#[tokio::test]
async fn session_overrides_survive_permission_changes_without_changing_defaults() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let client = &mut test.client;
    let id = test.session.as_str();
    let session = Some(id);
    let timeout = InputTimeout {
        amount: 45,
        unit: TimeoutUnit::S,
    };
    let settings = client
        .rpc_as::<SettingsView>(session, GetSettings::default())
        .await?;
    let receipt = client
        .rpc(
            session,
            UpdateSettings::portable(
                SettingScope::User,
                settings.revision,
                PortableSettings {
                    approval_timeout: Some(timeout),
                    ..settings.layers.user
                },
            ),
        )
        .await?;
    assert!(matches!(
        receipt.state,
        forge_harness::protocol::settings::SettingsState::Completed
    ));
    for id in ["enable-yolo", "disable-yolo"] {
        let toggle = SetPermission::new(id, PermissionChange::ToggleYolo);
        let changed = client.rpc(session, toggle).await?;
        assert_eq!(changed.state, ConfigurationState::Completed, "{changed:?}");
    }
    let resume = ResumeSession {
        session_id: id.into(),
    };
    let snapshot = client.rpc(session, resume.clone()).await?;
    let mut access = snapshot.session.access;
    access.write_access = WriteScope::Workspace;
    client
        .rpc(
            session,
            ConfigureSession::default()
                .access(access)
                .show_transcript_guides(false)
                .show_exchange_timestamps(false)
                .show_sticky_prompt(false),
        )
        .await?;
    let changed = client
        .rpc(
            session,
            SetPermission::new(
                "ask",
                PermissionChange::SetApproval {
                    mode: ApprovalMode::Ask,
                },
            ),
        )
        .await?;
    assert_eq!(changed.state, ConfigurationState::Completed, "{changed:?}");
    let current = client.rpc(session, resume).await?;
    assert_eq!(current.session.access.write_access, WriteScope::Workspace);
    assert_eq!(
        current.access_preference.write_access,
        WriteScope::Workspace
    );
    assert_eq!(current.session.approval_timeout, timeout);
    assert!(!current.show_transcript_guides);
    assert!(!current.show_exchange_timestamps);
    assert!(!current.show_sticky_prompt);
    let saved = client
        .rpc_as::<SettingsView>(session, GetSettings::default())
        .await?;
    let layers = saved.layers;
    assert_eq!(layers.session.show_transcript_guides, Some(false));
    assert_eq!(layers.session.show_exchange_timestamps, Some(false));
    assert_eq!(layers.session.show_sticky_prompt, Some(false));
    assert!(layers.session.approval_timeout.is_none());
    assert!(layers.global.show_transcript_guides.is_none());
    assert!(layers.global.show_exchange_timestamps.is_none());
    assert!(layers.global.show_sticky_prompt.is_none());
    assert_eq!(layers.user.approval_timeout, Some(timeout));
    let sibling = client.rpc(session, NewSessionRequest::default()).await?;
    assert!(sibling.show_transcript_guides);
    assert!(sibling.show_exchange_timestamps);
    assert!(sibling.show_sticky_prompt);
    assert_eq!(sibling.session.approval_timeout, timeout);
    test.shutdown().await
}
