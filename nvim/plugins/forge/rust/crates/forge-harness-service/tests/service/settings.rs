use super::{Client, initialize, service};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::configuration::{
    ConfigurationState, ConfigureSession, PermissionChange, PermissionCommand,
};
use forge_harness::protocol::settings::{
    ConfigureTimeouts, GetSettings, ProviderDefaults, SettingsReply, SettingsTarget, UpdateSettings,
};
use forge_harness::settings::{PortableSettings, SettingScope};
use forge_harness::{
    protocol::session::{ListSessions, NewSessionRequest, ResumeSession},
    session::{ApprovalMode, SessionStore, WriteScope},
};
use forge_protocol::timeout::{InputTimeout, TimeoutUnit};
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
        host.initialize_services(1, initialize(&fixture)?).await?;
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
        let SettingsReply::Features(settings) = client.rpc(None, query).await? else {
            forge_harness::bail!("missing features")
        };
        assert_eq!(settings.revision, 1);
        let feature = settings
            .provider_features
            .iter()
            .find(|row| row.provider == "codex" && row.feature.id == "async_compaction")
            .context("missing compaction feature")?;
        assert!(feature.saved);
        assert_eq!(feature.running, restarted);
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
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
    forge_harness_storage::layout::prepare(root)?;
    std::fs::create_dir_all(root.join("user"))?;
    std::fs::create_dir(fixture.path().join(".forge"))?;
    std::fs::write(root.join("config.toml"), "[settings]\nlogging = 'error'\n")?;
    std::fs::write(root.join("user/config.toml"), "[settings]\nlogging = 'none'\n")?;
    std::fs::write(fixture.path().join(".forge/config.toml"), "[settings]\nlogging = 'warn'\n")?;
    let host = service();
    host.initialize_services(1, request).await?;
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
async fn repeated_settings_reads_reuse_the_workspace_discovery_owner() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut starts = providers.session_controls();
    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    host.initialize_services(1, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    for _ in 0..2 {
        let mut query = mock_models();
        query.target.provider = Some("codex".into());
        let reply = client.rpc(None, query).await?;
        assert!(reply.settings()?.model_catalog.is_some());
    }
    assert!(starts.try_recv().is_ok());
    assert!(starts.try_recv().is_err());
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn routing_only_catalog_reports_no_concrete_model() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (peer, _) = forge_test::provider::recording_provider(crate::descriptor());
    providers.session(peer.with_models(vec![forge_test::model("auto"), forge_test::model("default")]));
    let root = tempfile::tempdir()?;
    let host = crate::service_with(&providers);
    host.initialize_services(1, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    let error = client.rpc(None, mock_models()).await.expect_err("accepted a routing-only catalog");
    assert!(format!("{error:#}").contains("no concrete model"), "{error:#}");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn main_model_is_remembered_by_the_session_command() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let revision = test.client.rpc(None, mock_defaults()).await?.settings()?.revision;
    let patch = ProviderDefaults {
        model: Some("default".into()),
        effort: Some("default".into()),
        ..ProviderDefaults::default()
    };
    let failure = test.client
        .rpc(None, UpdateSettings::provider("mock", revision, patch))
        .await
        .expect_err("accepted main model settings into config");
    assert!(format!("{failure:#}").contains("use /model"));
    let change = ConfigureSession::default().model("default")?.effort("default")?;
    test.client.rpc(Some(&test.session), change).await?;
    let session = test.store.load_session(&test.session)?.context("missing session")?;
    let choice = test.store.load_preference(&session.workspace, "mock")?.context("missing workspace choice")?;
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
    host.initialize_services(1, launch.clone()).await?;
    let mut client = Client::new(&host);
    let defaults = client.rpc(None, mock_defaults()).await?.settings()?;
    client.rpc(None, UpdateSettings::portable(
        SettingScope::Global,
        defaults.revision,
        PortableSettings {
            approval_mode: Some(ApprovalMode::Deny),
            show_token_usage: Some(false),
            show_sticky_prompt: Some(false),
            auto_scroll_timeline: Some(false),
            ..PortableSettings::default()
        },
    )).await?;
    let preview = client
        .rpc(None, mock_models())
        .await?
        .settings()?
        .model_catalog
        .context("missing provider catalog")?
        .initial_model;
    let sessions = client.rpc(None, ListSessions::all()).await?;
    assert!(sessions.is_empty());
    let opened = host.open_session(2, launch).await?;
    let initial: forge_harness::protocol::session::SessionSnapshot = opened
        .decode_result()?
        .context("missing initial snapshot")?;
    assert_eq!(initial.show_token_usage, Some(false));
    assert!(!initial.show_sticky_prompt);
    assert!(!initial.auto_scroll_timeline);
    assert_eq!(initial.session.approval_mode, ApprovalMode::Deny);
    assert_eq!(initial.session.model, "mock-model");
    assert_eq!(initial.session.model, preview.model);
    assert_eq!(initial.session.effort, preview.effort);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn scopes_resolve_each_field_and_unsetting_restores_inheritance() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let mut revision = test.client.rpc(None, mock_defaults()).await?.settings()?.revision;
    for (scope, display) in [
        (SettingScope::Global, PortableSettings {
            show_token_usage: Some(true),
            show_sticky_prompt: Some(true),
            ..PortableSettings::default()
        }),
        (SettingScope::User, PortableSettings {
            show_sticky_prompt: Some(false),
            ..PortableSettings::default()
        }),
        (SettingScope::Workspace, PortableSettings {
            show_token_usage: Some(false),
            ..PortableSettings::default()
        }),
    ] {
        revision = test.client.rpc(None, UpdateSettings::portable(scope, revision, display))
            .await?.revision.context("missing settings revision")?;
    }
    let snapshot = test.client.rpc(None, mock_defaults()).await?.settings()?;
    assert_eq!(snapshot.desired.show_token_usage, Some(false));
    assert_eq!(snapshot.desired.show_sticky_prompt, Some(false));
    assert_eq!(snapshot.layers.workspace.show_sticky_prompt, None);
    assert_eq!(snapshot.layers.user.show_token_usage, None);

    test.client.rpc(None, UpdateSettings::portable(
        SettingScope::Workspace, snapshot.revision, PortableSettings::default()
    )).await?;
    let snapshot = test.client.rpc(None, mock_defaults()).await?.settings()?;
    assert_eq!(snapshot.desired.show_token_usage, Some(true));
    assert_eq!(snapshot.desired.show_sticky_prompt, Some(false));
    let next = test.client.rpc(Some(&test.session), NewSessionRequest::default()).await?;
    assert!(next.lsp_tools);

    test.client.rpc(None, UpdateSettings::portable(
        SettingScope::User, snapshot.revision, PortableSettings {
            lsp_tools: Some(false),
            subagent_tools: Some(false),
            ..snapshot.layers.user
        },
    )).await?;
    let disabled = test.client.rpc(Some(&test.session), NewSessionRequest::default()).await?;
    assert!(!disabled.lsp_tools);
    let snapshot = test.client.rpc(None, mock_defaults()).await?.settings()?;
    assert_eq!(snapshot.desired.subagent_tools, Some(false));
    test.shutdown().await
}

#[tokio::test]
async fn auto_scroll_defaults_to_enabled_and_accepts_a_session_override() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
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
        .rpc(session, GetSettings::default())
        .await?
        .settings()?;
    assert_eq!(settings.layers.session.auto_scroll_timeline, Some(false));
    let sibling = test.client.rpc(session, NewSessionRequest::default()).await?;
    assert!(sibling.auto_scroll_timeline);
    test.shutdown().await
}

/// Mixed dialog and slash-command edits must preserve the session's own timeout and write scope.
#[tokio::test]
async fn session_overrides_survive_permission_changes_without_changing_defaults() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let id = test.session.as_str();
    let session = Some(id);
    let timeout = InputTimeout {
        amount: 45,
        unit: TimeoutUnit::S,
    };
    client
        .rpc(
            session,
            ConfigureTimeouts {
                approval_timeout: Some(timeout),
                tool_timeout: None,
            },
        )
        .await?;
    let toggle = PermissionCommand::new(PermissionChange::ToggleYolo);
    for _ in 0..2 {
        let changed = client.rpc(session, toggle.clone()).await?;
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
            PermissionCommand::new(PermissionChange::SetApproval {
                mode: ApprovalMode::Ask,
            }),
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
        .rpc(session, GetSettings::default())
        .await?
        .settings()?;
    let layers = saved.layers;
    assert_eq!(layers.session.show_transcript_guides, Some(false));
    assert_eq!(layers.session.show_exchange_timestamps, Some(false));
    assert_eq!(layers.session.show_sticky_prompt, Some(false));
    assert_eq!(layers.session.approval_timeout, Some(timeout));
    assert!(layers.global.show_transcript_guides.is_none());
    assert!(layers.global.show_exchange_timestamps.is_none());
    assert!(layers.global.show_sticky_prompt.is_none());
    assert!(layers.global.approval_timeout.is_none());
    let sibling = client.rpc(session, NewSessionRequest::default()).await?;
    assert!(sibling.show_transcript_guides);
    assert!(sibling.show_exchange_timestamps);
    assert!(sibling.show_sticky_prompt);
    let sibling_id = sibling.session.id.as_str();
    let other = client
        .rpc(Some(sibling_id), GetSettings::default())
        .await?
        .settings()?;
    assert!(other.desired.approval_timeout.is_none());
    test.shutdown().await
}
