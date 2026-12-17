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
use std::num::NonZeroUsize;
use std::time::Duration;

/// A feature edit is visible immediately but takes effect only on the next host launch.
#[tokio::test]
async fn provider_features_are_validated_and_frozen_until_restart() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let enable = |provider, feature: &str| {
        UpdateSettings::provider(
            provider,
            0,
            ProviderDefaults {
                features: Some([(feature.to_owned(), true)].into()),
                ..ProviderDefaults::default()
            },
        )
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

async fn set_defaults(
    client: &mut Client,
    revision: u64,
    desired: PortableSettings,
    provider: ProviderDefaults,
) -> Result<()> {
    let saved = client
        .rpc(
            None,
            UpdateSettings::portable(SettingScope::Global, revision, desired),
        )
        .await?;
    let revision = saved.revision.context("missing saved revision")?;
    client
        .rpc(None, UpdateSettings::provider("mock", revision, provider))
        .await?;
    Ok(())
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
async fn default_commands_save_concrete_provider_and_workspace_choices() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let revision = test.client.rpc(None, mock_defaults()).await?.settings()?.revision;
    let patch = ProviderDefaults {
        model: Some("default".into()),
        effort: Some("default".into()),
        ..ProviderDefaults::default()
    };
    test.client.rpc(None, UpdateSettings::provider("mock", revision, patch)).await?;
    let saved = test.client.rpc(None, mock_defaults()).await?.settings()?.provider.context("missing defaults")?;
    assert_eq!(saved.model.as_deref(), Some("mock-model"));
    assert_eq!(saved.effort.as_deref(), Some("medium"));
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
    host.initialize_services(1, initialize(&fixture)?).await?;
    let mut client = Client::new(&host);
    let defaults = client.rpc(None, mock_defaults()).await?.settings()?;
    set_defaults(
        &mut client,
        defaults.revision,
        PortableSettings {
            approval_mode: Some(ApprovalMode::Deny),
            subagent_limit: Some(NonZeroUsize::try_from(12usize)?.into()),
            show_token_usage: Some(false),
            show_sticky_prompt: Some(false),
            ..PortableSettings::default()
        },
        ProviderDefaults {
            model: Some("mock-model".into()),
            effort: Some("low".into()),
            ..ProviderDefaults::default()
        },
    )
    .await?;
    let preview = client
        .rpc(None, mock_models())
        .await?
        .settings()?
        .model_catalog
        .context("missing provider catalog")?
        .initial_model;
    forge_test_support::protocol::assert_matches_recording("initial-model.json", &preview);
    let sessions = client.rpc(None, ListSessions::all()).await?;
    assert!(sessions.is_empty());
    let opened = host.open_session(2, initialize(&fixture)?).await?;
    let initial: forge_harness::protocol::session::SessionSnapshot = opened
        .decode_result()?
        .context("missing initial snapshot")?;
    assert_eq!(initial.subagent_limit, 12);
    assert_eq!(initial.show_token_usage, Some(false));
    assert!(!initial.show_sticky_prompt);
    assert_eq!(initial.session.approval_mode, ApprovalMode::Deny);
    assert_eq!(initial.session.model, "mock-model");
    assert_eq!(initial.session.effort, "low");
    assert_eq!(initial.session.model, preview.model);
    assert_eq!(initial.session.effort, preview.effort);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn newer_global_defaults_supersede_workspace_choices_only_for_new_sessions() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let client = &mut test.client;
    let session = test.session.as_str();
    let defaults = client.rpc(None, mock_defaults()).await?.settings()?;
    set_defaults(
        client,
        defaults.revision,
        PortableSettings {
            approval_mode: Some(ApprovalMode::Deny),
            ..PortableSettings::default()
        },
        ProviderDefaults {
            effort: Some("low".into()),
            ..ProviderDefaults::default()
        },
    )
    .await?;
    client
        .rpc(
            Some(session),
            ConfigureSession::default()
                .approval_mode(forge_harness::session::ApprovalMode::Deny)
                .effort("high")?,
        )
        .await?;
    let inherited = client
        .rpc(Some(session), NewSessionRequest::default())
        .await?;
    assert_eq!(inherited.session.effort, "high");
    let global = client.rpc(None, mock_models()).await?.settings()?;
    let preview = global.model_catalog.context("missing workspace catalog")?;
    assert_eq!(preview.initial_model.effort, inherited.session.effort);
    assert_eq!(
        global
            .provider
            .context("missing provider")?
            .effort
            .as_deref(),
        Some("low")
    );
    set_defaults(
        client,
        global.revision,
        PortableSettings {
            approval_mode: Some(ApprovalMode::Ask),
            subagent_limit: Some(NonZeroUsize::try_from(20usize)?.into()),
            ..PortableSettings::default()
        },
        ProviderDefaults {
            effort: Some("medium".into()),
            ..ProviderDefaults::default()
        },
    )
    .await?;
    let resumed = client
        .rpc(
            Some(session),
            ResumeSession {
                session_id: session.to_owned(),
            },
        )
        .await?;
    assert_eq!(resumed.session.approval_mode, ApprovalMode::Deny);
    assert_eq!(resumed.session.effort, "high");
    let preview = client
        .rpc(None, mock_models())
        .await?
        .settings()?
        .model_catalog
        .context("missing updated catalog")?;
    let next = client
        .rpc(Some(session), NewSessionRequest::default())
        .await?;
    assert_eq!(next.subagent_limit, 20);
    assert_eq!(next.session.approval_mode, ApprovalMode::Ask);
    assert_eq!(next.session.effort, "medium");
    assert_eq!(preview.initial_model.effort, next.session.effort);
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
                .subagent_limit(24)?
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
    assert_eq!(current.subagent_limit, 24);
    assert!(!current.show_transcript_guides);
    assert!(!current.show_exchange_timestamps);
    assert!(!current.show_sticky_prompt);
    let saved = client
        .rpc(session, GetSettings::default())
        .await?
        .settings()?;
    let layers = saved.layers;
    assert_eq!(
        layers.session.subagent_limit,
        Some(NonZeroUsize::try_from(24usize)?.into())
    );
    assert_eq!(layers.session.show_transcript_guides, Some(false));
    assert_eq!(layers.session.show_exchange_timestamps, Some(false));
    assert_eq!(layers.session.show_sticky_prompt, Some(false));
    assert_eq!(layers.session.approval_timeout, Some(timeout));
    assert!(layers.global.subagent_limit.is_none());
    assert!(layers.global.show_transcript_guides.is_none());
    assert!(layers.global.show_exchange_timestamps.is_none());
    assert!(layers.global.show_sticky_prompt.is_none());
    assert!(layers.global.approval_timeout.is_none());
    let sibling = client.rpc(session, NewSessionRequest::default()).await?;
    assert!(sibling.show_transcript_guides);
    assert!(sibling.show_exchange_timestamps);
    assert!(sibling.show_sticky_prompt);
    assert_eq!(sibling.subagent_limit, 8);
    let sibling_id = sibling.session.id.as_str();
    let other = client
        .rpc(Some(sibling_id), GetSettings::default())
        .await?
        .settings()?;
    assert!(other.desired.approval_timeout.is_none());
    test.shutdown().await
}
