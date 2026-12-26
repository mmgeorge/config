use forge_harness::error::{Context, Result};
use forge_harness::protocol::settings::GetSettings;
use forge_harness::settings::{PortableSettings, SettingScope};
use forge_provider_api::catalog::{McpDefinition, McpStatus, McpTransportKind};
use forge_test::protocol::settings::{SettingsView, UpdateSettings};
use forge_test::{
    client::Client,
    descriptor, initialize,
    provider::{MockProvider, held_provider},
    service_with, with_models,
};
use std::time::Duration;

fn reported_server(name: &str, enabled: bool) -> McpDefinition {
    McpDefinition {
        name: name.into(),
        enabled,
        status: if enabled {
            McpStatus::Connected
        } else {
            McpStatus::Disabled
        },
        transport: McpTransportKind::Stdio,
        resource_id: None,
        scope: None,
        source_path: None,
        status_detail: None,
        token_count: None,
        token_estimated: false,
        tools: Vec::new(),
        tool_error: None,
    }
}

/// Preserve overrides at launch, including ones the provider no longer reports.
#[tokio::test]
async fn native_overrides_reach_the_provider_at_launch() -> Result<()> {
    let root = tempfile::tempdir()?;
    let providers = MockProvider::default();
    let (provider, _turns) = held_provider(descriptor());
    provider.with_skills(Vec::new());
    provider.with_mcp_answer(|_| async {
        Ok(vec![
            reported_server("archive", false),
            reported_server("search", true),
        ])
    });
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    provider.with_session_open(move |request| {
        let _ = sent.send(request.configuration.resources);
        async { Ok(()) }
    });
    providers.session(with_models(provider));
    let host = service_with(&providers);
    let mut client = Client::new(&host);
    forge_harness::ensure!(
        forge_test::initialize_services(&host, initialize(&root)?)
            .await?
            .is_success(),
        "services failed to start"
    );
    let current = client
        .rpc_as::<SettingsView>(None, GetSettings::default())
        .await?;
    let choices = PortableSettings {
        skill: [("native:mock:summary".into(), false)].into(),
        mcp: [
            ("native:mock:archive".into(), false),
            ("native:mock:retired".into(), true),
        ]
        .into(),
        ..PortableSettings::default()
    };
    client
        .rpc(
            None,
            UpdateSettings::portable(SettingScope::Workspace, current.revision, choices),
        )
        .await?;
    let (session, _) = client.open_session(&root).await?;
    let resources = received.recv().await.context("missing provider open")?;
    assert_eq!(
        resources.mcp_overrides,
        [("archive".into(), false), ("retired".into(), true)].into()
    );
    assert_eq!(
        resources.skill_overrides,
        [("summary".into(), false)].into()
    );
    let skills = client
        .rpc(
            Some(&session),
            forge_test::protocol::settings::ListSkills {},
        )
        .await?;
    assert!(skills.is_empty(), "{skills:?}");
    let catalog = client
        .rpc(
            Some(&session),
            forge_harness::protocol::settings::ListMcp::default(),
        )
        .await?;
    assert_eq!(catalog.len(), 2, "{catalog:?}");
    assert!(
        catalog
            .iter()
            .any(|row| row.name == "search" && row.enabled)
    );
    assert!(
        catalog
            .iter()
            .any(|row| row.name == "archive" && !row.enabled)
    );
    host.sessions.shutdown(Duration::from_secs(2)).await
}
