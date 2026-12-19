use forge_harness::error::{Context, Result};
use forge_harness::protocol::settings::{
    ApplyImport, ImportPreview, PreviewImport, ResourceSelection, SetMcpEnabled, SetSkillEnabled,
};
use forge_harness::settings::{SettingScope, SettingsStore};
use forge_provider_api::session::{McpToolSelection, McpTransport};
use forge_test::{
    client::Client,
    descriptor, initialize,
    provider::{MockProvider, held_provider},
    service_with, with_models,
};
use serde::Serialize;
use std::{collections::BTreeMap, path::Path};

fn provider_patch(
    model: Option<&'static str>,
    effort: Option<Option<&'static str>>,
) -> forge_harness::settings::ProviderPreferences {
    forge_harness::settings::ProviderPreferences::tuning(
        model.map(|model| Some(model.into())),
        effort.map(|effort| effort.map(str::to_owned)),
    )
}

#[derive(Default, Serialize)]
struct NativeSettings<'a> {
    #[serde(rename = "mcpServers")]
    servers: BTreeMap<&'static str, NativeServer<'a>>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    projects: BTreeMap<String, NativeSettings<'a>>,
}

#[derive(Serialize)]
struct NativeServer<'a> {
    command: &'a Path,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    tools: Vec<&'static str>,
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    env: BTreeMap<&'static str, &'static str>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    disabled_tools: Vec<&'static str>,
    #[serde(flatten)]
    unsupported: BTreeMap<&'static str, &'static str>,
}

impl<'a> NativeServer<'a> {
    fn new(command: &'a Path) -> Self {
        Self {
            command,
            tools: Vec::new(),
            env: BTreeMap::new(),
            disabled_tools: Vec::new(),
            unsupported: BTreeMap::new(),
        }
    }
}
use std::time::Duration;

/// Check that concurrent provider patches preserve unmodified preferences.
#[test]
fn provider_patch_preserves_other_preferences_and_rejects_stale_writers() {
    let fixture = tempfile::tempdir().unwrap();
    let mut first = SettingsStore::open(fixture.path()).unwrap();
    let mut second = SettingsStore::open(fixture.path()).unwrap();
    first
        .save_provider(
            0,
            "fixture-gamma",
            &provider_patch(Some("haiku"), Some(Some("low"))),
        )
        .unwrap();
    assert!(
        second
            .save_provider(0, "fixture-gamma", &provider_patch(Some("other"), None))
            .is_err()
    );
    second
        .save_provider(
            1,
            "fixture-gamma",
            &provider_patch(None, Some(Some("high"))),
        )
        .unwrap();
    let snapshot = first.get("workspace", "session", "fixture-gamma").unwrap();
    assert_eq!(snapshot.revision, 2);
    assert_eq!(
        snapshot.provider.unwrap(),
        provider_patch(Some("haiku"), Some(Some("high")))
    );
    assert!(
        first
            .get("workspace", "session", "fixture-delta")
            .unwrap()
            .provider
            .is_none()
    );
    first
        .save_provider(2, "fixture-gamma", &provider_patch(None, Some(None)))
        .unwrap();
    assert_eq!(
        first
            .get("workspace", "session", "fixture-gamma")
            .unwrap()
            .provider
            .unwrap(),
        provider_patch(Some("haiku"), None)
    );
}

/// Keep explicit choices across native regeneration without claiming newly added servers.
#[tokio::test]
async fn native_overrides_follow_names_after_regeneration() -> Result<()> {
    let root = tempfile::tempdir()?;
    let directory = root.path().join(".mock");
    let skill = directory.join("skills/summary");
    std::fs::create_dir_all(&skill)?;
    std::fs::write(skill.join("SKILL.md"), "---\nname: summary\n---\nSummarize.")?;
    let source = directory.join("mcp.json");
    let mut native = NativeSettings::default();
    native
        .servers
        .insert("archive", NativeServer::new(Path::new("indexer")));
    std::fs::write(&source, serde_json::to_vec(&native)?)?;

    let providers = MockProvider::default();
    let (provider, _turns) = held_provider(descriptor());
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    provider.with_session_open(move |request| {
        let _ = sent.send(request.configuration.resources);
        async { Ok(()) }
    });
    providers.session(with_models(provider)?);
    let host = service_with(&providers);
    let mut client = Client::new(&host);
    forge_harness::ensure!(
        host.initialize_services(1, initialize(&root)?)
            .await?
            .is_success(),
        "services failed to start"
    );
    let disable = |name: &str| ResourceSelection::new(SettingScope::Workspace, name, None, false);
    client.rpc(None, SetSkillEnabled(disable("summary"))).await?;
    client.rpc(None, SetMcpEnabled(disable("archive"))).await?;
    assert_eq!(std::fs::read(&source)?, serde_json::to_vec(&native)?);

    native
        .servers
        .insert("archive", NativeServer::new(Path::new("replacement")));
    native
        .servers
        .insert("search", NativeServer::new(Path::new("searcher")));
    let regenerated = serde_json::to_vec(&native)?;
    std::fs::write(&source, &regenerated)?;
    let (session, _) = client.open_session(&root).await?;
    let resources = received.recv().await.context("missing provider open")?;
    assert_eq!(resources.mcp_overrides, [("archive".into(), false)].into());
    assert_eq!(resources.skill_overrides, [("summary".into(), false)].into());
    assert!(resources.mcp.is_empty());
    let catalog = client
        .rpc(
            Some(&session),
            forge_harness::protocol::settings::ListMcp::default(),
        )
        .await?;
    assert!(catalog.iter().any(|row| row.name == "search" && row.enabled));
    assert!(catalog.iter().any(|row| row.name == "archive" && !row.enabled));
    assert_eq!(std::fs::read(source)?, regenerated);
    host.sessions.shutdown(Duration::from_secs(2)).await
}

/// Import before opening a session so the native file can change between review and launch.
#[tokio::test]
async fn native_policy_and_launch_changes_cannot_silently_widen_an_import() -> Result<()> {
    let root = tempfile::tempdir()?;
    let source = root.path().join("native.json");
    let mut project = root.path().to_string_lossy().into_owned();
    if cfg!(windows) {
        project = project.to_uppercase().replace('\\', "/");
    }
    let command = std::env::current_exe()?;
    let mut document = NativeSettings::default();
    document.servers.insert(
        "restricted",
        NativeServer {
            tools: vec!["*"],
            ..NativeServer::new(&command)
        },
    );
    document
        .servers
        .insert("changed", NativeServer::new(Path::new("original-command")));
    document
        .servers
        .insert("policy", NativeServer::new(&command));
    let restricted = NativeServer {
        tools: vec!["only-this-tool"],
        env: [("TOKEN", "literal$token")].into(),
        ..NativeServer::new(&command)
    };
    document
        .projects
        .entry(project.clone())
        .or_default()
        .servers
        .insert("restricted", restricted);
    std::fs::write(&source, serde_json::to_vec(&document)?)?;
    let providers = MockProvider::default();
    let (native, _turns) = held_provider(descriptor());
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    native.with_session_open(move |request| {
        let _ = sent.send(request.configuration.resources.mcp);
        async { Ok(()) }
    });
    providers.session(with_models(native)?);
    let host = service_with(&providers);
    let mut client = Client::new(&host);
    if !host
        .initialize_services(1, initialize(&root)?)
        .await?
        .is_success()
    {
        return Err(forge_harness::HarnessError::Rejected(
            "services failed to start".into(),
        ));
    }
    import_servers(&mut client, &source).await?;

    document
        .projects
        .get_mut(&project)
        .unwrap()
        .servers
        .get_mut("restricted")
        .unwrap()
        .env
        .insert("TOKEN", "rotated$token");
    document
        .servers
        .get_mut("policy")
        .unwrap()
        .disabled_tools
        .push("secret");
    document.servers.get_mut("changed").unwrap().command = &command;
    std::fs::write(source, serde_json::to_vec(&document)?)?;
    let (session, _store) = client.open_session(&root).await?;
    let launched = received.recv().await.context("missing launch selection")?;
    assert_eq!(launched.len(), 1);
    assert_eq!(launched[0].name, "restricted");
    assert_eq!(
        launched[0].tools,
        Some(McpToolSelection::from_names(vec!["only-this-tool".into()])?)
    );
    assert!(
        matches!(&launched[0].transport, McpTransport::Stdio { environment, .. }
        if environment.get("TOKEN").map(String::as_str) == Some("rotated$token"))
    );
    let status = client
        .rpc(
            Some(&session),
            forge_harness::protocol::settings::ListMcp { details: None },
        )
        .await?;
    assert_rejected_changes(&status)?;
    host.sessions.shutdown(Duration::from_secs(2)).await
}

fn assert_rejected_changes(servers: &[forge_provider_api::catalog::McpDefinition]) -> Result<()> {
    for (name, reason) in [
        ("changed", "launch structure changed"),
        ("policy", "disabled_tools"),
    ] {
        let row = servers
            .iter()
            .find(|row| row.name == name)
            .with_context(|| format!("missing status for {name}"))?;
        assert_eq!(
            row.status,
            forge_provider_api::catalog::McpStatus::Unavailable
        );
        assert!(
            row.status_detail
                .as_ref()
                .is_some_and(|detail| detail.to_string().contains(reason)),
            "{row:?}"
        );
    }
    Ok(())
}

#[tokio::test]
async fn unsupported_import_settings_are_blocked_without_disclosing_values() -> Result<()> {
    let root = tempfile::tempdir()?;
    let source = root.path().join("native.json");
    let command = std::env::current_exe()?;
    let mut document = NativeSettings::default();
    let unsupported = [
        "enabled_tools",
        "disabled_tools",
        "cwd",
        "timeout",
        "auth",
        "disabled",
    ];
    for key in unsupported {
        document.servers.insert(
            key,
            NativeServer {
                unsupported: [(key, "PRIVATE_POLICY_VALUE")].into(),
                ..NativeServer::new(&command)
            },
        );
    }
    std::fs::write(&source, serde_json::to_vec(&document)?)?;

    let host = service_with(&MockProvider::default());
    let mut client = Client::new(&host);
    if !host
        .initialize_services(1, initialize(&root)?)
        .await?
        .is_success()
    {
        return Err(forge_harness::HarnessError::Rejected(
            "services failed to start".into(),
        ));
    }
    let response = client
        .rpc_response(None, PreviewImport::mcp(&source))
        .await?;
    assert!(!serde_json::to_string(&response)?.contains("PRIVATE_POLICY_VALUE"));
    let preview: ImportPreview = response
        .decode_result()?
        .context("missing import preview")?;
    for key in unsupported {
        let reason = preview
            .candidate
            .iter()
            .find(|candidate| candidate.name == key)
            .and_then(|candidate| candidate.blocked.as_deref())
            .with_context(|| format!("missing rejection for {key}"))?;
        assert!(reason.contains(key), "{reason}");
    }
    host.sessions.shutdown(Duration::from_secs(2)).await
}

async fn import_servers(client: &mut Client, source: &std::path::Path) -> Result<()> {
    let preview = PreviewImport::mcp(source);
    let report = client.rpc(None, preview.clone()).await?;
    let approved: Vec<_> = report
        .candidate
        .iter()
        .filter(|entry| entry.blocked.is_none())
        .collect();
    assert_eq!(approved.len(), 3);
    client
        .rpc(
            None,
            ApplyImport {
                preview,
                operation_id: Some("import".into()),
                fingerprint: report.fingerprint,
                selected: approved.iter().map(|entry| entry.id.clone()).collect(),
                expected_revision: report.revision,
            },
        )
        .await?;
    for entry in approved {
        client
            .rpc(
                None,
                SetMcpEnabled(ResourceSelection::new(
                    SettingScope::Workspace,
                    &entry.name,
                    Some(entry.id.clone()),
                    true,
                )),
            )
            .await?;
    }
    Ok(())
}
