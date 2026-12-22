use forge_harness::error::{Context, Result};
use forge_harness::protocol::settings::{
    ApplyImport, GetSettings, ImportPreview, PreviewImport, ResourceSelection, SetMcpEnabled,
    UpdateSettings,
};
use forge_harness::settings::{PortableSettings, SettingScope, SettingsStore};
use forge_provider_api::catalog::{McpDefinition, McpStatus, McpTransportKind};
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

/// Exercise all three settings files, explicit false, inheritance and user-authored comments.
#[test]
fn scope_precedence_and_unset_preserve_sibling_tables() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let workspace = root.path().join("example");
    let path = workspace.to_str().unwrap();
    std::fs::write(root.path().join("config.toml"), "[settings]\nstatus_thoughts = true\n")?;
    let mut user = PortableSettings { status_thoughts: Some(false), ..Default::default() };
    let rev = store.update(0, SettingScope::User, path, "", &user)?;
    assert_eq!(store.get(path, "", "mock")?.desired.status_thoughts, Some(false));
    let file = workspace.join(".forge/config.toml");
    std::fs::create_dir_all(file.parent().unwrap())?;
    let original = "# preserved\n[worktree]\nbranch_prefix = 'sample/'\n";
    std::fs::write(&file, original)?;
    user.status_thoughts = Some(true);
    let rev = store.update(rev, SettingScope::Workspace, path, "", &user)?;
    assert_eq!(store.get(path, "", "mock")?.desired.status_thoughts, Some(true));
    store.reset(rev, SettingScope::Workspace, path, "")?;
    assert_eq!(store.get(path, "", "mock")?.desired.status_thoughts, Some(false));
    assert_eq!(std::fs::read_to_string(file)?, original);
    assert!(!root.path().join("settings.db").exists());
    Ok(())
}

#[test]
fn scoped_settings_drop_retired_check_preferences() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let file = root.path().join("config.toml");
    std::fs::write(
        &file,
        "[settings]\nautomatic_checks = true\ncheck_timing = 'between_work'\nstatus_thoughts = true\n",
    )?;
    let mut layer = store.layer_settings(SettingScope::Global, "", "")?;
    assert_eq!(layer.automatic_checks, None);
    assert_eq!(layer.check_timing, None);
    assert_eq!(layer.status_thoughts, Some(true));
    layer.status_thoughts = Some(false);
    store.update(0, SettingScope::Global, "", "", &layer)?;
    let saved = std::fs::read_to_string(file)?;
    assert!(!saved.contains("automatic_checks"));
    assert!(!saved.contains("check_timing"));
    assert!(saved.contains("status_thoughts = false"));
    Ok(())
}

#[test]
fn clearing_access_keeps_legacy_restrictions_and_follows_lower_scope_changes() -> Result<()> {
    use forge_harness::session::{AccessPolicy, ApprovalMode, WriteScope};

    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let user = root.path().join("user");
    std::fs::create_dir_all(&user)?;
    std::fs::write(
        user.join("config.toml"),
        "[settings]\napproval_mode = 'deny'\naccess = { sandbox = false, write_access = 'off', writable_directory = [] }\n",
    )?;
    let revision = store.reset(0, SettingScope::User, "", "")?;
    let reset = store.get("", "", "mock")?.desired;
    let access = reset.access.context("missing inherited access")?;
    assert!(access.sandbox);
    assert_eq!(access.write_access, WriteScope::Off);
    assert_eq!(reset.approval_mode, Some(ApprovalMode::Deny));

    let defaults = PortableSettings {
        access: Some(AccessPolicy {
            sandbox: false,
            ..AccessPolicy::default()
        }),
        ..PortableSettings::default()
    };
    store.update(revision, SettingScope::Global, "", "", &defaults)?;
    let changed = store.get("", "", "mock")?.desired;
    let access = changed.access.context("missing updated access")?;
    assert!(!access.sandbox);
    assert_eq!(access.write_access, WriteScope::Off);
    Ok(())
}

#[test]
fn workspace_edits_preserve_unapproved_controls_without_enabling_them() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let workspace = root.path().join("garden");
    let path = workspace.to_str().unwrap();
    let file = workspace.join(".forge/config.toml");
    std::fs::create_dir_all(file.parent().unwrap())?;
    std::fs::write(
        &file,
        "[settings]\nlsp_tools = false\nsubagent_tools = true\ncheck_editing = true\n",
    )?;
    let mut layer = store.get(path, "", "mock")?.desired;
    assert_eq!(layer.lsp_tools, Some(false));
    assert_eq!(layer.check_editing, None);
    layer.status_thoughts = Some(true);
    store.update(0, SettingScope::Workspace, path, "", &layer)?;
    let saved = std::fs::read_to_string(file)?;
    assert!(saved.contains("subagent_tools = true"));
    assert!(!saved.contains("check_editing"));
    assert_eq!(store.get(path, "", "mock")?.desired, layer);
    Ok(())
}

/// Check that concurrent provider patches preserve unmodified preferences.
#[test]
fn provider_patch_preserves_other_preferences_and_rejects_stale_writers() {
    let fixture = tempfile::tempdir().unwrap();
    let mut first = SettingsStore::open(fixture.path()).unwrap();
    let mut second = SettingsStore::open(fixture.path()).unwrap();
    first
        .save_provider(
            0,
            "commit",
            &provider_patch(Some("haiku"), Some(Some("low"))),
        )
        .unwrap();
    assert!(
        second
            .save_provider(0, "commit", &provider_patch(Some("other"), None))
            .is_err()
    );
    second
        .save_provider(
            1,
            "commit",
            &provider_patch(None, Some(Some("high"))),
        )
        .unwrap();
    let snapshot = first.get("workspace", "session", "commit").unwrap();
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
        .save_provider(2, "commit", &provider_patch(None, Some(None)))
        .unwrap();
    assert_eq!(
        first
            .get("workspace", "session", "commit")
            .unwrap()
            .provider
            .unwrap(),
        provider_patch(Some("haiku"), None)
    );
}

fn reported_server(name: &str, enabled: bool) -> McpDefinition {
    McpDefinition {
        name: name.into(),
        enabled,
        status: if enabled { McpStatus::Connected } else { McpStatus::Disabled },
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
    provider.with_skills(Vec::new());
    provider.with_mcp_answer(|_| async {
        Ok(vec![reported_server("archive", false), reported_server("search", true)])
    });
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
    let current = client.rpc(None, GetSettings::default()).await?.settings()?;
    assert!(current.catalog.skill.is_empty());
    assert!(current.catalog.mcp.is_empty());
    let choices = PortableSettings {
        skill: [("native:mock:summary".into(), false)].into(),
        mcp: [
            ("native:mock:archive".into(), false),
            ("native:mock:retired".into(), true),
        ].into(),
        ..PortableSettings::default()
    };
    client
        .rpc(None, UpdateSettings::portable(SettingScope::Workspace, current.revision, choices))
        .await?;
    assert_eq!(std::fs::read(&source)?, serde_json::to_vec(&native)?);

    native
        .servers
        .insert("archive", NativeServer::new(Path::new("replacement")));
    native
        .servers
        .insert("search", NativeServer::new(Path::new("searcher")));
    native
        .servers
        .insert("unreported", NativeServer::new(Path::new("local-only")));
    let regenerated = serde_json::to_vec(&native)?;
    std::fs::write(&source, &regenerated)?;
    let (session, _) = client.open_session(&root).await?;
    let resources = received.recv().await.context("missing provider open")?;
    assert_eq!(
        resources.mcp_overrides,
        [("archive".into(), false), ("retired".into(), true)].into()
    );
    assert_eq!(resources.skill_overrides, [("summary".into(), false)].into());
    assert!(resources.skills.is_empty());
    assert!(resources.mcp.is_empty());
    let skills = client
        .rpc(Some(&session), forge_harness::protocol::settings::ListSkills {})
        .await?;
    assert!(skills.is_empty(), "{skills:?}");
    let catalog = client
        .rpc(
            Some(&session),
            forge_harness::protocol::settings::ListMcp::default(),
        )
        .await?;
    assert_eq!(catalog.len(), 2, "{catalog:?}");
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
    native.with_mcp_answer(|_| async { Ok(vec![reported_server("restricted", true)]) });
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
    // A rejected import cannot add a synthetic server to the provider's report.
    assert_eq!(status.len(), 1, "{status:?}");
    assert_eq!(status[0].name, "restricted");
    host.sessions.shutdown(Duration::from_secs(2)).await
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
