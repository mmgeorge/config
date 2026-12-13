use anyhow::{Context, Result};
use forge_harness::settings::SettingsStore;
use forge_provider_api::session::{McpToolSelection, McpTransport};
use forge_test::{
    client::Client,
    descriptor, initialize,
    provider::{MockProvider, held_provider},
    service_with, with_models,
};
use serde_json::json;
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
            &serde_json::json!({"model":"haiku","effort":"low"}),
        )
        .unwrap();
    assert!(
        second
            .save_provider(0, "fixture-gamma", &serde_json::json!({"model":"other"}))
            .is_err()
    );
    second
        .save_provider(1, "fixture-gamma", &serde_json::json!({"effort":"high"}))
        .unwrap();
    let snapshot = first.get("workspace", "session", "fixture-gamma").unwrap();
    assert_eq!(snapshot.revision, 2);
    assert_eq!(
        snapshot.provider,
        serde_json::json!({"model":"haiku","effort":"high"})
    );
    assert!(
        first
            .get("workspace", "session", "fixture-delta")
            .unwrap()
            .provider
            .is_null()
    );
    first
        .save_provider(2, "fixture-gamma", &serde_json::json!({"effort":null}))
        .unwrap();
    assert_eq!(
        first
            .get("workspace", "session", "fixture-gamma")
            .unwrap()
            .provider,
        serde_json::json!({"model":"haiku"})
    );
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
    let mut document = json!({
        "mcpServers":{
            "restricted":{"command":command, "tools":["*"]},
            "changed":{"command":"original-command"},
            "policy":{"command":command}
        },
        "projects":{(project.clone()):{"mcpServers":{"restricted":{
            "command":command, "tools":["only-this-tool"], "env":{"TOKEN":"literal$token"}
        }}}}
    });
    std::fs::write(&source, document.to_string())?;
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
    host.initialize_services(1, initialize(&root)?)
        .await?
        .result()
        .context("services failed to start")?;
    import_servers(&mut client, &source).await?;

    document["projects"][&project]["mcpServers"]["restricted"]["env"]["TOKEN"] =
        json!("rotated$token");
    document["mcpServers"]["policy"]["disabled_tools"] = json!(["secret"]);
    document["mcpServers"]["changed"]["command"] = json!(command);
    std::fs::write(source, document.to_string())?;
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
        .call(
            Some(&session),
            "session.active.provider.mcp.list",
            json!({}),
        )
        .await?;
    assert_rejected_changes(&status)?;
    host.sessions.shutdown(Duration::from_secs(2)).await
}

fn assert_rejected_changes(status: &serde_json::Value) -> Result<()> {
    let servers = status.as_array().context("MCP server status")?;
    for (name, reason) in [
        ("changed", "launch structure changed"),
        ("policy", "disabled_tools"),
    ] {
        let row = servers
            .iter()
            .find(|row| row["name"] == name)
            .with_context(|| format!("missing status for {name}"))?;
        assert_eq!(row["status"], "unavailable");
        assert!(
            row["status_detail"]
                .as_str()
                .is_some_and(|detail| detail.contains(reason)),
            "{row}"
        );
    }
    Ok(())
}

#[tokio::test]
async fn unsupported_import_settings_are_blocked_without_disclosing_values() -> Result<()> {
    let root = tempfile::tempdir()?;
    let source = root.path().join("native.json");
    let command = std::env::current_exe()?;
    let mut document = json!({"mcpServers":{}});
    let unsupported = [
        "enabled_tools",
        "disabled_tools",
        "cwd",
        "timeout",
        "auth",
        "disabled",
    ];
    for key in unsupported {
        document["mcpServers"][key] = json!({"command":command, (key):"PRIVATE_POLICY_VALUE"});
    }
    std::fs::write(&source, document.to_string())?;

    let host = service_with(&MockProvider::default());
    let mut client = Client::new(&host);
    host.initialize_services(1, initialize(&root)?)
        .await?
        .result()
        .context("services failed to start")?;
    let preview = client
        .call(
            None,
            "settings.import.preview",
            json!({"kind":"mcp","source":source}),
        )
        .await?;
    assert!(!preview.to_string().contains("PRIVATE_POLICY_VALUE"));
    let candidates = preview["candidate"].as_array().context("MCP candidates")?;
    for key in unsupported {
        let reason = candidates
            .iter()
            .find(|candidate| candidate["name"] == key)
            .and_then(|candidate| candidate["blocked"].as_str())
            .with_context(|| format!("missing rejection for {key}"))?;
        assert!(reason.contains(key), "{reason}");
    }
    host.sessions.shutdown(Duration::from_secs(2)).await
}

async fn import_servers(client: &mut Client, source: &std::path::Path) -> Result<()> {
    let preview = client
        .call(
            None,
            "settings.import.preview",
            json!({"kind":"mcp","source":source}),
        )
        .await?;
    let candidates = preview["candidate"].as_array().context("MCP candidates")?;
    let approved: Vec<_> = candidates
        .iter()
        .filter(|entry| entry["blocked"].is_null())
        .collect();
    assert_eq!(approved.len(), 3);
    let selected: Vec<_> = approved.iter().map(|entry| &entry["id"]).collect();
    client
        .call(
            None,
            "settings.import.apply",
            json!({"kind":"mcp","source":source,"operation_id":"import",
                "fingerprint":preview["fingerprint"],"selected":selected,
                "expected_revision":preview["revision"]}),
        )
        .await?;
    for entry in approved {
        client
            .call(
                None,
                "settings.mcp.set_enabled",
                json!({"name":entry["name"],"resource_id":entry["id"],
                    "scope":"workspace","enabled":true}),
            )
            .await?;
    }

    Ok(())
}
