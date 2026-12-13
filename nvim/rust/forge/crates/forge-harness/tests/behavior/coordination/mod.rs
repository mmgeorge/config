use anyhow::{Context, Result};
use forge_harness::{agent::AgentProfileStore, settings::SettingsStore};
use serde_json::{Value, json};
use std::fs;

/// Verify the picker and spawn eligibility against the same persisted settings.
#[test]
fn profile_overrides_follow_the_root_provider_and_reject_stale_edits() -> Result<()> {
    let root = tempfile::tempdir()?;
    let directory = root.path().join(".rulesync/subagents");
    fs::create_dir_all(&directory)?;
    let definition =
        "---\nname: audit\nforge:\n  history: fresh\ntargets: [codexcli]\n---\nReview.\n";
    let path = directory.join("audit.md");
    fs::write(&path, definition)?;
    let open = |provider: &str| -> Result<_> {
        let catalog = forge_provider_fixtures::catalog();
        Ok(AgentProfileStore::new(
            catalog,
            root.path().join("data"),
            root.path().into(),
            catalog.select(provider)?,
        ))
    };
    let row = |store: &AgentProfileStore| -> Result<Value> {
        let snapshot = serde_json::to_value(store.snapshot()?)?;
        snapshot["sources"]
            .as_array()
            .context("missing profiles")?
            .iter()
            .find(|source| source["name"] == "audit")
            .cloned()
            .context("missing audit profile")
    };
    let first = open("copilot")?;
    let other = open("claude")?;
    let original = row(&first)?;
    let id = &original["id"];
    assert_eq!(original["effective_provider"], "codex");
    let change_model = json!({"id":id,"model_provider":"claude","model_override":{"model":"selected","effort":"high"}});
    assert!(first.save(change_model.clone()).is_err());
    first.save(json!({"id":id,"provider":"claude"}))?;
    first.save(change_model.clone())?;
    first.save(json!({"id":id,"mode":"global","history":"fork"}))?;
    let shared = row(&other)?;
    assert_eq!(shared["model_override"]["model"], "selected");
    assert_eq!(shared["history"], "fork");
    first.save(json!({"set_mode":"provider"}))?;
    assert!(first.save(change_model.clone()).is_err());
    assert_eq!(row(&first)?["history"], "fresh");
    first.save(json!({"id":id,"mode":"provider","history":"fork"}))?;
    other.save(json!({"id":id,"mode":"provider","enabled":false}))?;
    assert!(other.require_enabled("audit").is_err());
    first.require_enabled("audit")?;
    assert_eq!(row(&other)?["history"], "fresh");
    assert_eq!(row(&open("copilot")?)?["history"], "fork");
    first.save(json!({"id":id,"mode":"provider","reset_history":true}))?;
    assert_eq!(row(&first)?["history"], "fresh");

    other.save(json!({"set_mode":"global"}))?;
    assert_eq!(row(&first)?, shared);
    first.save(json!({"id":id,"provider":"inherit"}))?;
    assert!(first.save(change_model).is_err());
    let inherited = row(&first)?;
    assert_eq!(inherited["effective_provider"], "copilot");
    assert!(inherited["model_override"].is_null());
    first.save(json!({"id":id,"provider":"default"}))?;
    assert_eq!(row(&first)?["effective_provider"], "codex");
    assert_eq!(fs::read_to_string(path)?, definition);
    Ok(())
}

/// Disabled workspace definitions fall back to user profiles, and built-ins cannot be shadowed.
#[test]
fn profile_discovery_keeps_sources_independent_and_reserves_builtin_names() -> Result<()> {
    let root = tempfile::tempdir()?;
    let data = root.path().join("data");
    let config = root.path().join("config");
    let user = config.join("rulesync-global/.rulesync/subagents");
    let workspace = root.path().join(".rulesync/subagents");
    fs::create_dir_all(&user)?;
    fs::create_dir_all(&workspace)?;
    SettingsStore::open(&data)?.configure_catalog(&config)?;
    for (directory, name, description) in [
        (&user, "explore", "user"),
        (&workspace, "explore", "workspace"),
        (&workspace, "worker", "shadow"),
        (&workspace, "plan-implementor", "shadow"),
    ] {
        fs::write(
            directory.join(format!("{name}.md")),
            format!("---\nname: {name}\ndescription: {description}\n---\nExplore."),
        )?;
    }
    let catalog = forge_provider_fixtures::catalog();
    let profiles = AgentProfileStore::new(
        catalog,
        data,
        root.path().into(),
        catalog.select("copilot")?,
    );
    let initial = serde_json::to_value(profiles.snapshot()?)?;
    let errors = initial["error"]
        .as_str()
        .context("missing reserved-name errors")?;
    for name in ["worker", "plan-implementor"] {
        assert!(errors.contains(&format!("reserved for a Forge built-in: {name}")));
        profiles.save(json!({"id":format!("builtin:{name}"),"enabled":false}))?;
        assert!(profiles.require_enabled(name).is_err());
    }
    assert_eq!(
        initial["document"]["profiles"]["explore"]["description"],
        "workspace"
    );
    let local = initial["sources"]
        .as_array()
        .context("missing profile sources")?
        .iter()
        .find(|row| row["scope"] == "workspace" && row["name"] == "explore")
        .context("missing local profile")?;
    let fallback = serde_json::to_value(profiles.save(json!({"id":local["id"],"enabled":false}))?)?;
    assert_eq!(
        fallback["document"]["profiles"]["explore"]["description"],
        "user"
    );
    profiles.require_enabled("explore")?;
    Ok(())
}

#[test]
fn stop_commit_restores_the_running_clock_on_rejection() -> Result<()> {
    use forge_harness::exchange::{Exchange, ExchangeState};
    let mut exchange = Exchange::agent_admission("root", 1, "Investigate".into(), 30);
    exchange.resume(30)?;
    exchange.metrics.user_wait_resume = true;
    exchange.cancellation_requested = true;
    let clock = exchange.clock;
    let refused = exchange.commit_stop(80, |staged, _| -> Result<()> {
        assert_eq!(staged.state(), ExchangeState::Cancelled);
        assert!(staged.execution_started_at_ms().is_none());
        anyhow::bail!("stop refused")
    });
    assert!(refused.is_err());
    assert_eq!(exchange.state(), ExchangeState::Running);
    assert_eq!(exchange.clock, clock);
    assert!(exchange.metrics.user_wait_resume);
    exchange.commit_stop(90, |_, _| Ok(()))?;
    assert_eq!(exchange.state(), ExchangeState::Cancelled);
    assert!(exchange.execution_started_at_ms().is_none());
    assert!(!exchange.metrics.user_wait_resume);
    Ok(())
}
