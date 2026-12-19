use forge_harness::error::{Context, Result};
use forge_harness::{
    agent::{AgentProfileStore, ModelSettings, ProfileScope, SaveProfile},
    settings::SettingsStore,
};
use std::fs;

/// Verify the picker and spawn eligibility against the same persisted settings.
#[test]
fn provider_native_agent_defaults_are_independently_overridable() -> Result<()> {
    let root = tempfile::tempdir()?;
    let directory = root.path().join(".codex/agents");
    fs::create_dir_all(&directory)?;
    let path = directory.join("audit.toml");
    let definition = r#"
name = "survey-orchard"
description = "Inspect fruit."
model = "pear"
model_reasoning_effort = "low"
service_tier = "fast"
developer_instructions = "Inspect apples."
"#;
    fs::write(&path, definition)?;
    let catalog = forge_test::provider::catalog();
    let provider = catalog.select("codex")?;
    let open = || {
        AgentProfileStore::new(
            catalog,
            root.path().join("data"),
            root.path().into(),
            provider.clone(),
        )
    };
    let first = open();
    let source = first.snapshot()?.sources.into_iter()
        .find(|source| source.name == "survey-orchard")
        .context("agent missing")?;
    let id = source.id;
    assert_eq!(source.effective, source.defaults);
    assert!(source.model_override.is_none());
    first.save(SaveProfile::Model {
        id: id.clone(),
        model_override: ModelSettings {
            effort: Some("high".into()),
            ..Default::default()
        },
    })?;
    let updated = open().snapshot()?.sources.into_iter()
        .find(|source| source.id == id)
        .context("agent missing")?;
    assert_eq!(updated.effective.model.as_deref(), Some("pear"));
    assert_eq!(updated.defaults.effort.as_deref(), Some("low"));
    assert_eq!(updated.effective.effort.as_deref(), Some("high"));
    assert_eq!(updated.effective.service_tier.as_deref(), Some("fast"));
    let reset = first.save(SaveProfile::ResetModel {
        id: id.clone(),
        reset_model: true,
    })?;
    let original = reset.sources.iter().find(|source| source.id == id).unwrap();
    assert_eq!(original.effective, original.defaults);
    assert!(original.model_override.is_none());
    assert_eq!(fs::read_to_string(&path)?, definition);
    fs::remove_file(path)?;
    assert!(first.save(SaveProfile::Enable { id, enabled: false }).is_err());
    Ok(())
}

#[test]
fn native_definitions_own_all_agent_names() -> Result<()> {
    let root = tempfile::tempdir()?;
    let data = root.path().join("data");
    let config = root.path().join("config");
    let user = config.join("mock/agents");
    let workspace = root.path().join(".mock/agents");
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
    let catalog = forge_test::provider::catalog();
    let profiles = AgentProfileStore::new(
        catalog,
        data,
        root.path().into(),
        catalog.nonselectable_id().context("mock missing")?,
    );
    let initial = profiles.snapshot()?;
    assert!(initial.error.is_none());
    let disable = |id| SaveProfile::Enable { id, enabled: false };
    for name in ["worker", "plan-implementor"] {
        let row = initial.sources.iter().find(|source| source.name == name).unwrap();
        assert_eq!(row.description, "shadow");
        profiles.save(disable(row.id.clone()))?;
        assert!(profiles.require_enabled(name).is_err());
    }
    assert_eq!(
        initial.document.profiles["explore"].description,
        "workspace"
    );
    let local = initial
        .sources
        .into_iter()
        .find(|row| row.scope == ProfileScope::Workspace && row.name == "explore")
        .context("missing local profile")?;
    let fallback = profiles.save(disable(local.id))?;
    assert_eq!(fallback.document.profiles["explore"].description, "user");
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
        Err(forge_harness::HarnessError::Rejected("stop refused".into()))
    });
    assert!(refused.is_err());
    assert_eq!(exchange.state(), ExchangeState::Running);
    assert_eq!(exchange.clock, clock);
    assert!(exchange.metrics.user_wait_resume);
    exchange.commit_stop(90, |_, _| Ok::<_, forge_harness::HarnessError>(()))?;
    assert_eq!(exchange.state(), ExchangeState::Cancelled);
    assert!(exchange.execution_started_at_ms().is_none());
    assert!(!exchange.metrics.user_wait_resume);
    Ok(())
}
