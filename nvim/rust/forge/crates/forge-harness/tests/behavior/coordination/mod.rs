use forge_harness::error::{Context, Result};
use forge_harness::{
    agent::{
        AgentProfileStore, ModelSettings, ProfileHistory, ProfileMode, ProfileOverride,
        ProfileScope, ProfileSource, SaveProfile,
    },
    settings::SettingsStore,
};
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
        let catalog = forge_test::provider::catalog();
        Ok(AgentProfileStore::new(
            catalog,
            root.path().join("data"),
            root.path().into(),
            catalog.select(provider)?,
        ))
    };
    let row = |store: &AgentProfileStore| -> Result<ProfileSource> {
        store
            .snapshot()?
            .sources
            .into_iter()
            .find(|source| source.name == "audit")
            .context("missing audit profile")
    };
    let first = open("copilot")?;
    let other = open("claude")?;
    let original = row(&first)?;
    let id = original.id;
    assert_eq!(original.effective_provider.as_str(), "codex");
    let change_model = SaveProfile::Override(ProfileOverride {
        id: id.clone(),
        model_provider: Some("claude".into()),
        model_override: Some(ModelSettings {
            model: Some("selected".into()),
            effort: Some("high".into()),
            ..Default::default()
        }),
        ..Default::default()
    });
    let provider = |name: &str| {
        SaveProfile::Override(ProfileOverride {
            id: id.clone(),
            provider: Some(name.into()),
            ..Default::default()
        })
    };
    let fork = |mode| SaveProfile::History {
        id: id.clone(),
        mode,
        history: ProfileHistory::Fork,
    };
    assert!(first.save(change_model.clone()).is_err());
    first.save(provider("claude"))?;
    first.save(change_model.clone())?;
    first.save(fork(ProfileMode::Global))?;
    let shared = row(&other)?;
    assert_eq!(
        shared
            .model_override
            .as_ref()
            .and_then(|settings| settings.model.as_deref()),
        Some("selected")
    );
    assert_eq!(shared.history, ProfileHistory::Fork);
    first.save(SaveProfile::Mode {
        set_mode: ProfileMode::Provider,
    })?;
    assert!(first.save(change_model.clone()).is_err());
    assert_eq!(row(&first)?.history, ProfileHistory::Fresh);
    first.save(fork(ProfileMode::Provider))?;
    other.save(SaveProfile::Override(ProfileOverride {
        id: id.clone(),
        mode: ProfileMode::Provider,
        enabled: Some(false),
        ..Default::default()
    }))?;
    assert!(other.require_enabled("audit").is_err());
    first.require_enabled("audit")?;
    assert_eq!(row(&other)?.history, ProfileHistory::Fresh);
    assert_eq!(row(&open("copilot")?)?.history, ProfileHistory::Fork);
    first.save(SaveProfile::ResetHistory {
        id: id.clone(),
        mode: ProfileMode::Provider,
        reset_history: true,
    })?;
    assert_eq!(row(&first)?.history, ProfileHistory::Fresh);
    other.save(SaveProfile::Mode {
        set_mode: ProfileMode::Global,
    })?;
    assert_eq!(row(&first)?, shared);
    first.save(provider("inherit"))?;
    assert!(first.save(change_model).is_err());
    let inherited = row(&first)?;
    assert_eq!(inherited.effective_provider.as_str(), "copilot");
    assert!(inherited.model_override.is_none());
    first.save(provider("default"))?;
    assert_eq!(row(&first)?.effective_provider.as_str(), "codex");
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
    let catalog = forge_test::provider::catalog();
    let profiles = AgentProfileStore::new(
        catalog,
        data,
        root.path().into(),
        catalog.select("copilot")?,
    );
    let initial = profiles.snapshot()?;
    let errors = initial
        .error
        .as_deref()
        .context("missing reserved-name errors")?;
    let disable = |id| {
        SaveProfile::Override(ProfileOverride {
            id,
            enabled: Some(false),
            ..Default::default()
        })
    };
    for name in ["worker", "plan-implementor"] {
        assert!(errors.contains(&format!("reserved for a Forge built-in: {name}")));
        profiles.save(disable(format!("builtin:{name}")))?;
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
        Err(forge_harness::HarnessError::Rejected(
            "stop refused".into(),
        ))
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
