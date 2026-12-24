use std::sync::Arc;
use std::sync::atomic::Ordering;

use crate::error::{Context, Result};
use crate::session::command::SettingsFields;
use crate::session::provider::{PromptMode, ProviderInput};
use crate::session::HarnessEvent;
use forge_provider_api::ProviderEvent;
use forge_provider_api::capability::CapabilityId;

use super::ResourceSelection;

/// Offer the session's model with two reasoning levels, so an effort change reaches the
/// provider. Toolset toggles are Harness-owned and commit without native reconciliation.
pub(super) fn effort_catalog() -> Vec<crate::session::provider::ProviderModel> {
    vec![crate::session::provider::ProviderModel {
        id: "mock-model".into(),
        label: None,
        service_tiers: vec![crate::session::provider::ServiceTier::Standard],
        reasoning: vec!["low".into(), "high".into()],
        default_reasoning: Some("low".into()),
        selected_reasoning: None,
        context_window: Vec::new(),
        default_context_window: None,
        selected_context_window: None,
        vision: false,
        description: None,
        is_default: true,
    }]
}

#[tokio::test]
async fn configuration_keeps_startup_delegation_until_relaunch() -> Result<()> {
    use forge_provider_api::capability::{CapabilityRestriction, FeatureLimitation, Support};
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    let integration = &mut live.capability.integration;
    integration.native_delegation = true;
    integration.native_agent_suppression = true;
    integration.limitations.push(FeatureLimitation {
        id: CapabilityId::NativeAgentSuppression,
        support: Support::Limited {
            restrictions: vec![CapabilityRestriction::StartupOnly],
        },
    });
    let mut settings = crate::settings::SettingsStore::open(data.path())?;
    let session = &live.info;
    let current = settings.get(&session.workspace, &session.id, &session.provider)?;
    let revision = settings.update(
        current.revision,
        crate::settings::SettingScope::Global,
        &session.workspace,
        &session.id,
        &crate::settings::PortableSettings {
            subagent_tools: Some(false),
            ..Default::default()
        },
    )?;
    let draft = live.draft_settings(SettingsFields {
        settings_revision: Some(revision),
        ..Default::default()
    })?;
    let validated = live.validate_settings(draft, &[])?;
    assert!(!validated.resources_changed());
    live.save_settings(validated)?;
    let status = live.snapshot()?.permission_state.subagent_tools;
    assert!(status.running && !status.saved);
    assert!(status.pending_restart.is_some() && status.disabled_reason.is_some());

    Ok(())
}

#[test]
fn mixed_server_edits_plan_native_overrides_and_launches_independently() {
    let defaults = crate::settings::PortableSettings::default();
    let mut desired = defaults.clone();
    let native = "native:sample:orchard".to_owned();
    desired.mcp.insert(native.clone(), false);
    let resources = ResourceSelection::from(&defaults);
    assert_eq!(
        resources.changes("sample", &desired, &[]),
        [CapabilityId::McpMutation]
    );
    let selected = ResourceSelection::from(&desired);
    desired.mcp.insert("greenhouse".to_owned(), true);
    assert_eq!(
        selected.changes("sample", &desired, &[]),
        [CapabilityId::McpDefinition]
    );
    let mixed = [CapabilityId::McpMutation, CapabilityId::McpDefinition];
    assert_eq!(resources.changes("sample", &desired, &[]), mixed);
    assert_eq!(selected.changes("sample", &defaults, &[]), mixed);
}

/// Persist ordered identity before inbox delivery.
#[tokio::test]
async fn settings_change_preserves_ordered_history() -> Result<()> {
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    let owner = crate::session::provider::ThreadIdentity::root(&live.info.id);
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .unwrap(),
        )
        .unwrap();
    let native = crate::session::provider::test_support::EventFixtureProvider::new(
        descriptor,
        |_, _, _, _| async {
            panic!("configuration-only fixture must not dispatch a native prompt")
        },
    );
    native.with_session_configure({
        let native = Arc::downgrade(&native);
        let owner = owner.clone();
        let configured = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        move |_, _| {
            let native = native
                .upgrade()
                .expect("configuration keeps its adapter alive");
            let owner = owner.clone();
            let history = format!(
                "configured-history-{}",
                configured.fetch_add(1, Ordering::AcqRel)
            );
            async move {
                native
                    .event_sink(&owner)
                    .await?
                    .send_wait(forge_provider_api::AdapterActivity::Thread {
                        thread_id: owner.thread_id(),
                        event: forge_provider_api::ThreadEvent::IdentityResolved(
                            history.try_into().unwrap(),
                        ),
                    })
                    .await?;
                Ok(())
            }
        }
    });
    let fixture =
        crate::session::provider::test_support::ProviderTestSession::from_native(native)?;
    live.set_provider_for_test(fixture.provider_handle());
    let runtime = live.provider_threads();
    let thread = runtime.open_thread(owner.session_id()).await?;
    live
        .provider_runtime
        .provider
        .thread_open(
            live
                .provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
        )
        .await?;
    let models = effort_catalog();
    let draft = live.draft_settings(
        crate::protocol::configuration::ConfigureSession::default()
            .effort("high")?
            .into_patch()?
            .1
            .fields(),
    )?;
    let mut validated = live.validate_settings(draft, &models)?;
    let result = live
        .provider_settings_update(&validated)?
        .context("effort change has no native reconciliation")?
        .run()
        .await?;
    assert!(
        live.info.provider_session_id.is_none(),
        "fixture consumed the provider events before settings validation"
    );
    live.record_provider_settings(&mut validated, result)?;
    live.save_settings(validated)?;
    assert_eq!(
        live.info.provider_session_id.as_deref(),
        Some("configured-history-0")
    );
    let draft = live.draft_settings(
        crate::protocol::configuration::ConfigureSession::default()
            .effort("low")?
            .into_patch()?
            .1
            .fields(),
    )?;
    let mut validated = live.validate_settings(draft, &models)?;
    let result = live
        .provider_settings_update(&validated)?
        .context("second effort change has no reconciliation")?
        .run()
        .await?;
    live.record_provider_settings(&mut validated, result)?;
    live.save_settings(validated)?;
    assert_eq!(
        live.info.provider_session_id.as_deref(),
        Some("configured-history-1")
    );
    let first_identity: forge_provider_api::ProviderSessionId =
        "configured-history-0".to_owned().try_into()?;
    let second_identity: forge_provider_api::ProviderSessionId =
        "configured-history-1".to_owned().try_into()?;
    let is_identity =
        |observation: &crate::session::provider::events::QueueItem,
         expected: &forge_provider_api::ProviderSessionId| {
            if let crate::session::provider::events::QueueItem::Event(HarnessEvent::Native {
                event,
                ..
            }) = observation
            {
                matches!(event.as_ref(), ProviderEvent::Thread { event: forge_provider_api::ThreadEvent::IdentityResolved(id), .. } if id == expected)
            } else {
                false
            }
        };
    let mut retained = Vec::new();
    async {
        loop {
            retained.extend(live.observer.session_events().drain()?);
            if [&first_identity, &second_identity]
                .iter()
                .all(|expected| retained.iter().any(|event| is_identity(event, expected)))
            {
                break;
            }
            tokio::task::yield_now().await;
        }
        Ok::<_, crate::error::HarnessError>(())
    }
    .await?;
    let prior_identity = retained
        .iter()
        .find(|event| is_identity(event, &first_identity))
        .context("original identity frame missing")?
        .clone();
    let current_identity = retained
        .iter()
        .find(|event| is_identity(event, &second_identity))
        .context("current identity frame missing")?
        .clone();
    live.observe_session_event(prior_identity)?;
    assert_eq!(
        live.info.provider_session_id.as_deref(),
        Some("configured-history-1")
    );
    assert_eq!(
        live
            .store
            .load_session(&live.info.id)?
            .unwrap()
            .provider_session_id
            .as_deref(),
        Some("configured-history-1")
    );
    live.drain_session_events()?;
    assert_eq!(
        live.info.provider_session_id.as_deref(),
        Some("configured-history-1")
    );
    live.observe_session_event(current_identity)?;
    let mut exchange = live
        .test_open_exchange("Preserve configured identity", 100)
        .await?;
    let settlement =
        Arc::new(crate::session::provider::threads::SettlementCell::default());
    for identity in [
        None,
        Some("configured-history-0"),
        Some("configured-history-1"),
    ] {
        let report = crate::session::provider::TurnReport {
            native: crate::session::provider::TurnMetadata {
                provider_session_id: identity.map(|id| id.to_owned().try_into().unwrap()),
                capability: live.capability.clone(),
                ..Default::default()
            },
            ..Default::default()
        };
        live.apply_turn_result(&mut exchange, report, PromptMode::Chat, None, &settlement)?;
        assert_eq!(
            live.info.provider_session_id.as_deref(),
            Some("configured-history-1"),
            "terminal identity {identity:?} replaced the current configured history"
        );
        assert_eq!(
            live
                .store
                .load_session(&live.info.id)?
                .unwrap()
                .provider_session_id
                .as_deref(),
            Some("configured-history-1")
        );
    }
    assert_eq!(
        live.info.provider_session_id.as_deref(),
        Some("configured-history-1")
    );
    assert!(!live.observer.session_cache.configuration_is_uncertain());
    runtime.collect_cleanup().await?;
    thread.close().await?;
    fixture.provider_handle().shutdown().await?;
    Ok(())
}

/// A failed settings file write retains the host intent and replays it exactly once.
#[tokio::test]
async fn configuration_commit_failure_recovers_after_host_write() -> Result<()> {
    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    let settings = crate::settings::SettingsStore::open(data.path())?;
    let lock = data.path().join("config.toml.lock");
    std::fs::create_dir(&lock)?;
    let draft = live.draft_settings(SettingsFields {
        approval_mode: Some(crate::session::ApprovalMode::Allow),
        show_context_growth: Some(true),
        ..Default::default()
    })?;
    let validated = live.validate_settings(draft, &[])?;
    assert!(live.save_settings(validated).is_err());
    assert_eq!(
        live
            .store
            .load_session(&live.info.id)?
            .unwrap()
            .approval_mode,
        crate::session::ApprovalMode::Allow
    );
    assert!(
        live
            .store
            .pending_configuration_intent(&live.info.id)?
            .is_some()
    );
    assert!(live.observer.session_cache.configuration_is_uncertain());
    assert!(
        live
            .store
            .save_leased_session(&live.info, &live.client_id)
            .is_err()
    );
    std::fs::remove_dir(lock)?;
    assert!(live.recover_pending_configuration()?);
    let snapshot = settings.get(
        &live.info.workspace,
        &live.info.id,
        &live.info.provider,
    )?;
    assert_eq!(snapshot.desired.show_context_growth, Some(true));
    assert!(
        live
            .store
            .pending_configuration_intent(&live.info.id)?
            .is_none()
    );
    assert!(!live.recover_pending_configuration()?);
    assert_eq!(
        settings
            .get(
                &live.info.workspace,
                &live.info.id,
                &live.info.provider
            )?
            .revision,
        snapshot.revision
    );
    Ok(())
}
