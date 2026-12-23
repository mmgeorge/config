#[cfg(test)]
use crate::history::event_store::session::SessionProjection as _;
use crate::{history::test::session as fixture_session, settings::SettingScope};

use super::*;

#[test]
fn recovery_replays_the_settings_half_once_and_forks_only_overrides() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut connection = crate::history::database::in_memory()?;
    crate::history::layout::prepare(root.path())?;
    let mut source = fixture_session("source", "/workspace");
    let transaction = connection.transaction()?;
    session::create(
        &transaction,
        &session::SessionRow::from_session(&source, None),
    )?;
    let first = PortableSettings {
        show_transcript_guides: Some(false),
        ..PortableSettings::default()
    };
    // Earlier hosts stored tool and timeout overrides alongside display preferences.
    let previous = PortableSettings {
        lsp_tools: Some(false),
        session_tools: Some(false),
        subagent_tools: Some(false),
        approval_timeout: Some(Default::default()),
        tool_timeout: Some(Default::default()),
        ..first.clone()
    };
    session::set_settings_overrides(&transaction, &source.id, &previous)?;
    begin_application(&transaction, &source.id, "application", 3)?;
    confirm_application(&transaction, &source.id, "application", 3, first)?;
    transaction.commit()?;

    source.model = "new-provider-model".into();
    source.provider_session_id = Some("native".into());
    source.updated_at_ms = 4;
    let intent = ConfigurationIntent {
        id: "configuration-op".into(),
        session: source.id.clone(),
        workspace: source.workspace.clone(),
        provider: source.provider.clone(),
        revision: 3,
        scope: SettingScope::Session,
        portable: Some(PortableSettings {
            show_exchange_timestamps: Some(true),
            ..PortableSettings::default()
        }),
        provider_setting: Some(crate::settings::ProviderPreferences::question(
            crate::settings::AskModel {
                model: Some("secondary".into()),
                effort: None,
                service_tier: None,
            },
        )),
    };
    let transaction = connection.transaction()?;
    commit_effect(&transaction, &source, intent.clone(), None)?;
    transaction.commit()?;

    let revision_before = preferences::Records::load(root.path())?.revision;
    // Simulate a restart after the settings half commits and before history acknowledges it.
    SettingsStore::recover_configuration_with_session_layer(
        &mut connection,
        root.path(),
        &intent,
        Some(patch_overrides),
    )?;
    assert_eq!(
        preferences::Records::load(root.path())?.revision,
        revision_before + 2
    );
    let mut conflicting = intent.clone();
    conflicting.provider_setting = Some(crate::settings::ProviderPreferences::default());
    assert!(
        SettingsStore::recover_configuration_with_session_layer(
            &mut connection,
            root.path(),
            &conflicting,
            Some(patch_overrides),
        )
        .is_err()
    );
    assert!(recover_effect(&mut connection, root.path(), &source.id)?);
    assert!(!recover_effect(&mut connection, root.path(), &source.id,)?);
    assert_eq!(
        preferences::Records::load(root.path())?.revision,
        revision_before + 2
    );
    assert!(pending_effect(&connection, &source.id)?.is_none());

    let row = session::get(&connection, &source.id)?.context("source row should exist")?;
    let saved = row.into_session(session::SessionObservations::default(), Default::default());
    assert_eq!(saved.model, "new-provider-model");
    assert_eq!(saved.provider_session_id.as_deref(), Some("native"));
    assert_eq!(
        application(&connection, &source.id)?.applied_revision,
        Some(3)
    );

    let child = fixture_session("child", "/workspace");
    let transaction = connection.transaction()?;
    let mut row = session::SessionRow::from_session(&child, None);
    row.parent = session::SessionParent::Aside(source.id.clone());
    let fork = forge_history::fork::select_fork(
        &transaction,
        &source.id,
        row,
        forge_history::fork::Boundary::Fresh,
    )?;
    forge_history::fork::commit(&transaction, fork, None)?;
    transaction.commit()?;

    let child_override = session::settings_overrides(&connection, &child.id)?
        .context("child inherits the explicit layer")?;
    assert_eq!(
        child_override,
        PortableSettings {
            show_transcript_guides: Some(false),
            show_exchange_timestamps: Some(true),
            ..Default::default()
        }
    );
    assert!(session::settings_application(&connection, &child.id)?.is_none());
    assert!(pending_effect(&connection, &child.id)?.is_none());
    Ok(())
}
