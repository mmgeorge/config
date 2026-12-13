#[cfg(test)]
use crate::storage::event_store::session::SessionProjection as _;
use crate::{settings::SettingScope, storage::test::session as fixture_session};

use super::*;

#[test]
fn recovery_replays_the_settings_half_once_and_forks_only_overrides() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut connection = database(root.path())?;
    let mut source = fixture_session("source", "/workspace");
    let transaction = connection.transaction()?;
    session::create(
        &transaction,
        &session::SessionRow::from_session(&source, None),
    )?;
    let first = PortableSettings {
        lsp_tools: Some(false),
        ..PortableSettings::default()
    };
    patch_overrides(&transaction, &source.id, &first)?;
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
            session_tools: Some(true),
            ..PortableSettings::default()
        }),
        provider_setting: Some(serde_json::json!({"effort": "high"})),
    };
    let transaction = connection.transaction()?;
    commit_effect(&transaction, &source, intent.clone(), None)?;
    transaction.commit()?;

    let revision_before = revision(&connection)?;
    // Simulate a restart after the settings half commits and before history acknowledges it.
    SettingsStore::recover_configuration_with_session_layer(
        &mut connection,
        &intent,
        Some(patch_overrides),
    )?;
    assert_eq!(revision(&connection)?, revision_before + 2);
    let mut conflicting = intent.clone();
    conflicting.provider_setting = Some(serde_json::json!({"effort": "low"}));
    assert!(
        SettingsStore::recover_configuration_with_session_layer(
            &mut connection,
            &conflicting,
            Some(patch_overrides),
        )
        .is_err()
    );
    assert!(recover_effect(&mut connection, root.path(), &source.id)?);
    assert!(!recover_effect(&mut connection, root.path(), &source.id,)?);
    assert_eq!(revision(&connection)?, revision_before + 2);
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
    session::create(
        &transaction,
        &session::SessionRow::from_session(
            &child,
            Some(session::ForkLineage {
                parent_id: source.id.clone(),
                source_turn_id: None,
                copied_native_history: false,
                state: None,
            }),
        ),
    )?;
    transaction.commit()?;

    let child_override = session::settings_overrides(&connection, &child.id)?
        .context("child inherits the explicit layer")?;
    assert_eq!(child_override.lsp_tools, Some(false));
    assert_eq!(child_override.session_tools, Some(true));
    assert!(session::settings_application(&connection, &child.id)?.is_none());
    assert!(pending_effect(&connection, &child.id)?.is_none());
    Ok(())
}

#[test]
fn stale_application_cannot_replace_the_last_confirmed_settings() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut connection = database(root.path())?;
    let source = fixture_session("source", "/workspace");
    let transaction = connection.transaction()?;
    session::create(
        &transaction,
        &session::SessionRow::from_session(&source, None),
    )?;
    begin_application(&transaction, &source.id, "first", 1)?;
    let first = PortableSettings {
        lsp_tools: Some(true),
        ..PortableSettings::default()
    };
    confirm_application(&transaction, &source.id, "first", 1, first)?;
    begin_application(&transaction, &source.id, "second", 2)?;
    assert!(
        confirm_application(
            &transaction,
            &source.id,
            "first",
            1,
            PortableSettings::default(),
        )
        .is_err()
    );
    transaction.commit()?;

    let current = application(&connection, &source.id)?;
    assert_eq!(current.operation_id.as_deref(), Some("second"));
    assert_eq!(current.desired_revision, 2);
    assert_eq!(current.applied_revision, Some(1));
    assert_eq!(current.generation, 1);
    assert_eq!(
        current.effective.and_then(|settings| settings.lsp_tools),
        Some(true)
    );
    Ok(())
}

#[test]
#[expect(
    clippy::disallowed_methods,
    reason = "verify ordinary settings attachment modes in isolation"
)]
fn ordinary_settings_and_configuration_apis_use_session_row() -> Result<()> {
    use crate::{
        session::SessionStore,
        storage::{SqliteStore, database::HistoryConnection},
    };

    let root = tempfile::tempdir()?;
    let mut history = SqliteStore::open(root.path())?;
    let session = fixture_session(
        "settings-session",
        root.path().to_str().context("workspace path")?,
    );
    history.save_session(&session)?;
    let mut session = history.acquire_session_lease(&session.id, "editor")?;
    let mut settings =
        SettingsStore::with_layer_view(HistoryConnection::open_settings_writer(root.path())?)?;
    let get =
        |settings: &SettingsStore| settings.get(&session.workspace, &session.id, &session.provider);
    let revision = settings.update(
        get(&settings)?.revision,
        SettingScope::Global,
        &session.workspace,
        &session.id,
        &PortableSettings {
            lsp_tools: Some(true),
            ..PortableSettings::default()
        },
    )?;
    let revision = settings.update(
        revision,
        SettingScope::Session,
        &session.workspace,
        &session.id,
        &PortableSettings {
            lsp_tools: Some(false),
            ..PortableSettings::default()
        },
    )?;
    assert_eq!(get(&settings)?.desired.lsp_tools, Some(false));
    settings.begin_application(&session.id, "apply", revision)?;
    settings.confirm_application(&session.id, "apply", revision, get(&settings)?.desired)?;

    session.model = "new-provider-model".into();
    let intent = ConfigurationIntent {
        id: "change".into(),
        session: session.id.clone(),
        workspace: session.workspace.clone(),
        provider: session.provider.clone(),
        revision,
        scope: SettingScope::Session,
        portable: Some(PortableSettings {
            session_tools: Some(true),
            ..PortableSettings::default()
        }),
        provider_setting: None,
    };
    history.commit_configuration_intent(&session, "editor", None, &intent)?;
    assert!(history.recover_configuration_intent(&session.id)?);
    assert!(!history.recover_configuration_intent(&session.id)?);
    assert_eq!(
        history
            .load_session(&session.id)?
            .context("configured session")?
            .model,
        session.model
    );

    let reader = SettingsStore::with_layer_view(HistoryConnection::read_only(root.path())?)?;
    let current = get(&reader)?;
    assert_eq!(current.revision, revision + 1);
    assert_eq!(current.desired.lsp_tools, Some(false));
    assert_eq!(current.desired.session_tools, Some(true));
    assert_eq!(
        reader.application(&session.id)?.applied_revision,
        Some(revision)
    );
    Ok(())
}

fn revision(connection: &Connection) -> Result<i64> {
    Ok(connection.query_row(
        "SELECT revision FROM preferences.setting_revision",
        [],
        |row| row.get(0),
    )?)
}

#[expect(
    clippy::disallowed_methods,
    reason = "isolate the target state schema from running hosts"
)]
fn database(root: &Path) -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", true)?;
    super::super::schema::initialize_current(&mut connection)?;
    preferences::attach_writable(&connection, root)?;
    Ok(connection)
}
