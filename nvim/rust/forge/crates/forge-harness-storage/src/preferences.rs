use crate::ensure;
use crate::{Context, Result};
use rusqlite::Connection;
use rusqlite::OptionalExtension;
use std::collections::BTreeSet;
use std::path::Path;

/// Pick the session identities saved for one picker preference.
#[derive(Clone, Copy)]
pub enum SessionListPreference {
    Pinned,
    Archived,
}

impl SessionListPreference {
    fn key(self) -> &'static str {
        match self {
            Self::Pinned => "session-pins",
            Self::Archived => "session-archives",
        }
    }

    /// Load this picker's saved session identities.
    pub fn load(self, root: &Path) -> Result<BTreeSet<String>> {
        Ok(host_get(root, self.key())?.unwrap_or_default())
    }

    /// Update one identity without losing another editor's changes.
    pub fn set(self, root: &Path, session_id: &str, included: bool) -> Result<()> {
        let mut connection = open(root)?;
        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let mut selection: BTreeSet<String> =
            host_get_on(&transaction, self.key())?.unwrap_or_default();
        if included {
            selection.insert(session_id.to_owned());
        } else {
            selection.remove(session_id);
        }
        host_set_on(&transaction, self.key(), &selection)?;
        transaction.commit()?;
        Ok(())
    }
}

/// Workspace resource whose exclusions belong to the user rather than the project file.
#[derive(Clone, Copy)]
pub enum WorkspaceExclusion {
    Check,
    CopilotInstruction,
}

impl WorkspaceExclusion {
    /// Get the settings record key without conflating linked worktrees.
    pub fn key(self, workspace: &Path) -> String {
        let scope = match self {
            Self::Check => "checks",
            Self::CopilotInstruction => "copilot-instructions",
        };
        let workspace = dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
        format!("workspace-exclusions:{scope}:{}", workspace.display())
    }

    /// Read saved identities, defaulting to an empty selection for existing workspaces.
    pub fn load(self, root: &Path, workspace: &Path) -> Result<BTreeSet<String>> {
        Ok(host_get(root, &self.key(workspace))?.unwrap_or_default())
    }

    /// Update one identity without losing concurrent edits from another editor.
    pub fn set(
        self,
        root: &Path,
        workspace: &Path,
        id: &str,
        excluded: bool,
    ) -> Result<BTreeSet<String>> {
        let key = self.key(workspace);
        let mut connection = open(root)?;
        let transaction =
            connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let mut selection: BTreeSet<String> = host_get_on(&transaction, &key)?.unwrap_or_default();
        if excluded {
            selection.insert(id.to_owned());
        } else {
            selection.remove(id);
        }
        host_set_on(&transaction, &key, &selection)?;
        transaction.commit()?;
        Ok(selection)
    }
}

const VERSION: i64 = 2;
const SCHEMA: &str = "
CREATE TABLE setting_revision (id INTEGER PRIMARY KEY CHECK(id=1), revision INTEGER NOT NULL);
INSERT INTO setting_revision VALUES (1,0);
CREATE TABLE persistent_setting_layer (scope TEXT NOT NULL, identity TEXT NOT NULL, payload TEXT NOT NULL, PRIMARY KEY(scope,identity));
CREATE TABLE setting_catalog (id INTEGER PRIMARY KEY CHECK(id=1), root TEXT NOT NULL);
CREATE TABLE setting_operation (id TEXT PRIMARY KEY, session_id TEXT NOT NULL, payload TEXT NOT NULL);
CREATE TABLE setting_resource (id TEXT PRIMARY KEY, scope TEXT NOT NULL, identity TEXT NOT NULL, payload TEXT NOT NULL);
CREATE TABLE preference_record(workspace TEXT NOT NULL,backend TEXT NOT NULL,payload TEXT NOT NULL,PRIMARY KEY(workspace,backend));
CREATE TABLE model_pin(backend TEXT NOT NULL,model TEXT NOT NULL,PRIMARY KEY(backend,model));
CREATE TABLE preference_operation(id TEXT PRIMARY KEY);
CREATE TABLE host_preference(name TEXT PRIMARY KEY,payload TEXT NOT NULL);";

/// Create canonical settings only when no earlier schema is present.
pub(super) fn initialize(root: &Path) -> Result<()> {
    #[expect(
        clippy::disallowed_methods,
        reason = "canonical settings initialization owns this connection"
    )]
    let mut connection = Connection::open(root.join("settings.db"))?;
    let version =
        connection.pragma_query_value(None, "user_version", |row| row.get::<_, i64>(0))?;
    if version == VERSION {
        return validate(&connection);
    }
    let count: i64 = connection.query_row(
        "SELECT count(*) FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'",
        [],
        |row| row.get(0),
    )?;
    ensure!(
        version == 0 && count == 0,
        "settings initialization refuses existing schema {version}"
    );
    connection.pragma_update(None, "journal_mode", "WAL")?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(SCHEMA)?;
    transaction.pragma_update(None, "user_version", VERSION)?;
    transaction.commit()?;
    validate(&connection)
}

/// Reject incompatible or incomplete settings before reading a saved choice.
pub fn validate(connection: &Connection) -> Result<()> {
    let version =
        connection.pragma_query_value(None, "user_version", |row| row.get::<_, i64>(0))?;
    ensure!(
        version == VERSION,
        "unsupported settings schema {version}; expected {VERSION}"
    );
    for query in [
        "SELECT id,revision FROM setting_revision WHERE id=1",
        "SELECT scope,identity,payload FROM persistent_setting_layer LIMIT 0",
        "SELECT id,root FROM setting_catalog LIMIT 0",
        "SELECT id,session_id,payload FROM setting_operation LIMIT 0",
        "SELECT id,scope,identity,payload FROM setting_resource LIMIT 0",
        "SELECT workspace,backend,payload FROM preference_record LIMIT 0",
        "SELECT backend,model FROM model_pin LIMIT 0",
        "SELECT id FROM preference_operation LIMIT 0",
        "SELECT name,payload FROM host_preference LIMIT 0",
    ] {
        connection
            .prepare(query)
            .context("incomplete settings schema")?;
    }
    connection.query_row(
        "SELECT revision FROM setting_revision WHERE id=1",
        [],
        |row| row.get::<_, i64>(0),
    )?;
    validate_structure(connection)?;
    Ok(())
}

/// Reject altered constraints as well as missing columns before accepting settings.
fn validate_structure(connection: &Connection) -> Result<()> {
    static EXPECTED: std::sync::OnceLock<Vec<(String, String)>> = std::sync::OnceLock::new();
    let expected = EXPECTED.get_or_init(|| {
        #[expect(clippy::disallowed_methods, reason = "derive settings validation from its compiled schema without opening user state")]
        let reference = Connection::open_in_memory().expect("in-memory settings connection must open");
        reference.execute_batch(SCHEMA).expect("compiled settings schema must initialize");
        schema_objects(&reference).expect("compiled settings schema must be readable")
    });
    let actual = schema_objects(connection)?;
    ensure!(
        expected.iter().all(|required| actual.contains(required)),
        "incompatible settings schema structure; saved settings have been preserved"
    );
    Ok(())
}

/// Read canonical table definitions without decoding user choices.
fn schema_objects(connection: &Connection) -> Result<Vec<(String, String)>> {
    Ok(connection.prepare("SELECT name,sql FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%' ORDER BY name")?
        .query_map([], |row| Ok((row.get(0)?, row.get::<_, String>(1)?.split_whitespace().collect::<String>())))?
        .collect::<rusqlite::Result<Vec<_>>>()?)
}

/// Open persistent choices without importing a retired representation.
pub fn open(root: &Path) -> Result<Connection> {
    super::layout::prepare(root)?;
    #[expect(
        clippy::disallowed_methods,
        reason = "canonical persistent settings open through this boundary"
    )]
    let connection = Connection::open_with_flags(
        root.join("settings.db"),
        rusqlite::OpenFlags::SQLITE_OPEN_READ_WRITE,
    )?;
    connection.busy_timeout(std::time::Duration::from_secs(5))?;
    connection.pragma_update(None, "synchronous", "FULL")?;
    validate(&connection)?;
    Ok(connection)
}

/// Read a typed host preference without opening disposable history.
pub fn host_get<Value: serde::de::DeserializeOwned>(
    root: &Path,
    name: &str,
) -> Result<Option<Value>> {
    host_get_on(&open(root)?, name)
}

/// Read the Forge configuration directory on the caller's connection.
pub fn catalog_root(connection: &Connection) -> Result<Option<std::path::PathBuf>> {
    Ok(connection
        .query_row("SELECT root FROM setting_catalog WHERE id=1", [], |row| {
            row.get::<_, String>(0)
        })
        .optional()?
        .map(std::path::PathBuf::from))
}

/// Read a preference on the caller's connection or transaction.
pub fn host_get_on<Value: serde::de::DeserializeOwned>(
    connection: &Connection,
    name: &str,
) -> Result<Option<Value>> {
    let payload: Option<String> = connection
        .query_row(
            "SELECT payload FROM host_preference WHERE name=?1",
            [name],
            |row| row.get(0),
        )
        .optional()?;
    payload
        .map(|payload| {
            serde_json::from_str(&payload)
                .with_context(|| format!("decode saved {name} preference"))
        })
        .transpose()
}

/// Persist a typed host preference atomically without opening disposable history.
pub fn host_set<Value: serde::Serialize>(root: &Path, name: &str, value: &Value) -> Result<()> {
    host_set_on(&open(root)?, name, value)
}

/// Remove a saved host preference so its source default takes effect.
pub fn host_remove(root: &Path, name: &str) -> Result<()> {
    open(root)?.execute("DELETE FROM host_preference WHERE name=?1", [name])?;
    Ok(())
}

/// Write a preference within the caller's transaction when supplied.
pub fn host_set_on<Value: serde::Serialize>(
    connection: &Connection,
    name: &str,
    value: &Value,
) -> Result<()> {
    connection.execute("INSERT INTO host_preference VALUES(?1,?2) ON CONFLICT(name) DO UPDATE SET payload=excluded.payload", rusqlite::params![name, serde_json::to_string(value)?])?;
    Ok(())
}

/// Attach canonical preferences read-only for history transactions that read a user choice.
///
/// SQLite's `BEGIN IMMEDIATE` takes the write lock of every writable attached database in
/// attachment order. A writable attachment would make every history write also lock the
/// settings database that every other host's settings writer locks, and opposite lock orders
/// between hosts then wait each other out until the busy timeout fails both.
pub(super) fn attach(connection: &Connection, root: &Path) -> Result<()> {
    drop(open(root)?);
    connection.execute(
        "ATTACH DATABASE ?1 AS preferences",
        [read_only_uri(&root.join("settings.db"))],
    )?;
    Ok(())
}

/// Attach canonical preferences writable after the history main database.
///
/// The settings store writes both databases in one transaction. Opening history as the main
/// database gives it index 0, so SQLite locks history before settings, the same order as every
/// history transaction.
pub fn attach_writable(connection: &Connection, root: &Path) -> Result<()> {
    drop(open(root)?);
    connection.execute(
        "ATTACH DATABASE ?1 AS preferences",
        [root.join("settings.db").to_string_lossy().as_ref()],
    )?;
    connection.pragma_update(Some("preferences"), "synchronous", "FULL")?;
    Ok(())
}

/// Build a read-only SQLite URI for `path`, escaping the characters URI syntax reserves.
fn read_only_uri(path: &Path) -> String {
    let path = dunce::simplified(path).to_string_lossy().replace('\\', "/");
    let mut encoded = String::with_capacity(path.len());
    for character in path.chars() {
        match character {
            '%' => encoded.push_str("%25"),
            '?' => encoded.push_str("%3f"),
            '#' => encoded.push_str("%23"),
            character => encoded.push(character),
        }
    }
    let authority = if encoded.starts_with('/') {
        "file://"
    } else if encoded.as_bytes().get(1) == Some(&b':') {
        "file:///"
    } else {
        "file:"
    };
    format!("{authority}{encoded}?mode=ro")
}

/// Persistent model preferences retain their own format outside session history.
const PREFERENCE_FORMAT_VERSION: u32 = 44;

pub fn load_preference<T: serde::de::DeserializeOwned>(
    connection: &Connection,
    workspace: &str,
    provider: &str,
) -> Result<Option<T>> {
    let raw: Option<String> = connection.query_row(
        "SELECT payload FROM preferences.preference_record WHERE workspace = ?1 AND backend = ?2",
        rusqlite::params![workspace, provider],
        |row| row.get(0),
    ).optional()?;
    decode_preference(raw.as_deref())
}

/// Decode the same workspace preference envelope for a batched settings reader.
pub fn decode_preference<T: serde::de::DeserializeOwned>(raw: Option<&str>) -> Result<Option<T>> {
    let Some(raw) = raw else {
        return Ok(None);
    };
    #[derive(serde::Deserialize)]
    struct Header {
        format_version: u32,
    }
    let header: Header =
        forge_protocol::codec::from_str(raw).context("decode Harness storage payload")?;
    crate::ensure!(
        header.format_version == PREFERENCE_FORMAT_VERSION,
        "unsupported saved workspace preference format"
    );
    let saved: SavedPreference<T> =
        forge_protocol::codec::from_str(raw).context("decode saved workspace preference")?;
    Ok(Some(saved.preference))
}

fn preference_object<'de, D, T>(input: D) -> Result<T, D::Error>
where
    D: serde::Deserializer<'de>,
    T: serde::Deserialize<'de>,
{
    struct Object<T>(std::marker::PhantomData<T>);

    impl<'de, T: serde::Deserialize<'de>> serde::de::Visitor<'de> for Object<T> {
        type Value = T;

        fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            formatter.write_str("a saved workspace preference object")
        }

        fn visit_map<A: serde::de::MapAccess<'de>>(self, map: A) -> Result<T, A::Error> {
            T::deserialize(serde::de::value::MapAccessDeserializer::new(map))
        }
    }

    input.deserialize_map(Object(std::marker::PhantomData))
}

#[derive(serde::Deserialize, serde::Serialize)]
struct SavedPreference<Preference> {
    format_version: u32,
    #[serde(
        deserialize_with = "preference_object",
        bound(deserialize = "Preference: serde::Deserialize<'de>")
    )]
    preference: Preference,
}

fn write_preference(
    connection: &Connection,
    workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    let payload = encode_preference(preference)?;
    connection.execute(
        "INSERT INTO preference_record(workspace, backend, payload) VALUES(?1, ?2, ?3) \
         ON CONFLICT(workspace, backend) DO UPDATE SET payload=excluded.payload",
        rusqlite::params![workspace, provider, payload],
    )?;
    Ok(())
}

/// Seed a workspace choice without overwriting a preference saved by another owner.
pub fn seed_preference(
    root: &Path,
    workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    let payload = encode_preference(preference)?;
    open(root)?.execute(
        "INSERT INTO preference_record(workspace, backend, payload) VALUES(?1, ?2, ?3)
         ON CONFLICT(workspace, backend) DO NOTHING",
        rusqlite::params![workspace, provider, payload],
    )?;
    Ok(())
}

fn encode_preference(preference: &impl serde::Serialize) -> Result<String> {
    forge_protocol::codec::to_string(&SavedPreference {
        format_version: PREFERENCE_FORMAT_VERSION,
        preference,
    })
    .context("encode Harness storage payload")
}

/// History attaches settings read-only, so a workspace selection uses the settings writer.
pub fn save_preference(
    root: &Path,
    workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    write_preference(&open(root)?, workspace, provider, preference)
}

/// Store the recovered selection and its idempotent replay receipt atomically.
pub fn apply_configuration(
    root: &Path,
    operation_id: &str,
    workspace: &str,
    provider: &str,
    preference: &impl serde::Serialize,
) -> Result<()> {
    let mut connection = open(root)?;
    let transaction =
        connection.transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
    if transaction.execute(
        "INSERT OR IGNORE INTO preference_operation(id) VALUES(?1)",
        [operation_id],
    )? != 0
    {
        write_preference(&transaction, workspace, provider, preference)?;
    }
    transaction.commit()?;
    Ok(())
}
