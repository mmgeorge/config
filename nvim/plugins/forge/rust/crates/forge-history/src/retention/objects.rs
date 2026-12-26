use std::{
    fs,
    io::{self, BufReader, Read},
    path::Path,
};

use crate::ensure;
use crate::{Context, Result};
use rusqlite::{Connection, OpenFlags, Statement};

use crate::{artifact, layout, objects, state::IdleVersion};
use forge_checkpoint::{CheckpointRecord, RestorePreview, RestoreProgress, visit_cached_objects};
use forge_plan::digest;

/// Resolve references that belong to the workflow and its capture files.
pub trait WorkflowObjects {
    fn task_report(task: &str) -> Result<Option<String>>;
    fn visit_captures(
        directory: &Path,
        check: &mut dyn FnMut() -> Result<()>,
        mark: impl FnMut(&str) -> Result<()>,
    ) -> Result<()>;
}

struct Marks<'connection> {
    insert: Statement<'connection>,
}

impl Marks<'_> {
    fn add(&mut self, key: &str) -> Result<()> {
        ensure!(
            key.len() == 64 && key.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "invalid retained SHA-256 object identity"
        );
        self.insert.execute([key.to_ascii_lowercase()])?;
        Ok(())
    }

    fn add_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        for file in &checkpoint.file {
            check()?;
            self.add(&file.object_id)?;
        }
        Ok(())
    }
}

struct CheckedReader<'check> {
    file: fs::File,
    check: &'check mut dyn FnMut() -> Result<()>,
}

impl Read for CheckedReader<'_> {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        (self.check)().map_err(io::Error::other)?;
        self.file.read(buffer)
    }
}

/// Reclaim unreferenced SHA-256 files under an already-acquired idle state lease.
///
/// The caller may interrupt through `check`. A retry rebuilds marks before deletion.
///
/// # Errors
///
/// An invalid or unreadable root prevents the sweep. An interrupted sweep may already have
/// removed some files whose absence from the complete root set was proved.
pub fn collect<Workflow: WorkflowObjects>(
    lease: &IdleVersion,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<u64> {
    check()?;
    let directory = lease.directory();
    let object_root = directory.join("objects");
    let sha = object_root.join("sha256");
    if !plain_directory(&object_root)? || !plain_directory(&sha)? {
        return Ok(0);
    }
    check()?;

    // Keep the deduplicated mark set on scratch disk regardless of history size.
    let mark_file = tempfile::NamedTempFile::new()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "a scratch database bounds mark memory without adding a history table"
    )]
    let mut mark_db =
        Connection::open_with_flags(mark_file.path(), OpenFlags::SQLITE_OPEN_READ_WRITE)?;
    // Yielding can abandon the entire scratch database without replaying a rollback journal.
    mark_db.pragma_update(None, "journal_mode", "OFF")?;
    mark_db.pragma_update(None, "synchronous", "OFF")?;
    mark_db.execute("CREATE TABLE mark (key TEXT PRIMARY KEY) WITHOUT ROWID", [])?;
    let transaction = mark_db.transaction()?;
    {
        let mut marks = Marks {
            insert: transaction.prepare("INSERT OR IGNORE INTO mark (key) VALUES (?1)")?,
        };
        mark_history::<Workflow>(directory, &sha, &mut marks, check)?;
        Workflow::visit_captures(directory, check, |id| marks.add(id))?;
        mark_restore(directory, &mut marks, check)?;
        mark_checkpoint_cache(&object_root, &mut marks, check)?;
    }
    check()?;
    transaction.commit()?;

    // Keep the exclusive lease across both phases. A new reference cannot enter between them.
    sweep(&sha, &mark_db, check)
}

fn mark_history<Workflow: WorkflowObjects>(
    directory: &Path,
    sha: &Path,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let path = directory.join(crate::state::HISTORY_DATABASE_NAME);
    ensure!(
        plain_database(&path)?,
        "indexed store has no history database"
    );
    check()?;
    #[expect(
        clippy::disallowed_methods,
        reason = "maintenance validates already-owned history without another shared lease"
    )]
    let connection = Connection::open_with_flags(&path, OpenFlags::SQLITE_OPEN_READ_ONLY)?;
    crate::schema::validate_current(&connection)?;
    // Forks keep the ancestor's summary through the exchange retention graph.
    // The net patch is a single object. Its endpoint digests are comparison facts.
    visit_text(
        &connection,
        "SELECT edit_object_id FROM exchange_summary WHERE edit_object_id IS NOT NULL",
        check,
        |key, _| marks.add(&key),
    )?;
    let mut artifacts = connection.prepare("SELECT storage_kind, object_key FROM artifact")?;
    let mut rows = artifacts.query([])?;
    while let Some(row) = rows.next()? {
        check()?;
        match artifact::StorageKind::decode(row.get_ref(0)?.as_str()?)? {
            artifact::StorageKind::Object => marks.add(row.get_ref(1)?.as_str()?)?,
            artifact::StorageKind::Git => {}
        }
    }
    visit_text(
        &connection,
        "SELECT id FROM checkpoint",
        check,
        |id, check| {
            let manifest = artifact::checkpoint_get_using(&connection, &id, |artifact| {
                read_artifact(sha, artifact, check)
            })?
            .with_context(|| format!("checkpoint {id} has no manifest"))?;
            marks.add_checkpoint(&manifest, check)
        },
    )?;
    visit_text(&connection, "SELECT task FROM session", check, |task, _| {
        if let Some(id) = Workflow::task_report(&task)? {
            marks.add(&id)?;
        }
        Ok(())
    })?;
    visit_text(
        &connection,
        "SELECT json_extract(record_json, '$.implementation_report.object_id') FROM plan_execution",
        check,
        |object_id, _| marks.add(&object_id),
    )?;
    Ok(())
}

fn read_artifact(
    sha: &Path,
    artifact: &artifact::record::Artifact,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<u8>> {
    ensure!(
        artifact.content.storage_kind == artifact::StorageKind::Object
            && hex(&artifact.content.object_key, 64),
        "artifact {} has an invalid SHA-256 object identity",
        artifact.id,
    );
    let path = forge_checkpoint::object_path(sha, &artifact.content.object_key)?;
    let shard = path.parent().context("object shard is missing")?;
    ensure!(
        plain_directory(shard)? && plain_file(&path)?,
        "artifact {} is missing its plain object",
        artifact.id,
    );
    let bytes = objects::read_immutable_file(&path, &artifact.content.object_key, &mut || {
        check().map_err(Into::into)
    })?;
    ensure!(
        u64::try_from(bytes.len())? == artifact.content.byte_length,
        "artifact {} length differs from stored metadata",
        artifact.id,
    );
    Ok(bytes)
}

fn mark_restore(
    directory: &Path,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    each_entry(
        &directory.join("restore"),
        check,
        |session, directory, check| {
            if !hex(&session, 64) || !plain_directory(directory)? {
                return Ok(());
            }
            let journal = directory.join("journal.json");
            if plain_file(&journal)? {
                let progress: RestoreProgress =
                    serde_json::from_reader(checked_reader(&journal, check)?)?;
                ensure!(
                    digest(progress.session_id.as_bytes()) == session
                        && plain_file(&directory.join(format!(
                            "preview-{}.json",
                            digest(progress.preview_id.as_bytes())
                        )))?,
                    "restore journal has no owned preview: {}",
                    journal.display()
                );
            }
            each_entry(directory, check, |name, path, check| {
                let Some(identity) = name
                    .strip_prefix("preview-")
                    .and_then(|name| name.strip_suffix(".json"))
                    .filter(|identity| hex(identity, 64))
                else {
                    return Ok(());
                };
                ensure!(
                    plain_file(path)?,
                    "restore preview is missing: {}",
                    path.display()
                );
                let preview: RestorePreview =
                    serde_json::from_reader(checked_reader(path, check)?)?;
                ensure!(
                    digest(preview.session_id.as_bytes()) == session
                        && digest(preview.id.as_bytes()) == identity,
                    "restore preview identity differs from its path: {}",
                    path.display()
                );
                for path in &preview.path {
                    check()?;
                    for file in path.before.iter().chain(&path.after) {
                        marks.add(&file.object_id)?;
                    }
                }
                Ok(())
            })
        },
    )
}

fn mark_checkpoint_cache(
    object_root: &Path,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let git = object_root.join("git");
    if !plain_directory(&git)? {
        return Ok(());
    }
    each_entry(&git.join("verified"), check, |identity, path, check| {
        if hex(&identity, 64) && plain_file(path)? {
            visit_cached_objects(checked_reader(path, check)?, |key| {
                marks.add(key).map_err(Into::into)
            })?;
        }
        Ok(())
    })
}

fn sweep(root: &Path, marks: &Connection, check: &mut dyn FnMut() -> Result<()>) -> Result<u64> {
    let mut contains = marks.prepare("SELECT EXISTS(SELECT 1 FROM mark WHERE key = ?1)")?;
    let mut removed = 0;
    each_entry(root, check, |prefix, shard, check| {
        if !hex(&prefix, 2) {
            return Ok(());
        }
        each_entry(shard, check, |suffix, path, check| {
            if !hex(&suffix, 62) {
                return Ok(());
            }
            let key = format!("{prefix}{suffix}");
            if contains.query_row([&key], |row| row.get::<_, bool>(0))? || !plain_file(path)? {
                return Ok(());
            }
            objects::verify_immutable_file(path, &key, &mut || check().map_err(Into::into))?;
            check()?;
            fs::remove_file(path)
                .with_context(|| format!("remove unreachable object {}", path.display()))?;
            removed += 1;
            Ok(())
        })
    })?;
    Ok(removed)
}

fn visit_text(
    connection: &Connection,
    sql: &str,
    check: &mut dyn FnMut() -> Result<()>,
    mut visit: impl FnMut(String, &mut dyn FnMut() -> Result<()>) -> Result<()>,
) -> Result<()> {
    check()?;
    let mut statement = connection.prepare(sql)?;
    let mut rows = statement.query([])?;
    loop {
        check()?;
        let Some(row) = rows.next()? else {
            return Ok(());
        };
        if let Some(text) = row.get(0)? {
            visit(text, check)?;
        }
    }
}

fn each_entry(
    directory: &Path,
    check: &mut dyn FnMut() -> Result<()>,
    mut visit: impl FnMut(String, &Path, &mut dyn FnMut() -> Result<()>) -> Result<()>,
) -> Result<()> {
    if !plain_directory(directory)? {
        return Ok(());
    }
    for entry in fs::read_dir(directory)? {
        check()?;
        let entry = entry?;
        if let Ok(name) = entry.file_name().into_string() {
            visit(name, &entry.path(), check)?;
        }
    }
    Ok(())
}

fn checked_reader<'check>(
    path: &Path,
    check: &'check mut dyn FnMut() -> Result<()>,
) -> Result<BufReader<CheckedReader<'check>>> {
    Ok(BufReader::new(CheckedReader {
        file: fs::File::open(path).with_context(|| format!("read {}", path.display()))?,
        check,
    }))
}

fn hex(value: &str, length: usize) -> bool {
    value.len() == length
        && value
            .bytes()
            .all(|byte| matches!(byte, b'0'..=b'9' | b'a'..=b'f'))
}

pub(crate) fn plain_database(path: &Path) -> Result<bool> {
    if !plain_file(path)? {
        return Ok(false);
    }
    for suffix in ["-journal", "-wal", "-shm"] {
        let mut sidecar = path.as_os_str().to_owned();
        sidecar.push(suffix);
        plain_file(Path::new(&sidecar))?;
    }
    Ok(true)
}

fn plain_directory(path: &Path) -> Result<bool> {
    plain_path(path, fs::Metadata::is_dir)
}

fn plain_file(path: &Path) -> Result<bool> {
    plain_path(path, fs::Metadata::is_file)
}

fn plain_path(path: &Path, kind: impl FnOnce(&fs::Metadata) -> bool) -> Result<bool> {
    match fs::symlink_metadata(path) {
        Ok(metadata) => {
            ensure!(
                kind(&metadata) && !layout::is_link(path)?,
                "not a plain Forge state path: {}",
                path.display()
            );
            Ok(true)
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
        Err(error) => Err(error).with_context(|| format!("inspect {}", path.display())),
    }
}
