use std::{
    fs,
    io::{self, BufReader, Read},
    path::Path,
};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OpenFlags, Statement};

use crate::{
    attachment::Attachment,
    checkpoint::{CheckpointRecord, RestorePreview, RestoreProgress, visit_cached_objects},
    checks::{CheckRun, decode_saved_record, read_baseline_checkpoint},
    plan::{PlanExecutionRecord, digest},
    provider::submission::SubmissionStore,
    storage::{database::EVENT_HISTORY_ACTIVE, layout, objects, state::IdleVersion},
    task::{Task, WorkflowSnapshot},
};

use super::super::{HISTORY_SCHEMA, artifact, check};

/// Reclaim unreferenced SHA-256 files while this executable's indexed store is idle.
///
/// Existing ownership, a waiting admission, or the absence of indexed state yields `None`.
/// The caller may interrupt through `check`. On success, `on_complete` runs under the same
/// exclusive lease and may retire the pending work. A retry rebuilds marks before deletion.
///
/// # Errors
///
/// An invalid or unreadable root prevents the sweep. An interrupted sweep may already have
/// removed some files whose absence from the complete root set was proved.
pub fn reclaim_idle_objects(
    root: &Path,
    mut check: impl FnMut() -> Result<()>,
    on_complete: impl FnOnce() -> Result<()>,
) -> Result<Option<u64>> {
    if !EVENT_HISTORY_ACTIVE {
        return Ok(None);
    }
    reclaim_indexed_objects(root, &mut check, on_complete)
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

    fn add_report(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        if let Some(report) = &execution.implementation_report {
            self.add(&report.object_id)?;
        }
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

    fn add_check_run(
        &mut self,
        run: &CheckRun,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        run.visit_retained_checkpoints(|checkpoint| self.add_checkpoint(checkpoint, check))?;
        for command in &run.commands {
            check()?;
            let paths = [&command.output, &command.stdout, &command.stderr]
                .into_iter()
                .chain(command.structured_log.as_ref().map(|(path, _)| path));
            for path in paths {
                if let Some(key) = retained_log_key(path) {
                    self.add(&key)?;
                }
            }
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

fn reclaim_indexed_objects(
    root: &Path,
    check: &mut dyn FnMut() -> Result<()>,
    on_complete: impl FnOnce() -> Result<()>,
) -> Result<Option<u64>> {
    let Some(lease) = IdleVersion::try_open(root, HISTORY_SCHEMA.version)? else {
        return Ok(None);
    };
    let mut preempted = false;
    let mut check = || {
        if !lease.admission_available()? {
            preempted = true;
            anyhow::bail!("Forge object reclamation yielded to state admission");
        }
        check()
    };
    let result = collect(root, &lease, &mut check).and_then(|removed| {
        check()?;
        on_complete()?;
        Ok(removed)
    });
    if preempted {
        return Ok(None);
    }
    result.map(Some)
}

fn collect(root: &Path, lease: &IdleVersion, check: &mut dyn FnMut() -> Result<()>) -> Result<u64> {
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
        mark_history(directory, &sha, &mut marks, check)?;
        mark_attachments(directory, &mut marks, check)?;
        mark_submissions(root, directory, &mut marks, check)?;
        mark_restore(directory, &mut marks, check)?;
        mark_checkpoint_cache(&object_root, &mut marks, check)?;
    }
    check()?;
    transaction.commit()?;

    // Keep the exclusive lease across both phases. A new reference cannot enter between them.
    sweep(&sha, &mark_db, check)
}

fn mark_history(
    directory: &Path,
    sha: &Path,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let path = directory.join("harness.sqlite3");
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
    (HISTORY_SCHEMA.validate)(&connection)?;
    visit_text(
        &connection,
        "SELECT CASE WHEN storage_kind = 'object' THEN object_key END FROM artifact",
        check,
        |key, _| marks.add(&key),
    )?;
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
        let task: Task = crate::codec::from_str(&task)?;
        if let WorkflowSnapshot::Implement { execution } = &task.workflow {
            marks.add_report(&execution.record)?;
        }
        Ok(())
    })?;
    visit_text(
        &connection,
        "SELECT CASE WHEN kind = 'plan_execution_state' THEN details END FROM session_event",
        check,
        |details, _| marks.add_report(&crate::codec::from_str(&details)?),
    )?;
    check()?;
    check::visit_record_artifacts(&connection, |id, artifact_id| {
        check()?;
        let artifact = artifact::artifact_get(&connection, &artifact_id)?
            .with_context(|| format!("indexed check {id} is missing artifact {artifact_id}"))?;
        let run: CheckRun = crate::codec::from_slice(&read_artifact(sha, &artifact, check)?)?;
        ensure!(
            run.id == id,
            "indexed check evidence has a different identity"
        );
        marks.add_check_run(&run, check)
    })?;
    visit_text(
        &connection,
        "SELECT id FROM session",
        check,
        |session, check| mark_check_files(directory, &session, marks, check),
    )
}

fn mark_check_files(
    directory: &Path,
    session: &str,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let session_path = Path::new(session);
    ensure!(
        session_path.components().count() == 1
            && session_path.file_name().is_some_and(|name| name == session),
        "invalid session directory identity"
    );
    let session_path = directory.join(session_path);
    if !plain_directory(&session_path)? {
        return Ok(());
    }
    each_entry(
        &session_path.join("checks"),
        check,
        |identity, path, check| {
            if identity == "change-baseline.json" {
                ensure!(plain_file(path)?, "check baseline is missing");
                let checkpoint = read_baseline_checkpoint(checked_reader(path, check)?)?;
                return marks.add_checkpoint(&checkpoint, check);
            }
            if !fs::symlink_metadata(path)?.is_dir() || !plain_directory(path)? {
                return Ok(());
            }
            let path = path.join("record.json");
            if plain_file(&path)? {
                let mut bytes = Vec::new();
                checked_reader(&path, check)?.read_to_end(&mut bytes)?;
                if let Some(run) = decode_saved_record(&bytes, HISTORY_SCHEMA.version, &identity)?
                    && run.owner.exchange_id().is_none()
                {
                    ensure!(
                        run.owner.session_id() == session,
                        "saved check belongs to another session"
                    );
                    marks.add_check_run(&run, check)?;
                }
            }
            Ok(())
        },
    )
}

fn read_artifact(
    sha: &Path,
    artifact: &artifact::Artifact,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<u8>> {
    ensure!(
        artifact.storage_kind == artifact::StorageKind::Object && hex(&artifact.object_key, 64),
        "artifact {} has an invalid SHA-256 object identity",
        artifact.id,
    );
    let shard = sha.join(&artifact.object_key[..2]);
    let path = shard.join(&artifact.object_key[2..]);
    ensure!(
        plain_directory(&shard)? && plain_file(&path)?,
        "artifact {} is missing its plain object",
        artifact.id,
    );
    let bytes = objects::read_immutable_file(&path, &artifact.object_key, check)?;
    ensure!(
        u64::try_from(bytes.len())? == artifact.byte_length,
        "artifact {} length differs from stored metadata",
        artifact.id,
    );
    Ok(bytes)
}

fn retained_log_key(path: &Path) -> Option<String> {
    let mut components = path.components().rev();
    let suffix = components.next()?.as_os_str().to_str()?;
    let prefix = components.next()?.as_os_str().to_str()?;
    let sha = components.next()?.as_os_str();
    let objects = components.next()?.as_os_str();
    let version = components.next()?.as_os_str();
    // A reused check can still name its original log under an equivalent root spelling.
    (hex(suffix, 62)
        && hex(prefix, 2)
        && sha == "sha256"
        && objects == "objects"
        && version == format!("v{}", HISTORY_SCHEMA.version).as_str())
    .then(|| format!("{prefix}{suffix}"))
}

fn mark_attachments(
    directory: &Path,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    each_entry(
        &directory.join("attachments"),
        check,
        |identity, directory, check| {
            if !hex(&identity, 64) || !plain_directory(directory)? {
                return Ok(());
            }
            let path = directory.join("metadata.json");
            if plain_file(&path)? {
                let attachment =
                    Attachment::read_metadata(checked_reader(&path, check)?, &identity)
                        .with_context(|| format!("read attachment metadata {}", path.display()))?;
                marks.add(attachment.object_id())?;
            }
            Ok(())
        },
    )
}

fn mark_submissions(
    root: &Path,
    directory: &Path,
    marks: &mut Marks<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let path = directory.join("provider-submissions.sqlite3");
    if !plain_database(&path)? {
        return Ok(());
    }
    let root = dunce::canonicalize(root)?;
    check()?;
    SubmissionStore::visit_stored(&path, |record| {
        check()?;
        for input in
            std::iter::once(&record.request.input).chain(record.request.recovered_input.iter())
        {
            for attachment in input.attachments() {
                check()?;
                marks.add(attachment.retained_object_id(&root, HISTORY_SCHEMA.version)?)?;
            }
        }
        Ok(())
    })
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
            visit_cached_objects(checked_reader(path, check)?, |key| marks.add(key))?;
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
            objects::verify_immutable_file(path, &key, check)?;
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

fn plain_database(path: &Path) -> Result<bool> {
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

#[cfg(test)]
mod tests;
