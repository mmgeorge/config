use super::CheckRun;
use crate::error::{Context, Result, ensure};
use crate::history::pending_messages::PendingInputs;
use std::path::Path;

const CHECK_HISTORY_VERSION: u32 = crate::history::state::VERSION;

#[derive(serde::Serialize)]
struct SavedRecord<'a> {
    version: u32,
    run: &'a CheckRun,
}

/// Load saved runs in start order and the IDs of results retired by Stop.
pub(super) fn load(
    data_root: &Path,
    check_root: &Path,
    session_id: &str,
) -> Result<(Vec<CheckRun>, Vec<String>)> {
    if !crate::history::state::database(data_root).exists() {
        return Ok((load_files(check_root)?, Vec::new()));
    }
    let store = crate::history::ReadStore::current(data_root)?;
    let runs = match store.load_check_history(session_id)? {
        Some(mut runs) => {
            runs.extend(
                load_files(check_root)?
                    .into_iter()
                    .filter(|run| run.placement.exchange_id().is_none()),
            );
            runs.sort_by_key(|run| run.started_at_ms);
            runs
        }
        None => load_files(check_root)?,
    };
    Ok((runs, store.retired_check_results(session_id)?))
}

/// Save a check record in indexed history or in its standalone file.
pub(super) fn save(
    root: &Path,
    path: &Path,
    run: &CheckRun,
    pending_inputs: Option<&PendingInputs>,
) -> Result<()> {
    if !save_exchange(root, run, None, pending_inputs)? {
        write_file(path, run)?;
    }
    Ok(())
}

/// Save a record in indexed history and queue any resulting pending inputs.
pub(super) fn save_exchange(
    root: &Path,
    run: &CheckRun,
    tool_receipt: Option<&[u8]>,
    pending_inputs: Option<&PendingInputs>,
) -> Result<bool> {
    if run.placement.exchange_id().is_none() {
        return Ok(false);
    }
    let writer = crate::history::writer::HistoryWriter::for_root(root)?;
    writer.exclusive(|store| {
        let Some(pending) = store.save_check_run(run, tool_receipt)? else {
            return Ok(false);
        };
        if let Some(pending_inputs) = pending_inputs {
            for message in pending {
                pending_inputs.publish(message);
            }
        }
        Ok(true)
    })?
}

/// Atomically replace one run record on a blocking persistence worker.
///
/// The replacement is synced before the rename, so a crash leaves either the previous record or
/// the complete new one, never a renamed file whose contents had not reached the disk.
pub(super) fn write_file(path: &Path, run: &CheckRun) -> Result<()> {
    if path.exists()
        && let Some(previous) = read_file(path, &run.id)?
    {
        ensure!(previous.placement == run.placement, "check placement cannot change");
    }
    std::fs::create_dir_all(path.parent().context("check history path has no parent")?)?;
    let temporary = path.with_extension("tmp");
    let encoded = crate::codec::to_vec(&SavedRecord {
        version: CHECK_HISTORY_VERSION,
        run,
    })?;
    let mut file = std::fs::File::create(&temporary)?;
    std::io::Write::write_all(&mut file, &encoded)?;
    file.sync_all()?;
    drop(file);
    std::fs::rename(temporary, path)?;
    Ok(())
}

/// Decode one current-format run record, or `None` for a record from another history version.
fn read_file(path: &Path, directory_name: &str) -> Result<Option<CheckRun>> {
    forge_history::check::history::decode_saved_record(
        &std::fs::read(path)?,
        CHECK_HISTORY_VERSION,
        directory_name,
    )
    .with_context(|| format!("decode check history {}", path.display()))
}

/// Skip damaged records so an unreadable check cannot prevent opening its session.
fn load_files(root: &Path) -> Result<Vec<CheckRun>> {
    if !root.exists() {
        return Ok(Vec::new());
    }
    let mut records = Vec::new();
    for directory in std::fs::read_dir(root)? {
        let directory = directory?;
        if !directory.file_type()?.is_dir() {
            continue;
        }
        let path = directory.path().join("record.json");
        if path.exists()
            && let Ok(Some(run)) = read_file(&path, &directory.file_name().to_string_lossy())
        {
            records.push(run);
        }
    }
    records.sort_by_key(|run| run.started_at_ms);
    Ok(records)
}
