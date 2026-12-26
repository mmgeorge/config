//! Git stash entries and exact reflog updates.

use std::{collections::HashSet, io::Write, path::Path, sync::Arc};

use crate::error::{Context, Result, ensure};
use gix::{ObjectId, lock};
use serde::{Deserialize, Serialize};

use crate::{repository::RepositoryState, store::RepositoryStore};

pub(crate) mod transfer;
pub use transfer::StashDestination;
pub use transfer::StashLines;
pub use transfer::StashPath;
pub use transfer::StashWrite;

const STASH: &str = "refs/stash";
const LOG: &str = "logs/refs/stash";

/// A stash selection captured from the Git reflog.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct StashTarget {
    /// Zero-based position, newest first.
    pub(crate) position: usize,
    /// Full object identity displayed at that position.
    pub(crate) object: String,
}

/// One Git stash row.
#[derive(Clone, Debug, Serialize)]
pub struct StashEntry {
    /// Position and object checked together before writing.
    pub(crate) target: StashTarget,
    /// Reflog description.
    pub(crate) message: String,
}

/// The three source comparisons a stash can contain.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum StashSide {
    /// Original base to saved index.
    Staged,
    /// Saved index to saved tracked worktree.
    Unstaged,
    /// Root commit containing saved new files.
    Untracked,
}

/// The immutable commits that Git uses to represent one saved stash.
pub(crate) struct StashSource {
    pub(crate) base: ObjectId,
    pub(crate) index: ObjectId,
    pub(crate) worktree: ObjectId,
    pub(crate) untracked: Option<ObjectId>,
}

impl StashSource {
    pub(crate) fn select(repository: &gix::Repository, target: &StashTarget) -> Result<Self> {
        let entries = read_log(repository)?;
        Self::load(repository, entries[select(&entries, target)?].new)
    }

    pub(crate) fn load(repository: &gix::Repository, object: ObjectId) -> Result<Self> {
        let commit = repository.find_commit(object)?;
        let mut parent = commit.parent_ids().map(|id| id.detach());
        let base = parent.next().context("stash has no base commit")?;
        let index = parent.next().context("stash has no index commit")?;
        let untracked = parent.next();
        ensure!(parent.next().is_none(), "stash has unexpected parents");
        Ok(Self {
            base,
            index,
            worktree: object,
            untracked,
        })
    }
}

struct LogEntry {
    old: ObjectId,
    new: ObjectId,
    metadata: Vec<u8>,
}

/// Load saved stashes, newest first, without making a Git process or reading file bodies.
pub async fn list(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
) -> Result<Vec<StashEntry>> {
    Ok(store
        .read(repository, |local, cancellation| {
            cancellation.check()?;
            let entries = read_log(&local)?;
            Ok(entries
                .iter()
                .rev()
                .enumerate()
                .map(|(position, entry)| StashEntry {
                    target: StashTarget {
                        position,
                        object: entry.new.to_string(),
                    },
                    message: message(entry),
                })
                .collect())
        })
        .await?
        .value)
}

fn read_log(repository: &gix::Repository) -> Result<Vec<LogEntry>> {
    let path = repository.common_dir().join(LOG);
    let bytes = match std::fs::read(&path) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Vec::new(),
        Err(error) => return Err(error).context("read Git stash reflog"),
    };
    let entries = parse_log(&bytes)?;
    let tip = repository
        .try_find_reference(STASH)?
        .map(|mut reference| reference.peel_to_id().map(|id| id.detach()))
        .transpose()?;
    ensure!(
        entries.last().map(|entry| entry.new) == tip,
        "Git stash reference and reflog differ"
    );
    Ok(entries)
}

fn parse_log(bytes: &[u8]) -> Result<Vec<LogEntry>> {
    bytes
        .split_inclusive(|byte| *byte == b'\n')
        .map(|line| {
            let line = line
                .strip_suffix(b"\n")
                .context("unterminated Git stash reflog entry")?;
            let mut field = line.splitn(3, |byte| *byte == b' ');
            let old = ObjectId::from_hex(field.next().context("missing previous stash object")?)?;
            let new = ObjectId::from_hex(field.next().context("missing stash object")?)?;
            let metadata = field
                .next()
                .context("missing Git stash reflog metadata")?
                .to_vec();
            Ok(LogEntry { old, new, metadata })
        })
        .collect()
}

fn message(entry: &LogEntry) -> String {
    let text = entry
        .metadata
        .iter()
        .position(|byte| *byte == b'\t')
        .map_or(&[][..], |index| &entry.metadata[index + 1..]);
    String::from_utf8_lossy(text).replace(|character: char| character.is_control(), " ")
}

fn select(entries: &[LogEntry], target: &StashTarget) -> Result<usize> {
    let offset = target
        .position
        .checked_add(1)
        .context("stash position overflow")?;
    let index = entries
        .len()
        .checked_sub(offset)
        .context("selected stash disappeared")?;
    ensure!(
        entries[index].new == ObjectId::from_hex(target.object.as_bytes())?,
        "selected stash moved or changed. Refresh Status and select it again."
    );
    Ok(index)
}

fn locked_file(root: &Path, name: &str) -> Result<lock::File> {
    Ok(lock::File::acquire_to_update_resource(
        root.join(name),
        lock::acquire::Fail::Immediately,
        Some(root.to_path_buf()),
    )?)
}

fn replace_entry(
    repository: &gix::Repository,
    target: &StashTarget,
    replacement: ObjectId,
) -> Result<()> {
    edit_log(repository, |entries| {
        let index = select(entries, target)?;
        entries[index].new = replacement;
        if let Some(next) = entries.get_mut(index + 1) {
            next.old = replacement;
        }
        Ok(())
    })
}

fn drop_entries(repository: &gix::Repository, target: &[StashTarget]) -> Result<()> {
    ensure!(!target.is_empty(), "select at least one stash to drop");
    let entries = read_log(repository)?;
    let selected = select_all(&entries, target)?;
    if selected.len() == entries.len() {
        return drop_stack(
            repository,
            target,
            entries.last().expect("nonempty selection").new,
        );
    }
    edit_log(repository, |entries| {
        let selected = select_all(entries, target)?;
        ensure!(
            selected.len() < entries.len(),
            "stash stack changed before deletion"
        );
        let mut index = 0;
        let mut previous = None;
        entries.retain_mut(|entry| {
            let drop = selected.contains(&index);
            index += 1;
            if drop {
                previous.get_or_insert(entry.old);
            } else if let Some(old) = previous.take() {
                entry.old = old;
            }
            !drop
        });
        Ok(())
    })
}

fn select_all(entries: &[LogEntry], target: &[StashTarget]) -> Result<HashSet<usize>> {
    let selected: HashSet<_> = target
        .iter()
        .map(|target| select(entries, target))
        .collect::<Result<_>>()?;
    ensure!(selected.len() == target.len(), "duplicate stash selection");
    Ok(selected)
}

fn edit_log(
    repository: &gix::Repository,
    edit: impl FnOnce(&mut Vec<LogEntry>) -> Result<()>,
) -> Result<()> {
    let root = repository.common_dir();
    // Git takes the ref lock before rewriting its reflog. Read the selected position only
    // after obtaining both locks so an external stash command cannot change that position.
    let mut reference = locked_file(root, STASH)?;
    let mut reflog = locked_file(root, LOG)?;
    let mut entries = read_log(repository)?;
    let old_tip = entries.last().context("stash stack is empty")?.new;
    edit(&mut entries)?;
    let new_tip = entries
        .last()
        .context("empty stash stack requires ref deletion")?
        .new;
    for entry in entries {
        write!(reflog, "{} {} ", entry.old, entry.new)?;
        reflog.write_all(&entry.metadata)?;
        reflog.write_all(b"\n")?;
    }
    if new_tip != old_tip {
        writeln!(reference, "{new_tip}")?;
    }
    reflog.commit().context("replace Git stash reflog")?;
    if new_tip != old_tip {
        reference.commit().context("replace Git stash reference")?;
    }
    Ok(())
}

fn drop_stack(repository: &gix::Repository, target: &[StashTarget], tip: ObjectId) -> Result<()> {
    use gix::refs::{
        Target,
        transaction::{Change, PreviousValue, RefEdit, RefLog},
    };
    let transaction = repository.refs.transaction().prepare(
        [RefEdit {
            name: STASH.try_into()?,
            deref: false,
            change: Change::Delete {
                expected: PreviousValue::MustExistAndMatch(Target::Object(tip)),
                log: RefLog::AndReference,
            },
        }],
        lock::acquire::Fail::Immediately,
        lock::acquire::Fail::Immediately,
    )?;
    let entries = read_log(repository)?;
    ensure!(
        entries.len() == target.len(),
        "stash stack changed before deletion"
    );
    select_all(&entries, target)?;
    transaction.commit(None)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{
        commit_index, init_repository, set_identity, set_reference, write_commit,
    };

    #[test]
    fn replacing_an_older_stash_preserves_order_and_fences_stale_targets() {
        let temporary = tempfile::tempdir().unwrap();
        let root = temporary.path();
        init_repository(root);
        set_identity(root);
        let head = commit_index(root, "base");
        let repository = gix::open(root).unwrap();
        let tree = repository
            .find_commit(head)
            .unwrap()
            .tree_id()
            .unwrap()
            .detach();
        let first = write_commit(root, tree, &[head], "first");
        let second = write_commit(root, tree, &[head], "second");
        let changed = write_commit(root, tree, &[head], "changed");
        set_reference(root, STASH, second);
        let logfile = repository.common_dir().join(LOG);
        std::fs::create_dir_all(logfile.parent().unwrap()).unwrap();
        std::fs::write(&logfile, format!(
            "{} {first} Test <test@example.com> 0 +0000\tfirst\n{first} {second} Test <test@example.com> 0 +0000\tsecond\n",
            repository.object_hash().null(),
        )).unwrap();
        let old = StashTarget {
            position: 1,
            object: first.to_string(),
        };
        let latest = StashTarget {
            position: 0,
            object: second.to_string(),
        };
        assert!(drop_stack(&repository, std::slice::from_ref(&latest), second).is_err());
        replace_entry(&repository, &old, changed).unwrap();
        let log = read_log(&repository).unwrap();
        assert_eq!(log[0].new, changed);
        assert_eq!(log[1].old, changed);
        assert_eq!(log[1].new, second);
        assert!(drop_entries(&repository, &[latest.clone(), old]).is_err());
        assert_eq!(read_log(&repository).unwrap().len(), 2);
        let updated = StashTarget {
            position: 1,
            object: changed.to_string(),
        };
        drop_entries(&repository, std::slice::from_ref(&updated)).unwrap();
        let log = read_log(&repository).unwrap();
        assert_eq!(log.len(), 1);
        assert_eq!(log[0].new, second);
        assert!(log[0].old.is_null());
        drop_entries(&repository, std::slice::from_ref(&latest)).unwrap();
        assert!(read_log(&repository).unwrap().is_empty());
    }
}
