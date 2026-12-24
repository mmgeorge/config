//! Count semantic changes for the walkthrough summary.

use crate::error::{Context, Result, ensure};
use forge_buffer::admission::DocumentAdmission;
use forge_git::{
    RepositoryPath,
    command::{CommandLimits, read_command},
    repository::RepositoryState,
    snapshot::{ChangeKind, PathSnapshot, PathState},
    store::RepositoryStore,
};
use serde::Deserialize;
use std::{
    collections::{BTreeMap, BTreeSet, HashSet},
    path::{Component, Path, PathBuf},
    sync::Arc,
    time::{Duration, Instant},
};

pub(crate) type ChangeCounts = BTreeMap<(&'static str, String), usize>;

#[derive(Deserialize)]
struct Tracked {
    changes: Vec<Entity>,
}

#[derive(Deserialize)]
struct Entity {
    #[serde(rename = "filePath", alias = "file", default)]
    file: String,
    #[serde(rename = "entityType", alias = "type", default)]
    kind: String,
    #[serde(rename = "entityName", alias = "name", default)]
    name: String,
    #[serde(rename = "changeType", default)]
    action: String,
    #[serde(rename = "entityId", alias = "parent_id", default)]
    identity: Option<String>,
    #[serde(rename = "startLine", alias = "start_line")]
    _line: Option<usize>,
    #[serde(rename = "oldStartLine", alias = "old_start_line")]
    _old_line: Option<usize>,
}

pub(crate) async fn collect(
    store: &RepositoryStore,
    repository: &RepositoryState,
    paths: &[PathSnapshot],
    admission: Arc<DocumentAdmission>,
) -> Result<ChangeCounts> {
    let root = repository
        .identity
        .worktree_root
        .clone()
        .context("Sem inventory requires a worktree")?;
    let mut untracked = Vec::new();
    let mut status = BTreeMap::new();
    for snapshot in paths {
        let record = &snapshot.change;
        let action = if matches!(record.state, PathState::Untracked)
            || record.staged == ChangeKind::Added
            || record.unstaged == ChangeKind::Added
        {
            "added"
        } else if record.staged == ChangeKind::Deleted || record.unstaged == ChangeKind::Deleted
        {
            "removed"
        } else {
            "modified"
        };
        status.insert(record.path.raw().to_vec(), action);
        if matches!(record.state, PathState::Untracked) {
            untracked.push(forge_git::validate_path(&root, &record.path)?);
        }
    }
    let generation = repository.generation();
    let result = store
        .reads
        .submit(16 * 1024 * 1024, move |cancellation| {
            Ok((|| -> Result<_> {
                let started = Instant::now();
                let mut check = || {
                    cancellation.check()?;
                    admission.check()?;
                    ensure!(
                        started.elapsed() < Duration::from_secs(30),
                        "Sem inventory exceeded 30 seconds"
                    );
                    Ok(())
                };
                let tracked = run(
                    std::process::Command::new("sem")
                        .args(["diff", "HEAD", "--format", "json", "--no-cosmetics", "-C"])
                        .arg(&root),
                    &mut check,
                )?;
                let tracked: Tracked = serde_json::from_slice(&tracked)
                    .context("invalid Sem tracked inventory JSON")?;
                let added = if untracked.is_empty() {
                    Vec::new()
                } else {
                    let output = run(
                        std::process::Command::new("sem")
                            .args(["entities", "--format", "json"])
                            .args(&untracked),
                        &mut check,
                    )?;
                    decode_untracked(&output, &untracked)?
                };
                count_changes(&root, tracked.changes, added, status)
            })())
        })?
        .finish()
        .await??;
    ensure!(
        repository.generation() == generation,
        "Sem inventory was superseded by repository change"
    );
    Ok(result)
}

fn count_changes(
    root: &Path,
    tracked: Vec<Entity>,
    added: Vec<Entity>,
    status: BTreeMap<Vec<u8>, &'static str>,
) -> Result<ChangeCounts> {
    let mut counts = ChangeCounts::new();
    let mut seen = HashSet::new();
    let mut touched = BTreeSet::new();
    for (entity, added) in tracked
        .into_iter()
        .map(|entity| (entity, false))
        .chain(added.into_iter().map(|entity| (entity, true)))
    {
        let path = repository_path(root, &entity.file)?;
        touched.insert(path.raw().to_vec());
        let kind = entity.kind.to_ascii_lowercase();
        if ![
            "function",
            "struct",
            "class",
            "interface",
            "enum",
            "trait",
            "type",
            "module",
        ]
        .contains(&kind.as_str())
        {
            continue;
        }
        let action = if added {
            "added"
        } else {
            match entity.action.to_ascii_lowercase().as_str() {
                "added" => "added",
                "deleted" => "removed",
                "modified" | "moved" | "renamed" | "reordered" => "modified",
                _ => continue,
            }
        };
        if entity.name.is_empty() {
            continue;
        }
        let identity = (
            action,
            kind.clone(),
            path,
            entity.identity,
            entity.name,
        );
        if seen.insert(identity) {
            *counts.entry((action, kind)).or_default() += 1;
        }
    }
    for raw in touched {
        let action = status.get(&raw).copied().unwrap_or("modified");
        let name = String::from_utf8(raw).context("Sem inventory filename is not UTF-8")?;
        *counts.entry((action, "files".into())).or_default() += 1;
        if let Some(kind) = name.split('/').find(|part| {
            part.eq_ignore_ascii_case("docs") || part.eq_ignore_ascii_case("plans")
        }) {
            *counts.entry((action, kind.to_ascii_lowercase())).or_default() += 1;
        }
    }
    Ok(counts)
}

fn decode_untracked(output: &[u8], requested: &[PathBuf]) -> Result<Vec<Entity>> {
    let mut entity: Vec<Entity> =
        serde_json::from_slice(output).context("invalid Sem untracked inventory JSON")?;
    for entry in &mut entity {
        if entry.file.is_empty() {
            let [path] = requested else {
                crate::error::bail!("Sem batched entity filename is missing");
            };
            entry.file = path
                .to_str()
                .context("Sem inventory requires UTF-8 filenames")?
                .to_owned();
        }
    }
    Ok(entity)
}

fn repository_path(root: &Path, filename: &str) -> Result<RepositoryPath> {
    let filename = filename.replace('\\', "/");
    let path = Path::new(&filename);
    if !path.is_absolute() {
        ensure!(
            path.components()
                .all(|component| matches!(component, Component::Normal(_))),
            "Sem entity path must be worktree-relative or an absolute worktree path"
        );
        return Ok(RepositoryPath::new(filename.into_bytes())?);
    }
    let root = root
        .to_str()
        .context("Sem inventory requires a UTF-8 root")?
        .replace('\\', "/");
    let prefix = format!("{}/", root.trim_end_matches('/'));
    let matches = if cfg!(windows) {
        filename
            .get(..prefix.len())
            .is_some_and(|value| value.eq_ignore_ascii_case(&prefix))
    } else {
        filename.starts_with(&prefix)
    };
    ensure!(matches, "Sem entity is outside the resolved worktree");
    Ok(RepositoryPath::new(
        filename.as_bytes()[prefix.len()..].to_vec(),
    )?)
}

fn run(
    command: &mut std::process::Command,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<u8>> {
    let mut interruption = None;
    let output = read_command(
        command,
        CommandLimits {
            stderr_bytes: 64 * 1024,
            timeout: Duration::from_secs(30),
        },
        || match check() {
            Ok(()) => Ok(()),
            Err(error) => {
                interruption = Some(error);
                Err(forge_git::GitError::Rejected(
                    "Sem inventory owner ended collection".into(),
                ))
            }
        },
    );
    let output = output
        .map_err(|command| match interruption {
            Some(source) => crate::error::WalkthroughError::InventoryInterrupted {
                source: Box::new(source),
                command: Box::new(command),
            },
            None => command.into(),
        })
        .context("Sem inventory failed, no fallback inventory engine is available")?;
    ensure!(
        output.status.success(),
        "Sem inventory failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(output.stdout)
}
