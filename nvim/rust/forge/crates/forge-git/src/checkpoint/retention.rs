use crate::command::{CommandLimits, read_command, write_command};
use crate::error::{Context, Result, ensure};
use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Duration,
};

/// Keep the checkpoint tree closure and verified index blobs in a Forge-owned object database.
/// The workspace supplies immutable objects but receives no writes, refs, or configuration.
pub fn retain<'a>(
    workspace: &Path,
    storage: &Path,
    tree: Option<&str>,
    blobs: impl Iterator<Item = &'a str>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<PathBuf> {
    let source = gix::open(workspace)?;
    let format = source.object_hash();
    let root = storage.join(format.to_string());
    let limits = CommandLimits {
        stderr_bytes: 64 * 1024,
        timeout: Duration::from_secs(60),
    };
    if !root.is_dir() {
        fs::create_dir_all(storage)?;
        let temporary = tempfile::tempdir_in(storage)?;
        let output = read_command(
            Command::new("git")
                .args(["init", "--quiet", "--bare", "--template="])
                .arg(format!("--object-format={format}"))
                .arg(temporary.path()),
            limits,
            &mut *check,
        )?;
        ensure!(
            output.status.success(),
            "initialize checkpoint object database: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        if let Err(error) = fs::rename(temporary.path(), &root)
            && !root.is_dir()
        {
            return Err(error.into());
        }
    }
    let mut needed = BTreeSet::new();
    for blob in blobs {
        needed.insert(gix::ObjectId::from_hex(blob.as_bytes())?);
    }
    // A linked pack can contain a tree without its dependencies. Only a completion marker
    // proves that every subtree and blob of this root was retained.
    let marker = tree
        .map(|tree| -> Result<_> {
            let oid = gix::ObjectId::from_hex(tree.as_bytes())?;
            Ok(root.join(format!("tree-{oid}")))
        })
        .transpose()?;
    let new_tree = match &marker {
        Some(path) => !path.try_exists()?,
        None => false,
    };
    if let Some(tree) = tree.filter(|_| new_tree) {
        let output = read_command(
            Command::new("git").current_dir(workspace).args([
                "--no-replace-objects",
                "rev-list",
                "--objects",
                "--no-object-names",
                tree,
                "--",
            ]),
            limits,
            &mut *check,
        )?;
        ensure!(
            output.status.success(),
            "enumerate checkpoint tree: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        for line in output
            .stdout
            .split(|byte| *byte == b'\n')
            .filter(|line| !line.is_empty())
        {
            needed.insert(gix::ObjectId::from_hex(line)?);
        }
    }
    let pack_dir = root.join("objects/pack");
    // This store only publishes packs. Query each immutable index once rather than
    // asking the live object database to refresh its inventory on every missing ID.
    for entry in fs::read_dir(&pack_dir)? {
        if needed.is_empty() {
            break;
        }
        check()?;
        let path = entry?.path();
        if path.extension().is_some_and(|ext| ext == "idx") {
            let index = gix::odb::pack::index::File::at(path, format)?;
            needed.retain(|id| index.lookup(id).is_none());
        }
    }
    if !needed.is_empty() {
        let source_pack = source.objects.store_ref().path().join("pack");
        if source_pack.is_dir() {
            for entry in fs::read_dir(source_pack)? {
                check()?;
                let path = entry?.path();
                if path.extension().is_none_or(|ext| ext != "idx") {
                    continue;
                }
                let Some(name) = path
                    .file_stem()
                    .and_then(|name| name.to_str())
                    .and_then(|s| s.strip_prefix("pack-"))
                else {
                    continue;
                };
                if gix::ObjectId::from_hex(name.as_bytes()).is_err() {
                    continue;
                }
                let index = gix::odb::pack::index::File::at(&path, format)?;
                if !needed.iter().any(|id| index.lookup(id).is_some()) {
                    continue;
                }
                // Link the immutable data before publishing its lookup index. Across volumes
                // the fallback below exports just the requested objects as a standalone pack.
                let mut linked = true;
                for path in [path.with_extension("pack"), path.clone()] {
                    if !fs::symlink_metadata(&path)?.is_file() {
                        linked = false;
                        break;
                    }
                    let dest = pack_dir.join(path.file_name().context("missing pack filename")?);
                    match fs::hard_link(&path, &dest) {
                        Ok(()) => {}
                        Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {}
                        Err(_) => {
                            linked = false;
                            break;
                        }
                    }
                }
                if linked {
                    needed.retain(|id| index.lookup(id).is_none());
                }
                if needed.is_empty() {
                    break;
                }
            }
        }
        if !needed.is_empty() {
            let mut input = Vec::new();
            for id in needed {
                use std::io::Write;
                writeln!(input, "{id}")?;
            }
            let output = write_command(
                Command::new("git")
                    .current_dir(workspace)
                    .args([
                        "--no-replace-objects",
                        "-c",
                        "core.fsync=all",
                        "pack-objects",
                        "--quiet",
                        "--window=0",
                        "--no-reuse-delta",
                    ])
                    .arg(pack_dir.join("pack")),
                limits,
                &input,
                &mut *check,
            )?;
            ensure!(
                output.status.success(),
                "retain checkpoint objects: {}",
                String::from_utf8_lossy(&output.stderr)
            );
        }
        #[cfg(unix)]
        fs::File::open(&pack_dir)?.sync_all()?;
    }
    if let Some(marker) = marker.filter(|_| new_tree) {
        fs::File::create(marker)?.sync_all()?;
        #[cfg(unix)]
        fs::File::open(&root)?.sync_all()?;
    }
    check()?;
    Ok(root)
}
