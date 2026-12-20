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
    let root = initialize(storage, format)?;
    let limits = CommandLimits {
        stderr_bytes: 64 * 1024,
        timeout: Duration::from_secs(60),
    };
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
    // Checkpoint tree retention publishes packs. Query each immutable index once rather than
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

/// Pin the exact displayed bytes in the private database. Independent discussions
/// sharing a file version share the object and its reachability root.
pub fn put_status_blob(storage: &Path, workspace: &Path, content: &[u8]) -> Result<String> {
    let format = gix::open_opts(workspace, gix::open::Options::isolated())?.object_hash();
    let root = initialize(storage, format)?;
    let repository = private_repository(&root, format)?;
    let id = repository.write_blob(content)?.detach();
    // A pre-existing object can come from a linked pack. Verify its contents
    // before making it readable through the discussion API.
    ensure!(
        repository.find_blob(id)?.data == content,
        "Status snapshot differs from stored Git blob {id}"
    );
    let name = status_reference(id);
    if repository.try_find_reference(name.as_str())?.is_none() {
        repository
            .reference(
                name.as_str(),
                id,
                gix::refs::transaction::PreviousValue::ExistingMustMatch(
                    gix::refs::Target::Object(id),
                ),
                "retain Status discussion source",
            )
            .map_err(|error| crate::GitError::external("retain Status snapshot", error))?;
    }
    verify_status_reference(&repository, id)?;
    Ok(id.to_string())
}

/// Read a discussion snapshot without consulting the original worktree.
pub fn read_status_blob(storage: &Path, blob: &str) -> Result<Vec<u8>> {
    let id = gix::ObjectId::from_hex(blob.as_bytes())?;
    ensure!(id == blob, "invalid Status snapshot identity");
    let repository = private_repository(&storage.join(id.kind().to_string()), id.kind())?;
    verify_status_reference(&repository, id)?;
    let mut object = repository.find_blob(id)?;
    ensure!(
        gix::objs::compute_hash(id.kind(), gix::objs::Kind::Blob, &object.data)? == id,
        "Status snapshot digest mismatch: {id}"
    );
    Ok(std::mem::take(&mut object.data))
}

fn initialize(storage: &Path, format: gix::hash::Kind) -> Result<PathBuf> {
    let root = storage.join(format.to_string());
    if !root.is_dir() {
        fs::create_dir_all(storage)?;
        let temporary = tempfile::tempdir_in(storage)?;
        gix::create::into(
            temporary.path(),
            gix::create::Kind::Bare,
            gix::create::Options {
                destination_must_be_empty: Some(true),
                fs_capabilities: None,
                object_hash: Some(format),
            },
        )
        .map_err(|error| {
            crate::GitError::external("initialize checkpoint object database", error)
        })?;
        // Another process may have published its complete database first.
        if let Err(error) = fs::rename(temporary.path(), &root)
            && !root.is_dir()
        {
            return Err(error.into());
        }
    }
    Ok(root)
}

fn private_repository(root: &Path, format: gix::hash::Kind) -> Result<gix::Repository> {
    let repository = gix::open_opts(root, gix::open::Options::isolated().open_path_as_is(true))?;
    ensure!(
        repository.is_bare() && repository.object_hash() == format,
        "unexpected checkpoint object database"
    );
    Ok(repository)
}

fn status_reference(id: gix::ObjectId) -> String {
    format!("refs/forge/status/{id}")
}

fn verify_status_reference(repository: &gix::Repository, id: gix::ObjectId) -> Result<()> {
    let name = status_reference(id);
    let reference = repository.find_reference(name.as_str())?;
    ensure!(
        reference.name().as_bstr() == name.as_bytes()
            && reference
                .try_id()
                .is_some_and(|target| target.detach() == id),
        "invalid Status snapshot reference {id}"
    );
    Ok(())
}
