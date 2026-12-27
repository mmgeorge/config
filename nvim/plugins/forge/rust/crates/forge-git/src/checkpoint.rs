use std::{
    collections::{BTreeMap, BTreeSet},
    io::{Read, Seek, Write},
    path::Path,
};

use crate::error::{Result, ensure};
use crate::identity::repository_identity;
use gix::bstr::ByteSlice;
use serde::{Deserialize, Serialize};

mod retention;
pub use retention::put_status_blob;
pub use retention::read_status_blob;
pub use retention::retain;

#[derive(Clone, Debug, Default, Deserialize, Eq, Hash, PartialEq, Serialize)]
/// Captures checkout conversion without retaining mutable repository configuration.
pub struct CheckoutRule {
    /// Expands LF to CRLF for text content.
    pub(crate) crlf: bool,
    /// Leaves binary content unchanged when text detection is automatic.
    pub(crate) automatic: bool,
    /// Explains a conversion that cannot be reproduced without an external dependency.
    pub unsupported: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
/// Identifies existing committed content and its working-tree representation.
pub struct BaseFile {
    /// Git object identity, including the repository's hash format.
    pub object_id: String,
    /// Git file mode.
    pub mode: u32,
    /// Conversion sampled at capture time.
    pub checkout: CheckoutRule,
}

/// Supplies changed paths from Git status and baseline metadata without scanning clean files.
#[derive(Debug, Eq, PartialEq)]
pub struct CheckpointSources {
    /// Existing commit, or no commit in an unborn repository.
    pub head: Option<String>,
    /// Existing tree, or no tree in an unborn repository.
    pub tree: Option<String>,
    /// Existing committed files. Trees are read, file blobs are not.
    pub base: BTreeMap<String, BaseFile>,
    /// Changed paths and non-LFS conversions requiring raw capture.
    pub capture_paths: BTreeSet<String>,
    /// Stage-zero blobs for staged-only regular files without non-EOL checkout conversions.
    pub staged: BTreeMap<String, StagedSource>,
    /// Paths excluded because Git LFS supplies their content.
    pub excluded: BTreeSet<String>,
    /// Baseline spellings replaced by case-only renames on Windows.
    pub missing: BTreeSet<String>,
}

/// A stage-zero blob paired with the working-file metadata captured after reading Git status.
#[derive(Debug, Eq, PartialEq)]
pub struct StagedSource {
    object: gix::ObjectId,
    stamp: crate::snapshot::MetadataStamp,
}

impl StagedSource {
    /// Use the canonical index bytes if the regular file still matches its metadata stamp.
    pub fn unchanged_blob(
        &self,
        metadata: &std::fs::Metadata,
        mode: u32,
    ) -> Result<Option<BaseFile>> {
        Ok(
            (metadata.is_file() && crate::snapshot::metadata_stamp(metadata)? == self.stamp).then(
                || BaseFile {
                    object_id: self.object.to_string(),
                    checkout: CheckoutRule::default(),
                    mode,
                },
            ),
        )
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
/// Identifies a worktree using native Git status and metadata for its changed paths.
pub struct CheckpointSignature {
    status: Vec<u8>,
    index: Option<(u64, std::time::SystemTime)>,
    path_stamps: Vec<crate::snapshot::WorktreeStamp>,
    paths: Vec<crate::snapshot::PathRecord>,
    listed: Vec<crate::RepositoryPath>,
    attributes: Vec<crate::snapshot::WorktreeStamp>,
    config: Vec<u8>,
    checkout: CheckoutAttributes,
    checkout_size: BTreeMap<String, u32>,
}

type CheckoutAttributes = BTreeMap<String, [gix::attrs::State; 6]>;

/// Checks checkpoint reuse without enumerating committed trees or creating checkpoint objects.
///
/// Runs a bounded, read-only Git status under the caller's repository admission. HEAD,
/// index identity, untracked paths, and metadata of already-dirty files all participate.
pub fn signature(
    root: &Path,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<CheckpointSignature> {
    let repository = gix::open(root)?;
    let index = match std::fs::metadata(repository.index_path()) {
        Ok(metadata) => Some((metadata.len(), metadata.modified()?)),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
        Err(error) => return Err(error.into()),
    };
    let temporary = tempfile::tempdir()?;
    let temporary_index = temporary.path().join("index");
    if index.is_some() {
        std::fs::copy(repository.index_path(), &temporary_index)?;
    }
    let mut status = std::process::Command::new("git");
    // A background monitor would outlive this read and prevent process collection.
    status.args(["-c", "core.fsmonitor=false"]);
    #[cfg(windows)]
    status.args(["-c", "core.ignoreCase=false"]);
    status
        .current_dir(root)
        .env("GIT_INDEX_FILE", &temporary_index)
        .args([
            "-c",
            "core.splitIndex=false",
            "-c",
            "filter.lfs.process=",
            "-c",
            "filter.lfs.clean=",
            "-c",
            "filter.lfs.required=false",
            "status",
            "--porcelain=v2",
            "-z",
            "--branch",
            "--untracked-files=all",
            "--ignore-submodules=none",
            "--no-renames",
            "--",
            ".",
            ":(exclude,attr:filter=lfs)",
        ]);
    let mut names = std::process::Command::new("git");
    names.args(["-c", "core.fsmonitor=false"]);
    #[cfg(windows)]
    names.args(["-c", "core.ignoreCase=false"]);
    names.current_dir(root).args([
        "ls-files",
        "--cached",
        "--others",
        "--exclude-standard",
        "-z",
    ]);
    let (output, names) = crate::command::read_command_pair(
        status,
        names,
        crate::command::CommandLimits {
            stderr_bytes: 64 * 1024,
            timeout: std::time::Duration::from_secs(20),
        },
        &mut *check,
    )?;
    ensure!(
        output.status.success(),
        "checkpoint status failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    ensure!(
        names.status.success(),
        "checkpoint path inventory failed: {}",
        String::from_utf8_lossy(&names.stderr)
    );
    let paths = crate::snapshot::parse_porcelain_v2(&output.stdout, repository.object_hash())?;
    let listed = names
        .stdout
        .split(|byte| *byte == 0)
        .filter(|name| !name.is_empty())
        .map(crate::snapshot::directory_entry_path)
        .collect::<Result<Vec<_>>>()?;
    let path_stamps = crate::snapshot::read_path_stamps(root, paths.iter(), check)?
        .into_iter()
        .map(|stamp| stamp.worktree)
        .collect();
    let mut attributes = Vec::new();
    for name in listed
        .iter()
        .filter(|name| name.raw() == b".gitattributes" || name.raw().ends_with(b"/.gitattributes"))
    {
        attributes.push(crate::snapshot::read_worktree_stamp(root, name)?);
    }
    let mut config = Vec::new();
    repository.config_snapshot().write_to(&mut config)?;
    let (checkout, info) = checkout_attributes(
        &repository,
        &repository_identity(&repository)?,
        &listed.iter().map(|path| path_key(path.raw())).collect(),
        check,
    )?;
    if let Some(info) = info {
        config.extend(info);
    }
    let refreshed = gix::index::File::at_or_default(
        &temporary_index,
        repository.object_hash(),
        false,
        Default::default(),
    )?;
    let checkout_size = refreshed
        .entries()
        .iter()
        .map(|entry| (path_key(entry.path(&refreshed)), entry.stat.size))
        .collect();
    Ok(CheckpointSignature {
        status: output.stdout,
        index,
        path_stamps,
        paths,
        listed,
        attributes,
        config,
        checkout,
        checkout_size,
    })
}

/// Reads existing trees and eligible paths without writing any Git object, ref, or index.
pub fn sources(
    root: &Path,
    signature: &CheckpointSignature,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<CheckpointSources> {
    let repository = gix::open(root)?;
    let head = repository.head()?.id().map(|id| id.to_string());
    let tree = repository.head_tree_id_or_empty()?;
    let tree_id = head.as_ref().map(|_| tree.to_string());
    let mut base = match &tree_id {
        Some(_) => read_tree(&repository, tree.detach())?,
        None => BTreeMap::new(),
    };
    let mut capture_paths = signature
        .paths
        .iter()
        .map(|entry| path_key(entry.path.raw()))
        .collect::<BTreeSet<_>>();
    let mut staged = signature
        .paths
        .iter()
        .zip(&signature.path_stamps)
        .filter_map(|(entry, path_stamps)| {
            use crate::snapshot::{ChangeKind, PathState, WorktreeStamp};
            let (PathState::Tracked { index, .. }, WorktreeStamp::File(stamp)) =
                (&entry.state, path_stamps)
            else {
                return None;
            };
            (entry.staged != ChangeKind::Unchanged
                && entry.unstaged == ChangeKind::Unchanged
                && matches!(index.mode, 0o100644 | 0o100755))
            .then(|| {
                (
                    path_key(entry.path.raw()),
                    StagedSource {
                        object: index.object,
                        stamp: stamp.clone(),
                    },
                )
            })
        })
        .collect::<BTreeMap<_, _>>();
    let mut paths = base
        .keys()
        .chain(capture_paths.iter())
        .cloned()
        .collect::<BTreeSet<_>>();
    let listed = signature
        .listed
        .iter()
        .map(|path| path_key(path.raw()))
        .collect::<BTreeSet<_>>();
    let missing = paths.difference(&listed).cloned().collect::<BTreeSet<_>>();
    paths.extend(listed);
    let additional = if missing.is_empty() {
        BTreeMap::new()
    } else {
        checkout_attributes(&repository, &repository_identity(&repository)?, &missing, check)?.0
    };
    let empty = std::array::from_fn(|_| gix::attrs::State::Unspecified);
    let mut excluded = BTreeSet::new();
    let mut missing = BTreeSet::new();
    for (entry, stamp) in signature.paths.iter().zip(&signature.path_stamps) {
        if matches!(stamp, crate::snapshot::WorktreeStamp::Missing) {
            let key = path_key(entry.path.raw());
            capture_paths.remove(&key);
            if base.contains_key(&key) {
                missing.insert(key);
            }
        }
    }
    let auto_crlf = repository
        .config_snapshot()
        .string("core.autocrlf")
        .is_some_and(|value| {
            value.eq_ignore_ascii_case(b"true") || value.eq_ignore_ascii_case(b"input")
        });
    for path in &paths {
        check()?;
        let state = signature
            .checkout
            .get(path)
            .or_else(|| additional.get(path))
            .unwrap_or(&empty);
        let Some(mut rule) = checkout_rule(&repository, state) else {
            missing.remove(path);
            excluded.insert(path.clone());
            capture_paths.remove(path);
            base.remove(path);
            staged.remove(path);
            continue;
        };
        if rule.unsupported.is_some() {
            staged.remove(path);
        }
        if let Some(file) = base.get_mut(path) {
            if rule.unsupported.is_some() || (cfg!(windows) && file.mode == 0o120000) {
                capture_paths.insert(path.clone());
            } else if !capture_paths.contains(path)
                && file.mode != 0o120000
                && file.mode != 0o160000
                && (auto_crlf
                    || [0, 3, 4].into_iter().any(|index| {
                        !matches!(
                            state[index],
                            gix::attrs::State::Unspecified | gix::attrs::State::Unset
                        )
                    }))
                && let Some(size) = signature.checkout_size.get(path)
            {
                let physical_size = u64::from(*size);
                let blob_size = repository
                    .find_header(gix::ObjectId::from_hex(file.object_id.as_bytes())?)?
                    .size();
                if physical_size >= blob_size && physical_size <= blob_size.saturating_mul(2) {
                    rule.crlf = physical_size > blob_size;
                    rule.automatic = false;
                } else {
                    capture_paths.insert(path.clone());
                }
            }
            file.checkout = rule;
        }
    }
    #[cfg(windows)]
    {
        let spelling = base
            .keys()
            .map(|path| (path.to_lowercase(), path))
            .collect::<BTreeMap<_, _>>();
        for path in &capture_paths {
            if let Some(original) = spelling.get(&path.to_lowercase())
                && *original != path
            {
                missing.insert((*original).clone());
            }
        }
    }
    for path in &missing {
        capture_paths.remove(path);
    }
    Ok(CheckpointSources {
        staged,
        head,
        tree: tree_id,
        base,
        capture_paths,
        excluded,
        missing,
    })
}

/// Resolve LFS exclusions from attributes without opening asset contents or invoking filters.
pub fn lfs_paths(root: &Path, paths: &BTreeSet<String>) -> Result<BTreeSet<String>> {
    let Some(identity) = crate::discover_identity(root)? else {
        return Ok(BTreeSet::new());
    };
    let (attributes, _) = checkout_attributes(&gix::open(root)?, &identity, paths, &mut || Ok(()))?;
    Ok(attributes
        .into_iter()
        .filter_map(|(path, state)| {
            matches!(&state[2], gix::attrs::State::Value(value)
            if value.as_ref().as_bstr() == b"lfs".as_bstr())
            .then_some(path)
        })
        .collect())
}

/// Resolve checkout rules and keep the exact info attributes that contributed to them.
fn checkout_attributes(
    repository: &gix::Repository,
    identity: &crate::RepositoryIdentity,
    paths: &BTreeSet<String>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<(CheckoutAttributes, Option<Vec<u8>>)> {
    let info = crate::content::conversion::read_info(identity, check)?;
    let (pipeline, _) = repository.filter_pipeline(None)?;
    let (_, mut attributes) = pipeline.into_parts();
    let mut result = BTreeMap::new();
    for path in paths {
        let state = crate::content::conversion::resolve_attribute_states(
            repository,
            identity,
            &crate::RepositoryPath::new(path_bytes(path)?)?,
            &mut attributes,
            info.as_deref(),
            check,
        )?;
        if state
            .iter()
            .any(|state| *state != gix::attrs::State::Unspecified)
        {
            result.insert(
                path.clone(),
                state
                    .try_into()
                    .map_err(crate::GitError::CheckpointAttributes)?,
            );
        }
    }
    Ok((result, info))
}

/// Reads a Git tree without consulting the current index or worktree.
pub fn tree_files(root: &Path, tree: Option<&str>) -> Result<BTreeMap<String, BaseFile>> {
    let Some(tree) = tree else {
        return Ok(BTreeMap::new());
    };
    read_tree(&gix::open(root)?, gix::ObjectId::from_hex(tree.as_bytes())?)
}

fn read_tree(repository: &gix::Repository, tree: gix::ObjectId) -> Result<BTreeMap<String, BaseFile>> {
    let tree = repository.find_tree(tree)?;
    let mut files = BTreeMap::new();
    for entry in tree.traverse().breadthfirst.files()? {
        if entry.mode.is_tree() {
            continue;
        }
        files.insert(
            path_key(entry.filepath.as_ref()),
            BaseFile {
                object_id: entry.oid.to_string(),
                mode: entry.mode.value() as u32,
                checkout: CheckoutRule::default(),
            },
        );
    }
    Ok(files)
}

/// Resolves an existing blob with the captured conversion, without invoking external filters.
pub fn read_blob(root: &Path, file: &BaseFile) -> Result<Vec<u8>> {
    ensure!(
        file.mode != 0o160000,
        "submodule checkpoint restoration is unavailable"
    );
    ensure!(
        file.checkout.unsupported.is_none(),
        "checkpoint conversion unavailable: {}",
        file.checkout.unsupported.as_deref().unwrap_or_default()
    );
    let repository = gix::open(root)?;
    let id = gix::ObjectId::from_hex(file.object_id.as_bytes())?;
    let mut blob = repository.find_blob(id)?;
    ensure!(
        gix::objs::compute_hash(id.kind(), gix::objs::Kind::Blob, &blob.data)? == id,
        "Git baseline object digest mismatch: {id}"
    );
    let mut converted = Vec::new();
    if file.checkout.crlf && file.mode != 0o120000 {
        use gix::filter::plumbing::eol::{self, AttributesDigest, Configuration};
        let digest = if file.checkout.automatic {
            AttributesDigest::TextAutoCrlf
        } else {
            AttributesDigest::TextCrlf
        };
        if eol::convert_to_worktree(&blob.data, digest, &mut converted, Configuration::default())? {
            return Ok(converted);
        }
    }
    Ok(std::mem::take(&mut blob.data))
}

/// Copies an immutable Git source with bounded memory, including large packed objects.
pub fn write_blob(root: &Path, file: &BaseFile, output: &mut impl Write) -> Result<()> {
    let repository = gix::open(root)?;
    let object = gix::ObjectId::from_hex(file.object_id.as_bytes())?;
    let size = repository.find_header(object)?.size();
    if size <= 8 * 1024 * 1024 {
        output.write_all(&read_blob(root, file)?)?;
        return Ok(());
    }
    ensure!(
        file.mode != 0o160000 && file.checkout.unsupported.is_none(),
        "checkpoint conversion unavailable"
    );
    let mut spool = tempfile::tempfile()?;
    let mut command = std::process::Command::new("git");
    command
        .current_dir(root)
        .args(["-c", "core.fsmonitor=false"])
        .args(["cat-file", "blob", &file.object_id]);
    let result = crate::command::file_command(
        &mut command,
        spool.try_clone()?,
        crate::command::CommandLimits {
            stderr_bytes: 64 * 1024,
            timeout: std::time::Duration::from_secs(30),
        },
        || Ok(()),
    )?;
    ensure!(
        result.status.success(),
        "read Git baseline failed: {}",
        String::from_utf8_lossy(&result.stderr)
    );
    ensure!(spool.metadata()?.len() == size, "Git baseline size changed");
    spool.rewind()?;
    let mut digest = gix::hash::hasher(object.kind());
    digest.update(format!("blob {size}\0").as_bytes());
    let mut stats = gix::filter::plumbing::eol::Stats::default();
    let mut previous = None;
    let mut buffer = [0; 64 * 1024];
    loop {
        let count = spool.read(&mut buffer)?;
        if count == 0 {
            break;
        }
        digest.update(&buffer[..count]);
        if !file.checkout.crlf {
            continue;
        }
        for byte in &buffer[..count] {
            if previous == Some(b'\r') {
                if *byte == b'\n' {
                    stats.crlf += 1;
                    previous = Some(*byte);
                    continue;
                }
                stats.lone_cr += 1;
            }
            match *byte {
                b'\r' => {}
                b'\n' => stats.lone_lf += 1,
                0 => {
                    stats.null += 1;
                    stats.non_printable += 1;
                }
                8 | 9 | 12 | 27 => stats.printable += 1,
                1..=31 | 127 => stats.non_printable += 1,
                _ => stats.printable += 1,
            }
            previous = Some(*byte);
        }
    }
    if previous == Some(b'\r') {
        stats.lone_cr += 1;
    }
    if previous == Some(0x1a) {
        stats.non_printable = stats.non_printable.saturating_sub(1);
    }
    ensure!(
        digest.try_finalize()? == object,
        "Git baseline object digest mismatch: {object}"
    );
    spool.rewind()?;
    use gix::filter::plumbing::eol::{AttributesDigest, Configuration};
    let digest = if file.checkout.automatic {
        AttributesDigest::TextAutoCrlf
    } else {
        AttributesDigest::TextCrlf
    };
    let convert =
        file.checkout.crlf && stats.will_convert_lf_to_crlf(digest, Configuration::default());
    previous = None;
    loop {
        let count = spool.read(&mut buffer)?;
        if count == 0 {
            break;
        }
        if !convert {
            output.write_all(&buffer[..count])?;
            continue;
        }
        let mut start = 0;
        for position in 0..count {
            let byte = buffer[position];
            if byte == b'\n' && previous != Some(b'\r') {
                output.write_all(&buffer[start..position])?;
                output.write_all(b"\r")?;
                start = position;
            }
            previous = Some(byte);
        }
        output.write_all(&buffer[start..count])?;
    }
    Ok(())
}

fn checkout_rule(
    repository: &gix::Repository,
    state: &[gix::attrs::State; 6],
) -> Option<CheckoutRule> {
    use gix::attrs::State;
    use gix::filter::plumbing::eol::{AttributesDigest as Digest, AutoCrlf, Configuration, Mode};
    if matches!(&state[2], State::Value(value) if value.as_ref().as_bstr() == b"lfs".as_bstr()) {
        return None;
    }
    let extract = |state: &State| match state {
        State::Set => Some(Digest::Text),
        State::Unset => Some(Digest::Binary),
        State::Value(value) if value.as_ref().as_bstr() == b"auto".as_bstr() => {
            Some(Digest::TextAuto)
        }
        State::Value(value) if value.as_ref().as_bstr() == b"input".as_bstr() => {
            Some(Digest::TextInput)
        }
        _ => None,
    };
    let config = repository.config_snapshot();
    let auto = config
        .string("core.autocrlf")
        .map(|value| value.to_ascii_lowercase())
        .unwrap_or_default();
    let auto_crlf = match auto.as_slice() {
        b"true" => AutoCrlf::Enabled,
        b"input" => AutoCrlf::Input,
        _ => AutoCrlf::Disabled,
    };
    let eol = config
        .string("core.eol")
        .and_then(|value| match value.as_bstr() {
            value if value == b"lf".as_bstr() => Some(Mode::Lf),
            value if value == b"crlf".as_bstr() => Some(Mode::CrLf),
            _ => None,
        });
    let configuration = Configuration { auto_crlf, eol };
    let mut digest = extract(&state[4]).or_else(|| extract(&state[0]));
    if digest != Some(Digest::Binary)
        && let State::Value(value) = &state[3]
    {
        digest = match value.as_ref().as_bstr() {
            value if value == b"crlf".as_bstr() => Some(if digest == Some(Digest::TextAuto) {
                Digest::TextAutoCrlf
            } else {
                Digest::TextCrlf
            }),
            value if value == b"lf".as_bstr() => Some(if digest == Some(Digest::TextAuto) {
                Digest::TextAutoInput
            } else {
                Digest::TextInput
            }),
            _ => digest,
        };
    }
    let digest = digest.unwrap_or_else(|| auto_crlf.into());
    let mut rule = CheckoutRule {
        crlf: digest.to_eol(configuration) == Some(Mode::CrLf),
        automatic: digest.is_auto_text(),
        unsupported: None,
    };
    if matches!(state[2], State::Value(_)) {
        rule.unsupported = Some("external content filter".into());
    }
    if matches!(state[5], State::Value(_)) {
        rule.unsupported = Some("working-tree encoding".into());
    }
    if matches!(state[1], State::Set) {
        rule.unsupported = Some("ident expansion".into());
    }
    if !rule.crlf {
        rule.automatic = false;
    }
    Some(rule)
}

/// Finds one baseline entry without traversing unrelated directories.
pub fn tree_file(root: &Path, tree: Option<&str>, path: &str) -> Result<Option<BaseFile>> {
    let Some(tree) = tree else { return Ok(None) };
    let repository = gix::open(root)?;
    let tree = repository.find_tree(gix::ObjectId::from_hex(tree.as_bytes())?)?;
    Ok(tree
        .lookup_entry_by_path(native_path(path)?)?
        .map(|entry| BaseFile {
            object_id: entry.object_id().to_string(),
            mode: entry.mode().value() as u32,
            checkout: CheckoutRule::default(),
        }))
}

/// Reads only the current commit identity, without scanning the working tree.
pub fn head(root: &Path) -> Result<Option<String>> {
    Ok(gix::open(root)?.head()?.id().map(|id| id.to_string()))
}

/// Encodes non-UTF-8 Git paths without losing identity or colliding with valid file names.
pub fn path_key(raw: &[u8]) -> String {
    match std::str::from_utf8(raw) {
        Ok(path) if !path.starts_with(":raw:") => path.to_owned(),
        _ => {
            let mut encoded = String::from(":raw:");
            for byte in raw {
                use std::fmt::Write;
                write!(&mut encoded, "{byte:02x}").unwrap();
            }
            encoded
        }
    }
}

/// Returns the exact bytes of a checkpoint path key.
pub(crate) fn path_bytes(key: &str) -> Result<Vec<u8>> {
    let Some(encoded) = key.strip_prefix(":raw:") else {
        return Ok(key.as_bytes().to_vec());
    };
    ensure!(encoded.len() % 2 == 0, "invalid encoded checkpoint path");
    encoded
        .as_bytes()
        .as_chunks::<2>()
        .0
        .iter()
        .map(|pair| Ok(u8::from_str_radix(std::str::from_utf8(pair)?, 16)?))
        .collect()
}

/// Resolves a persisted path key without a lossy Unicode conversion.
pub fn native_path(key: &str) -> Result<std::ffi::OsString> {
    crate::resolve_argument(&crate::RepositoryPath::new(path_bytes(key)?)?)
}
