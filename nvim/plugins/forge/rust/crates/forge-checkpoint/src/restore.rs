use super::manifest::{CheckpointFile, CheckpointRecord, Content, ResolvedFile};
use crate::error::{Context, Result, ensure};
use crate::objects::ObjectStore;
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeSet, HashMap},
    fs,
    io::Write,
    path::{Component, Path, PathBuf},
    sync::{LazyLock, Mutex},
};

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RestorePath {
    pub path: String,
    pub before: Option<CheckpointFile>,
    pub after: Option<CheckpointFile>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RestorePreview {
    pub id: String,
    pub session_id: String,
    pub workspace: String,
    pub head: String,
    pub path: Vec<RestorePath>,
    pub warning: Vec<String>,
    pub exchange_ids: Vec<String>,
    pub recovery_of: Option<String>,
    /// Git common directory identity pinned for a repository-authorized restore.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    repository_id: Option<String>,
}

impl RestorePreview {
    /// Prepare a restore when both snapshots were captured in the destination worktree.
    pub fn prepare(
        objects: &ObjectStore,
        root: &Path,
        expected: &CheckpointRecord,
        target: &CheckpointRecord,
    ) -> Result<Self> {
        ensure!(
            crate::same_workspace(&expected.workspace, &target.workspace),
            "restore crossed a worktree boundary"
        );
        ensure!(
            fs::canonicalize(root)? == fs::canonicalize(&target.workspace)?,
            "checkpoint belongs to another worktree"
        );
        Self::prepare_files(objects, root, expected, target, None)
    }

    /// Prepare a restore after the caller validates the affected exchanges' repository origins.
    ///
    /// `repository_id` is the recorded Git common directory encoded as hex. The destination must
    /// still belong to that repository. Both checkpoints retain their original capture paths.
    pub fn prepare_in_repository(
        objects: &ObjectStore,
        root: &Path,
        expected: &CheckpointRecord,
        target: &CheckpointRecord,
        repository_id: String,
    ) -> Result<Self> {
        Self::prepare_files(objects, root, expected, target, Some(repository_id))
    }

    pub(crate) fn require_destination_repository(&self) -> Result<()> {
        if let Some(repository_id) = &self.repository_id {
            require_repository(Path::new(&self.workspace), repository_id)?;
        }
        Ok(())
    }

    fn prepare_files(
        objects: &ObjectStore,
        root: &Path,
        expected: &CheckpointRecord,
        target: &CheckpointRecord,
        repository_id: Option<String>,
    ) -> Result<Self> {
        ensure!(
            expected.session_id == target.session_id,
            "restore crossed a session boundary"
        );
        let root = dunce::canonicalize(root)?;
        if let Some(repository_id) = &repository_id {
            require_repository(&root, repository_id)?;
        }
        let workspace = root.to_str().context("restore workspace is not UTF-8")?;
        let (before, after) = expected.resolve_pair(target)?;
        let mut path = Vec::new();
        let mut warning = Vec::new();
        if !crate::same_workspace(&expected.workspace, workspace)
            || !crate::same_workspace(&target.workspace, workspace)
        {
            warning.push(format!(
                "Restore will write to {workspace}, using snapshots from another worktree."
            ));
        }
        let head = current_head(&root)?;
        if head != expected.head || head != target.head {
            warning.push(
                "Git HEAD changed. Restore will use the checkpoint's exact file contents.".into(),
            );
        }
        let paths = before
            .keys()
            .chain(after.keys())
            .cloned()
            .collect::<BTreeSet<_>>();
        for relative in paths {
            #[cfg(windows)]
            if !after.contains_key(&relative)
                && after
                    .keys()
                    .any(|path| path.eq_ignore_ascii_case(&relative))
            {
                continue;
            }
            let old = before.get(&relative);
            #[cfg(windows)]
            let old = old.or_else(|| {
                before
                    .iter()
                    .find(|(path, _)| path.eq_ignore_ascii_case(&relative))
                    .map(|(_, file)| file)
            });
            let new = after.get(&relative);
            if old == new && before.contains_key(&relative) {
                continue;
            }
            let old = prepare_content(objects, expected.git_root(), &relative, old)?;
            let new = prepare_content(objects, target.git_root(), &relative, new)?;
            if old == new && !cfg!(windows) {
                continue;
            }
            let actual = read_actual(objects, &root, &relative)?;
            if actual.as_ref().map(CheckpointFile::identity)
                != old.as_ref().map(CheckpointFile::identity)
            {
                warning.push(format!("Later changes will be overwritten: {relative}"));
            }
            if actual == new {
                continue;
            }
            path.push(RestorePath {
                path: relative,
                before: actual,
                after: new,
            });
        }
        for relative in expected.excluded.union(&target.excluded) {
            warning.push(format!("Excluded from restore: {relative}"));
        }
        order_paths(&mut path);
        Ok(Self {
            id: uuid::Uuid::new_v4().to_string(),
            session_id: target.session_id.clone(),
            workspace: workspace.to_owned(),
            head,
            path,
            warning,
            exchange_ids: Vec::new(),
            recovery_of: None,
            repository_id,
        })
    }

    pub(crate) fn retained_bytes(&self) -> Result<usize> {
        let mut bytes = std::mem::size_of::<Self>();
        for path in &self.path {
            bytes = bytes
                .checked_add(std::mem::size_of::<RestorePath>() + path.path.capacity())
                .context("restore input size overflow")?;
            for file in [path.before.as_ref(), path.after.as_ref()]
                .into_iter()
                .flatten()
            {
                bytes = bytes
                    .checked_add(file.path.capacity() + file.object_id.capacity())
                    .context("restore input size overflow")?;
            }
        }
        Ok(bytes)
    }

    pub fn save(&self, objects: &ObjectStore) -> Result<()> {
        let root = objects
            .recovery_root()
            .join(crate::digest(self.session_id.as_bytes()));
        fs::create_dir_all(&root)?;
        let mut output = tempfile::NamedTempFile::new_in(&root)?;
        serde_json::to_writer(&mut output, self)?;
        output.as_file().sync_all()?;
        output
            .persist(root.join(format!(
                "preview-{}.json",
                crate::digest(self.id.as_bytes())
            )))
            .map_err(|error| error.error)?;
        Ok(())
    }

    pub fn load(objects: &ObjectStore, session: &str, id: &str) -> Result<Self> {
        let root = objects
            .recovery_root()
            .join(crate::digest(session.as_bytes()));
        let file =
            fs::File::open(root.join(format!("preview-{}.json", crate::digest(id.as_bytes()))))?;
        let preview: Self = serde_json::from_reader(file)?;
        ensure!(
            preview.id == id && preview.session_id == session,
            "restore preview belongs to another session"
        );
        Ok(preview)
    }

    pub(crate) fn revalidate(&self, objects: &ObjectStore) -> Result<()> {
        let root = Path::new(&self.workspace);
        ensure!(
            current_head(root)? == self.head,
            "restore preview is stale: Git HEAD changed"
        );
        for path in &self.path {
            ensure!(
                same_file(
                    read_actual(objects, root, &path.path)?.as_ref(),
                    path.before.as_ref()
                ),
                "restore preview is stale: {} changed",
                path.path
            );
        }
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub enum RestoreState {
    Applying,
    FilesComplete,
    Complete,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct RestoreJournal {
    pub preview: RestorePreview,
    pub applied: usize,
    pub state: RestoreState,
}

/// Count the claims on each journal whose restore is still running in this process.
///
/// A restore writes its journal before the first file changes and marks it complete only after
/// the conversation rewind commits, so an incomplete journal alone cannot tell a running restore
/// from one that stopped part-way. A session's owner lives in one process, so a claim held in this
/// process is the evidence that its restore is still running.
static RUNNING_RESTORE_CLAIMS: LazyLock<Mutex<HashMap<PathBuf, usize>>> =
    LazyLock::new(Default::default);

/// Mark one session's restore journal as owned by a restore that is still running.
///
/// The restore holds the claim from before its first file write until its outcome commits or
/// fails; dropping it leaves an incomplete journal to read as interrupted.
pub struct RunningRestoreClaim {
    journal: PathBuf,
}

impl RunningRestoreClaim {
    pub fn hold(objects: &ObjectStore, session: &str) -> Self {
        let journal = journal_path(objects, session);
        *RUNNING_RESTORE_CLAIMS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .entry(journal.clone())
            .or_default() += 1;
        Self { journal }
    }

    fn is_held(objects: &ObjectStore, session: &str) -> bool {
        RUNNING_RESTORE_CLAIMS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .contains_key(&journal_path(objects, session))
    }
}

impl Drop for RunningRestoreClaim {
    fn drop(&mut self) {
        let mut claims = RUNNING_RESTORE_CLAIMS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(count) = claims.get_mut(&self.journal) {
            *count -= 1;
            if *count == 0 {
                claims.remove(&self.journal);
            }
        }
    }
}

/// Locate one session's restore journal under the recovery root.
fn journal_path(objects: &ObjectStore, session: &str) -> PathBuf {
    objects
        .recovery_root()
        .join(crate::digest(session.as_bytes()))
        .join("journal.json")
}

#[derive(Deserialize, Eq, PartialEq, Serialize)]
pub struct RestoreProgress {
    pub preview_id: String,
    pub session_id: String,
    pub applied: usize,
    pub files: usize,
    pub state: RestoreState,
}

/// Describe the progress of a retained restore without exposing its filesystem journal.
#[derive(Debug, Serialize, Deserialize)]
pub struct RestoreStatus {
    /// A stopped restore needs recovery.
    pub pending: bool,
    /// A live restore still holds its running claim.
    pub applying: bool,
    /// Number of files already restored.
    pub applied: usize,
    /// Number of files in the complete restore.
    pub files: usize,
}

impl RestoreJournal {
    pub(crate) fn begin(objects: &ObjectStore, preview: RestorePreview) -> Result<Self> {
        preview.revalidate(objects)?;
        preview.save(objects)?;
        let journal = Self {
            preview,
            applied: 0,
            state: RestoreState::Applying,
        };
        journal.save(objects)?;
        Ok(journal)
    }

    pub fn save(&self, objects: &ObjectStore) -> Result<()> {
        let journal = journal_path(objects, &self.preview.session_id);
        let directory = journal
            .parent()
            .context("restore journal has no directory")?;
        fs::create_dir_all(directory)?;
        let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
        serde_json::to_writer(
            &mut temporary,
            &RestoreProgress {
                preview_id: self.preview.id.clone(),
                session_id: self.preview.session_id.clone(),
                applied: self.applied,
                files: self.preview.path.len(),
                state: self.state,
            },
        )?;
        temporary.flush()?;
        temporary.as_file().sync_all()?;
        temporary.persist(&journal).map_err(|error| error.error)?;
        Ok(())
    }

    pub fn progress(objects: &ObjectStore, session: &str) -> Result<Option<RestoreProgress>> {
        match fs::File::open(journal_path(objects, session)) {
            Ok(file) => {
                let progress: RestoreProgress = serde_json::from_reader(file)?;
                ensure!(
                    progress.session_id == session,
                    "restore progress belongs to another session"
                );
                Ok(Some(progress))
            }
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
            Err(error) => Err(error.into()),
        }
    }

    /// Read the progress of a restore that stopped part-way, or none when the retained journal is
    /// complete or belongs to a restore still running in this process.
    pub fn interrupted(objects: &ObjectStore, session: &str) -> Result<Option<RestoreProgress>> {
        Ok(Self::progress(objects, session)?.filter(|progress| {
            progress.state != RestoreState::Complete
                && !RunningRestoreClaim::is_held(objects, session)
        }))
    }

    /// Observe a retained restore without taking an execution permit or broker ownership.
    pub fn status(objects: &ObjectStore, session: &str) -> Result<Option<RestoreStatus>> {
        let running = RunningRestoreClaim::is_held(objects, session);
        Ok(Self::progress(objects, session)?.map(|progress| {
            let incomplete = progress.state != RestoreState::Complete;
            RestoreStatus {
                pending: incomplete && !running,
                applying: incomplete && running,
                applied: progress.applied,
                files: progress.files,
            }
        }))
    }

    pub fn load(objects: &ObjectStore, session: &str) -> Result<Option<Self>> {
        Self::progress(objects, session)?
            .map(|progress| {
                let preview = RestorePreview::load(objects, session, &progress.preview_id)?;
                ensure!(
                    preview.path.len() == progress.files && progress.applied <= progress.files,
                    "restore progress is corrupt"
                );
                Ok(Self {
                    preview,
                    applied: progress.applied,
                    state: progress.state,
                })
            })
            .transpose()
    }

    pub(crate) fn apply(
        &mut self,
        objects: &ObjectStore,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        let root = Path::new(&self.preview.workspace);
        let managed: std::collections::HashSet<PathBuf> = self
            .preview
            .path
            .iter()
            .map(|change| checked_path(root, &change.path))
            .collect::<Result<_>>()?;
        for position in 0..self.preview.path.len() {
            check()?;
            let change = &self.preview.path[position];
            let actual = read_actual(objects, root, &change.path)?;
            if change.after.is_none() && actual.as_ref().is_some_and(|file| file.mode == 0o040000) {
                self.applied = position + 1;
                self.save(objects)?;
                continue;
            }
            if !same_file(actual.as_ref(), change.after.as_ref()) {
                ensure!(
                    same_file(actual.as_ref(), change.before.as_ref()),
                    "restore interrupted by a concurrent edit: {}",
                    change.path
                );
                write_file(objects, root, &change.path, change.after.as_ref())?;
                if change.after.is_none() {
                    remove_emptied_parents(root, &checked_path(root, &change.path)?, &managed)?;
                }
            }
            self.applied = position + 1;
            self.save(objects)?;
        }
        self.state = RestoreState::FilesComplete;
        self.save(objects)
    }

    /// Build a recovery preview from the journal's paths and their current worktree state.
    pub fn reverse(self, objects: &ObjectStore) -> Result<RestorePreview> {
        let mut preview = self.preview;
        preview.require_destination_repository()?;
        let root = Path::new(&preview.workspace);
        preview.recovery_of = Some(std::mem::replace(
            &mut preview.id,
            uuid::Uuid::new_v4().to_string(),
        ));
        preview.head = current_head(root)?;
        preview.warning.clear();
        preview.exchange_ids.clear();
        for change in &mut preview.path {
            let current = read_actual(objects, root, &change.path)?;
            if current != change.after && current != change.before {
                preview.warning.push(format!(
                    "Later changes will be overwritten: {}",
                    change.path
                ));
            }
            change.after = change.before.take();
            change.before = current;
            if let Some(file) = &change.after {
                change.path = file.path.clone();
            }
        }
        order_paths(&mut preview.path);
        Ok(preview)
    }
}

fn require_repository(root: &Path, repository_id: &str) -> Result<()> {
    let identity = forge_git::discover_identity(root)?.context("restore repository is missing")?;
    ensure!(
        hex::encode(identity.common_directory.to_string_lossy().as_bytes()) == repository_id,
        "restore destination belongs to another repository"
    );
    Ok(())
}

fn prepare_content(
    objects: &ObjectStore,
    root: &Path,
    path: &str,
    file: Option<&ResolvedFile>,
) -> Result<Option<CheckpointFile>> {
    let Some(file) = file else { return Ok(None) };
    ensure!(
        file.mode != 0o160000,
        "submodule restore is unavailable: {path}"
    );
    let object_id = match &file.source {
        Content::Stored(identity) => {
            objects.verify(identity)?;
            identity.clone()
        }
        Content::Git(source) => objects.put_git(root, source)?,
    };
    Ok(Some(CheckpointFile {
        path: path.into(),
        object_id,
        mode: file.mode,
        directory_link: file.directory_link,
    }))
}

pub(super) fn file_mode(metadata: &fs::Metadata) -> u32 {
    if metadata.is_symlink() {
        return 0o120000;
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        if metadata.permissions().mode() & 0o111 != 0 {
            return 0o100755;
        }
    }
    0o100644
}

pub(super) fn checked_path(root: &Path, path: &str) -> Result<PathBuf> {
    let native = forge_git::checkpoint::native_path(path)?;
    let relative = Path::new(&native);
    ensure!(
        !relative.as_os_str().is_empty()
            && relative
                .components()
                .all(|part| matches!(part, Component::Normal(_)))
            && !relative.components().any(|part| part
                .as_os_str()
                .to_string_lossy()
                .eq_ignore_ascii_case(".git")),
        "invalid checkpoint path: {path}"
    );
    let mut current = root.to_owned();
    let parts = relative.components().collect::<Vec<_>>();
    for (position, part) in parts.iter().enumerate() {
        current.push(part.as_os_str());
        if position + 1 != parts.len() {
            match fs::symlink_metadata(&current) {
                Ok(metadata) => ensure!(
                    !metadata.is_symlink(),
                    "unsafe checkpoint ancestor: {}",
                    current.display()
                ),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(error.into()),
            }
        }
    }
    Ok(current)
}

fn read_actual(
    objects: &ObjectStore,
    root: &Path,
    relative: &str,
) -> Result<Option<CheckpointFile>> {
    let path = checked_path(root, relative)?;
    ensure!(
        !forge_git::checkpoint::lfs_paths(
            root,
            &std::collections::BTreeSet::from([relative.to_owned()])
        )?
        .contains(relative),
        "restore path is now excluded by Git LFS: {relative}"
    );
    let metadata = match fs::symlink_metadata(&path) {
        Ok(metadata) => metadata,
        Err(error)
            if matches!(
                error.kind(),
                std::io::ErrorKind::NotFound | std::io::ErrorKind::NotADirectory
            ) =>
        {
            return Ok(None);
        }
        Err(error) => return Err(error.into()),
    };
    if metadata.is_dir() {
        return Ok(Some(CheckpointFile {
            path: relative.into(),
            object_id: String::new(),
            mode: 0o040000,
            directory_link: false,
        }));
    }
    ensure!(
        metadata.is_file() || metadata.is_symlink(),
        "restore destination is not a file: {relative}"
    );
    let object_id = if metadata.is_symlink() {
        objects.put(fs::read_link(&path)?.as_os_str().as_encoded_bytes())?
    } else {
        objects.put_file(&path)?
    };
    #[allow(unused_mut)]
    let mut actual_path = relative.to_owned();
    #[cfg(windows)]
    {
        if !metadata.is_symlink() {
            let actual = fs::canonicalize(&path)?;
            let canonical_root = fs::canonicalize(root)?;
            actual_path = actual
                .strip_prefix(canonical_root)?
                .to_string_lossy()
                .replace('\\', "/");
        }
    }
    Ok(Some(CheckpointFile {
        path: actual_path,
        object_id,
        mode: file_mode(&metadata),
        directory_link: super::file_kind::is_directory_link(&metadata),
    }))
}

/// Remove the directories between `root` and a deleted file that the deletion left empty.
///
/// Checkpoints record files, not directories, so a directory created only to hold a restored-away
/// file is not part of the target state. Like Git checkout, the walk stops at the first ancestor
/// that still holds an entry, and it never removes `root` or a path this restore itself manages,
/// such as a directory that another change turns back into a file.
fn remove_emptied_parents(
    root: &Path,
    removed: &Path,
    managed: &std::collections::HashSet<PathBuf>,
) -> Result<()> {
    let mut directory = removed.parent();
    while let Some(current) = directory {
        if current == root || !current.starts_with(root) || managed.contains(current) {
            break;
        }
        match fs::remove_dir(current) {
            Ok(()) => directory = current.parent(),
            Err(error)
                if matches!(
                    error.kind(),
                    std::io::ErrorKind::DirectoryNotEmpty | std::io::ErrorKind::NotFound
                ) =>
            {
                break;
            }
            Err(error) => return Err(error.into()),
        }
    }
    Ok(())
}

fn write_file(
    objects: &ObjectStore,
    root: &Path,
    relative: &str,
    file: Option<&CheckpointFile>,
) -> Result<()> {
    let path = checked_path(root, relative)?;
    #[cfg(windows)]
    if fs::symlink_metadata(&path)
        .is_ok_and(|metadata| super::file_kind::is_directory_link(&metadata))
    {
        // Windows must unlink a directory link before replacing it with a file.
        if let Some(file) = file.filter(|file| file.mode != 0o040000) {
            objects.verify(&file.object_id)?;
        }
        fs::remove_dir(&path)?;
    }
    if let Some(file) = file {
        if file.mode == 0o040000 {
            if path.is_file() {
                fs::remove_file(&path)?;
            }
            fs::create_dir_all(&path)?;
            return Ok(());
        }
        if fs::symlink_metadata(&path).is_ok_and(|metadata| metadata.is_dir()) {
            fs::remove_dir(&path)?;
        }
        if file.mode == 0o120000 {
            let bytes = objects.get(&file.object_id)?;
            #[cfg(windows)]
            let target = Path::new(std::str::from_utf8(&bytes)?);
            #[cfg(unix)]
            let target = {
                use std::os::unix::ffi::OsStrExt;
                Path::new(std::ffi::OsStr::from_bytes(&bytes))
            };
            if fs::symlink_metadata(&path).is_ok() {
                fs::remove_file(&path)?;
            }
            fs::create_dir_all(path.parent().context("missing destination parent")?)?;
            #[cfg(unix)]
            std::os::unix::fs::symlink(target, &path)?;
            #[cfg(windows)]
            if file.directory_link {
                std::os::windows::fs::symlink_dir(target, &path)?;
            } else {
                std::os::windows::fs::symlink_file(target, &path)?;
            }
        } else {
            objects.restore_file(&file.object_id, &path)?;
            #[cfg(unix)]
            {
                use std::os::unix::fs::PermissionsExt;
                fs::set_permissions(&path, fs::Permissions::from_mode(file.mode & 0o777))?;
            }
        }
    } else if fs::symlink_metadata(&path).is_ok() {
        fs::remove_file(&path)?;
    }
    Ok(())
}

fn current_head(root: &Path) -> Result<String> {
    Ok(forge_git::checkpoint::head(root)?.unwrap_or_else(|| "UNBORN".into()))
}

fn same_file(left: Option<&CheckpointFile>, right: Option<&CheckpointFile>) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => {
            left.path == right.path
                && left.object_id == right.object_id
                && left.directory_link == right.directory_link
                && (left.mode == right.mode
                    || cfg!(windows) && left.mode & 0o170000 == right.mode & 0o170000)
        }
        (None, None) => true,
        _ => false,
    }
}

fn order_paths(paths: &mut [RestorePath]) {
    paths.sort_by(
        |left, right| match (left.after.is_none(), right.after.is_none()) {
            (true, false) => std::cmp::Ordering::Less,
            (false, true) => std::cmp::Ordering::Greater,
            (true, true) => right
                .path
                .len()
                .cmp(&left.path.len())
                .then_with(|| left.path.cmp(&right.path)),
            _ => left
                .path
                .len()
                .cmp(&right.path.len())
                .then_with(|| left.path.cmp(&right.path)),
        },
    );
}
