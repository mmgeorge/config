use std::{
    fs,
    io::ErrorKind,
    path::{Path, PathBuf},
};

use gix::bstr::ByteSlice;
use serde::{Deserialize, Serialize};

use crate::{
    GitError, RepositoryIdentity, RepositoryPath,
    error::{Context, Result, ensure},
    identity::discover_repository,
    snapshot::{HeadState, read_head},
    store::RepositoryStore,
    validate_path,
    writer::{GitWriteAction, GitWriteService, TargetCompletion},
};

mod copy;

pub use copy::CopyPaths;

/// Choices captured for a Status worktree picker.
#[derive(Debug, Serialize)]
pub struct WorktreeList {
    /// Canonical parent of the shared .bare directory.
    pub root: PathBuf,
    /// Canonical checkout that owns the Status view.
    pub source: PathBuf,
    /// Local and remote branches, excluding symbolic aliases.
    pub bases: Vec<Base>,
    /// Registered checkouts with a live working directory and a born HEAD.
    pub checkouts: Vec<Checkout>,
}

/// Exact branch selection, including the object observed before prompting.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Base {
    /// Full name in refs/heads or refs/remotes.
    pub reference: String,
    /// Full object ID in the repository's hash format.
    pub commit: String,
}

/// Worktree identity to verify before setup or editor launch.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Checkout {
    /// Canonical checkout directory.
    pub path: PathBuf,
    /// Local name without refs/heads/, absent for a detached HEAD.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub branch: Option<String>,
    /// Full object ID of HEAD.
    pub commit: String,
}

/// Request to create a linked checkout from a picker selection.
#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Create {
    /// Workspace captured by Status before opening the picker.
    pub workspace: PathBuf,
    /// Shared parent from the picker.
    pub root: PathBuf,
    /// Source checkout from the picker.
    pub source: PathBuf,
    /// Selected branch and commit.
    pub base: Base,
    /// New local branch name, also the path relative to the shared parent.
    pub branch: String,
}

impl Create {
    /// Create a checkout under shared-ref admission and verify its registration.
    ///
    /// A failure after Git starts can leave a branch or checkout on disk.
    /// Inspect the destination before retrying.
    pub async fn run(self, store: &RepositoryStore, writer: &GitWriteService) -> Result<Checkout> {
        write(
            store,
            writer,
            &self.workspace,
            GitWriteAction::CreateWorktree(Box::new(self.clone())),
            || format!("create worktree {}", self.root.join(&self.branch).display()),
        )
        .await?;

        // Git can run checkout hooks. Reopen the result before authorizing any setup.
        let checkout = Checkout {
            path: self.root.join(&self.branch),
            branch: Some(self.branch),
            commit: self.base.commit,
        };
        let destination = checkout.path.clone();
        verify(store, self.workspace, self.root, self.source, checkout)
            .await
            .with_context(|| format!("created {} but verification failed", destination.display()))
    }

    /// Account for the input retained while waiting for the writer.
    pub(crate) fn retained_bytes(&self) -> usize {
        self.workspace.capacity()
            + self.root.capacity()
            + self.source.capacity()
            + self.base.reference.capacity()
            + self.base.commit.capacity()
            + self.branch.capacity()
    }

    /// Reopen the workspace under writer admission before Git can change a reference.
    pub(crate) fn validate(
        &self,
        admitted: &RepositoryIdentity,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        check()?;
        let layout = Layout::open(&self.workspace)?;
        layout.validate_source(&self.root, &self.source)?;
        ensure!(
            layout.identity == *admitted,
            "source Git registration changed"
        );

        // Reject stale or ambiguous names before passing only the pinned object to Git.
        ensure!(
            is_branch(self.base.reference.as_bytes()),
            "select a local or remote branch"
        );
        let reference = layout
            .repository
            .find_reference(self.base.reference.as_str())?;
        let commit = reference
            .try_id()
            .context("base branch became a symbolic reference")?;
        ensure!(
            reference.name().as_bstr() == self.base.reference.as_bytes()
                && commit.detach() == gix::ObjectId::from_hex(self.base.commit.as_bytes())?,
            "base branch changed since selection"
        );
        layout.repository.find_commit(commit.detach())?;

        self.validate_destination(&layout.repository, check)
    }

    fn validate_destination(
        &self,
        repository: &gix::Repository,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        let name = format!("refs/heads/{}", self.branch);
        ensure!(!self.branch.starts_with('-'), "invalid branch name");
        gix::validate::reference::branch_name(name.as_bytes().as_bstr())?;
        ensure!(
            repository.try_find_reference(name.as_str())?.is_none(),
            "branch {} already exists",
            self.branch
        );
        let path = RepositoryPath::new(self.branch.as_bytes().to_vec())?;
        let destination = validate_path(&self.root, &path)?;
        let destination_key = path_key(&destination);
        for registration in repository.worktrees()? {
            check()?;
            // Missing worktrees still reserve their paths, even with relative registrations.
            let registered = gix::path::normalize(registration.base()?.into(), &self.root)
                .context("invalid registered worktree path")?;
            let registered_key = path_key(&registered);
            ensure!(
                !destination_key.starts_with(&registered_key)
                    && !registered_key.starts_with(&destination_key),
                "worktree destination conflicts with registration {}",
                registered.display()
            );
        }
        for parent in destination
            .ancestors()
            .skip(1)
            .take_while(|path| *path != self.root)
        {
            match fs::symlink_metadata(parent) {
                Ok(metadata) => ensure!(
                    metadata.is_dir()
                        && path_key(&dunce::canonicalize(parent)?) == path_key(parent)
                        && !parent.join(".git").try_exists()?,
                    "worktree destination crosses a link or another checkout"
                ),
                Err(error) if error.kind() == ErrorKind::NotFound => {}
                Err(error) => return Err(error.into()),
            }
        }
        match fs::symlink_metadata(&destination) {
            Err(error) if error.kind() == ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error.into()),
            Ok(_) => crate::error::bail!(
                "worktree destination already exists: {}",
                destination.display()
            ),
        }
    }
}

struct Layout {
    root: PathBuf,
    source: PathBuf,
    identity: RepositoryIdentity,
    repository: gix::Repository,
}

impl Layout {
    fn open(workspace: &Path) -> Result<Self> {
        let (identity, repository) = discover_repository(workspace)?
            .context("worktree actions require a linked Git checkout")?;
        let repository = repository.to_thread_local();
        let source = identity
            .worktree_root
            .clone()
            .context("select a linked checkout")?;
        let common = &identity.common_directory;
        let root = common
            .parent()
            .context("missing worktree parent")?
            .to_owned();
        ensure!(
            path_key(common) == path_key(&root.join(".bare"))
                && source.starts_with(&root)
                && !source.starts_with(common)
                && identity.git_directory.parent() == Some(common.join("worktrees").as_path())
                && repository.main_repo()?.is_bare(),
            "worktree actions require linked checkouts beside a .bare store"
        );
        let target = gix::discover::path::from_gitdir_file(&root.join(".git"))
            .map_err(|error| GitError::external("read worktree root .git file", error))?;
        ensure!(
            dunce::canonicalize(target)? == *common,
            "root .git file does not point to the shared .bare store"
        );
        let worktree = repository
            .worktree()
            .context("source checkout is missing")?;
        let registration = worktree
            .id()
            .and_then(|id| repository.worktree_proxy_by_id(id))
            .context("source checkout registration is missing")?;
        ensure!(
            dunce::canonicalize(registration.base()?)? == source,
            "source checkout registration changed"
        );
        Ok(Self {
            root,
            source,
            identity,
            repository,
        })
    }

    fn validate_source(&self, root: &Path, source: &Path) -> Result<()> {
        ensure!(
            self.root == root && self.source == source,
            "worktree source or repository changed since selection"
        );
        Ok(())
    }

    fn bases(&self, check: &mut dyn FnMut() -> Result<()>) -> Result<Vec<Base>> {
        let mut bases = Vec::new();
        for reference in self.repository.references()?.all()? {
            check()?;
            let reference = reference.map_err(|source| GitError::External {
                operation: "enumerate worktree base branches".into(),
                source,
            })?;
            let name = reference.name().as_bstr().as_bytes();
            if let Some(commit) = reference.try_id()
                && is_branch(name)
            {
                bases.push(Base {
                    reference: std::str::from_utf8(name)?.to_owned(),
                    commit: commit.to_string(),
                });
            }
        }
        bases.sort_unstable_by(|left, right| left.reference.cmp(&right.reference));
        Ok(bases)
    }

    fn checkouts(
        &self,
        selected: Option<&Path>,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Vec<Checkout>> {
        let mut checkouts = Vec::new();
        for registration in self.repository.worktrees()? {
            check()?;
            let base = match registration.base() {
                Err(error)
                    if matches!(error.kind(), ErrorKind::NotFound | ErrorKind::InvalidData) =>
                {
                    continue;
                }
                result => result?,
            };
            if !base.is_dir() || !base.join(".git").is_file() {
                continue;
            }
            let path = dunce::canonicalize(base)?;
            if !path.starts_with(&self.root)
                || path.starts_with(&self.identity.common_directory)
                || selected.is_some_and(|target| path_key(target) != path_key(&path))
            {
                continue;
            }
            // A directory can be reused while its old registration still exists.
            let Some((identity, repository)) = discover_repository(&path)? else {
                continue;
            };
            if identity.storage != self.identity.storage
                || identity.worktree_root.as_ref() != Some(&path)
                || identity.git_directory != dunce::canonicalize(registration.git_dir())?
            {
                continue;
            }
            let (branch, target) = match read_head(&repository.to_thread_local())? {
                HeadState::Unborn { .. } => continue,
                HeadState::Attached { reference, target } => {
                    let name = reference
                        .strip_prefix(b"refs/heads/")
                        .context("invalid local branch")?;
                    (Some(std::str::from_utf8(name)?.to_owned()), target)
                }
                HeadState::Detached { target } => (None, target),
            };
            checkouts.push(Checkout {
                path,
                branch,
                commit: target.to_string(),
            });
        }
        checkouts.sort_unstable_by(|left, right| left.path.cmp(&right.path));
        Ok(checkouts)
    }
}

/// Capture choices on the shared blocking read pool without invoking a shell.
pub async fn list(store: &RepositoryStore, workspace: PathBuf) -> Result<WorktreeList> {
    store
        .reads
        .submit(workspace.capacity(), move |cancellation| {
            cancellation.check()?;
            let layout = Layout::open(&workspace)?;
            let mut check = || cancellation.check();
            Ok(WorktreeList {
                bases: layout.bases(&mut check)?,
                checkouts: layout.checkouts(None, &mut check)?,
                root: layout.root,
                source: layout.source,
            })
        })?
        .finish()
        .await
}

/// Revalidate the selected checkout and source against fresh registrations and HEAD.
pub async fn verify(
    store: &RepositoryStore,
    workspace: PathBuf,
    root: PathBuf,
    source: PathBuf,
    checkout: Checkout,
) -> Result<Checkout> {
    let bytes = workspace.capacity()
        + root.capacity()
        + source.capacity()
        + checkout.path.capacity()
        + checkout.commit.capacity()
        + checkout.branch.as_ref().map_or(0, String::capacity);
    store
        .reads
        .submit(bytes, move |cancellation| {
            cancellation.check()?;
            let layout = Layout::open(&workspace)?;
            layout.validate_source(&root, &source)?;
            let mut choices =
                layout.checkouts(Some(&checkout.path), &mut || cancellation.check())?;
            let current = choices.pop().context("worktree registration disappeared")?;
            ensure!(
                choices.is_empty()
                    && current.branch == checkout.branch
                    && current.commit == checkout.commit,
                "worktree registration, branch or commit changed since selection"
            );
            Ok(current)
        })?
        .finish()
        .await
}

async fn write(
    store: &RepositoryStore,
    writer: &GitWriteService,
    workspace: &Path,
    action: GitWriteAction,
    diagnostic: impl FnOnce() -> String,
) -> Result<()> {
    let repository = store
        .open(workspace.to_owned())
        .await?
        .context("worktree repository disappeared")?;
    let intent = writer.reserve(repository, action)?;
    let outcome = writer.submit(intent)?.finish().await?;
    writer.acknowledge(outcome.operation);
    if let Some(failure) = outcome.failures.first() {
        return Err(GitError::external(diagnostic(), failure.clone()));
    }
    let target = outcome
        .target
        .first()
        .context("missing worktree write result")?;
    ensure!(
        target.completion == TargetCompletion::Completed,
        "{}",
        target
            .diagnostic
            .as_deref()
            .unwrap_or("worktree write failed")
    );
    Ok(())
}

fn is_branch(reference: &[u8]) -> bool {
    reference.starts_with(b"refs/heads/") || reference.starts_with(b"refs/remotes/")
}

fn path_key(path: &Path) -> PathBuf {
    if cfg!(windows) {
        PathBuf::from(path.to_string_lossy().to_lowercase())
    } else {
        path.to_owned()
    }
}
