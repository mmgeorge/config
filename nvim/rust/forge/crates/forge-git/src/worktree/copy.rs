use std::{
    fs,
    io::ErrorKind,
    path::{Path, PathBuf},
};

use gix::parallel::{self, reduce::IdentityWithResult};
use serde::Deserialize;

use super::{Checkout, Layout, verify, write};
use crate::{
    RepositoryIdentity, RepositoryPath,
    error::{Context, Result, ensure},
    resolve_argument,
    store::RepositoryStore,
    writer::{GitWriteAction, GitWriteService},
};

/// Copy selected paths from a registered main or master checkout into a new checkout.
#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CopyPaths {
    /// Canonical parent of the shared bare store.
    pub root: PathBuf,
    /// Verified destination returned by worktree creation.
    pub checkout: Checkout,
    /// Literal checkout-relative paths supplied by trusted editor configuration.
    pub copy_paths: Vec<String>,
}

impl CopyPaths {
    /// Reserve the destination worktree and verify it again before setup continues.
    pub async fn run(self, store: &RepositoryStore, writer: &GitWriteService) -> Result<Checkout> {
        let destination = self.checkout.path.clone();
        let checkout = self.checkout.clone();
        let root = self.root.clone();
        write(
            store,
            writer,
            &destination,
            GitWriteAction::CopyWorktreePaths(Box::new(self)),
            || format!("copy worktree files into {}", destination.display()),
        )
        .await?;
        verify(store, destination.clone(), root, destination, checkout).await
    }

    /// Account for strings retained while the destination waits for write admission.
    pub(crate) fn retained_bytes(&self) -> usize {
        self.root.capacity()
            + self.checkout.path.capacity()
            + self.checkout.commit.capacity()
            + self.checkout.branch.as_ref().map_or(0, String::capacity)
            + self.copy_paths.capacity() * size_of::<String>()
            + self.copy_paths.iter().map(String::capacity).sum::<usize>()
    }

    /// Resolve both registrations under admission before writing any checkout files.
    pub(crate) fn execute(
        &self,
        admitted: &RepositoryIdentity,
        check: &(impl Fn() -> Result<()> + Sync),
    ) -> Result<()> {
        let layout = Layout::open_checkout(&self.checkout.path)?;
        layout.validate_source(&self.root, &self.checkout.path)?;
        ensure!(
            layout.identity == *admitted,
            "destination registration changed"
        );
        let checkouts = layout.checkouts(None, &mut || check())?;
        ensure!(
            checkouts.contains(&self.checkout),
            "destination branch or commit changed before copying"
        );
        let source = ["main", "master"].into_iter().find_map(|branch| {
            checkouts.iter().find(|entry| {
                entry.path != self.checkout.path && entry.branch.as_deref() == Some(branch)
            })
        });
        let Some(source) = source else { return Ok(()) };
        let paths = self
            .copy_paths
            .iter()
            .map(|name| {
                let path = RepositoryPath::new(name.as_bytes().to_vec())?;
                ensure!(
                    !name.contains('\\')
                        && name
                            .split('/')
                            .all(|part| !part.eq_ignore_ascii_case(".git")),
                    "expected a checkout-relative path outside .git: {name}"
                );
                Ok(PathBuf::from(resolve_argument(&path)?))
            })
            .collect::<Result<Vec<_>>>()?;
        for path in paths {
            check()?;
            copy_path(&source.path, &self.checkout.path, &path, check)
                .with_context(|| format!("copy {}", path.display()))?;
        }
        Ok(())
    }
}

fn copy_path(
    source: &Path,
    destination: &Path,
    relative: &Path,
    check: &(impl Fn() -> Result<()> + Sync),
) -> Result<()> {
    let mut source = source.to_owned();
    let mut destination = destination.to_owned();
    let mut components = relative.components().peekable();
    let metadata = loop {
        let component = components.next().context("empty worktree copy path")?;
        source.push(component);
        destination.push(component);
        let Some(metadata) = inspect(&source)? else {
            return Ok(());
        };
        let existing = inspect(&destination)?;
        if components.peek().is_none() {
            if existing.is_some() {
                return Ok(());
            }
            break metadata;
        }
        ensure!(
            metadata.is_dir(),
            "expected a source directory at {}",
            source.display()
        );
        if let Some(existing) = existing {
            ensure!(
                existing.is_dir(),
                "expected a directory at {}",
                destination.display()
            );
        }
    };

    let parent = destination.parent().context("missing destination parent")?;
    fs::create_dir_all(parent)?;
    let staging = tempfile::tempdir_in(parent)?;
    let staged = staging.path().join("content");
    if metadata.is_dir() {
        fs::create_dir(&staged)?;
        // Peek only far enough to avoid starting idle threads for small trees. Feed the
        // remaining crate directories to workers as they become available.
        let mut entries = fs::read_dir(&source)?;
        let first: Vec<_> = entries.by_ref().take(parallel::num_threads(None)).collect();
        let workers = first.len();
        parallel::in_parallel_if(
            || workers > 1,
            first.into_iter().chain(entries),
            Some(workers),
            |_| (),
            |entry, _| copy_entry(entry?, &staged, check),
            IdentityWithResult::default(),
        )?;
    } else {
        copy_file(&source, &staged, &metadata)?;
    }
    check()?;
    if inspect(&destination)?.is_none() {
        fs::rename(staged, destination)?;
    }
    Ok(())
}

fn copy_entry(
    entry: fs::DirEntry,
    parent: &Path,
    check: &(impl Fn() -> Result<()> + Sync),
) -> Result<()> {
    check()?;
    let name = entry.file_name();
    ensure!(
        !name.eq_ignore_ascii_case(std::ffi::OsStr::new(".git")),
        "cannot copy nested Git metadata"
    );
    let metadata = entry.metadata()?;
    let source = entry.path();
    reject_link(&source, &metadata)?;
    let destination = parent.join(name);
    if metadata.is_dir() {
        fs::create_dir(&destination)?;
        for child in fs::read_dir(&source)? {
            copy_entry(child?, &destination, check)?;
        }
        Ok(())
    } else {
        copy_file(&source, &destination, &metadata)
            .with_context(|| format!("copy {}", source.display()))
    }
}

fn copy_file(source: &Path, destination: &Path, metadata: &fs::Metadata) -> Result<()> {
    ensure!(
        metadata.is_file(),
        "cannot copy special file {}",
        source.display()
    );
    fs::copy(source, destination)?;
    // Windows CopyFile preserves last-write time. Unix copies can replace it with the
    // current time, which makes Cargo invalidate otherwise reusable dependencies.
    #[cfg(unix)]
    fs::File::open(destination)?.set_modified(metadata.modified()?)?;
    Ok(())
}

fn inspect(path: &Path) -> Result<Option<fs::Metadata>> {
    match fs::symlink_metadata(path) {
        Ok(metadata) => {
            reject_link(path, &metadata)?;
            Ok(Some(metadata))
        }
        Err(error) if error.kind() == ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error.into()),
    }
}

fn reject_link(path: &Path, metadata: &fs::Metadata) -> Result<()> {
    #[cfg(windows)]
    let link = {
        use std::os::windows::fs::MetadataExt;
        const FILE_ATTRIBUTE_REPARSE_POINT: u32 = 0x400;
        metadata.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0
    };
    #[cfg(unix)]
    let link = metadata.is_symlink();
    ensure!(
        !link,
        "refusing to copy through a link at {}",
        path.display()
    );
    Ok(())
}
