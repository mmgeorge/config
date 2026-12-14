//! One filesystem subscription per live Status worktree. Only the regular
//! refresh path reads changed content or advances a document revision.
use std::{
    collections::{HashMap, HashSet},
    fs,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, Weak, mpsc},
    time::{Duration, Instant},
};

use forge_git::RepositoryIdentity;
use gix::bstr::ByteSlice;
use notify::{RecursiveMode::NonRecursive, Watcher};
use tokio::sync::watch;

use crate::error::{Context, Result};

#[derive(Default)]
pub(crate) struct WorktreeStore(Mutex<HashMap<PathBuf, Weak<WorktreeWatch>>>);

impl WorktreeStore {
    pub(crate) fn subscribe<F>(
        &self,
        identity: &RepositoryIdentity,
        publish: impl Fn(Option<String>) -> F + Send + 'static,
    ) -> Result<Subscription>
    where
        F: Future<Output = bool> + Send,
    {
        let root = identity
            .worktree_root
            .as_ref()
            .context("Status needs a worktree")?;
        let mut watches = self.0.lock().expect("worktree subscriptions");
        watches.retain(|_, watch| watch.strong_count() > 0);
        let owner = match watches.get(root).and_then(Weak::upgrade) {
            Some(owner) => owner,
            None => {
                let owner = Arc::new(WorktreeWatch::start(identity.clone())?);
                watches.insert(root.clone(), Arc::downgrade(&owner));
                owner
            }
        };
        let mut changes = owner.changes.clone();
        let task = tokio::spawn(async move {
            while changes.changed().await.is_ok() {
                let failure = changes.borrow_and_update().clone();
                if !publish(failure).await {
                    break;
                }
            }
        });
        Ok(Subscription {
            _owner: owner,
            task,
        })
    }
}

pub(crate) struct Subscription {
    _owner: Arc<WorktreeWatch>,
    task: tokio::task::JoinHandle<()>,
}

impl Drop for Subscription {
    fn drop(&mut self) {
        self.task.abort();
    }
}

struct WorktreeWatch {
    changes: watch::Receiver<Option<String>>,
    stop: mpsc::Sender<Input>,
}

impl WorktreeWatch {
    fn start(identity: RepositoryIdentity) -> Result<Self> {
        let (sender, changes) = watch::channel(None);
        let (stop, input) = mpsc::channel();
        let events = stop.clone();
        let failure = sender.clone();
        if let Err(error) = std::thread::Builder::new()
            .name("forge-status-watch".into())
            .spawn(move || {
                if let Err(error) = observe(&identity, events, input, &sender) {
                    sender.send_replace(Some(format!("Status watcher stopped: {error}")));
                }
            })
        {
            failure.send_replace(Some(format!("Status watcher could not start: {error}")));
        }
        Ok(Self { changes, stop })
    }
}

impl Drop for WorktreeWatch {
    fn drop(&mut self) {
        let _ = self.stop.send(Input::Stop);
    }
}

enum Input {
    Change(notify::Result<notify::Event>),
    Stop,
}

type WatchResult<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn observe(
    identity: &RepositoryIdentity,
    events: mpsc::Sender<Input>,
    input: mpsc::Receiver<Input>,
    sender: &watch::Sender<Option<String>>,
) -> WatchResult<()> {
    let mut watcher = notify::recommended_watcher(move |event: notify::Result<notify::Event>| {
        if !event.as_ref().is_ok_and(|event| event.kind.is_access()) {
            let _ = events.send(Input::Change(event));
        }
    })?;
    let mut directories = HashSet::new();
    let mut rules = Rules::open(identity)?;
    rules.install(&mut watcher, &mut directories)?;
    // Cover writes between the opening scan and installation of the last watch.
    sender.send_replace(None);
    while let Ok(Input::Change(first)) = input.recv() {
        let deadline = Instant::now() + Duration::from_millis(150);
        let mut paths = HashSet::new();
        let mut rescan = false;
        let mut event = first;
        loop {
            match event {
                Ok(change) => {
                    rescan |= change.need_rescan() || change.paths.is_empty();
                    paths.extend(change.paths);
                }
                Err(_) => rescan = true,
            }
            let Some(left) = deadline.checked_duration_since(Instant::now()) else {
                break;
            };
            match input.recv_timeout(left) {
                Ok(Input::Change(next)) => event = next,
                Ok(Input::Stop) => return Ok(()),
                Err(_) => break,
            }
        }
        let change = if rescan {
            Change::Rebuild
        } else {
            rules.classify(&directories, paths)?
        };
        if change == Change::Rebuild {
            rules = Rules::open(identity)?;
            rules.install(&mut watcher, &mut directories)?;
        }
        if change != Change::Ignore {
            sender.send_replace(None);
        }
    }
    Ok(())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Change {
    Ignore,
    Refresh,
    Rebuild,
}

struct Rules<'a> {
    identity: &'a RepositoryIdentity,
    root: &'a Path,
    repository: gix::Repository,
    index: gix::worktree::Index,
    global: Option<PathBuf>,
}

impl<'a> Rules<'a> {
    fn open(identity: &'a RepositoryIdentity) -> WatchResult<Self> {
        let root = identity.worktree_root.as_deref().expect("worktree root");
        let repository = gix::open(root)?;
        let index = repository.index_or_empty()?;
        let global = repository
            .config_snapshot()
            .trusted_path("core.excludesFile")?
            .or_else(|| gix::path::env::xdg_config("ignore", &mut gix::path::env::var));
        Ok(Self {
            identity,
            root,
            repository,
            index,
            global,
        })
    }

    fn excludes(&self) -> WatchResult<gix::AttributeStack<'_>> {
        Ok(self.repository.excludes(
            &self.index,
            None,
            gix::worktree::stack::state::ignore::Source::WorktreeThenIdMappingIfNotSkipped,
        )?)
    }

    fn included(
        &self,
        excludes: &mut gix::AttributeStack<'_>,
        path: &Path,
        directory: bool,
    ) -> WatchResult<bool> {
        let relative = path.strip_prefix(self.root)?;
        let mode = directory.then_some(gix::index::entry::Mode::DIR);
        if !excludes.at_path(relative, mode)?.is_excluded() {
            return Ok(true);
        }
        // Ignore rules cannot hide an already tracked file or its parents.
        let bytes = gix::path::to_unix_separators_on_windows(gix::path::try_into_bstr(relative)?);
        if self.index.entry_by_path(&bytes).is_some() {
            return Ok(true);
        }
        if !directory {
            return Ok(false);
        }
        let mut prefix = bytes.to_vec();
        prefix.push(b'/');
        Ok(self.index.prefixed_entries(prefix.as_bstr()).is_some())
    }

    fn directories(&self) -> WatchResult<HashSet<PathBuf>> {
        let mut excludes = self.excludes()?;
        let mut result = HashSet::new();
        let mut queue = vec![self.root.to_owned()];
        while let Some(parent) = queue.pop() {
            for path in subdirectories(&parent)? {
                if path.ends_with(".git") {
                    continue;
                }
                if self.included(&mut excludes, &path, true)? {
                    queue.push(path);
                }
            }
            result.insert(parent);
        }
        let common = &self.identity.common_directory;
        result.insert(self.identity.git_directory.clone());
        result.insert(common.clone());
        for parent in [
            self.identity.index.parent(),
            self.global.as_deref().and_then(Path::parent),
        ]
        .into_iter()
        .flatten()
        {
            if parent.is_dir() {
                result.insert(parent.to_owned());
            }
        }
        let info = common.join("info");
        if info.is_dir() {
            result.insert(info);
        }
        queue.push(common.join("refs"));
        while let Some(parent) = queue.pop() {
            if !parent.is_dir() {
                continue;
            }
            queue.extend(subdirectories(&parent)?);
            result.insert(parent);
        }
        Ok(result)
    }

    fn install(
        &self,
        watcher: &mut notify::RecommendedWatcher,
        previous: &mut HashSet<PathBuf>,
    ) -> WatchResult<()> {
        let mut next = self.directories()?;
        let mut vanished = Vec::new();
        let mut batch = watcher.paths_mut();
        for path in previous.difference(&next) {
            let _ = batch.remove(path);
        }
        for path in next.difference(previous) {
            if let Err(error) = batch.add(path, NonRecursive) {
                if path.exists() {
                    return Err(error.into());
                }
                vanished.push(path.clone());
            }
        }
        batch.commit()?;
        for path in vanished {
            next.remove(&path);
        }
        *previous = next;
        Ok(())
    }

    fn classify(
        &self,
        directories: &HashSet<PathBuf>,
        paths: HashSet<PathBuf>,
    ) -> WatchResult<Change> {
        let mut excludes = self.excludes()?;
        let mut result = Change::Ignore;
        for path in paths {
            let git = self.git_change(&path);
            if let Some(change) = git {
                result = result.max(change);
            } else if path.starts_with(self.root) && path != self.root {
                if path.ends_with(".gitignore") || directories.contains(&path) && !path.is_dir() {
                    return Ok(Change::Rebuild);
                }
                let directory = path
                    .symlink_metadata()
                    .is_ok_and(|metadata| metadata.is_dir());
                if !directories.contains(&path) && self.included(&mut excludes, &path, directory)? {
                    result = result.max(if directory {
                        Change::Rebuild
                    } else {
                        Change::Refresh
                    });
                }
            }
        }
        Ok(result)
    }

    fn git_change(&self, path: &Path) -> Option<Change> {
        let common = &self.identity.common_directory;
        let git = &self.identity.git_directory;
        if path == self.identity.index
            || path == common.join("config")
            || path == git.join("config.worktree")
            || path == common.join("info/exclude")
            || path == common.join("info")
            || self.global.as_deref() == Some(path)
        {
            return Some(Change::Rebuild);
        }
        if path == git.join("HEAD") || path == common.join("packed-refs") {
            return Some(Change::Refresh);
        }
        if path.starts_with(common.join("refs")) && path.extension().is_none_or(|ext| ext != "lock")
        {
            return Some(if path.is_dir() || !path.exists() {
                Change::Rebuild
            } else {
                Change::Refresh
            });
        }
        (path.starts_with(common) || path.starts_with(git)).then_some(Change::Ignore)
    }
}

// Editors and Git can rename or remove entries while the scan is in progress.
fn subdirectories(parent: &Path) -> std::io::Result<Vec<PathBuf>> {
    let mut children = Vec::new();
    let entries = match fs::read_dir(parent) {
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(children),
        result => result?,
    };
    for entry in entries {
        match entry.and_then(|item| Ok((item.file_type()?, item.path()))) {
            Ok((kind, path)) if kind.is_dir() => children.push(path),
            Ok(_) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(error),
        }
    }
    Ok(children)
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_git::test_support::{init_repository, set_config, stage};

    #[test]
    fn status_watch_prunes_git_excludes_and_preserves_tracked_paths() {
        let temp = tempfile::tempdir().unwrap();
        let repository = temp.path().join("repo");
        fs::create_dir(&repository).unwrap();
        init_repository(&repository);
        let global = temp.path().join("global-ignore");
        fs::write(&global, "generated/\n").unwrap();
        set_config(
            &repository,
            "core",
            "excludesFile",
            &global.to_string_lossy().replace('\\', "/"),
        );
        let identity = forge_git::discover_identity(&repository).unwrap().unwrap();
        let root = identity.worktree_root.as_ref().unwrap();
        for dir in [
            "src/target/debug",
            "src/cache",
            "generated",
            "private",
            "kept/sub",
            ".git/info",
        ] {
            fs::create_dir_all(root.join(dir)).unwrap();
        }
        fs::write(root.join("kept/sub/file"), "tracked").unwrap();
        stage(root, &["kept/sub/file"]);
        fs::write(root.join(".gitignore"), "target/\nkept/\n*.log\n!ok.log\n").unwrap();
        fs::write(root.join("src/.gitignore"), "cache/\n").unwrap();
        fs::write(root.join(".git/info/exclude"), "private/\n").unwrap();
        let rules = Rules::open(&identity).unwrap();
        let directories = rules.directories().unwrap();
        let change = |path: &str| {
            rules
                .classify(&directories, HashSet::from([root.join(path)]))
                .unwrap()
        };
        for path in [
            "src/target",
            "src/target/debug",
            "src/cache",
            "generated",
            "private",
            ".git/objects",
        ] {
            assert!(!directories.contains(&root.join(path)), "{path}");
            assert_eq!(change(path), Change::Ignore, "{path}");
        }
        assert!(directories.contains(&root.join("kept/sub")));
        assert_eq!(change("kept/sub/file"), Change::Refresh);
        assert_eq!(change("kept/sub/untracked"), Change::Ignore);
        assert_eq!(change("ignored.log"), Change::Ignore);
        assert_eq!(change("ok.log"), Change::Refresh);
        assert_eq!(change(".git/HEAD"), Change::Refresh);
        assert_eq!(change(".git/index.lock"), Change::Ignore);
        assert_eq!(change(".git/index"), Change::Rebuild);
        assert_eq!(change("src/.gitignore"), Change::Rebuild);
        fs::write(root.join("src/.gitignore"), "").unwrap();
        assert!(
            Rules::open(&identity)
                .unwrap()
                .directories()
                .unwrap()
                .contains(&root.join("src/cache"))
        );
    }

    #[tokio::test]
    async fn status_watch_shares_a_worktree_and_releases_the_last_subscription() {
        let (directory, service, _, _) = crate::tests::fixture().await;
        let root = directory.path().to_owned();
        let mut subscriptions = Vec::new();
        for name in ["first", "second"] {
            let id = forge_buffer::identity::DocumentId(name.into());
            service.open(id.clone(), root.clone()).await.unwrap();
            let (send, mut receive) = tokio::sync::mpsc::unbounded_channel();
            service
                .watch_worktree(&id, move |error| {
                    let sent = send.send(error).is_ok();
                    async move { sent }
                })
                .await
                .unwrap();
            assert_eq!(receive.recv().await, Some(None));
            let owner = service.get(&id).unwrap();
            let document = owner.lock().await;
            let watch = Arc::downgrade(&document.watch.as_ref().unwrap()._owner);
            subscriptions.push((id, receive, watch));
        }
        let [(first, mut left, one), (second, mut right, two)] =
            subscriptions.try_into().ok().unwrap();
        assert!(Weak::ptr_eq(&one, &two));
        fs::write(root.join("outside.txt"), "created outside Neovim").unwrap();
        assert_eq!(left.recv().await, Some(None));
        assert_eq!(right.recv().await, Some(None));
        assert!(service.refresh(&first).await.unwrap().is_some());
        service.close(&first);
        assert!(one.upgrade().is_some());
        service.close(&second);
        assert!(two.upgrade().is_none());
    }
}
