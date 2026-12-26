//! One filesystem subscription per live Status worktree. Only the regular
//! refresh path reads changed content or advances a document revision.
use std::{
    collections::{HashMap, HashSet},
    path::{Path, PathBuf},
    sync::{Arc, Mutex, Weak, mpsc},
    time::{Duration, Instant},
};

use forge_git::RepositoryIdentity;
use gix::bstr::ByteSlice;
use notify::{
    EventKind,
    RecursiveMode::{self, NonRecursive, Recursive},
    Watcher,
    event::{CreateKind, RemoveKind},
};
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
        let watch = match watches.get(root).and_then(Weak::upgrade) {
            Some(watch) => watch,
            None => {
                let watch = Arc::new(WorktreeWatch::start(identity.clone())?);
                watches.insert(root.clone(), Arc::downgrade(&watch));
                watch
            }
        };
        let mut changes = watch.changes.clone();
        let task = tokio::spawn(async move {
            while changes.changed().await.is_ok() {
                let failure = changes.borrow_and_update().clone();
                if !publish(failure).await {
                    break;
                }
            }
        });
        Ok(Subscription {
            _watch: watch,
            task,
        })
    }
}

pub(crate) struct Subscription {
    _watch: Arc<WorktreeWatch>,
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
    let mut registrations = HashMap::new();
    let mut rules = Rules::open(identity)?;
    rules.install(&mut watcher, &mut registrations)?;
    // Cover writes between the opening scan and installation of the last watch.
    sender.send_replace(None);
    while let Ok(Input::Change(first)) = input.recv() {
        let deadline = Instant::now() + Duration::from_millis(150);
        let mut paths = HashSet::new();
        let mut folders = HashSet::new();
        let mut rescan = false;
        let mut event = first;
        loop {
            match event {
                Ok(change) => {
                    rescan |= change.need_rescan() || change.paths.is_empty();
                    if matches!(
                        change.kind,
                        EventKind::Create(CreateKind::Folder)
                            | EventKind::Remove(RemoveKind::Folder)
                    ) {
                        folders.extend(change.paths.iter().cloned());
                    }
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
            rules.classify(paths, &folders)?
        };
        if change == Change::Rebuild {
            rules = Rules::open(identity)?;
            rules.install(&mut watcher, &mut registrations)?;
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
        Ok(self.has_tracked_descendants(bytes.to_vec()))
    }

    fn has_tracked_descendants(&self, mut prefix: Vec<u8>) -> bool {
        prefix.push(b'/');
        self.index.prefixed_entries(prefix.as_bstr()).is_some()
    }

    fn watch_paths(&self) -> HashMap<PathBuf, RecursiveMode> {
        let mut result = HashMap::new();
        let common = &self.identity.common_directory;
        result.insert(self.identity.git_directory.clone(), NonRecursive);
        result.insert(common.clone(), NonRecursive);
        for parent in [
            self.identity.index.parent(),
            self.global.as_deref().and_then(Path::parent),
        ]
        .into_iter()
        .flatten()
        {
            if parent.is_dir() {
                result.insert(parent.to_owned(), NonRecursive);
            }
        }
        let info = common.join("info");
        if info.is_dir() {
            result.insert(info, NonRecursive);
        }

        let refs = common.join("refs");
        result.retain(|path, _| !path.starts_with(self.root));
        if !refs.starts_with(self.root) && refs.is_dir() {
            result.insert(refs, Recursive);
        }
        result.insert(self.root.to_owned(), Recursive);
        result
    }

    fn install(
        &self,
        watcher: &mut notify::RecommendedWatcher,
        previous: &mut HashMap<PathBuf, RecursiveMode>,
    ) -> WatchResult<()> {
        let mut next = self.watch_paths();
        if next == *previous {
            return Ok(());
        }
        let mut vanished = Vec::new();
        let mut batch = watcher.paths_mut();
        for (path, mode) in &*previous {
            if next.get(path) != Some(mode) {
                let _ = batch.remove(path);
            }
        }
        for (path, &mode) in &next {
            if previous.get(path) != Some(&mode)
                && let Err(error) = batch.add(path, mode)
            {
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

    fn classify(&self, paths: HashSet<PathBuf>, folders: &HashSet<PathBuf>) -> WatchResult<Change> {
        let mut excludes = self.excludes()?;
        let mut result = Change::Ignore;
        for path in paths {
            let git = self.git_change(&path);
            if let Some(change) = git {
                result = result.max(change);
            } else if let Ok(relative) = path.strip_prefix(self.root)
                && !relative.as_os_str().is_empty()
            {
                if relative.parent().is_some_and(|parent| {
                    parent
                        .components()
                        .any(|component| component.as_os_str() == ".git")
                }) {
                    continue;
                }
                if path.ends_with(".gitignore") {
                    let parent = path.parent().expect("worktree file has a parent");
                    if parent == self.root || self.included(&mut excludes, parent, true)? {
                        return Ok(Change::Rebuild);
                    }
                    continue;
                }
                let directory = match path.symlink_metadata() {
                    Ok(metadata) => metadata.is_dir(),
                    Err(_) if folders.contains(&path) => true,
                    Err(_) => {
                        // A rename can report an old path without its original type.
                        let relative = gix::path::try_into_bstr(relative)?;
                        let relative = gix::path::to_unix_separators_on_windows(relative);
                        self.has_tracked_descendants(relative.to_vec())
                    }
                };
                if self.included(&mut excludes, &path, directory)? {
                    result = result.max(Change::Refresh);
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

#[cfg(test)]
mod tests {
    use std::fs;

    use super::*;
    use forge_git::test_support::{
        add_detached_worktree, commit_index, init_repository, set_config, set_identity, stage,
    };

    // A small checkout works even with the wrong registrations. Check the path
    // budget directly rather than creating enough directories to break FSEvents.
    #[test]
    fn status_watch_bounds_linked_worktree_registrations() {
        let temp = tempfile::tempdir().unwrap();
        let main = temp.path().join("main");
        fs::create_dir(&main).unwrap();
        init_repository(&main);
        set_identity(&main);
        let linked = temp.path().join("linked");
        add_detached_worktree(&main, &linked, commit_index(&main, "initial"));
        let identity = forge_git::discover_identity(&linked).unwrap().unwrap();
        let root = identity.worktree_root.as_ref().unwrap();
        fs::create_dir_all(root.join("src/nested")).unwrap();
        let refs = identity.common_directory.join("refs");
        fs::create_dir_all(refs.join("heads/topic")).unwrap();
        let paths = Rules::open(&identity).unwrap().watch_paths();
        assert_eq!(paths.get(root), Some(&Recursive));
        assert_eq!(paths.get(&identity.git_directory), Some(&NonRecursive));
        assert_eq!(paths.get(&refs), Some(&Recursive));
        assert!(!paths.contains_key(&root.join("src")));
        assert!(!paths.contains_key(&refs.join("heads")));
    }

    #[test]
    fn status_watch_filters_git_excludes_and_preserves_tracked_paths() {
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
        let change = |path: &str| {
            rules
                .classify(HashSet::from([root.join(path)]), &HashSet::new())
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
            assert_eq!(change(path), Change::Ignore, "{path}");
        }
        assert_eq!(change("kept/sub/file"), Change::Refresh);
        assert_eq!(change("kept/sub/untracked"), Change::Ignore);
        assert_eq!(change("ignored.log"), Change::Ignore);
        assert_eq!(change("ok.log"), Change::Refresh);
        assert_eq!(change(".git/HEAD"), Change::Refresh);
        assert_eq!(change(".git/index.lock"), Change::Ignore);
        assert_eq!(change(".git/index"), Change::Rebuild);
        assert_eq!(change("src/.gitignore"), Change::Rebuild);
        fs::write(root.join("src/.gitignore"), "").unwrap();
        assert_eq!(
            Rules::open(&identity)
                .unwrap()
                .classify(HashSet::from([root.join("src/cache")]), &HashSet::new())
                .unwrap(),
            Change::Refresh
        );
    }

    // The native API may coalesce ignored events with relevant ones. Check the
    // decisions for individual paths without depending on that timing.
    #[test]
    fn status_watch_classifies_missing_directories() {
        let temp = tempfile::tempdir().unwrap();
        init_repository(temp.path());
        let identity = forge_git::discover_identity(temp.path()).unwrap().unwrap();
        let root = identity.worktree_root.as_ref().unwrap();
        fs::create_dir_all(root.join("src/kept")).unwrap();
        fs::write(root.join("src/kept/file"), "tracked").unwrap();
        stage(root, &["src/kept/file"]);
        fs::write(root.join(".gitignore"), "target/\nkept/\nkept\n").unwrap();
        let rules = Rules::open(&identity).unwrap();
        let classify = |path: &str, folders: &[&str]| {
            let folders = folders.iter().map(|name| root.join(name)).collect();
            rules
                .classify(HashSet::from([root.join(path)]), &folders)
                .unwrap()
        };
        assert_eq!(classify("target/.gitignore", &[]), Change::Ignore);
        assert_eq!(classify("target", &["target"]), Change::Ignore);
        fs::remove_dir_all(root.join("src/kept")).unwrap();
        assert_eq!(classify("src/kept", &[]), Change::Refresh);
    }

    #[tokio::test]
    async fn status_watch_shares_a_worktree_and_releases_the_last_subscription() {
        let (directory, service, _, _) = crate::tests::fixture().await;
        let root = directory.path().to_owned();
        fs::create_dir_all(root.join("src/nested")).unwrap();
        let mut subscriptions = Vec::new();
        for name in ["first", "second"] {
            let id = forge_buffer::identity::DocumentId(name.into());
            service
                .open_with_view(id.clone(), root.clone(), Default::default())
                .await
                .unwrap();
            let (send, mut receive) = tokio::sync::mpsc::unbounded_channel();
            service
                .watch_worktree(&id, move |error| {
                    let sent = send.send(error).is_ok();
                    async move { sent }
                })
                .await
                .unwrap();
            assert_eq!(receive.recv().await, Some(None));
            let document_handle = service.get(&id).unwrap();
            let document = document_handle.lock().await;
            let watch = Arc::downgrade(&document.watch.as_ref().unwrap()._watch);
            subscriptions.push((id, receive, watch));
        }
        let [(first, mut left, one), (second, mut right, two)] =
            subscriptions.try_into().ok().unwrap();
        assert!(Weak::ptr_eq(&one, &two));
        fs::write(
            root.join("src/nested/outside.txt"),
            "created outside Neovim",
        )
        .unwrap();
        assert_eq!(left.recv().await, Some(None));
        assert_eq!(right.recv().await, Some(None));
        assert!(service.refresh(&first).await.unwrap().is_some());
        service.close(&first);
        assert!(one.upgrade().is_some());
        service.close(&second);
        assert!(two.upgrade().is_none());
    }
}
