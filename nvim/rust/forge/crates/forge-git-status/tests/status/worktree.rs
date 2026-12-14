use std::{fs, path::PathBuf, sync::Arc};

use forge_git::{
    error::Result,
    store::RepositoryStore,
    test_support::{
        add_detached_worktree, commit_index, head_commit, init_bare_repository, init_repository,
        set_head_branch, set_identity, set_reference, set_symbolic_reference, write_commit,
        write_index_tree,
    },
    worktree::{self, Base, Checkout, Create},
    writer::GitWriteService,
};

struct Fixture {
    _directory: tempfile::TempDir,
    root: PathBuf,
    source: PathBuf,
    bare: PathBuf,
    main: gix::ObjectId,
    remote: gix::ObjectId,
    store: Arc<RepositoryStore>,
    writer: GitWriteService,
}

impl Fixture {
    fn new() -> Result<Self> {
        let directory = tempfile::tempdir()?;
        let root = directory.path().join("bare layout");
        fs::create_dir(&root)?;
        fs::write(root.join(".git"), "gitdir: ./.bare\n")?;
        let bare = root.join(".bare");
        init_bare_repository(&bare);
        let bare = forge_git::discover_identity(&bare)?
            .unwrap()
            .common_directory;
        let root = bare.parent().unwrap().to_owned();
        set_identity(&bare);
        set_head_branch(&bare, "main");
        let main = commit_index(&bare, "main");
        let remote = write_commit(&bare, write_index_tree(&bare), &[main], "remote");
        set_reference(&bare, "refs/remotes/origin/main", remote);
        set_symbolic_reference(
            &bare,
            "refs/remotes/origin/HEAD",
            "refs/remotes/origin/main",
        );
        set_reference(&bare, "refs/tags/main", remote);
        let source = root.join("main");
        add_detached_worktree(&bare, &source, main);
        set_head_branch(&source, "main");
        let store = Arc::new(RepositoryStore::default());
        let writer = GitWriteService::new(Arc::clone(&store));
        Ok(Self {
            _directory: directory,
            root,
            source,
            bare,
            main,
            remote,
            store,
            writer,
        })
    }

    fn create(&self, branch: &str) -> Create {
        Create {
            workspace: self.source.clone(),
            root: self.root.clone(),
            source: self.source.clone(),
            base: Base {
                reference: "refs/remotes/origin/main".into(),
                commit: self.remote.to_string(),
            },
            branch: branch.into(),
        }
    }

    async fn verify(&self, checkout: Checkout) -> Result<Checkout> {
        worktree::verify(
            &self.store,
            self.source.clone(),
            self.root.clone(),
            self.source.clone(),
            checkout,
        )
        .await
    }
}

#[tokio::test]
async fn linked_picker_omits_bare_storage_tags_symbolic_aliases_and_prunable_entries() -> Result<()>
{
    let fixture = Fixture::new()?;
    let nested = fixture.root.join("team/previous");
    add_detached_worktree(&fixture.bare, &nested, fixture.remote);
    let missing = fixture.root.join("missing");
    add_detached_worktree(&fixture.bare, &missing, fixture.main);
    fs::remove_dir_all(missing)?;
    let mut list = worktree::list(&fixture.store, nested.clone()).await?;
    assert_eq!(list.source, nested);
    assert_eq!(list.root, fixture.root);
    assert_eq!(list.checkouts[0].path, fixture.source);
    assert_eq!(list.checkouts[1].path, list.source);

    list.root = "/ferrous".into();
    list.source = "/ferrous/team/previous".into();
    list.checkouts[0].path = "/ferrous/main".into();
    list.checkouts[1].path = list.source.clone();
    forge_test_support::protocol::assert_matches_recording_with_commits(
        "status-worktrees.json",
        &list,
        &[
            (&fixture.main.to_string(), 'a'),
            (&fixture.remote.to_string(), 'b'),
        ],
    );
    Ok(())
}

#[tokio::test]
async fn writer_creates_nested_branch_at_remote_commit_and_leaves_source_untouched() -> Result<()> {
    let fixture = Fixture::new()?;
    let head = fixture.bare.join("worktrees/main/HEAD");
    let original = fs::read(&head)?;
    fs::write(fixture.source.join("local"), "unsaved")?;
    let checkout = fixture
        .create("team/topic")
        .run(&fixture.store, &fixture.writer)
        .await?;
    assert_eq!(checkout.path, fixture.root.join("team/topic"));
    assert_eq!(checkout.branch.as_deref(), Some("team/topic"));
    assert_eq!(head_commit(&checkout.path), fixture.remote);
    assert_eq!(fs::read(head)?, original);
    assert_eq!(fs::read(fixture.source.join("local"))?, b"unsaved");
    assert_eq!(fixture.verify(checkout.clone()).await?, checkout);
    Ok(())
}

#[tokio::test]
async fn writer_rejects_base_moved_after_selection_without_creating_a_branch() -> Result<()> {
    let fixture = Fixture::new()?;
    let create = fixture.create("topic");
    set_reference(&fixture.bare, &create.base.reference, fixture.main);
    let error = create
        .run(&fixture.store, &fixture.writer)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("base branch changed"), "{error}");
    assert!(!fixture.root.join("topic").exists());
    assert!(!fixture.bare.join("refs/heads/topic").exists());
    Ok(())
}

#[tokio::test]
async fn writer_rejects_existing_branches_and_empty_or_nested_destinations() -> Result<()> {
    let fixture = Fixture::new()?;
    fs::create_dir(fixture.root.join("empty"))?;
    set_reference(&fixture.bare, "refs/heads/existing", fixture.main);
    for branch in ["existing", "empty", "main/nested"] {
        let request = fixture.create(branch);
        assert!(
            request.run(&fixture.store, &fixture.writer).await.is_err(),
            "{branch}"
        );
    }
    assert!(!fixture.root.join("existing").exists());
    assert!(!fixture.bare.join("refs/heads/empty").exists());
    assert!(!fixture.source.join("nested").exists());
    Ok(())
}

#[tokio::test]
async fn writer_keeps_missing_registrations_reserved() -> Result<()> {
    let fixture = Fixture::new()?;
    let missing = fixture.root.join("team/topic");
    add_detached_worktree(&fixture.bare, &missing, fixture.main);
    fs::remove_dir_all(&missing)?;
    let branch = if cfg!(windows) {
        "TEAM/TOPIC"
    } else {
        "team/topic"
    };
    let request = fixture.create(branch);
    let error = request
        .run(&fixture.store, &fixture.writer)
        .await
        .unwrap_err();
    assert!(
        error.to_string().contains("conflicts with registration"),
        "{error}"
    );
    assert!(fixture.bare.join("worktrees/topic/gitdir").is_file());
    assert!(!missing.exists());
    Ok(())
}

#[tokio::test]
async fn writer_rejects_branch_shorthand_and_non_relative_destinations() -> Result<()> {
    let fixture = Fixture::new()?;
    for branch in [
        "HEAD",
        "@{-1}",
        "-b",
        "../escape",
        "team/.git/topic",
        ".BARE/topic",
        "/outside",
    ] {
        let request = fixture.create(branch);
        assert!(
            request.run(&fixture.store, &fixture.writer).await.is_err(),
            "{branch}"
        );
    }
    assert!(!fixture.bare.join("topic").exists());
    Ok(())
}

#[cfg(unix)]
#[tokio::test]
async fn writer_rejects_a_parent_link_to_another_checkout_or_outside_the_root() -> Result<()> {
    let fixture = Fixture::new()?;
    let outside = tempfile::tempdir()?;
    for (name, target) in [
        ("inside", fixture.source.as_path()),
        ("outside", outside.path()),
    ] {
        std::os::unix::fs::symlink(target, fixture.root.join(name))?;
        let request = fixture.create(&format!("{name}/topic"));
        assert!(request.run(&fixture.store, &fixture.writer).await.is_err());
        assert!(!target.join("topic").exists());
    }
    Ok(())
}

#[tokio::test]
async fn detached_selection_expires_when_a_branch_is_attached_at_the_same_commit() -> Result<()> {
    let fixture = Fixture::new()?;
    let path = fixture.root.join("team/detached");
    add_detached_worktree(&fixture.bare, &path, fixture.main);
    let checkout = Checkout {
        path: path.clone(),
        branch: None,
        commit: fixture.main.to_string(),
    };
    assert_eq!(fixture.verify(checkout.clone()).await?, checkout);
    set_head_branch(&path, "main");
    assert!(fixture.verify(checkout).await.is_err());
    Ok(())
}

#[tokio::test]
async fn only_registered_sources_with_the_matching_bare_root_marker_can_create() -> Result<()> {
    let fixture = Fixture::new()?;
    let ordinary = fixture.root.join("ordinary");
    init_repository(&ordinary);
    assert!(worktree::list(&fixture.store, ordinary).await.is_err());
    let request = fixture.create("topic");
    fs::write(fixture.root.join(".git"), "gitdir: ./ordinary/.git\n")?;
    let error = request
        .run(&fixture.store, &fixture.writer)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("root .git file"), "{error}");
    assert!(!fixture.root.join("topic").exists());
    Ok(())
}
