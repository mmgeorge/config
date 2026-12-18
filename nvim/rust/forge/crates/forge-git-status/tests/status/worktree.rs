use std::{fs, path::PathBuf, sync::Arc};

use forge_git::{
    error::Result,
    store::RepositoryStore,
    test_support::{
        add_detached_worktree, commit_index, head_commit, init_bare_repository, init_repository,
        set_config, set_head_branch, set_identity, set_reference, set_symbolic_reference, stage,
        write_commit, write_index_tree,
    },
    worktree::{self, Base, Checkout, CopyPaths, Create, Removal, Remove},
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
            mode: Default::default(),
        }
    }

    fn copy_request(&self, paths: &[&str]) -> CopyPaths {
        let path = self.root.join("team/topic");
        add_detached_worktree(&self.bare, &path, self.remote);
        CopyPaths {
            root: self.root.clone(),
            checkout: Checkout {
                path,
                branch: None,
                commit: self.remote.to_string(),
            },
            copy_paths: paths.iter().map(|path| (*path).to_owned()).collect(),
        }
    }

    fn removal(&self) -> Remove {
        Remove {
            source: self.root.clone(),
            root: self.root.clone(),
            checkout: Checkout {
                path: self.source.clone(),
                branch: Some("main".into()),
                commit: self.main.to_string(),
            },
            confirmation: None,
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
async fn copy_paths_preserve_file_times_and_skip_unlisted_missing_and_existing_paths() -> Result<()>
{
    let fixture = Fixture::new()?;
    let request =
        fixture.copy_request(&["Cargo.lock", "target/debug/build", "missing", "existing"]);
    let output = request.checkout.path.clone();
    let build = fixture.source.join("target/debug/build");
    fs::create_dir_all(build.join("one/artifacts"))?;
    let modified = std::time::UNIX_EPOCH + std::time::Duration::from_secs(1_700_000_000);
    fs::File::create(build.join("one/artifacts/.stamp"))?.set_modified(modified)?;
    fs::write(build.join("two"), "compiled")?;
    fs::write(fixture.source.join("target/debug/incremental"), "omit")?;
    fs::write(fixture.source.join("Cargo.lock"), "dependencies")?;
    fs::write(fixture.source.join("existing"), "original")?;
    fs::write(output.join("existing"), "keep")?;
    request.run(&fixture.store, &fixture.writer).await?;
    assert_eq!(fs::read(output.join("Cargo.lock"))?, b"dependencies");
    assert_eq!(fs::read(output.join("existing"))?, b"keep");
    assert!(!output.join("missing").exists());
    assert!(!output.join("target/debug/incremental").exists());
    let copied = output.join("target/debug/build");
    assert_eq!(
        fs::metadata(copied.join("one/artifacts/.stamp"))?.modified()?,
        modified
    );
    fs::write(copied.join("two"), "changed")?;
    assert_eq!(fs::read(build.join("two"))?, b"compiled");
    Ok(())
}

#[tokio::test]
async fn copy_paths_use_master_when_main_is_not_checked_out() -> Result<()> {
    let fixture = Fixture::new()?;
    let request = fixture.copy_request(&["Cargo.lock"]);
    set_reference(&fixture.bare, "refs/heads/master", fixture.main);
    set_head_branch(&fixture.source, "master");
    fs::write(fixture.source.join("Cargo.lock"), "master")?;
    let checkout = request.run(&fixture.store, &fixture.writer).await?;
    assert_eq!(fs::read(checkout.path.join("Cargo.lock"))?, b"master");
    Ok(())
}

#[tokio::test]
async fn copy_paths_skip_an_unavailable_main_and_master() -> Result<()> {
    let fixture = Fixture::new()?;
    let request = fixture.copy_request(&["Cargo.lock"]);
    set_reference(&fixture.bare, "refs/heads/topic", fixture.main);
    set_head_branch(&fixture.source, "topic");
    fs::write(fixture.source.join("Cargo.lock"), "other checkout")?;
    let checkout = request.run(&fixture.store, &fixture.writer).await?;
    assert!(!checkout.path.join("Cargo.lock").exists());
    Ok(())
}

#[cfg(unix)]
#[tokio::test]
async fn copy_paths_never_follow_source_or_destination_links() -> Result<()> {
    let fixture = Fixture::new()?;
    let request = fixture.copy_request(&["target/build"]);
    let external = tempfile::tempdir()?;
    let target = fixture.source.join("target");
    std::os::unix::fs::symlink(external.path(), &target)?;
    assert!(
        request
            .clone()
            .run(&fixture.store, &fixture.writer)
            .await
            .is_err()
    );
    fs::remove_file(&target)?;
    fs::create_dir(&target)?;
    fs::write(target.join("build"), "compiled")?;
    std::os::unix::fs::symlink(external.path(), request.checkout.path.join("target"))?;
    assert!(request.run(&fixture.store, &fixture.writer).await.is_err());
    assert!(!external.path().join("build").exists());
    Ok(())
}

#[tokio::test]
async fn copy_paths_reject_escapes_and_stale_destinations_before_copying() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut request = fixture.copy_request(&["Cargo.lock"]);
    fs::write(fixture.source.join("Cargo.lock"), "private")?;
    for path in ["../escape", "/absolute", ".git/config", "a/../b"] {
        let mut invalid = request.clone();
        invalid.copy_paths.push(path.into());
        assert!(invalid.run(&fixture.store, &fixture.writer).await.is_err());
    }
    request.checkout.commit = fixture.main.to_string();
    let output = request.checkout.path.clone();
    assert!(request.run(&fixture.store, &fixture.writer).await.is_err());
    assert!(!output.join("Cargo.lock").exists());
    Ok(())
}

#[tokio::test]
async fn failed_copy_discards_staging_and_retry_keeps_completed_paths() -> Result<()> {
    let fixture = Fixture::new()?;
    let request = fixture.copy_request(&["Cargo.lock", "build"]);
    let output = request.checkout.path.clone();
    fs::write(fixture.source.join("Cargo.lock"), "first")?;
    fs::create_dir(fixture.source.join("build"))?;
    fs::write(fixture.source.join("build/ok"), "compiled")?;
    let blocked = fixture.source.join("build/.git");
    fs::write(&blocked, "nested repository")?;
    assert!(
        request
            .clone()
            .run(&fixture.store, &fixture.writer)
            .await
            .is_err()
    );
    assert!(!output.join("build").exists());
    fs::remove_file(blocked)?;
    fs::write(fixture.source.join("Cargo.lock"), "second")?;
    request.run(&fixture.store, &fixture.writer).await?;
    assert_eq!(fs::read(output.join("Cargo.lock"))?, b"first");
    assert_eq!(fs::read(output.join("build/ok"))?, b"compiled");
    Ok(())
}

#[tokio::test]
async fn root_picker_lists_and_verifies_linked_checkouts_without_a_source_checkout() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut list = worktree::list(&fixture.store, fixture.root.clone()).await?;
    assert_eq!(list.source, fixture.root);
    assert!(list.bases.is_empty());
    assert!(list.tips.is_empty());
    assert_eq!(list.checkouts.len(), 1);
    let checkout = list.checkouts.pop().unwrap();
    assert_eq!(checkout.path, fixture.source);
    let verify = || {
        worktree::verify(
            &fixture.store,
            list.source.clone(),
            list.root.clone(),
            list.source.clone(),
            checkout.clone(),
        )
    };
    assert_eq!(verify().await?, checkout);
    fs::remove_file(fixture.root.join(".git"))?;
    assert!(verify().await.is_err());
    Ok(())
}

#[tokio::test]
async fn linked_picker_omits_bare_storage_tags_symbolic_aliases_and_prunable_entries() -> Result<()>
{
    let fixture = Fixture::new()?;
    set_config(
        &fixture.bare,
        r#"remote "origin""#,
        "url",
        "https://example.invalid/repo",
    );
    set_config(
        &fixture.bare,
        r#"remote "origin""#,
        "fetch",
        "+refs/heads/*:refs/remotes/origin/*",
    );
    set_config(&fixture.bare, r#"branch "main""#, "remote", "origin");
    set_config(
        &fixture.bare,
        r#"branch "main""#,
        "merge",
        "refs/heads/main",
    );
    let nested = fixture.root.join("team/previous");
    add_detached_worktree(&fixture.bare, &nested, fixture.remote);
    let missing = fixture.root.join("missing");
    add_detached_worktree(&fixture.bare, &missing, fixture.main);
    fs::remove_dir_all(missing)?;
    fs::create_dir(fixture.root.join(".forge"))?;
    fs::write(
        fixture.root.join(".forge/config.toml"),
        "[providers.example]\n[worktree]\nbranch_prefix = 'garden/'\nsetup = ['seed']\n\
         [worktree.symlink_paths]\n'.plants' = 'plants'\n",
    )?;
    let mut list = worktree::branches(&fixture.store, nested.clone()).await?;
    assert_eq!(list.source, nested);
    assert_eq!(list.root, fixture.root);
    assert_eq!(list.checkouts[0].path, fixture.source);
    assert_eq!(list.checkouts[1].path, list.source);
    let main = list.revisions.remove(&fixture.source).unwrap();
    assert_eq!(
        main.upstream.as_ref().unwrap().commit,
        fixture.remote.to_string()
    );
    let detached = list.revisions.remove(&nested).unwrap();
    assert!(detached.upstream.is_none());

    set_reference(&fixture.bare, "refs/remotes/origin/main", fixture.main);
    let refreshed = worktree::list(&fixture.store, nested.clone()).await?;
    assert_eq!(
        refreshed.revisions[&fixture.source]
            .upstream
            .as_ref()
            .unwrap()
            .commit,
        fixture.main.to_string()
    );

    list.root = "/ferrous".into();
    list.source = "/ferrous/team/previous".into();
    list.checkouts[0].path = "/ferrous/main".into();
    list.checkouts[1].path = list.source.clone();
    list.revisions.insert(list.checkouts[0].path.clone(), main);
    list.revisions.insert(list.source.clone(), detached);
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
async fn writer_previews_pushed_checkout_before_branch_deletion() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut request = worktree::DeleteBranch {
        root: fixture.root.clone(),
        source: fixture.source.clone(),
        base: Base { reference: "refs/heads/main".into(), commit: fixture.main.to_string() },
        confirmation: None,
    };
    let preview = request.clone().run(&fixture.store, &fixture.writer).await?;
    let Removal::Confirm { changes, confirmation } = preview else { panic!("missing preview") };
    assert_eq!(changes, ["Pushed tip"]);
    request.confirmation = Some(confirmation);
    assert!(request.run(&fixture.store, &fixture.writer).await.is_err());
    assert_eq!(head_commit(&fixture.source), fixture.main);
    Ok(())
}

#[tokio::test]
async fn writer_requires_consent_for_unpublished_branch() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut tip = fixture.main;
    for i in 1..=6 {
        tip = write_commit(&fixture.bare, write_index_tree(&fixture.bare), &[tip], &format!("local {i}"));
    }
    set_reference(&fixture.bare, "refs/heads/topic", tip);
    let mut request = worktree::DeleteBranch {
        root: fixture.root.clone(),
        source: fixture.source.clone(),
        base: Base { reference: "refs/heads/topic".into(), commit: tip.to_string() },
        confirmation: None,
    };
    let preview = request.clone().run(&fixture.store, &fixture.writer).await?;
    let Removal::Confirm { confirmation, changes } = preview else { panic!("deleted unpublished branch") };
    assert_eq!(changes[0], "Unpushed commits: 6");
    assert!(changes[1].ends_with("local 6"));
    assert!(changes[4].ends_with("local 3"));
    assert_eq!(changes[5], "  ...and 2 more");
    request.confirmation = Some(confirmation);
    request.run(&fixture.store, &fixture.writer).await?;
    assert!(!fixture.bare.join("refs/heads/topic").exists());
    Ok(())
}

#[tokio::test]
async fn writer_attaches_an_existing_local_branch_without_resetting_it() -> Result<()> {
    let fixture = Fixture::new()?;
    set_reference(&fixture.bare, "refs/heads/topic", fixture.remote);
    let mut request = fixture.create("topic");
    request.mode = forge_git::worktree::BranchMode::Local;
    request.base.reference = "refs/heads/topic".into();
    let checkout = request.run(&fixture.store, &fixture.writer).await?;
    assert_eq!(head_commit(&checkout.path), fixture.remote);
    assert_eq!(checkout.branch.as_deref(), Some("topic"));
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
async fn removal_protects_nested_registered_checkouts() -> Result<()> {
    let fixture = Fixture::new()?;
    let nested = fixture.source.join("nested");
    add_detached_worktree(&fixture.bare, &nested, fixture.remote);
    let error = fixture
        .removal()
        .run(&fixture.store, &fixture.writer)
        .await
        .unwrap_err();
    assert!(
        error.to_string().contains("containing another checkout"),
        "{error}"
    );
    assert!(nested.join(".git").is_file());
    Ok(())
}

#[tokio::test]
async fn removal_keeps_the_branch_and_refuses_the_invoking_checkout() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut current = fixture.removal();
    current.source = fixture.source.clone();
    assert!(current.run(&fixture.store, &fixture.writer).await.is_err());
    let mut request = fixture.removal();
    let Removal::Confirm { confirmation, .. } = request.clone().run(&fixture.store, &fixture.writer).await?
    else { panic!("removed clean checkout without confirmation") };
    request.confirmation = Some(confirmation);
    let removed = request.run(&fixture.store, &fixture.writer).await?;
    assert!(matches!(removed, Removal::Removed));
    forge_test_support::protocol::assert_matches_recording("worktree-removed.json", &removed);
    assert!(!fixture.source.exists());
    let list = worktree::branches(&fixture.store, fixture.root.clone()).await?;
    assert!(list.checkouts.is_empty());
    assert!(
        list.bases
            .iter()
            .any(|base| base.reference == "refs/heads/main" && base.commit == fixture.main)
    );
    Ok(())
}

#[tokio::test]
async fn removal_requires_consent_for_exact_staged_unstaged_and_untracked_changes() -> Result<()> {
    let fixture = Fixture::new()?;
    fs::write(fixture.source.join("tracked"), "staged")?;
    stage(&fixture.source, &["tracked"]);
    fs::write(fixture.source.join("tracked"), "additional edits")?;
    let local = fixture.source.join("local");
    fs::write(&local, "one")?;
    let mut request = fixture.removal();
    let preview = request.clone().run(&fixture.store, &fixture.writer).await?;
    let Removal::Confirm {
        changes,
        confirmation,
    } = &preview
    else {
        panic!("deleted before consent")
    };
    assert_eq!(
        changes.as_slice(),
        [
            "Pushed tip",
            "Untracked  local",
            "Staged Added  tracked",
            "Unstaged Modified  tracked"
        ]
    );
    forge_test_support::protocol::assert_matches_recording_with_commits(
        "worktree-confirm.json",
        &preview,
        &[(confirmation, 'c')],
    );
    request.confirmation = Some(confirmation.clone());
    fs::write(&local, "two")?;
    assert!(
        request
            .clone()
            .run(&fixture.store, &fixture.writer)
            .await
            .is_err()
    );
    assert_eq!(fs::read(&local)?, b"two");
    fs::write(&local, "one")?;
    assert!(matches!(
        request.run(&fixture.store, &fixture.writer).await?,
        Removal::Removed
    ));
    assert!(!fixture.source.exists());
    Ok(())
}

#[tokio::test]
async fn shared_root_cannot_authorize_worktree_creation() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut request = fixture.create("topic");
    request.workspace = fixture.root.clone();
    request.source = fixture.root.clone();
    assert!(request.run(&fixture.store, &fixture.writer).await.is_err());
    assert!(!fixture.root.join("topic").exists());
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
