use super::Lease;
use forge_checkpoint::{ObjectStore, object_path};
use forge_git::test_support::{
    init_repository, init_sha256_repository, resolve_revision, set_reference, write_blob,
    write_commit,
};
use std::{fs, sync::Arc};

#[test]
fn status_snapshots_share_a_private_blob_and_reopen_without_the_worktree() {
    let directory = Arc::new(tempfile::tempdir().unwrap());
    let content = b"captured index line\r\nsecond line";
    for initialize in [init_repository, init_sha256_repository] {
        let workspace = tempfile::tempdir().unwrap();
        let repository = initialize(workspace.path());
        let private = directory
            .path()
            .join("objects/git")
            .join(repository.object_hash().to_string());
        let objects = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
        let first = objects.put_status_blob(workspace.path(), content).unwrap();
        let reference = format!("refs/forge/status/{first}");
        let id = resolve_revision(&private, &reference);
        assert_eq!(first, id.to_string());
        assert!(!repository.has_object(id));
        assert!(
            repository
                .try_find_reference(reference.as_str())
                .unwrap()
                .is_none()
        );

        let other = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
        assert_eq!(
            other.put_status_blob(workspace.path(), content).unwrap(),
            first
        );
        let next = other
            .put_status_blob(workspace.path(), b"modified")
            .unwrap();
        drop((other, objects, repository));
        workspace.close().unwrap();

        let reopened = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
        assert_eq!(reopened.read_status_blob(&first).unwrap(), content);
        assert_eq!(reopened.read_status_blob(&next).unwrap(), b"modified");
    }
}

#[test]
fn status_reads_reject_arbitrary_objects_and_misdirected_refs() {
    let directory = Arc::new(tempfile::tempdir().unwrap());
    let workspace = tempfile::tempdir().unwrap();
    let repository = init_repository(workspace.path());
    let private = directory
        .path()
        .join("objects/git")
        .join(repository.object_hash().to_string());
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
    let snapshot = objects
        .put_status_blob(workspace.path(), b"selected")
        .unwrap();
    let unrelated = write_blob(&private, b"unrelated checkpoint");
    assert!(objects.read_status_blob(&unrelated.to_string()).is_err());
    assert!(
        objects
            .read_status_blob("refs/forge/status/../../HEAD")
            .is_err()
    );
    assert!(objects.read_status_blob(&snapshot[..8]).is_err());
    set_reference(
        &private,
        &format!("refs/forge/status/{snapshot}"),
        unrelated,
    );
    assert!(objects.read_status_blob(&snapshot).is_err());
    let commit = write_commit(
        &private,
        repository.empty_tree().id().detach(),
        &[],
        "fixture",
    );
    set_reference(&private, &format!("refs/forge/status/{commit}"), commit);
    assert!(objects.read_status_blob(&commit.to_string()).is_err());
}

#[test]
fn last_store_clone_releases_the_leased_object_directory() {
    let lease = Arc::new(tempfile::tempdir().unwrap());
    let directory = lease.path().to_path_buf();
    let store = ObjectStore::with_lease(Lease(lease)).unwrap();
    let reader = store.clone();
    let key = store.put(b"abc").unwrap();
    drop(store);
    assert_eq!(reader.get(&key).unwrap(), b"abc");
    drop(reader);
    assert!(!directory.exists());
}

#[test]
fn concurrent_publication_retains_one_complete_object() {
    let directory = Arc::new(tempfile::tempdir().unwrap());
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
    let content = vec![42; 256 * 1024];
    let source = directory.path().join("source.bin");
    fs::write(&source, &content).unwrap();
    let barrier = std::sync::Barrier::new(4);
    let identities = std::thread::scope(|scope| {
        let workers: Vec<_> = (0..4)
            .map(|_| {
                scope.spawn(|| {
                    barrier.wait();
                    objects.put_file(&source).unwrap()
                })
            })
            .collect();
        workers
            .into_iter()
            .map(|worker| worker.join().unwrap())
            .collect::<Vec<_>>()
    });
    assert!(identities.iter().all(|identity| identity == &identities[0]));
    assert_eq!(objects.get(&identities[0]).unwrap(), content);
}

#[test]
fn corrupt_objects_leave_restore_destinations_untouched_and_remove_temporary_files() {
    let directory = Arc::new(tempfile::tempdir().unwrap());
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
    let identity = objects.put(b"valid").unwrap();
    fs::write(
        object_path(&directory.path().join("objects/sha256"), &identity).unwrap(),
        b"wrong",
    )
    .unwrap();
    let destination = directory.path().join("destination");
    fs::write(&destination, b"keep this").unwrap();
    assert!(objects.restore_file(&identity, &destination).is_err());
    assert_eq!(fs::read(&destination).unwrap(), b"keep this");
    let absent = directory.path().join("absent");
    assert!(objects.restore_file(&identity, &absent).is_err());
    assert!(!absent.exists());
    assert!(
        fs::read_dir(directory.path().join("objects/sha256"))
            .unwrap()
            .all(|entry| entry.unwrap().file_type().unwrap().is_dir())
    );
}

#[cfg(unix)]
#[test]
fn streamed_restore_preserves_existing_executable_permissions() {
    use std::os::unix::fs::PermissionsExt;
    let directory = Arc::new(tempfile::tempdir().unwrap());
    let objects = ObjectStore::with_lease(Lease(Arc::clone(&directory))).unwrap();
    let identity = objects.put(b"restored executable\n").unwrap();
    let destination = directory.path().join("executable");
    fs::write(&destination, b"previous").unwrap();
    fs::set_permissions(&destination, fs::Permissions::from_mode(0o755)).unwrap();
    objects.restore_file(&identity, &destination).unwrap();
    assert_eq!(
        fs::metadata(destination).unwrap().permissions().mode() & 0o777,
        0o755
    );
}
