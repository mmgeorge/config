use std::collections::HashMap;
use std::fs;
use std::io::{Read, Seek, Write};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};

/// Protect one state directory from cleanup while objects are in use.
pub trait ObjectLease: Send + Sync + 'static {
    /// Get the state directory protected for the lifetime of this guard.
    fn directory(&self) -> &Path;
}

/// Share immutable checkpoint bytes and hold the lease through the last clone.
#[derive(Clone)]
pub struct ObjectStore {
    shared: Arc<ObjectStorage>,
}

struct ObjectStorage {
    root: PathBuf,
    cache: Mutex<HashMap<(PathBuf, String), SourceCapture>>,
    baseline: Mutex<HashMap<String, String>>,
    lease: Box<dyn ObjectLease>,
}

struct SourceCapture {
    stamp: FileStamp,
    object_id: String,
    unchanged: bool,
}

/// Identifies captured source bytes across replacement and metadata-preserving edits.
#[derive(Clone, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct FileStamp {
    length: u64,
    modified: std::time::SystemTime,
    created: Option<std::time::SystemTime>,
    readonly: bool,
    #[cfg(windows)]
    identity: Option<(u32, u64, i64)>,
    #[cfg(unix)]
    identity: (u64, u64, u32, i64, i64),
}

/// Records acquired bytes and whether their source version remains reusable.
pub(crate) struct FileCapture {
    /// Content override, absent when the bytes match the Git baseline.
    pub object_id: Option<String>,
    /// Source version for caching, absent when the file changed during its read.
    pub stamp: Option<FileStamp>,
}

impl ObjectStore {
    /// Share the caller's validated state directory and lifetime.
    pub fn with_lease(lease: impl ObjectLease) -> Result<Self> {
        let root = lease.directory().join("objects").join("sha256");
        fs::create_dir_all(&root)
            .with_context(|| format!("create Harness object directory {}", root.display()))?;
        Ok(Self {
            shared: Arc::new(ObjectStorage {
                lease: Box::new(lease),
                root,
                cache: Mutex::default(),
                baseline: Mutex::default(),
            }),
        })
    }

    /// Locate retained native objects inside the same leased state version.
    pub(crate) fn git_storage(&self) -> PathBuf {
        self.shared.root.with_file_name("git")
    }

    /// Publishes complete bytes without replacing an existing content identity.
    pub fn put(&self, content: &[u8]) -> Result<String> {
        let object_id = crate::digest(content);
        let path = self.path(&object_id)?;
        let directory = path.parent().context("object directory is missing")?;
        fs::create_dir_all(directory)?;
        if path.exists() {
            self.verify(&object_id)?;
            return Ok(object_id);
        }
        let mut temporary = tempfile::NamedTempFile::new_in(directory)?;
        temporary.write_all(content)?;
        self.publish(temporary, object_id)
    }

    /// Captures a regular file with bounded buffers and rejects observed changes during acquisition.
    pub fn put_file(&self, source: &Path) -> Result<String> {
        let mut file = fs::File::open(source)
            .with_context(|| format!("open checkpoint source {}", source.display()))?;
        let before = handle_stamp(&file)?;
        ensure!(
            before == source_stamp(source)?,
            "checkpoint source changed before acquisition"
        );
        let mut temporary = tempfile::NamedTempFile::new_in(&self.shared.root)?;
        let object_id = copy_exact(&mut file, &mut temporary, before.length)?;
        ensure!(
            before == handle_stamp(&file)? && before == source_stamp(source)?,
            "checkpoint source changed during acquisition"
        );
        self.publish(temporary, object_id)
    }

    /// Reads current bytes to EOF once and publishes only deviations from the Git baseline.
    /// Exclude files containing NUL in the first 8 KiB during the existing read.
    /// Concurrent edits disable reuse rather than failing the capture.
    pub(crate) fn capture_file(
        &self,
        source: &Path,
        root: &Path,
        baseline: Option<&forge_git::checkpoint::BaseFile>,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Option<FileCapture>> {
        let stamp = source_stamp(source)?;
        let baseline_key = baseline
            .map(serde_json::to_string)
            .transpose()?
            .unwrap_or_default();
        let cache_key = (source.to_owned(), baseline_key);
        if let Some(captured) = self
            .shared
            .cache
            .lock()
            .map_err(|_| anyhow::anyhow!("checkpoint cache poisoned"))?
            .get(&cache_key)
            && captured.stamp == stamp
            && (captured.unchanged || self.path(&captured.object_id)?.is_file())
        {
            return Ok(Some(FileCapture {
                object_id: (!captured.unchanged).then(|| captured.object_id.clone()),
                stamp: Some(stamp),
            }));
        }
        let mut input = fs::File::open(source)?;
        let opened = handle_stamp(&input)?;
        let mut temporary = tempfile::NamedTempFile::new_in(&self.shared.root)?;
        let mut digest = Sha256::new();
        let mut buffer = [0; 64 * 1024];
        let mut sniffed = 0;
        loop {
            check()?;
            let length = match input.read(&mut buffer) {
                Ok(0) => break,
                Ok(length) => length,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(error) => return Err(error.into()),
            };
            let probe = length.min(8192 - sniffed);
            if buffer[..probe].contains(&0) {
                return Ok(None);
            }
            sniffed += probe;
            temporary.write_all(&buffer[..length])?;
            digest.update(&buffer[..length]);
        }
        let identity = hex::encode(digest.finalize());
        let reusable = stamp == opened
            && handle_stamp(&input).is_ok_and(|current| current == opened)
            && source_stamp(source).is_ok_and(|current| current == opened);
        let unchanged = match baseline {
            Some(baseline) => self.matches_baseline(root, baseline, &identity)?,
            None => false,
        };
        if !unchanged {
            self.publish(temporary, identity.clone())?;
        }
        let mut cache = self
            .shared
            .cache
            .lock()
            .map_err(|_| anyhow::anyhow!("checkpoint cache poisoned"))?;
        if cache.len() >= 65536 {
            cache.clear();
        }
        if reusable {
            cache.insert(
                cache_key,
                SourceCapture {
                    stamp: stamp.clone(),
                    object_id: identity.clone(),
                    unchanged,
                },
            );
        } else {
            cache.remove(&cache_key);
        }
        Ok(Some(FileCapture {
            object_id: (!unchanged).then_some(identity),
            stamp: reusable.then_some(stamp),
        }))
    }

    /// Compares a captured identity with an immutable Git blob without repeatedly reading that blob.
    pub(crate) fn matches_baseline(
        &self,
        root: &Path,
        baseline: &forge_git::checkpoint::BaseFile,
        identity: &str,
    ) -> Result<bool> {
        Ok(self.baseline_identity(root, baseline)? == identity)
    }

    /// Identify Git content, treating a gitlink as a commit pointer rather than a blob.
    pub(crate) fn baseline_identity(
        &self,
        root: &Path,
        baseline: &forge_git::checkpoint::BaseFile,
    ) -> Result<String> {
        if baseline.mode == 0o160000 {
            return Ok(crate::digest(baseline.object_id.as_bytes()));
        }
        let key = serde_json::to_string(baseline)?;
        if let Some(digest) = self
            .shared
            .baseline
            .lock()
            .map_err(|_| anyhow::anyhow!("baseline cache poisoned"))?
            .get(&key)
        {
            return Ok(digest.clone());
        }
        let mut digest_writer = DigestWriter {
            output: std::io::sink(),
            digest: Sha256::new(),
        };
        forge_git::checkpoint::write_blob(root, baseline, &mut digest_writer)?;
        let digest = hex::encode(digest_writer.digest.finalize());
        let mut cache = self
            .shared
            .baseline
            .lock()
            .map_err(|_| anyhow::anyhow!("baseline cache poisoned"))?;
        if cache.len() >= 65536 {
            cache.clear();
        }
        cache.insert(key, digest.clone());
        Ok(digest)
    }

    /// Publishes an existing Git source through a bounded writer without an object-sized copy.
    pub(crate) fn put_git(
        &self,
        root: &Path,
        source: &forge_git::checkpoint::BaseFile,
    ) -> Result<String> {
        let temporary = tempfile::NamedTempFile::new_in(&self.shared.root)?;
        let mut writer = DigestWriter {
            output: temporary,
            digest: Sha256::new(),
        };
        forge_git::checkpoint::write_blob(root, source, &mut writer)?;
        self.publish(writer.output, hex::encode(writer.digest.finalize()))
    }

    /// Locates session-owned recovery records beside immutable content objects.
    pub(crate) fn recovery_root(&self) -> PathBuf {
        self.shared.lease.directory().join("restore")
    }

    fn publish(&self, temporary: tempfile::NamedTempFile, object_id: String) -> Result<String> {
        let path = self.path(&object_id)?;
        fs::create_dir_all(path.parent().context("object directory is missing")?)?;
        temporary.as_file().sync_all()?;
        match temporary.persist_noclobber(&path) {
            Ok(_) => {}
            Err(error) if error.error.kind() == std::io::ErrorKind::AlreadyExists => {
                self.verify(&object_id)?;
            }
            Err(error) => {
                return Err(error.error)
                    .with_context(|| format!("publish Harness object {}", path.display()));
            }
        }
        Ok(object_id)
    }

    /// Load verified bytes from an immutable object, rejecting observed changes.
    pub fn get(&self, object_id: &str) -> Result<Vec<u8>> {
        let path = self.path(object_id)?;
        read_immutable_file(&path, object_id, &mut || Ok(()))
    }

    /// Verifies bytes before atomically replacing the destination from a same-directory temporary file.
    /// The caller owns path validation, mutation admission, and recovery journaling.
    pub fn restore_file(&self, object_id: &str, destination: &Path) -> Result<()> {
        let path = self.path(object_id)?;
        let mut source = fs::File::open(&path)
            .with_context(|| format!("open Harness object {}", path.display()))?;
        let before = file_stamp(&source.metadata()?)?;
        let mut verified = tempfile::NamedTempFile::new_in(&self.shared.root)?;
        ensure!(
            copy_exact(&mut source, &mut verified, before.length)?.eq_ignore_ascii_case(object_id),
            "Harness object digest mismatch: {object_id}"
        );
        ensure!(
            before == file_stamp(&source.metadata()?)?,
            "Harness object changed during restoration preparation"
        );
        verified.rewind()?;
        let parent = destination
            .parent()
            .context("rollback destination has no parent")?;
        fs::create_dir_all(parent)?;
        let mut output = tempfile::NamedTempFile::new_in(parent)?;
        ensure!(
            copy_exact(&mut verified, &mut output, before.length)?.eq_ignore_ascii_case(object_id),
            "verified rollback bytes changed during restoration"
        );
        match fs::symlink_metadata(destination) {
            Ok(metadata) if metadata.is_file() => {
                output.as_file().set_permissions(metadata.permissions())?;
            }
            Ok(_) => {}
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(error).context("read rollback destination permissions"),
        }
        output.as_file().sync_all()?;
        output
            .persist(destination)
            .map_err(|error| error.error)
            .with_context(|| format!("replace rollback destination {}", destination.display()))?;
        Ok(())
    }

    /// Locate an immutable object for internal streaming reads after validating its identity.
    pub(crate) fn path(&self, object_id: &str) -> Result<PathBuf> {
        object_path(&self.shared.root, object_id)
    }

    /// Validates stored bytes without allocating an object-sized buffer or changing workspace files.
    pub fn verify(&self, object_id: &str) -> Result<()> {
        let path = self.path(object_id)?;
        verify_immutable_file(&path, object_id, &mut || Ok(()))
    }
}

/// Locate a validated object in the SHA-256 directory held by a reader or idle collector.
pub fn object_path(root: &Path, object_id: &str) -> Result<PathBuf> {
    ensure!(
        object_id.len() == 64 && object_id.bytes().all(|byte| byte.is_ascii_hexdigit()),
        "invalid Harness object identifier"
    );
    Ok(root.join(&object_id[..2]).join(&object_id[2..]))
}

/// Read verified bytes from a path protected by the caller's state lease.
pub fn read_immutable_file(
    path: &Path,
    object_id: &str,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<u8>> {
    let mut source =
        fs::File::open(path).with_context(|| format!("open Harness object {}", path.display()))?;
    let before = file_stamp(&source.metadata()?)?;
    let length = usize::try_from(before.length).context("object length exceeds address space")?;
    let mut content = Vec::new();
    content.try_reserve_exact(length)?;
    ensure!(
        copy_checked(&mut source, &mut content, before.length, check)?
            .eq_ignore_ascii_case(object_id),
        "Harness object digest mismatch: {object_id}"
    );
    ensure!(
        before == file_stamp(&source.metadata()?)?,
        "Harness object changed during retrieval"
    );
    Ok(content)
}

/// Verify a protected object's bytes without allocating its contents.
pub fn verify_immutable_file(
    path: &Path,
    object_id: &str,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    let mut file = fs::File::open(path)?;
    let before = file_stamp(&file.metadata()?)?;
    ensure!(
        copy_checked(&mut file, &mut std::io::sink(), before.length, check)?
            .eq_ignore_ascii_case(object_id),
        "Harness object digest mismatch: {object_id}"
    );
    ensure!(
        before == file_stamp(&file.metadata()?)?,
        "Harness object changed during verification"
    );
    Ok(())
}

struct DigestWriter<Output> {
    output: Output,
    digest: Sha256,
}

impl<Output: Write> Write for DigestWriter<Output> {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        let count = self.output.write(bytes)?;
        self.digest.update(&bytes[..count]);
        Ok(count)
    }
    fn flush(&mut self) -> std::io::Result<()> {
        self.output.flush()
    }
}

fn file_stamp(metadata: &fs::Metadata) -> Result<FileStamp> {
    ensure!(
        metadata.is_file(),
        "checkpoint source is not a regular file"
    );
    Ok(FileStamp {
        length: metadata.len(),
        modified: metadata.modified()?,
        created: metadata.created().ok(),
        readonly: metadata.permissions().readonly(),
        #[cfg(windows)]
        identity: None,
        #[cfg(unix)]
        identity: {
            use std::os::unix::fs::MetadataExt;
            (
                metadata.dev(),
                metadata.ino(),
                metadata.mode(),
                metadata.ctime(),
                metadata.ctime_nsec(),
            )
        },
    })
}

/// Reads file identity and timestamps, rejecting missing or nonregular sources.
pub fn source_stamp(path: &Path) -> Result<FileStamp> {
    #[cfg(unix)]
    {
        // lstat supplies inode and change time without opening the file on the reuse path.
        file_stamp(&fs::symlink_metadata(path)?)
    }
    #[cfg(not(unix))]
    {
        ensure!(
            fs::symlink_metadata(path)?.is_file(),
            "checkpoint source is no longer a regular file"
        );
        let stamp = handle_stamp(&fs::File::open(path)?)?;
        ensure!(
            fs::symlink_metadata(path)?.is_file(),
            "checkpoint source changed kind during acquisition"
        );
        Ok(stamp)
    }
}

/// Stamp the same regular-file metadata used to select a staged source.
pub(crate) fn source_stamp_from_metadata(
    path: &Path,
    metadata: &fs::Metadata,
) -> Result<Option<FileStamp>> {
    let observed = file_stamp(metadata)?;
    #[cfg(unix)]
    {
        let _ = path;
        Ok(Some(observed))
    }
    #[cfg(not(unix))]
    {
        let stamp = source_stamp(path)?;
        let mut metadata_stamp = stamp.clone();
        #[cfg(windows)]
        {
            metadata_stamp.identity = None;
        }
        Ok((metadata_stamp == observed).then_some(stamp))
    }
}

pub fn handle_stamp(file: &fs::File) -> Result<FileStamp> {
    #[allow(unused_mut)]
    let mut stamp = file_stamp(&file.metadata()?)?;
    #[cfg(windows)]
    {
        use std::os::windows::io::AsRawHandle;
        use windows::Win32::{
            Foundation::HANDLE,
            Storage::FileSystem::{
                BY_HANDLE_FILE_INFORMATION, FILE_BASIC_INFO, FileBasicInfo,
                GetFileInformationByHandle, GetFileInformationByHandleEx,
            },
        };
        let mut identity = BY_HANDLE_FILE_INFORMATION::default();
        let mut basic = FILE_BASIC_INFO::default();
        unsafe {
            let handle = HANDLE(file.as_raw_handle());
            GetFileInformationByHandle(handle, &mut identity)?;
            GetFileInformationByHandleEx(
                handle,
                FileBasicInfo,
                (&mut basic as *mut FILE_BASIC_INFO).cast(),
                std::mem::size_of::<FILE_BASIC_INFO>() as u32,
            )?;
        }
        stamp.identity = Some((
            identity.dwVolumeSerialNumber,
            (u64::from(identity.nFileIndexHigh) << 32) | u64::from(identity.nFileIndexLow),
            basic.ChangeTime,
        ));
    }
    Ok(stamp)
}

fn copy_exact(reader: &mut impl Read, writer: &mut impl Write, length: u64) -> Result<String> {
    copy_checked(reader, writer, length, &mut || Ok(()))
}

fn copy_checked(
    reader: &mut impl Read,
    writer: &mut impl Write,
    length: u64,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<String> {
    let mut buffer = [0; 64 * 1024];
    let mut remaining = length;
    let mut digest = Sha256::new();
    while remaining > 0 {
        check()?;
        let count = remaining.min(buffer.len() as u64) as usize;
        reader
            .read_exact(&mut buffer[..count])
            .context("checkpoint source shortened during acquisition")?;
        writer.write_all(&buffer[..count])?;
        digest.update(&buffer[..count]);
        remaining -= count as u64;
    }
    loop {
        match reader.read(&mut buffer[..1]) {
            Ok(0) => break,
            Ok(_) => anyhow::bail!("checkpoint source grew during acquisition"),
            Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(error) => return Err(error.into()),
        }
    }
    Ok(hex::encode(digest.finalize()))
}

#[cfg(test)]
mod tests {
    use super::*;

    impl ObjectLease for Arc<tempfile::TempDir> {
        fn directory(&self) -> &Path {
            self.path()
        }
    }

    #[test]
    fn last_store_clone_releases_the_leased_object_directory() {
        let lease = Arc::new(tempfile::tempdir().unwrap());
        let directory = lease.path().to_path_buf();
        let store = ObjectStore::with_lease(lease).unwrap();
        let reader = store.clone();
        let key = store.put(b"abc").unwrap();
        assert_eq!(
            key,
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        drop(store);
        assert_eq!(reader.get(&key).unwrap(), b"abc");
        drop(reader);
        assert!(!directory.exists());
    }

    #[test]
    fn concurrent_publication_retains_one_complete_object() {
        let directory = Arc::new(tempfile::tempdir().unwrap());
        let objects = ObjectStore::with_lease(Arc::clone(&directory)).unwrap();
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
        let path = objects.path(&identities[0]).unwrap();
        assert_eq!(fs::read_dir(path.parent().unwrap()).unwrap().count(), 1);
    }

    #[test]
    fn corrupt_objects_leave_restore_destinations_untouched_and_remove_temporary_files() {
        let directory = Arc::new(tempfile::tempdir().unwrap());
        let objects = ObjectStore::with_lease(Arc::clone(&directory)).unwrap();
        let identity = objects.put(b"valid").unwrap();
        fs::write(objects.path(&identity).unwrap(), b"wrong").unwrap();
        let destination = directory.path().join("destination");
        fs::write(&destination, b"keep this").unwrap();
        assert!(objects.restore_file(&identity, &destination).is_err());
        assert_eq!(fs::read(&destination).unwrap(), b"keep this");
        let absent = directory.path().join("absent");
        assert!(objects.restore_file(&identity, &absent).is_err());
        assert!(!absent.exists());
        assert!(
            fs::read_dir(&objects.shared.root)
                .unwrap()
                .all(|entry| entry.unwrap().file_type().unwrap().is_dir())
        );
    }

    #[cfg(unix)]
    #[test]
    fn streamed_restore_preserves_existing_executable_permissions() {
        use std::os::unix::fs::PermissionsExt;
        let directory = Arc::new(tempfile::tempdir().unwrap());
        let objects = ObjectStore::with_lease(Arc::clone(&directory)).unwrap();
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
}
