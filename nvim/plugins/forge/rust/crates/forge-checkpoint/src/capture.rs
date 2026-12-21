use forge_diff::source::DocumentPair;
use crate::error::{Context, Result};
use crate::objects::ObjectStore;
use std::collections::BTreeMap;
use std::fs;
use std::io::Write;
use std::path::PathBuf;
use std::sync::Arc;

use forge_diff::engine::DiffEngine;
use forge_diff::{write_file_header, write_unified};
use forge_git::coordinator::AdmissionGuard;
use forge_git::mutation::{MutationScope, OperationCompletion, OperationId};
use forge_git::read_pool::{BlockingReadPool, ReadCancellation};
use forge_git::repository::RepositoryState;
use forge_git::store::RepositoryStore;
use forge_syntax::source::{Representation, SourceError, SourceVersion};
use forge_syntax::workers::WorkPriority;

use super::manifest::ResolvedFile;
use super::manifest::{CheckpointFile, CheckpointRecord};
use super::restore::{RestoreJournal, RestorePreview};

#[derive(Clone)]
/// Owns Git-backed capture and a single reusable checkpoint for one worktree.
pub struct GitCheckpoint {
    workspace: PathBuf,
    cache: Arc<std::sync::Mutex<Option<Arc<CachedCheckpoint>>>>,
}

struct CachedCheckpoint {
    signature: forge_git::checkpoint::CheckpointSignature,
    record: CheckpointRecord,
    source: Vec<(PathBuf, crate::objects::FileStamp)>,
    #[cfg(windows)]
    link_kinds: Vec<(PathBuf, bool)>,
    references: BTreeMap<String, VerifiedReference>,
    complete: bool,
}

/// Remember the captured content reference alongside the file's metadata.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
struct VerifiedReference {
    stamp: crate::objects::FileStamp,
    file: super::manifest::Content,
}

/// Visit every immutable object the next capture may reuse from this cache.
pub fn visit_cached_objects(
    reader: impl std::io::Read,
    mut visit: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    let references: BTreeMap<String, VerifiedReference> = serde_json::from_reader(reader)?;
    for reference in references.values() {
        if let super::manifest::Content::Stored(object_id) = &reference.file {
            visit(object_id)?;
        }
    }
    Ok(())
}

impl CachedCheckpoint {
    fn unchanged(&self) -> bool {
        // Git reports identical link text as clean even when Windows changed the link kind.
        #[cfg(windows)]
        if !self.link_kinds.iter().all(|(path, directory)| {
            fs::symlink_metadata(path).is_ok_and(|metadata| {
                metadata.is_symlink()
                    && super::file_kind::is_directory_link(&metadata) == *directory
            })
        }) {
            return false;
        }
        self.source.iter().all(|(path, stamp)| {
            crate::objects::source_stamp(path).is_ok_and(|current| current == *stamp)
        })
    }
}

struct CheckpointCapture {
    checkpoint: GitCheckpoint,
    session_id: String,
    now_ms: i64,
    input_bytes: usize,
    // Dispose copied inputs before acknowledging their retained-byte receipt.
    admission: CaptureAdmission,
}

struct CaptureAdmission {
    repositories: Arc<RepositoryStore>,
    operation: OperationId,
    guard: Option<AdmissionGuard>,
}

impl CheckpointCapture {
    fn run(
        mut self,
        objects: &ObjectStore,
        cancellation: ReadCancellation,
    ) -> Result<(CheckpointRecord, Self)> {
        let result = self
            .checkpoint
            .capture_native(objects, &self.session_id, self.now_ms, || {
                self.check(&cancellation)
            })
            .and_then(|record| {
                self.check(&cancellation)?;
                Ok(record)
            });
        let completion = self
            .admission
            .guard
            .take()
            .context("checkpoint capture lost admission")?
            .finish(if result.is_ok() {
                OperationCompletion::Completed
            } else {
                OperationCompletion::Failed
            })
            .map_err(crate::CheckpointError::from);
        let secondary = completion.err().into_iter().collect();
        crate::CheckpointError::combine(result, secondary).map(|record| (record, self))
    }

    fn check(&self, cancellation: &ReadCancellation) -> Result<()> {
        cancellation.check()?;
        crate::error::ensure!(
            !self
                .admission
                .guard
                .as_ref()
                .context("checkpoint capture has no admission")?
                .cancellation_requested(),
            "checkpoint capture cancelled"
        );
        Ok(())
    }
}

impl Drop for CaptureAdmission {
    fn drop(&mut self) {
        // Capture only publishes immutable objects, so abandonment cannot leave a worktree mutation.
        if let Some(guard) = self.guard.take() {
            let _ = guard.finish(OperationCompletion::Failed);
        }
        let _ = self.repositories.writes.cancel(self.operation);
        self.repositories.writes.take_receipt(self.operation);
    }
}

impl GitCheckpoint {
    /// Applies a confirmed preview under repository mutation ownership.
    pub async fn apply_preview(
        self,
        repositories: Arc<RepositoryStore>,
        objects: ObjectStore,
        preview: RestorePreview,
        resume: bool,
    ) -> Result<RestoreJournal> {
        crate::error::ensure!(
            crate::same_workspace(&self.workspace.to_string_lossy(), &preview.workspace),
            "restore preview belongs to another worktree"
        );
        // Capture journal progress before waiting for repository serialization.
        // A queued restore must never inherit a different recovery operation.
        let expected_progress = RestoreJournal::progress(&objects, &preview.session_id)?;
        let repository = repositories
            .open(self.workspace.clone())
            .await?
            .context("restore repository is missing")?;
        let operation = repositories
            .writes
            .admit(checkpoint_scopes(&repository)?, preview.retained_bytes()?)?;
        let mut admission = CaptureAdmission {
            repositories: Arc::clone(&repositories),
            operation,
            guard: None,
        };
        admission.guard = Some(repositories.writes.wait_start(operation)?.await?);
        let waiter = RestoreWait {
            repositories: Arc::clone(&repositories),
            operation,
        };
        let result = tokio::task::spawn_blocking(move || {
            let result = (|| {
                let current_progress = RestoreJournal::progress(&objects, &preview.session_id)?;
                crate::error::ensure!(
                    current_progress == expected_progress,
                    "restore journal changed while waiting for repository ownership"
                );
                let retained_preview =
                    RestorePreview::load(&objects, &preview.session_id, &preview.id)?;
                crate::error::ensure!(
                    retained_preview == preview,
                    "restore preview changed while waiting for repository ownership"
                );
                preview.require_destination_repository()?;
                let mut journal = if resume {
                    let journal = RestoreJournal::load(&objects, &preview.session_id)?
                        .context("restore journal is missing")?;
                    crate::error::ensure!(
                        journal.preview.id == preview.id,
                        "restore journal changed"
                    );
                    journal
                } else {
                    if let Some(journal) = RestoreJournal::load(&objects, &preview.session_id)? {
                        crate::error::ensure!(
                            journal.state == super::restore::RestoreState::Complete
                                || preview.recovery_of.as_deref()
                                    == Some(journal.preview.id.as_str()),
                            "an interrupted restore requires recovery"
                        );
                        crate::error::ensure!(
                            journal.preview.id != preview.id,
                            "restore preview was already applied"
                        );
                    }
                    RestoreJournal::begin(&objects, preview)?
                };
                journal.apply(&objects, &mut || {
                    crate::error::ensure!(
                        !admission.guard.as_ref().unwrap().cancellation_requested(),
                        "restore cancelled; recovery required"
                    );
                    Ok(())
                })?;
                Ok(journal)
            })();
            let mut secondary = Vec::new();
            if let Err(error) = repository.invalidate() {
                secondary.push(
                    crate::CheckpointError::from(error).context("invalidate restored repository"),
                );
            }
            let completion = admission.guard.take().unwrap().finish(if result.is_ok() {
                OperationCompletion::Completed
            } else {
                OperationCompletion::Uncertain
            });
            if let Err(error) = completion {
                secondary
                    .push(crate::CheckpointError::from(error).context("settle restore receipt"));
            }
            crate::CheckpointError::combine(result, secondary)
        })
        .await
        .context("restore worker failed")?;
        drop(waiter);
        repositories.writes.take_receipt(operation);
        result
    }

    /// Build a checkpoint adapter for one exact worktree root.
    pub fn new(workspace: impl Into<PathBuf>) -> Self {
        Self {
            workspace: workspace.into(),
            cache: Arc::default(),
        }
    }

    fn file_path(&self, relative: &str) -> Result<PathBuf> {
        super::restore::checked_path(&self.workspace, relative)
    }
}

impl GitCheckpoint {
    /// Capture changed non-LFS files from Git's status inventory under shared repository admission.
    /// Concurrent workspace edits do not require a globally consistent snapshot or a retry.
    ///
    /// Discovery resolves the canonical worktree before admitting its index, file, and shared-ref
    /// scopes. Capacity and closure errors reject before checkpoint file acquisition. Observed
    /// repository invalidation rejects the result. Dropping the waiter requests cancellation and
    /// retains native ownership until acquisition exits. Cancellation can leave unreferenced
    /// immutable objects, but returns no checkpoint for publication. File I/O already in progress
    /// is not interrupted, while active Git children receive a termination request.
    pub async fn capture(
        &self,
        objects: &ObjectStore,
        repositories: &Arc<RepositoryStore>,
        session_id: &str,
        now_ms: i64,
    ) -> Result<CheckpointRecord> {
        let capture = self
            .admit_capture(Arc::clone(repositories), session_id.to_owned(), now_ms)
            .await?;
        let objects = objects.clone();
        let (record, _capture) = repositories
            .reads
            .submit(capture.input_bytes, move |cancellation| {
                Ok(capture.run(&objects, cancellation))
            })?
            .finish()
            .await??;
        Ok(record)
    }

    async fn admit_capture(
        &self,
        repositories: Arc<RepositoryStore>,
        session_id: String,
        now_ms: i64,
    ) -> Result<CheckpointCapture> {
        let repository = repositories
            .open(self.workspace.clone())
            .await?
            .context("checkpoint repository is missing")?;
        let checkpoint = Self {
            workspace: repository
                .identity
                .worktree_root
                .clone()
                .context("checkpoint requires a worktree")?,
            cache: Arc::clone(&self.cache),
        };
        let input_bytes = checkpoint
            .workspace
            .capacity()
            .checked_add(session_id.capacity())
            .context("checkpoint capture input size overflow")?;
        let operation = repositories
            .writes
            .admit(checkpoint_scopes(&repository)?, input_bytes)?;
        let mut capture = CheckpointCapture {
            checkpoint,
            session_id,
            now_ms,
            input_bytes,
            admission: CaptureAdmission {
                repositories: Arc::clone(&repositories),
                operation,
                guard: None,
            },
        };
        capture.admission.guard = Some(repositories.writes.wait_start(operation)?.await?);
        Ok(capture)
    }

    fn capture_native(
        &self,
        objects: &ObjectStore,
        session_id: &str,
        now_ms: i64,
        mut check: impl FnMut() -> Result<()>,
    ) -> Result<CheckpointRecord> {
        check()?;
        let signature = run_git_capture(&mut check, |check| {
            forge_git::checkpoint::signature(&self.workspace, check)
        })?;
        let previous = self
            .cache
            .lock()
            .map_err(|_| crate::CheckpointError::CachePoisoned)?
            .clone();
        if let Some(previous) = &previous
            && previous.complete
            && previous.signature == signature
            && previous.record.session_id == session_id
            && previous.unchanged()
        {
            check()?;
            return Ok(previous.record.clone());
        }
        let inventory = run_git_capture(&mut check, |check| {
            forge_git::checkpoint::inventory(&self.workspace, &signature, check)
        })?;
        let cache_dir = objects.git_storage().join("verified");
        let cache_path =
            cache_dir.join(crate::digest(self.workspace.as_os_str().as_encoded_bytes()));
        let disk_cache: BTreeMap<String, VerifiedReference> = if previous.is_none() {
            match fs::File::open(&cache_path) {
                Ok(file) => serde_json::from_reader(std::io::BufReader::new(file))?,
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => Default::default(),
                Err(error) => return Err(error.into()),
            }
        } else {
            Default::default()
        };
        let prior_refs = previous.as_ref().map_or(&disk_cache, |p| &p.references);
        let mut references = BTreeMap::new();
        let mut git_files = BTreeMap::new();
        let mut file = Vec::new();
        let mut deleted = inventory.missing.into_iter().collect::<Vec<_>>();
        let mut source = Vec::new();
        #[cfg(windows)]
        let mut link_kinds = Vec::new();
        let mut reusable = true;
        let mut excluded = inventory.excluded;
        for relative in &inventory.candidate {
            check()?;
            let path = self.file_path(relative)?;
            let metadata = match fs::symlink_metadata(&path) {
                Ok(metadata) => metadata,
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                    if inventory.base.contains_key(relative) {
                        deleted.push(relative.clone());
                    }
                    continue;
                }
                Err(error) => return Err(error.into()),
            };
            if metadata.is_dir() {
                if inventory
                    .base
                    .get(relative)
                    .is_some_and(|base| base.mode == 0o160000)
                {
                    continue;
                }
                if inventory.base.contains_key(relative) {
                    deleted.push(relative.clone());
                }
                continue;
            }
            let kind = super::file_kind::classify(&path, &metadata)?;
            if matches!(kind, super::file_kind::FileKind::Excluded) {
                excluded.insert(relative.clone());
                reusable = false;
                continue;
            }
            #[allow(unused_mut)]
            let mut mode = super::restore::file_mode(&metadata);
            #[cfg(windows)]
            if mode == 0o100644
                && inventory
                    .base
                    .get(relative)
                    .is_some_and(|base| base.mode == 0o100755)
            {
                mode = 0o100755;
            }
            let directory_link = super::file_kind::is_directory_link(&metadata);
            // Git cannot supply the directory bit, even when the target text is unchanged.
            let base = inventory.base.get(relative).filter(|base| {
                !directory_link && base.mode == mode && base.checkout.unsupported.is_none()
            });
            if metadata.is_file()
                && (prior_refs.contains_key(relative) || inventory.staged.contains_key(relative))
                && let Some(stamp) = crate::objects::source_stamp_from_metadata(&path, &metadata)?
            {
                use super::manifest::Content;
                let content =
                    if let Some(saved) = prior_refs.get(relative).filter(|r| r.stamp == stamp) {
                        Some(saved.file.clone())
                    } else if let Some(staged) = inventory.staged.get(relative) {
                        staged.unchanged_blob(&metadata, mode)?.map(Content::Git)
                    } else {
                        None
                    };
                if let Some(mut content) = content {
                    source.push((path.clone(), stamp.clone()));
                    match &mut content {
                        Content::Git(blob) => {
                            blob.mode = mode;
                            if base != Some(blob) {
                                git_files.insert(relative.clone(), blob.clone());
                            }
                        }
                        Content::Stored(id) => {
                            crate::error::ensure!(
                                objects.path(id)?.is_file(),
                                "cached raw checkpoint object is missing: {id}"
                            );
                            file.push(CheckpointFile {
                                directory_link,
                                path: relative.clone(),
                                object_id: id.clone(),
                                mode,
                            });
                        }
                    }
                    references.insert(
                        relative.clone(),
                        VerifiedReference {
                            stamp,
                            file: content,
                        },
                    );
                    continue;
                }
            }
            let identity = if matches!(kind, super::file_kind::FileKind::Symlink) {
                #[cfg(windows)]
                link_kinds.push((path.clone(), directory_link));
                let target = fs::read_link(&path)?;
                let content = target.as_os_str().as_encoded_bytes();
                let digest = crate::digest(content);
                let unchanged = base
                    .map(|base| objects.matches_baseline(&self.workspace, base, &digest))
                    .transpose()?
                    .unwrap_or(false);
                if unchanged {
                    None
                } else {
                    Some(objects.put(content)?)
                }
            } else {
                let captured = match objects.capture_file(&path, &self.workspace, base, &mut check)
                {
                    Ok(captured) => captured,
                    Err(error)
                        if matches!(error.kind(), crate::CheckpointError::Io(source) if source.kind() == std::io::ErrorKind::NotFound)
                            && fs::symlink_metadata(&path).is_err_and(|error| {
                                error.kind() == std::io::ErrorKind::NotFound
                            }) =>
                    {
                        if inventory.base.contains_key(relative) {
                            deleted.push(relative.clone());
                        }
                        reusable = false;
                        continue;
                    }
                    Err(error) => {
                        return Err(error).with_context(|| {
                            format!("capture checkpoint source {}", path.display())
                        });
                    }
                };
                let Some(captured) = captured else {
                    excluded.insert(relative.clone());
                    reusable = false;
                    continue;
                };
                if let Some(stamp) = captured.stamp {
                    if let Some(content) = captured
                        .object_id
                        .as_ref()
                        .map(|id| super::manifest::Content::Stored(id.clone()))
                        .or_else(|| base.cloned().map(super::manifest::Content::Git))
                    {
                        references.insert(
                            relative.clone(),
                            VerifiedReference {
                                stamp: stamp.clone(),
                                file: content,
                            },
                        );
                    }
                    source.push((path.clone(), stamp));
                } else {
                    reusable = false;
                }
                captured.object_id
            };
            let Some(identity) = identity else {
                continue;
            };
            file.push(CheckpointFile {
                directory_link,
                path: relative.clone(),
                object_id: identity,
                mode,
            });
        }
        check()?;
        let repository = run_git_capture(&mut check, |check| {
            forge_git::checkpoint::retain(
                &self.workspace,
                &objects.git_storage(),
                inventory.tree.as_deref(),
                git_files.values().map(|file| file.object_id.as_str()),
                check,
            )
        })?;
        if !references.is_empty() || !prior_refs.is_empty() {
            fs::create_dir_all(&cache_dir)?;
            let mut temporary = tempfile::NamedTempFile::new_in(&cache_dir)?;
            let mut writer = std::io::BufWriter::new(temporary.as_file_mut());
            serde_json::to_writer(&mut writer, &references)?;
            writer.flush()?;
            drop(writer);
            temporary.persist(cache_path)?;
        }
        let head = inventory.head.unwrap_or_else(|| "UNBORN".into());
        let checkout = inventory
            .base
            .into_iter()
            .filter_map(|(path, base)| {
                (base.checkout != Default::default()).then_some((path, base.checkout))
            })
            .collect::<BTreeMap<_, _>>();
        let id = crate::digest_serialized(&(
            session_id,
            &inventory.tree,
            &file,
            &git_files,
            &deleted,
            &checkout,
            &excluded,
        ))?;
        let record = CheckpointRecord {
            id,
            session_id: session_id.into(),
            workspace: self.workspace.to_string_lossy().into_owned(),
            head,
            tree: inventory.tree,
            retained: Some(super::manifest::RetainedSources {
                repository,
                files: git_files,
            }),
            file,
            deleted,
            checkout,
            excluded,
            created_at_ms: now_ms,
        };
        let cached = CachedCheckpoint {
            signature,
            record: record.clone(),
            source,
            #[cfg(windows)]
            link_kinds,
            references,
            complete: reusable,
        };
        *self
            .cache
            .lock()
            .map_err(|_| crate::CheckpointError::CachePoisoned)? = Some(Arc::new(cached));
        Ok(record)
    }
}

/// Stop the Git operation on a failed checkpoint check and retain both error types.
fn run_git_capture<T>(
    check: &mut impl FnMut() -> Result<()>,
    run: impl FnOnce(
        &mut dyn FnMut() -> Result<(), forge_git::GitError>,
    ) -> Result<T, forge_git::GitError>,
) -> Result<T> {
    let mut interruption = None;
    let result = run(&mut || match check() {
        Ok(()) => Ok(()),
        Err(error) => {
            interruption = Some(error);
            Err(forge_git::GitError::Rejected(
                "checkpoint owner ended capture".into(),
            ))
        }
    });
    result.map_err(|git| match interruption {
        Some(source) => crate::error::CheckpointError::CaptureInterrupted {
            source: Box::new(source),
            git: Box::new(git),
        },
        None => git.into(),
    })
}

fn checkpoint_scopes(repository: &RepositoryState) -> Result<Vec<MutationScope>> {
    let worktree = repository
        .identity
        .worktree
        .clone()
        .context("checkpoint requires a worktree")?;
    Ok(vec![
        MutationScope::Index(worktree.clone()),
        MutationScope::WorktreeFiles(worktree),
        MutationScope::SharedRefs(repository.identity.storage.clone()),
    ])
}

/// Build the exact per-interaction diff between two durable checkpoints.
pub async fn checkpoint_diff(
    objects: &ObjectStore,
    reads: &BlockingReadPool,
    engine: &Arc<DiffEngine>,
    before: &CheckpointRecord,
    after: &CheckpointRecord,
) -> Result<String> {
    checkpoint_diff_matching(objects, reads, engine, before, after, None).await
}

/// Build the exact per-interaction diff for one selected set of normalized paths.
pub async fn checkpoint_diff_for_paths(
    objects: &ObjectStore,
    reads: &BlockingReadPool,
    engine: &Arc<DiffEngine>,
    before: &CheckpointRecord,
    after: &CheckpointRecord,
    path_set: &std::collections::BTreeSet<String>,
) -> Result<String> {
    checkpoint_diff_matching(objects, reads, engine, before, after, Some(path_set)).await
}

/// Render a reconstructed path on the caller's blocking worker using checkpoint semantics.
pub fn text_patch(
    path: &str,
    before: Option<(u32, Arc<String>)>,
    after: Option<(u32, Arc<String>)>,
) -> Result<String> {
    if before == after {
        return Ok(String::new());
    }
    let mut output = Vec::new();
    let (old, new) = write_checkpoint_header(
        path,
        before.as_ref().map(|(mode, _)| *mode),
        after.as_ref().map(|(mode, _)| *mode),
        &mut output,
    )?;
    let version = |file: Option<(u32, Arc<String>)>| match file {
        Some((_, content)) => SourceVersion::from_shared(content, Representation::Raw),
        None => Ok(SourceVersion::empty(Representation::Raw)),
    };
    let diff = DocumentPair::Both(
        version(before)?,
        version(after)?,
    ).exact();
    write_unified(&diff, &old, &new, 3, &mut output)?;
    Ok(String::from_utf8(output)?)
}

fn write_checkpoint_header(
    path: &str,
    before_mode: Option<u32>,
    after_mode: Option<u32>,
    output: &mut Vec<u8>,
) -> Result<(String, String)> {
    let mut before = format!("a/{path}");
    let mut after = format!("b/{path}");
    write_file_header(&before, &after, output)?;
    match (before_mode, after_mode) {
        (None, Some(mode)) => {
            writeln!(output, "new file mode {mode:o}")?;
            before = "/dev/null".into();
        }
        (Some(mode), None) => {
            writeln!(output, "deleted file mode {mode:o}")?;
            after = "/dev/null".into();
        }
        (Some(old), Some(new)) if old != new => {
            writeln!(output, "old mode {old:o}\nnew mode {new:o}")?;
        }
        _ => {}
    }
    Ok((before, after))
}

async fn checkpoint_diff_matching(
    objects: &ObjectStore,
    reads: &BlockingReadPool,
    engine: &Arc<DiffEngine>,
    before: &CheckpointRecord,
    after: &CheckpointRecord,
    selected_path_set: Option<&std::collections::BTreeSet<String>>,
) -> Result<String> {
    let (before_file, after_file) = before.resolve_pair(after)?;
    let mut path_set = std::collections::BTreeSet::new();
    path_set.extend(before_file.keys().cloned());
    path_set.extend(after_file.keys().cloned());
    let mut output = Vec::new();
    for path in path_set {
        if selected_path_set.is_some_and(|selected| !selected.contains(&path)) {
            continue;
        }
        let before_id = before_file.get(&path);
        let after_id = after_file.get(&path);
        if before_id == after_id {
            continue;
        }
        let source = checkpoint_source(
            objects,
            reads,
            before.git_root(),
            after.git_root(),
            before_id,
            after_id,
        )
        .await?;
        let before_mode = before_id.map(|file| file.mode);
        let after_mode = after_id.map(|file| file.mode);
        if matches!(source, CheckpointSource::IdenticalBytes) && before_mode == after_mode {
            continue;
        }
        let (before_header, after_header) =
            write_checkpoint_header(&path, before_mode, after_mode, &mut output)?;
        let pair = match source {
            CheckpointSource::IdenticalBytes => continue,
            CheckpointSource::Text(pair) => pair,
            CheckpointSource::Binary => {
                writeln!(output, "Binary files a/{path} and b/{path} differ")?;
                continue;
            }
            CheckpointSource::UnsupportedEncoding => {
                output.write_all(b"Diff unavailable: checkpoint source is not valid UTF-8\n")?;
                continue;
            }
        };
        let diff = pair.prepare(&engine, [None, None]).analyze_one(WorkPriority::Foreground)
            .await
            .map_err(|error| {
                crate::CheckpointError::external("compare checkpoint sources", error)
            })?;
        write_unified(&diff, &before_header, &after_header, 3, &mut output)?;
    }
    String::from_utf8(output).context("checkpoint diff output is not UTF-8")
}

#[derive(Debug)]
enum CheckpointSource {
    IdenticalBytes,
    Text(DocumentPair<forge_syntax::source::SourceVersion>),
    Binary,
    UnsupportedEncoding,
}

async fn checkpoint_source(
    objects: &ObjectStore,
    reads: &BlockingReadPool,
    before_root: &std::path::Path,
    after_root: &std::path::Path,
    before_id: Option<&ResolvedFile>,
    after_id: Option<&ResolvedFile>,
) -> Result<CheckpointSource> {
    let before_id = before_id.cloned();
    let after_id = after_id.cloned();
    let before_root = before_root.to_owned();
    let after_root = after_root.to_owned();
    let input_bytes = before_root.capacity() + after_root.capacity() + 1024;
    let objects = objects.clone();
    reads
        .submit(input_bytes, move |cancellation| {
            Ok((|| -> Result<_> {
                let before_content = match before_id.as_ref() {
                    Some(identity) => identity.read(&objects, &before_root)?,
                    None => Vec::new(),
                };
                cancellation.check()?;
                let after_content = match after_id.as_ref() {
                    Some(identity) => identity.read(&objects, &after_root)?,
                    None => Vec::new(),
                };
                cancellation.check()?;
                if before_content == after_content {
                    return Ok(CheckpointSource::IdenticalBytes);
                }
                let old = SourceVersion::new(before_content, Representation::Raw);
                cancellation.check()?;
                let new = SourceVersion::new(after_content, Representation::Raw);
                match (old, new) {
                    (Ok(old), Ok(new)) => Ok(CheckpointSource::Text(DocumentPair::Both( old, new ))),
                    (Err(SourceError::Binary), _) | (_, Err(SourceError::Binary)) => {
                        Ok(CheckpointSource::Binary)
                    }
                    (Err(SourceError::UnsupportedEncoding(_)), _)
                    | (_, Err(SourceError::UnsupportedEncoding(_))) => {
                        Ok(CheckpointSource::UnsupportedEncoding)
                    }
                    (Err(error), _) | (_, Err(error)) => Err(error.into()),
                }
            })())
        })?
        .finish()
        .await?
}

struct RestoreWait {
    repositories: Arc<RepositoryStore>,
    operation: OperationId,
}

impl Drop for RestoreWait {
    fn drop(&mut self) {
        let _ = self.repositories.writes.cancel(self.operation);
    }
}

#[cfg(test)]
mod test;
