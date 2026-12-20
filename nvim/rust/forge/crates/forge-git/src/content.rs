use std::{
    fs::OpenOptions,
    io::{self, Read},
    sync::Arc,
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};
use forge_syntax::source::{Representation, SourceError, SourceIdentity, SourceVersion};

use crate::{
    RepositoryIdentity, RepositoryPath, WorktreeId,
    repository::{RepositoryRead, RepositoryState},
    snapshot::{ObjectState, WorktreeStamp, metadata_stamp, read_worktree_stamp},
    store::RepositoryStore,
    validate_path,
};

mod batch;
pub(crate) mod conversion;
mod diff;
pub(crate) use batch::ContentBatch;
pub(crate) use diff::comparison_worktree_object;
pub use conversion::ConversionIdentity;
pub use forge_diff::body::DiffContent;

/// Explain why a requested source cannot participate in the comparison.
#[derive(Debug)]
pub struct SourceUnavailable(pub String);

impl std::fmt::Display for SourceUnavailable {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.0)
    }
}

impl std::error::Error for SourceUnavailable {}

/// Read a comparison side, treating a missing side as empty canonical content.
pub async fn acquire_source(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    source: Option<ContentSource>,
) -> Result<SourceVersion> {
    let Some(source) = source else {
        return Ok(SourceVersion::new(
            Vec::new(),
            Representation::GitCanonical,
        )?);
    };
    match repository
        .content(
            store,
            ContentRequest {
                source,
                expected: None,
            },
        )
        .await?
        .value
    {
        ContentResult::Ready(content) => Ok(content.source),
        ContentResult::Missing => Ok(SourceVersion::new(
            Vec::new(),
            Representation::GitCanonical,
        )?),
        ContentResult::Failed(error) => Err(error),
        unavailable => {
            Err(SourceUnavailable(format!("source unavailable: {unavailable:?}")).into())
        }
    }
}

pub(crate) fn verify_conversion(
    local: &mut gix::Repository,
    repository: &RepositoryIdentity,
    path: &RepositoryPath,
    identity: &ConversionIdentity,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<bool> {
    match conversion::verify_context(local, repository, path, identity, check) {
        Ok(()) => Ok(true),
        Err(error)
            if matches!(
                error.kind(),
                crate::GitError::ConfigurationChangedDuringCanonicalConversion
                    | crate::GitError::IndexChangedDuringCanonicalConversion
                    | crate::GitError::AttributesChangedDuringCanonicalConversion
            ) =>
        {
            Ok(false)
        }
        Err(error) => Err(error),
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum WorktreeConversion {
    Raw,
    GitCanonical,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum IndexStage {
    Normal,
    Base,
    Ours,
    Theirs,
}

#[derive(Clone, Debug)]
/// Selects immutable object bytes, a current index stage, worktree conversion, or validated input.
pub enum ContentSource {
    Object(gix::ObjectId),
    IndexStage {
        path: RepositoryPath,
        stage: IndexStage,
    },
    Worktree {
        path: RepositoryPath,
        conversion: WorktreeConversion,
    },
    Supplied(SourceVersion),
}

impl ContentSource {
    /// Account for retained source inputs before admitting a native read.
    fn retained_bytes(&self) -> usize {
        match self {
            Self::Object(_) => 0,
            Self::IndexStage { path, .. } | Self::Worktree { path, .. } => path.retained_bytes(),
            Self::Supplied(source) => source.retained_bytes(),
        }
    }
}

#[derive(Clone, Debug)]
pub struct ContentRequest {
    pub source: ContentSource,
    /// Rejects a ready source whose bytes or representation differ from this identity.
    pub expected: Option<SourceIdentity>,
}

struct WorktreeRead<'session> {
    path: RepositoryPath,
    conversion: WorktreeConversion,
    expected: Option<SourceIdentity>,
    session: Option<&'session mut conversion::ConversionSession>,
}

#[derive(Clone, Debug)]
pub enum ContentOrigin {
    Object(gix::ObjectId),
    IndexStage {
        worktree: WorktreeId,
        path: RepositoryPath,
        stage: IndexStage,
        state: ObjectState,
    },
    Worktree {
        worktree: WorktreeId,
        path: RepositoryPath,
        stamp: WorktreeStamp,
        conversion: Option<Arc<ConversionIdentity>>,
    },
    Supplied,
}

#[derive(Clone, Debug)]
/// Shares the immutable analysis allocation and retains acquisition provenance separately.
pub struct FileContent {
    pub source: SourceVersion,
    pub origin: ContentOrigin,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ContentUnavailable {
    UnsupportedEncoding(usize),
    NotBlob(gix::objs::Kind),
    Directory,
    SpecialFile,
    Gitlink,
    ExternalFilter,
}

#[derive(Debug)]
/// Keeps unavailable content separate from acquisition failures and successful empty sources.
pub enum ContentResult {
    Ready(FileContent),
    Binary(usize),
    Missing,
    Unavailable(ContentUnavailable),
    Failed(crate::GitError),
}

#[derive(Debug)]
pub struct ContentAcquisition {
    pub content: ContentResult,
    pub identity: Option<SourceIdentity>,
}

impl RepositoryState {
    /// Acquire complete source bytes on the shared read pool and reject invalidation.
    ///
    /// Object bytes use immutable object identity, index reads verify the selected stage before
    /// and after acquisition, and worktree reads verify metadata without following leaf symlinks.
    /// Worktree requests select raw bytes or canonical built-in conversion. Failures remain distinct from missing,
    /// binary, and unsupported content. Admission and cancellation fail the outer read.
    pub async fn content(
        self: &Arc<Self>,
        store: &RepositoryStore,
        request: ContentRequest,
    ) -> Result<RepositoryRead<ContentResult>> {
        let result = self.acquire_content(store, request, false).await?;
        Ok(RepositoryRead {
            generation: result.generation,
            value: result.value.content,
        })
    }

    /// Retains the canonical byte identity before text classification, including binary sources.
    /// Sources unavailable before acquisition have no identity.
    pub async fn content_with_identity(
        self: &Arc<Self>,
        store: &RepositoryStore,
        request: ContentRequest,
    ) -> Result<RepositoryRead<ContentAcquisition>> {
        self.acquire_content(store, request, true).await
    }

    async fn acquire_content(
        self: &Arc<Self>,
        store: &RepositoryStore,
        request: ContentRequest,
        retain_identity: bool,
    ) -> Result<RepositoryRead<ContentAcquisition>> {
        let input_bytes = request
            .source
            .retained_bytes()
            .checked_add(size_of::<ContentRequest>())
            .context("content request accounting overflow")?;
        let worker = Arc::clone(self);
        let generation = self.generation();
        store
            .read(
                Arc::clone(self),
                input_bytes,
                move |mut local, cancellation| {
                    local.objects.ignore_replacements = true;
                    let started = Instant::now();
                    let mut check = || {
                        cancellation.check()?;
                        if worker.generation() != generation {
                            return Err(crate::GitError::ContentAcquisitionInvalidated);
                        }
                        ensure!(
                            started.elapsed() < Duration::from_secs(30),
                            "content acquisition exceeded 30-second deadline"
                        );
                        Ok(())
                    };
                    check()?;
                    let mut identity = None;
                    let result = acquire_with_identity(
                        &mut local,
                        &worker,
                        request,
                        retain_identity.then_some(&mut identity),
                        &mut check,
                    )
                    .unwrap_or_else(ContentResult::Failed);
                    check()?;
                    if matches!(result, ContentResult::Failed(_)) {
                        identity = None;
                    }
                    Ok(ContentAcquisition {
                        content: result,
                        identity,
                    })
                },
            )
            .await
    }
}

pub(crate) fn acquire(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    request: ContentRequest,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ContentResult> {
    acquire_inner(local, repository, request, None, None, check)
}

fn acquire_with_session(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    request: ContentRequest,
    session: Option<&mut conversion::ConversionSession>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ContentResult> {
    acquire_inner(local, repository, request, None, session, check)
}

/// Acquire a source and optionally retain its identity even when it is not renderable text.
pub(crate) fn acquire_with_identity(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    request: ContentRequest,
    identity: Option<&mut Option<SourceIdentity>>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ContentResult> {
    acquire_inner(local, repository, request, identity, None, check)
}

fn acquire_inner(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    request: ContentRequest,
    identity: Option<&mut Option<SourceIdentity>>,
    session: Option<&mut conversion::ConversionSession>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ContentResult> {
    match request.source {
        ContentSource::Object(object) => read_object(
            local,
            object,
            request.expected,
            ContentOrigin::Object(object),
            identity,
            check,
        ),
        ContentSource::Supplied(source) => {
            if let Some(identity) = identity {
                *identity = Some(source.identity());
            }
            finish_source(source, ContentOrigin::Supplied, request.expected)
        }
        ContentSource::Worktree { path, conversion } => read_worktree(
            local,
            &repository.identity,
            WorktreeRead {
                path,
                conversion,
                expected: request.expected,
                session,
            },
            identity,
            check,
        ),
        ContentSource::IndexStage { path, stage } => {
            repository
                .identity
                .worktree_root
                .as_ref()
                .context("index source requires a worktree")?;
            let Some(state) = read_index_stage(local, &path, stage, check)? else {
                return Ok(ContentResult::Missing);
            };
            if state.mode == 0o160000 {
                return Ok(ContentResult::Unavailable(ContentUnavailable::Gitlink));
            }
            let origin = ContentOrigin::IndexStage {
                worktree: repository
                    .identity
                    .worktree
                    .clone()
                    .context("index source has no worktree identity")?,
                path: path.clone(),
                stage,
                state: state.clone(),
            };
            let result = read_object(
                local,
                state.object,
                request.expected,
                origin,
                identity,
                check,
            )?;
            ensure!(
                Some(state) == read_index_stage(local, &path, stage, check)?,
                "index stage changed during content acquisition"
            );
            Ok(result)
        }
    }
}

fn read_object(
    repository: &gix::Repository,
    object: gix::ObjectId,
    expected: Option<SourceIdentity>,
    origin: ContentOrigin,
    identity: Option<&mut Option<SourceIdentity>>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ContentResult> {
    check()?;
    ensure!(
        object.kind() == repository.object_hash(),
        "content object hash kind mismatch"
    );
    let Some(header) = repository
        .try_find_header(object)
        .context("read content object header")?
    else {
        return Ok(ContentResult::Missing);
    };
    if header.kind() != gix::objs::Kind::Blob {
        return Ok(ContentResult::Unavailable(ContentUnavailable::NotBlob(
            header.kind(),
        )));
    }
    check()?;
    let loaded = repository
        .find_object(object)
        .context("decode admitted content object")?;
    ensure!(
        loaded.kind == header.kind() && loaded.data.len() as u64 == header.size(),
        "object changed after header admission"
    );
    check()?;
    finish_bytes(
        loaded.detach().data,
        Representation::GitCanonical,
        origin,
        expected,
        identity,
    )
}

fn read_worktree(
    local: &mut gix::Repository,
    repository: &RepositoryIdentity,
    request: WorktreeRead<'_>,
    identity: Option<&mut Option<SourceIdentity>>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ContentResult> {
    let expected = request.expected;
    match worktree_bytes(local, repository, request, check)? {
        SavedContent::Bytes(bytes, representation, origin) =>
            finish_bytes(bytes, representation, origin, expected, identity),
        SavedContent::Missing => Ok(ContentResult::Missing),
        SavedContent::Unavailable(reason) => Ok(ContentResult::Unavailable(reason)),
    }
}

pub(crate) enum SavedContent {
    Bytes(Vec<u8>, Representation, ContentOrigin),
    Missing,
    Unavailable(ContentUnavailable),
}

pub(crate) fn saved_content(local: &mut gix::Repository, repository: &RepositoryIdentity, path: &RepositoryPath,
    check: &mut dyn FnMut() -> Result<()>) -> Result<SavedContent> {
    worktree_bytes(local, repository, WorktreeRead {
        path: path.clone(), conversion: WorktreeConversion::GitCanonical, expected: None, session: None,
    }, check)
}

fn worktree_bytes(
    local: &mut gix::Repository, repository: &RepositoryIdentity, request: WorktreeRead<'_>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<SavedContent> {
    let WorktreeRead {
        path,
        conversion,
        expected: _,
        session,
    } = request;
    check()?;
    let root = repository
        .worktree_root
        .as_ref()
        .context("worktree source requires a worktree")?;
    let worktree = repository
        .worktree
        .clone()
        .context("worktree source has no identity")?;
    let stamp = read_worktree_stamp(root, &path)?;
    let bytes = match &stamp {
        WorktreeStamp::Unobserved => {
            crate::error::bail!("content read requires inspected metadata")
        }
        WorktreeStamp::Missing => return Ok(SavedContent::Missing),
        WorktreeStamp::Directory(_) => {
            return Ok(SavedContent::Unavailable(ContentUnavailable::Directory));
        }
        WorktreeStamp::Other(_) => {
            return Ok(SavedContent::Unavailable(ContentUnavailable::SpecialFile));
        }
        WorktreeStamp::Symlink { target, .. } => {
            let bytes = target.as_os_str().as_encoded_bytes();
            bytes.to_vec()
        }
        WorktreeStamp::File(metadata) => {
            let mut options = OpenOptions::new();
            options.read(true);
            #[cfg(unix)]
            {
                use std::os::unix::fs::OpenOptionsExt;
                options.custom_flags(libc::O_NOFOLLOW);
            }
            #[cfg(windows)]
            {
                use std::os::windows::fs::OpenOptionsExt;
                const OPEN_REPARSE_POINT: u32 = 0x0020_0000;
                options.custom_flags(OPEN_REPARSE_POINT);
            }
            let mut file = options
                .open(validate_path(root, &path)?)
                .context("open worktree content without following a leaf symlink")?;
            let opened = file.metadata()?;
            if !opened.is_file() || opened.is_symlink() || *metadata != metadata_stamp(&opened)? {
                return Err(crate::GitError::WorktreeChangedBeforeContentAcquisition);
            }
            let expected = usize::try_from(metadata.length).context("worktree length overflow")?;
            let bytes = read_exact_content(&mut file, expected, check)?;
            if *metadata != metadata_stamp(&file.metadata()?)? {
                return Err(crate::GitError::WorktreeChangedDuringContentAcquisition);
            }
            bytes
        }
    };
    check()?;
    if stamp != read_worktree_stamp(root, &path)? {
        return Err(crate::GitError::WorktreePathChangedDuringContentAcquisition);
    }
    let (bytes, representation, conversion) = match conversion {
        WorktreeConversion::Raw => (bytes, Representation::Raw, None),
        WorktreeConversion::GitCanonical if matches!(stamp, WorktreeStamp::Symlink { .. }) => {
            (bytes, Representation::GitCanonical, None)
        }
        WorktreeConversion::GitCanonical => match if let Some(session) = session {
            session.convert(local, repository, &path, bytes, check)
        } else {
            conversion::convert(local, repository, &path, bytes, check)
        }? {
            conversion::ConversionResult::Ready { bytes, identity } => {
                (bytes, Representation::GitCanonical, Some(identity))
            }
            conversion::ConversionResult::Unavailable(reason) => {
                return Ok(SavedContent::Unavailable(reason));
            }
        },
    };
    check()?;
    if stamp != read_worktree_stamp(root, &path)? {
        return Err(crate::GitError::WorktreeChangedDuringConversion);
    }
    Ok(SavedContent::Bytes(
        bytes,
        representation,
        ContentOrigin::Worktree {
            worktree,
            path,
            stamp,
            conversion,
        },
    ))
}

fn read_exact_content(
    file: &mut impl Read,
    expected: usize,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<u8>> {
    let mut bytes = Vec::new();
    bytes
        .try_reserve_exact(expected)
        .context("reserve worktree content")?;
    let mut scratch = [0; 8192];
    loop {
        check()?;
        let requested = scratch
            .len()
            .min(expected.saturating_sub(bytes.len()).saturating_add(1));
        let count = match file.read(&mut scratch[..requested]) {
            Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
            result => result.context("read worktree content")?,
        };
        if count == 0 {
            break;
        }
        ensure!(
            count <= expected.saturating_sub(bytes.len()),
            "worktree grew during content acquisition"
        );
        bytes.extend_from_slice(&scratch[..count]);
    }
    ensure!(
        bytes.len() == expected,
        "worktree shrank during content acquisition"
    );
    Ok(bytes)
}

fn read_index_stage(
    repository: &gix::Repository,
    path: &RepositoryPath,
    stage: IndexStage,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Option<ObjectState>> {
    use gix::bstr::ByteSlice;
    check()?;
    let index = repository
        .index_or_empty()
        .context("read repository index")?;
    let stage = match stage {
        IndexStage::Normal => gix::index::entry::Stage::Unconflicted,
        IndexStage::Base => gix::index::entry::Stage::Base,
        IndexStage::Ours => gix::index::entry::Stage::Ours,
        IndexStage::Theirs => gix::index::entry::Stage::Theirs,
    };
    let selected = index
        .entry_by_path_and_stage(path.raw().as_bstr(), stage)
        .map(|entry| ObjectState {
            mode: entry.mode.bits(),
            object: entry.id,
        });
    check()?;
    Ok(selected)
}

fn finish_bytes(
    bytes: Vec<u8>,
    representation: Representation,
    origin: ContentOrigin,
    expected: Option<SourceIdentity>,
    identity: Option<&mut Option<SourceIdentity>>,
) -> Result<ContentResult> {
    let bytes = match String::from_utf8(bytes) {
        Ok(text) => Arc::new(text),
        Err(failure) => {
            if let Some(identity) = identity {
                *identity = Some(SourceIdentity::from_bytes(
                    failure.as_bytes(),
                    representation,
                ));
                ensure!(
                    expected.is_none_or(|expected| Some(expected) == *identity),
                    "content identity differs from the requested source"
                );
            }
            return Ok(if failure.as_bytes().contains(&0) {
                ContentResult::Binary(failure.as_bytes().len())
            } else {
                ContentResult::Unavailable(ContentUnavailable::UnsupportedEncoding(
                    failure.as_bytes().len(),
                ))
            });
        }
    };
    let source = SourceVersion::from_shared(Arc::clone(&bytes), representation);
    if let Some(identity) = identity {
        *identity = Some(match &source {
            Ok(source) => source.identity(),
            Err(_) => SourceIdentity::from_bytes(bytes.as_bytes(), representation),
        });
        ensure!(
            expected.is_none_or(|expected| Some(expected) == *identity),
            "content identity differs from the requested source"
        );
    }
    let source = match source {
        Ok(source) => source,
        Err(SourceError::Binary) => return Ok(ContentResult::Binary(bytes.len())),
        Err(SourceError::UnsupportedEncoding(_)) => {
            return Ok(ContentResult::Unavailable(
                ContentUnavailable::UnsupportedEncoding(bytes.len()),
            ));
        }
        Err(error) => return Err(error.into()),
    };
    finish_source(source, origin, expected)
}

fn finish_source(
    source: SourceVersion,
    origin: ContentOrigin,
    expected: Option<SourceIdentity>,
) -> Result<ContentResult> {
    ensure!(
        expected.is_none_or(|expected| expected == source.identity()),
        "content identity differs from the requested source"
    );
    Ok(ContentResult::Ready(FileContent { source, origin }))
}
