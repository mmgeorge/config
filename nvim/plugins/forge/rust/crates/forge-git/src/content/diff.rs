use forge_diff::source::DocumentPair;
use std::{
    fs::OpenOptions,
    io,
    path::Path,
    sync::Arc,
    time::{Duration, Instant},
};

use crate::error::{Context, Result, ensure};
use forge_diff::body::DiffContent;
use forge_syntax::source::{Representation, SourceIdentity, SourceVersion};

use super::{
    ContentRequest, ContentResult, ContentSource, WorktreeConversion, conversion::ConversionSession,
};
use crate::{
    RepositoryPath,
    repository::{RepositoryRead, RepositoryState},
    store::RepositoryStore,
};

struct LfsPointer {
    object: gix::ObjectId,
    size: usize,
}

enum Side {
    Text(SourceVersion),
    Binary(usize),
    MissingPayload(usize),
}

impl Side {
    fn size(&self) -> usize {
        match self {
            Self::Text(source) => source.bytes().len(),
            Self::Binary(size) | Self::MissingPayload(size) => *size,
        }
    }
}

impl LfsPointer {
    /// Parse recognized LFS pointers, rejecting malformed identities and unsupported extensions.
    fn parse(text: &str) -> Result<Option<Self>> {
        if !text.starts_with("version https://git-lfs.github.com/spec/")
            && !text.starts_with("version https://hawser.github.com/spec/")
        {
            return Ok(None);
        }
        let mut lines = text.split_terminator('\n');
        ensure!(
            matches!(
                lines.next(),
                Some(
                    "version https://git-lfs.github.com/spec/v1"
                        | "version https://hawser.github.com/spec/v1"
                )
            ),
            "unsupported LFS pointer version"
        );
        let object = lines
            .next()
            .and_then(|line| line.strip_prefix("oid sha256:"))
            .context("invalid LFS pointer or unsupported LFS extensions")?;
        ensure!(
            object.len() == 64
                && object
                    .bytes()
                    .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte)),
            "invalid LFS SHA-256 object identity"
        );
        let size = lines
            .next()
            .and_then(|line| line.strip_prefix("size "))
            .context("LFS pointer has no size")?;
        ensure!(
            !size.is_empty() && size.bytes().all(|byte| byte.is_ascii_digit()),
            "invalid LFS object size"
        );
        let size = size
            .parse()
            .context("LFS object size exceeds addressable memory")?;
        ensure!(
            lines.next().is_none() && text.ends_with('\n'),
            "unsupported or malformed LFS pointer fields"
        );
        Ok(Some(Self {
            object: gix::ObjectId::from_hex(object.as_bytes())?,
            size,
        }))
    }

    /// Read only a locally stored payload and verify its size and SHA-256 before text decoding.
    fn read(&self, storage: &Path, check: &mut dyn FnMut() -> Result<()>) -> Result<Side> {
        check()?;
        let object = self.object.to_string();
        let path = storage
            .join("objects")
            .join(&object[..2])
            .join(&object[2..4])
            .join(&object);
        let bytes = if self.size == 0 {
            Vec::new()
        } else {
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
                options.custom_flags(0x0020_0000);
            }
            let mut file = match options.open(&path) {
                Ok(file) => file,
                Err(error) if error.kind() == io::ErrorKind::NotFound => {
                    return Ok(Side::MissingPayload(self.size));
                }
                Err(error) => return Err(error).context("open local LFS content"),
            };
            let metadata = file.metadata()?;
            ensure!(
                metadata.is_file() && !metadata.is_symlink(),
                "LFS object is not a regular file"
            );
            ensure!(
                usize::try_from(metadata.len())? == self.size,
                "LFS object size mismatch: {object}"
            );
            super::read_exact_content(&mut file, self.size, check)?
        };
        check()?;
        let identity = SourceIdentity::from_bytes(&bytes, Representation::DisplayOnly);
        ensure!(
            identity.content_hash.as_slice() == self.object.as_bytes(),
            "LFS object SHA-256 mismatch: {object}"
        );
        match SourceVersion::new(bytes, Representation::DisplayOnly) {
            Ok(source) => Ok(Side::Text(source)),
            Err(
                forge_syntax::source::SourceError::Binary
                | forge_syntax::source::SourceError::UnsupportedEncoding(_),
            ) => Ok(Side::Binary(self.size)),
            Err(error) => Err(error.into()),
        }
    }
}

impl RepositoryState {
    /// Read a display comparison, expanding verified LFS pointers only from local storage.
    pub async fn diff_content(
        self: &Arc<Self>,
        store: &RepositoryStore,
        paths: [RepositoryPath; 2],
        sources: [Option<ContentSource>; 2],
    ) -> Result<RepositoryRead<DiffContent>> {
        let input_bytes = sources.iter().flatten().try_fold(
            paths
                .iter()
                .map(RepositoryPath::retained_bytes)
                .sum::<usize>(),
            |total, source| {
                total
                    .checked_add(source.retained_bytes())
                    .context("diff input accounting overflow")
            },
        )?;
        let worker = Arc::clone(self);
        let generation = self.generation();
        store
            .read(
                Arc::clone(self),
                input_bytes,
                move |mut local, cancellation| {
                    let started = Instant::now();
                    let mut check = || {
                        cancellation.check()?;
                        if worker.generation() != generation {
                            return Err(crate::GitError::ContentAcquisitionInvalidated);
                        }
                        ensure!(
                            started.elapsed() < Duration::from_secs(30),
                            "diff content acquisition exceeded 30-second deadline"
                        );
                        Ok(())
                    };
                    let mut session =
                        ConversionSession::new(&mut local, &worker.identity, &mut check)?;
                    let old_lfs =
                        session.is_lfs(&local, &worker.identity, &paths[0], &mut check)?;
                    let new_lfs = if paths[0] == paths[1] {
                        old_lfs
                    } else {
                        session.is_lfs(&local, &worker.identity, &paths[1], &mut check)?
                    };
                    let configured = local
                        .config_snapshot()
                        .string("lfs.storage")
                        .map(|value| gix::path::from_bstr(value).into_owned());
                    let storage = worker.identity.common_directory.join(
                        configured
                            .filter(|path| !path.as_os_str().is_empty())
                            .unwrap_or_else(|| "lfs".into()),
                    );
                    let [old, new] = sources;
                    let old = read_side(
                        &mut local,
                        &worker,
                        &mut session,
                        old,
                        old_lfs.then_some(storage.as_path()),
                        &mut check,
                    )?;
                    let new = read_side(
                        &mut local,
                        &worker,
                        &mut session,
                        new,
                        new_lfs.then_some(storage.as_path()),
                        &mut check,
                    )?;
                    session.verify(&mut local, &worker.identity, &mut check)?;
                    let (before, after) = (old.size(), new.size());
                    Ok(match (old, new) {
                        (Side::Binary(_), _) | (_, Side::Binary(_)) => {
                            DiffContent::Binary { before, after }
                        }
                        (Side::MissingPayload(_), _) | (_, Side::MissingPayload(_)) => {
                            DiffContent::MissingPayload { before, after }
                        }
                        (Side::Text(old), Side::Text(new)) => {
                            DiffContent::Text(DocumentPair::Both( old, new ))
                        }
                    })
                },
            )
            .await
    }

    /// Identify LFS paths under one verified attribute snapshot without reading payloads.
    pub async fn lfs_paths(
        self: &Arc<Self>,
        store: &RepositoryStore,
        paths: Vec<RepositoryPath>,
    ) -> Result<RepositoryRead<Vec<RepositoryPath>>> {
        let worker = Arc::clone(self);
        let generation = self.generation();
        store
            .read(
                Arc::clone(self),
                paths.iter().map(RepositoryPath::retained_bytes).sum(),
                move |mut local, cancellation| {
                    let started = Instant::now();
                    let mut check = || {
                        cancellation.check()?;
                        if worker.generation() != generation {
                            return Err(crate::GitError::ContentAcquisitionInvalidated);
                        }
                        ensure!(
                            started.elapsed() < Duration::from_secs(30),
                            "LFS attribute read exceeded 30-second deadline"
                        );
                        Ok(())
                    };
                    let mut session =
                        ConversionSession::new(&mut local, &worker.identity, &mut check)?;
                    let mut selected = Vec::new();
                    for path in paths {
                        if session.is_lfs(&local, &worker.identity, &path, &mut check)? {
                            selected.push(path);
                        }
                    }
                    session.verify(&mut local, &worker.identity, &mut check)?;
                    Ok(selected)
                },
            )
            .await
    }
}

/// Identify the saved side of a branch comparison without executing clean filters.
pub(crate) fn comparison_worktree_object(
    local: &mut gix::Repository,
    repository: &crate::RepositoryIdentity,
    path: &RepositoryPath,
    stamp: &crate::snapshot::WorktreeStamp,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Option<gix::ObjectId>> {
    let mut session = ConversionSession::new(local, repository, check)?;
    let lfs = matches!(stamp, crate::snapshot::WorktreeStamp::File(_))
        && session.is_lfs(local, repository, path, check)?;
    let content = super::worktree_bytes(local, repository, super::WorktreeRead {
        path: path.clone(),
        conversion: if lfs { WorktreeConversion::Raw } else { WorktreeConversion::GitCanonical },
        expected: None,
        session: Some(&mut session),
    }, check)?;
    session.verify(local, repository, check)?;
    let super::SavedContent::Bytes(mut bytes, _, _) = content else {
        return Ok(None);
    };
    // Git stores an empty LFS file as an empty blob and an existing pointer as a pointer.
    if lfs && !bytes.is_empty() {
        let pointer = if bytes.starts_with(b"version ") {
            std::str::from_utf8(&bytes).ok().map(LfsPointer::parse).transpose()?.flatten()
        } else {
            None
        };
        if pointer.is_none() {
            let digest = SourceIdentity::from_bytes(&bytes, Representation::Raw).content_hash;
            let object = gix::ObjectId::Sha256(digest);
            bytes = format!("version https://git-lfs.github.com/spec/v1\noid sha256:{object}\nsize {}\n", bytes.len()).into_bytes();
        }
    }
    Ok(Some(gix::objs::compute_hash(local.object_hash(), gix::objs::Kind::Blob, &bytes)?))
}

/// Read a selected side without clean filters and expand a pointer only inside an LFS-marked file.
fn read_side(
    local: &mut gix::Repository,
    repository: &RepositoryState,
    session: &mut ConversionSession,
    source: Option<ContentSource>,
    storage: Option<&Path>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Side> {
    let representation = if storage.is_some() {
        Representation::DisplayOnly
    } else {
        Representation::GitCanonical
    };
    let Some(source) = source else {
        return Ok(Side::Text(SourceVersion::empty(representation)));
    };
    let source = match source {
        ContentSource::Worktree { path, .. } if storage.is_some() => ContentSource::Worktree {
            path,
            conversion: WorktreeConversion::Raw,
        },
        source => source,
    };
    local.objects.ignore_replacements = true;
    let content = match super::acquire_with_session(
        local,
        repository,
        ContentRequest {
            source,
            expected: None,
        },
        Some(session),
        check,
    )? {
        ContentResult::Ready(content) => content.source,
        ContentResult::Failed(error) => return Err(error),
        ContentResult::Binary(size)
        | ContentResult::Unavailable(super::ContentUnavailable::UnsupportedEncoding(size)) => {
            return Ok(Side::Binary(size));
        }
        ContentResult::Missing => return Ok(Side::Text(SourceVersion::empty(representation))),
        ContentResult::Unavailable(reason) => {
            return Err(super::SourceUnavailableError(format!("source unavailable: {reason:?}")).into());
        }
    };
    let Some(storage) = storage else {
        return Ok(Side::Text(content));
    };
    if let Some(pointer) = LfsPointer::parse(content.text())? {
        return pointer.read(storage, check);
    }
    Ok(Side::Text(SourceVersion::new(
        content.bytes().to_vec(),
        Representation::DisplayOnly,
    )?))
}
