use std::sync::Arc;

use anyhow::Result;
use forge_diff::{
    body::BodyKind,
    source::{Representation, SourcePair, SourceVersion},
    syntax::SyntaxLanguage,
};
use forge_git::{
    content::{ContentRequest, ContentResult, ContentSource, WorktreeConversion},
    repository::RepositoryState,
    snapshot::{ChangeKind, ObjectState, PathRecord, PathState},
    store::RepositoryStore,
};

use crate::StatusSection;

#[derive(Debug)]
pub(crate) struct SourceUnavailable(pub String);

impl std::fmt::Display for SourceUnavailable {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(&self.0)
    }
}

impl std::error::Error for SourceUnavailable {}

struct SourceSelection {
    old: Option<ContentSource>,
    new: Option<ContentSource>,
    kind: BodyKind,
}

fn selection(record: &PathRecord, section: StatusSection) -> Result<SourceSelection> {
    let section = if section == StatusSection::Ignored {
        if matches!(record.state, PathState::Untracked) {
            StatusSection::Untracked
        } else {
            StatusSection::Unstaged
        }
    } else {
        section
    };
    let (old, new, kind) = match (&record.state, section) {
        (PathState::Tracked { head, index, .. }, StatusSection::Staged) => {
            (object(head), object(index), kind(record.staged))
        }
        (PathState::Tracked { index, .. }, StatusSection::Unstaged) => (
            object(index),
            Some(ContentSource::Worktree {
                path: record.path.clone(),
                conversion: WorktreeConversion::GitCanonical,
            }),
            kind(record.unstaged),
        ),
        (PathState::Untracked, StatusSection::Untracked) => (
            None,
            Some(ContentSource::Worktree {
                path: record.path.clone(),
                conversion: WorktreeConversion::GitCanonical,
            }),
            BodyKind::Added,
        ),
        _ => {
            return Err(SourceUnavailable(
                "conflicted or unsupported source requires explicit index-stage selection".into(),
            )
            .into());
        }
    };
    Ok(SourceSelection { old, new, kind })
}

/// Load a verified cached analysis source or acquire fresh canonical bytes.
pub(crate) async fn body_sources(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    record: &PathRecord,
    section: StatusSection,
    prepared: Option<&forge_git::snapshot::PreparedAnalysis>,
) -> Result<SourcePair> {
    if let Some(prepared) = prepared
        && let Some(analysis) = prepared.load(repository, store).await?
    {
        return Ok(analysis.source().clone());
    }
    sources(store, repository, record, section)
        .await
        .map(|(source, _)| source)
}

pub(crate) async fn sources(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    record: &PathRecord,
    section: StatusSection,
) -> Result<(SourcePair, BodyKind)> {
    let selected = selection(record, section)?;
    let old = acquire(store, repository, selected.old).await?;
    let new = acquire(store, repository, selected.new).await?;
    Ok((SourcePair { old, new }, selected.kind))
}

fn object(state: &ObjectState) -> Option<ContentSource> {
    (state.mode != 0 && !state.object.is_null()).then_some(ContentSource::Object(state.object))
}

fn kind(change: ChangeKind) -> BodyKind {
    match change {
        ChangeKind::Added => BodyKind::Added,
        ChangeKind::Deleted => BodyKind::Deleted,
        _ => BodyKind::Modified,
    }
}

pub(crate) async fn acquire(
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

pub(crate) fn language(path: &forge_git::RepositoryPath) -> Option<SyntaxLanguage> {
    SyntaxLanguage::for_path(&path.display_label())
}

/// Select syntax only for complete editable sources, never expanded LFS display content.
pub(crate) fn diff_language(
    path: &forge_git::RepositoryPath,
    source: &SourcePair,
) -> Option<SyntaxLanguage> {
    if source.old.identity().representation == Representation::DisplayOnly
        || source.new.identity().representation == Representation::DisplayOnly
    {
        return None;
    }
    language(path)
}

/// Reject selected stash transfers and discards that touch an LFS path.
pub(crate) async fn ensure_non_lfs(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    selected: Vec<forge_git::RepositoryPath>,
) -> Result<()> {
    if let Some(path) = repository.lfs_paths(store, selected).await?.value.first() {
        anyhow::bail!(
            "This action does not support Git LFS files: {}",
            path.display_label()
        );
    }
    Ok(())
}
