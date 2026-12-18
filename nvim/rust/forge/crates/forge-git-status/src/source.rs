use forge_diff::source::DocumentPair;
use std::sync::Arc;

use crate::error::Result;
use forge_diff::body::BodyKind;
use forge_git::{
    content::{ContentSource, SourceUnavailable, WorktreeConversion, acquire_source},
    repository::RepositoryState,
    snapshot::{ChangeKind, ObjectState, PathRecord, PathState},
    store::RepositoryStore,
};
use forge_syntax::{syntax::SyntaxLanguage};

use crate::StatusSection;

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
) -> Result<forge_diff::body::DiffContent> {
    if let Some(prepared) = prepared
        && let Some(analysis) = prepared.load(repository, store).await?
    {
        return Ok(forge_diff::body::DiffContent::Text(
            analysis.source().clone(),
        ));
    }
    let selected = selection(record, section)?;
    let old_path = match (&record.state, section) {
        (
            PathState::Tracked {
                relocation: Some(move_),
                ..
            },
            StatusSection::Staged,
        ) => &move_.origin,
        _ => &record.path,
    };
    Ok(repository
        .diff_content(
            store,
            [old_path.clone(), record.path.clone()],
            [selected.old, selected.new],
        )
        .await?
        .value)
}

pub(crate) async fn sources(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    record: &PathRecord,
    section: StatusSection,
) -> Result<(DocumentPair<forge_syntax::source::SourceVersion>, BodyKind)> {
    let selected = selection(record, section)?;
    let old = acquire_source(store, repository, selected.old).await?;
    let new = acquire_source(store, repository, selected.new).await?;
    Ok((DocumentPair::Both( old, new ), selected.kind))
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

/// Select syntax only for complete editable sources, never expanded LFS display content.
pub(crate) fn diff_language(
    path: &forge_git::RepositoryPath,
    source: &DocumentPair<forge_syntax::source::SourceVersion>,
) -> Option<SyntaxLanguage> {
    if source.display_only() {
        return None;
    }
    SyntaxLanguage::for_path(&path.display_label())
}

/// Reject selected stash transfers and discards that touch an LFS path.
pub(crate) async fn ensure_non_lfs(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    selected: Vec<forge_git::RepositoryPath>,
) -> Result<()> {
    if let Some(path) = repository.lfs_paths(store, selected).await?.value.first() {
        crate::error::bail!(
            "This action does not support Git LFS files: {}",
            path.display_label()
        );
    }
    Ok(())
}
