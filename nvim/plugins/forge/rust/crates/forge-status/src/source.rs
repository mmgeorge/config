use forge_diff::source::DocumentPair;
use std::sync::Arc;

use crate::error::{Result, ensure};
use forge_diff::body::BodyKind;
use forge_git::{
    content::{ContentSource, SourceUnavailableError, WorktreeConversion, acquire_source},
    repository::RepositoryState,
    snapshot::{ChangeKind, ObjectState, PathRecord, PathState},
    store::RepositoryStore,
};
use forge_diff_view::blocks::optional_syntax_pair;
use forge_syntax::{
    syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage},
    workers::WorkPriority,
};

use crate::{StatusSection, StatusService, mutation::IndexPreview};

/// Text analysis and syntax, or the summary of an unsupported diff body.
pub(crate) enum LoadedBody {
    Text(
        forge_diff::cache::AnalysisHandle,
        Option<HighlightedSource>,
        Option<HighlightedSource>,
        Option<String>,
    ),
    Summary(String),
}

struct SourceSelection {
    old: Option<ContentSource>,
    new: Option<ContentSource>,
    kind: BodyKind,
}

/// Load a file comparison from the captured sources and attach any available syntax.
pub(crate) async fn load_body(
    service: &StatusService,
    repository: &Arc<RepositoryState>,
    record: &PathRecord,
    section: StatusSection,
    prepared: Option<&forge_git::snapshot::PreparedAnalysis>,
    preview: Option<&IndexPreview>,
) -> Result<LoadedBody> {
    let generation = repository.generation();
    let content =
        load_content(&service.store, repository, record, section, prepared, preview).await?;
    let source = match content {
        forge_diff::body::DiffContent::Text(source) => source,
        forge_diff::body::DiffContent::Binary { before, after } => {
            return Ok(LoadedBody::Summary(
                forge_diff_view::file_header::binary_summary(Some((before, after))),
            ));
        }
        forge_diff::body::DiffContent::MissingPayload { before, after } => {
            return Err(forge_git::content::SourceUnavailableError(format!(
                "LFS content not downloaded: {}",
                forge_diff_view::file_header::size_change(before, after)
            ))
            .into());
        }
    };
    let (old_syntax, new_syntax, diagnostic) = source_syntax(&service.syntax, record, &source).await;
    let analysis = source
        .prepare(&service.diff, [old_syntax.as_ref(), new_syntax.as_ref()])
        .analyze_one(WorkPriority::Visible)
        .await
        .map_err(|error| crate::StatusError::external("compare Status sources", error))?;
    ensure!(
        preview.is_some() || generation == repository.generation(),
        "status body source generation changed"
    );
    Ok(LoadedBody::Text(
        analysis, old_syntax, new_syntax, diagnostic,
    ))
}

/// Load binary, text, or missing-payload content for the current index or its preview.
pub(crate) async fn load_content(
    store: &RepositoryStore,
    repository: &Arc<RepositoryState>,
    record: &PathRecord,
    section: StatusSection,
    prepared: Option<&forge_git::snapshot::PreparedAnalysis>,
    preview: Option<&IndexPreview>,
) -> Result<forge_diff::body::DiffContent> {
    if preview.is_some()
        && !repository
            .lfs_paths(store, record.source_paths().cloned().collect())
            .await?
            .value
            .is_empty()
    {
        return Err(forge_git::content::SourceUnavailableError(
            "LFS content awaits index settlement".into(),
        )
        .into());
    }
    if let Some(preview) = preview {
        Ok(forge_diff::body::DiffContent::Text(
            preview.sources(store, repository, section).await?,
        ))
    } else {
        body_sources(store, repository, record, section, prepared).await
    }
}

/// Load highlights for the comparison sides and capture parser diagnostics.
pub(crate) async fn source_syntax(
    syntax: &Arc<SourceAnalysis>,
    record: &PathRecord,
    source: &DocumentPair<forge_syntax::source::SourceVersion>,
) -> (
    Option<HighlightedSource>,
    Option<HighlightedSource>,
    Option<String>,
) {
    let Some(language) = diff_language(&record.path, source) else {
        return (None, None, None);
    };
    optional_syntax_pair(
        syntax,
        ParseRequest {
            source: source.old().clone(),
            language,
            priority: WorkPriority::Visible,
            deadline: None,
        },
        ParseRequest {
            source: source.new_side().clone(),
            language,
            priority: WorkPriority::Visible,
            deadline: None,
        },
    )
    .await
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
            return Err(SourceUnavailableError(
                "conflicted or unsupported source requires explicit index-stage selection".into(),
            )
            .into());
        }
    };
    Ok(SourceSelection { old, new, kind })
}

/// Load a verified cached analysis source or acquire fresh canonical bytes.
async fn body_sources(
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
    Ok((DocumentPair::Both(old, new), selected.kind))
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

/// Include the old path when a write removes the origin of a rename.
pub(crate) fn write_paths(record: &PathRecord) -> impl Iterator<Item = forge_git::RepositoryPath> + '_ {
    record
        .source_paths()
        .filter(move |path| record.affects(path))
        .cloned()
}

/// Reject selected stash transfers that touch an LFS path.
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
