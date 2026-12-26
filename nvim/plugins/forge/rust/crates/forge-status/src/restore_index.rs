use forge_diff::source::DocumentPair;
use std::{collections::HashMap, sync::Arc};

use forge_diff::{
    DiffVisibility,
    edit::{EditDirection, EditSelection},
};
use forge_git::{
    snapshot::{HeadState, PathState},
    writer::{
        GitWriteAction, RestoreBranchIndex, RestoreIndexChange, RestoreIndexPath, WriteTargetState,
    },
};
use forge_syntax::source::Representation;

use crate::{
    StatusInput, StatusLocation, StatusSection, StatusSelection, StatusService, StatusSnapshot,
    document::{FileTarget, StatusDocument},
    error::{Context, Result, bail, ensure},
    protocol::file_target,
    selection::ChangeSelection,
    selection::{SelectionUnit, SelectionVersion, resolve_position},
};

/// Validate the confirmed document selection, apply it through the Git writer, and publish its result.
pub(super) async fn restore(
    service: &StatusService,
    input: StatusInput,
    selection: Option<StatusSelection>,
) -> Result<StatusSnapshot> {
    let document_handle = service.get(&input.document)?;
    let mut document = document_handle.lock().await;
    let comparison = document
        .comparison
        .as_ref()
        .filter(|view| view.worktree)
        .context("Can't discard changes outside a comparison against your current checkout.")?;
    let checkout = document
        .comparison_checkout
        .clone()
        .context("comparison has no checkout")?;
    let HeadState::Detached { target: base } = document.displayed_head else {
        bail!("comparison has no resolved base");
    };
    resolve_position(&document, &input)?;
    let paths = capture(service, &document, &input, selection.as_ref()).await?;
    let action = GitWriteAction::RestoreBranchIndex(Box::new(RestoreBranchIndex {
        reference: comparison.reference.clone(),
        base,
        checkout,
        paths,
    }));

    // Keep this document from admitting another input while its confirmed selection settles.
    let intent = service
        .writer
        .reserve_with_preconditions(Arc::clone(&document.repository), action)
        .await?;
    document._admission.check()?;
    let outcome = service.writer.submit(intent)?.finish().await?;
    if let Some(target) = outcome
        .target
        .iter()
        .find(|target| target.state != WriteTargetState::Completed)
    {
        if let Some((primary, secondary)) = outcome.failures.split_first() {
            return Err(crate::StatusError::WriteFailure {
                primary: Arc::clone(primary),
                secondary: secondary.to_vec(),
            });
        }
        bail!(
            "{}",
            target
                .diagnostic
                .as_deref()
                .unwrap_or("branch index restore did not complete")
        );
    }
    document.input.insert(input.view, input.sequence);
    drop(document);
    service.refresh(&input.document).await.map_err(|error| {
        crate::error::rejected!("changes discarded, but branch review refresh failed: {error:#}")
    })?;
    service.snapshot(&input.document).await
}

async fn capture(
    service: &StatusService,
    document: &StatusDocument,
    input: &StatusInput,
    selection: Option<&StatusSelection>,
) -> Result<Vec<RestoreIndexPath>> {
    let version = SelectionVersion::for_input(document, input, selection);
    let mut selected = HashMap::new();
    if let Some(selection) = selection {
        for location in &selection.target {
            ensure!(
                matches!(location, StatusLocation::Body { .. }),
                "select changed diff lines to restore"
            );
            version.select(location, SelectionUnit::Line, &mut selected)?;
        }
    } else {
        ensure!(
            matches!(
                input.location,
                StatusLocation::File { .. } | StatusLocation::Body { .. }
            ),
            "select a file or hunk to restore"
        );
        version.select(&input.location, SelectionUnit::DisplayedHunk, &mut selected)?;
    }
    let mut paths: HashMap<_, RestoreIndexPath> = HashMap::new();
    for (id, selected) in selected {
        let file = &document.file[&file_target(id)];
        let root = document
            .repository
            .identity
            .worktree_root
            .as_deref()
            .context("missing worktree")?;
        let review = file
            .review
            .as_ref()
            .context("branch review source expired")?;
        ensure!(
            forge_git::snapshot::read_worktree_stamp(root, &file.record.path)?
                == *review.worktree_stamp(),
            "working file changed, refresh branch review"
        );
        let record = file
            .review
            .as_ref()
            .context("branch review source expired")?
            .original_record();
        ensure!(
            std::str::from_utf8(record.path.raw()).is_ok(),
            "cannot check for unsaved buffers for a non-UTF-8 path"
        );
        let PathState::Tracked {
            head: base,
            index,
            relocation: None,
        } = &record.state
        else {
            bail!("branch restore does not support conflicts or relocated paths");
        };
        ensure!(
            [base.mode, index.mode]
                .iter()
                .all(|mode| matches!(mode, 0 | 0o100644 | 0o100755 | 0o120000)),
            "unsupported branch entry mode"
        );
        let change = if selected.whole {
            RestoreIndexChange::Whole
        } else {
            ensure!(
                base.mode != 0o120000 && index.mode != 0o120000,
                "select the whole file to restore a symbolic link"
            );
            let (source, _) = crate::source::sources(
                &service.store,
                &document.repository,
                file.review
                    .as_ref()
                    .expect("verified review")
                    .worktree_source(),
                StatusSection::Unstaged,
            )
            .await?;
            let edit = reverse_selection(file, &selected, &source)?;
            if edit.is_empty() {
                continue;
            }
            RestoreIndexChange::Text(Box::new(edit))
        };
        match paths.entry(record.path.clone()) {
            std::collections::hash_map::Entry::Vacant(entry) => {
                entry.insert(RestoreIndexPath {
                    path: record.path.clone(),
                    base: base.clone(),
                    working: index.clone(),
                    change,
                });
            }
            std::collections::hash_map::Entry::Occupied(mut entry) => {
                let target = entry.get_mut();
                target.change = match (
                    std::mem::replace(&mut target.change, RestoreIndexChange::Whole),
                    change,
                ) {
                    (RestoreIndexChange::Text(left), RestoreIndexChange::Text(right)) => {
                        RestoreIndexChange::Text(Box::new(left.combine(*right)?))
                    }
                    (RestoreIndexChange::Whole, _) | (_, RestoreIndexChange::Whole) => {
                        RestoreIndexChange::Whole
                    }
                };
            }
        }
    }
    ensure!(
        !paths.is_empty(),
        "selection contains no restorable branch changes"
    );
    let mut paths: Vec<_> = paths.into_values().collect();
    paths.sort_by(|left, right| left.path.raw().cmp(right.path.raw()));
    Ok(paths)
}

fn reverse_selection(
    file: &FileTarget,
    selected: &ChangeSelection,
    source: &DocumentPair<forge_syntax::source::SourceVersion>,
) -> Result<EditSelection> {
    let analysis = file
        .source_state
        .analysis()
        .context("selected diff is no longer loaded")?;
    ensure!(
        !analysis.source().display_only(),
        "select the whole file to restore display-only content"
    );
    let comparison = file.source_view.as_ref().and_then(|view| view.comparison());
    let edit = selected
        .capture(
            analysis,
            comparison.map(Arc::as_ref),
            DiffVisibility::All,
            EditDirection::Reverse,
        )?
        .context("selected diff contains no text edits")?;
    if edit.before().identity() == source.new_side().identity() {
        return Ok(edit);
    }
    ensure!(
        file.section == StatusSection::Staged
            && analysis.source().old().identity() == source.old().identity()
            && edit.before().identity().representation == Representation::GitCanonical,
        "selected diff is not a canonical index source"
    );

    // Translate Viewed coordinates through the unviewed edge without broadening the edit.
    let remainder = DocumentPair::Both(edit.before().clone(), source.new_side().clone()).exact();
    let raw = remainder
        .hunks()
        .iter()
        .map(|hunk| hunk.id)
        .collect::<Vec<_>>();
    let forward = EditSelection::capture(&remainder, &raw, EditDirection::Forward)?;
    ensure!(
        !edit.overlaps(&forward)?,
        "selected viewed change cannot be isolated from the unviewed changes"
    );
    Ok(edit.rebase_over(&forward.apply()?)?)
}
