use std::{collections::HashMap, sync::Arc};

use forge_buffer::identity::TargetId;
use forge_diff::edit::{EditDirection, EditSelection};
use forge_git::writer::{
    DiscardSource, GitWriteAction, GitWriteTicket, PatchDirection, PatchTarget,
};
use forge_syntax::workers::WorkPriority;

use crate::{
    StatusDelta, StatusInput, StatusSection, StatusSelection, StatusService,
    document::StatusDocument,
    error::{Context, Result, ensure},
    protocol::file_target,
    selection::{
        ChangeSelection, SelectedSource, SelectionVersion, capture_path, resolve_location,
        validate_input,
    },
    source::{sources, write_paths},
};

/// Result of applying a Status action.
#[expect(
    clippy::large_enum_variant,
    reason = "The router consumes one action immediately. Keep the public status delta inline without allocating a separate box for each reply."
)]
pub enum StatusAction {
    Accepted(crate::StatusActionAccepted, crate::StatusOperationTicket),
    Write(GitWriteTicket),
    Delta(Option<StatusDelta>),
}

/// Apply a discard or change the Forge ignore markers for a validated selection.
pub(crate) async fn write_selection(
    service: &StatusService,
    mut input: StatusInput,
    mut selection: Option<StatusSelection>,
    unignore: bool,
) -> Result<StatusAction> {
    let document_handle = service.get(&input.document)?;
    let mut document = document_handle.lock().await;
    ensure!(
        document.comparison.is_none(),
        "comparison documents are read-only"
    );
    if (input.action == "ignore" || unignore) && input.revision != document.revision {
        let captured = SelectionVersion::historical(&document, input.revision)?;
        let rebased = captured.rebase_file_selection(&document, &input, selection.as_ref())?;
        input.location = rebased.target[0].clone();
        input.revision = document.revision;
        selection = Some(rebased);
    }
    let target = validate_input(&mut document, &input)?;
    ensure!(
        matches!(input.action.as_str(), "unstage" | "discard" | "ignore"),
        "unknown status action"
    );
    let discard_lines = selection.as_ref().filter(|_| input.action == "discard");
    let selected = if let Some(selection) = discard_lines {
        SelectionVersion::for_input(&document, &input, Some(selection))
            .select_lines(selection)?
            .into_iter()
            .map(|(id, choice)| (file_target(id), choice))
            .collect()
    } else {
        selected_files(&document, selection.as_ref(), &target)?
    };
    let mut selected: Vec<_> = selected.into_iter().collect();
    selected.sort_by(|(left, _), (right, _)| {
        document.file[left]
            .record
            .path
            .raw()
            .cmp(document.file[right].record.path.raw())
    });
    let mut path_selection = HashMap::new();
    if input.action == "discard" {
        for (id, choice) in &selected {
            let entry = path_selection
                .entry(document.file[id].record.path.clone())
                .or_insert((0usize, false));
            entry.0 += 1;
            entry.1 |= !choice.whole;
        }
    }
    let mut captured = HashMap::new();
    let mut missing = Vec::new();
    for (id, _) in &selected {
        let file = &document.file[id];
        let mixed = path_selection
            .get(&file.record.path)
            .is_some_and(|(count, partial)| *count > 1 && *partial);
        if mixed {
            if let Some(analysis) = file.source_state.analysis() {
                captured.insert(id.clone(), analysis.clone());
            } else {
                missing.push((
                    id.clone(),
                    file.record.clone(),
                    file.section,
                    file.stamp.clone(),
                ));
            }
        }
    }
    if !missing.is_empty() {
        let repository = Arc::clone(&document.repository);
        drop(document);
        for (id, record, section, _) in &missing {
            let (source, _) = sources(&service.store, &repository, record, *section).await?;
            let analysis = source
                .prepare(&service.diff, [None, None])
                .analyze_one(WorkPriority::Visible)
                .await
                .map_err(|error| {
                    crate::StatusError::external("analyze discard selection", error)
                })?;
            captured.insert(id.clone(), analysis);
        }
        document = document_handle.lock().await;
        document._admission.check()?;
        ensure!(
            document.revision == input.revision
                && document.input.get(&input.view) == Some(&input.sequence),
            "discard input changed while capturing sources"
        );
        for (id, record, _, stamp) in &missing {
            let current = document
                .file
                .get(id)
                .context("discard target disappeared")?;
            ensure!(
                current.record == *record && current.stamp == *stamp,
                "discard source changed"
            );
        }
    }
    let visibility = document.diff_view.committed().visibility;
    let mut scoped_source = selected
        .iter()
        .filter(|(_, selected)| {
            input.action != "ignore" && selected.requires_comparison(visibility)
        })
        .map(|(id, _)| {
            (
                id.clone(),
                SelectedSource::capture(&document.file[id], &document.hunk),
            )
        })
        .collect::<HashMap<_, _>>();
    let mut scoped_edit = HashMap::new();
    if !scoped_source.is_empty() {
        let repository = Arc::clone(&document.repository);
        drop(document);
        for (id, source) in &mut scoped_source {
            let selected = &selected
                .iter()
                .find(|(target, _)| target == id)
                .context("selected source disappeared")?
                .1;
            source
                .prepare_comparison(service, &repository, selected.whole)
                .await?;
            if let Some(analysis) = &source.analysis {
                let edit = selected.capture(
                    analysis,
                    source.comparison.as_deref(),
                    visibility,
                    EditDirection::Reverse,
                )?;
                captured.insert(id.clone(), analysis.clone());
                scoped_edit.insert(id.clone(), edit);
            }
        }
        document = document_handle.lock().await;
        document._admission.check()?;
        ensure!(
            document.revision == input.revision
                && document.input.get(&input.view) == Some(&input.sequence),
            "scoped status input changed while capturing sources"
        );
        for (id, source) in &scoped_source {
            let current = document.file.get(id).context("scoped target disappeared")?;
            ensure!(
                current.record == source.path_snapshot.change
                    && current.stamp == source.path_snapshot.worktree
                    && current.generation == source.generation,
                "scoped status source changed"
            );
        }
    }
    let mut action = Vec::new();
    let mut path_snapshots = Vec::new();
    let displayed_head = document.displayed_head.clone();
    let mut private_path = Vec::new();
    let mut line_path = Vec::new();
    let mut ignored_unstage = std::collections::HashSet::new();
    for (id, selected) in selected {
        let file = &document.file[&id];
        if scoped_edit
            .get(&id)
            .and_then(Option::as_ref)
            .is_some_and(|edit| edit.is_empty())
        {
            continue;
        }
        if input.action == "ignore" {
            if file.section == StatusSection::Staged {
                let path: Vec<_> = write_paths(&file.record).collect();
                ignored_unstage.extend(path.iter().cloned());
                private_path.extend(path.iter().cloned());
                action.push(GitWriteAction::Unstage { path });
            } else if matches!(
                file.section,
                StatusSection::Unstaged | StatusSection::Untracked
            ) {
                private_path.push(file.record.path.clone());
            }
            continue;
        }
        if input.action == "unstage" {
            if file.section == StatusSection::Ignored {
                private_path.push(file.record.path.clone());
            }
            if file.section != StatusSection::Staged {
                continue;
            }
        }
        path_snapshots.push(forge_git::snapshot::PathSnapshot {
            change: file.record.clone(),
            worktree: file.stamp.clone(),
            origin: file.origin_stamp.clone(),
            worktree_count: None,
        });
        if selected.whole && !captured.contains_key(&id) {
            let path = write_paths(&file.record).collect();
            action.push(whole_action(file.section, path, &input.action));
        } else {
            let direction = match input.action.as_str() {
                "unstage" => PatchDirection::Unstage,
                "discard" if file.section == StatusSection::Staged => PatchDirection::DiscardStaged,
                "discard" => PatchDirection::Discard,
                _ => unreachable!("validated Git action"),
            };
            let analysis = captured
                .get(&id)
                .or(file.source_state.analysis())
                .context("selection analysis expired")?;
            if discard_lines.is_some() && !selected.whole {
                line_path.extend(file.record.source_paths().cloned());
            }
            let edit = match scoped_edit.remove(&id).flatten() {
                Some(edit) => edit,
                None if selected.whole => {
                    let hunks = selected.raw_ids(analysis);
                    EditSelection::capture(analysis, &hunks, EditDirection::Reverse)?
                }
                None => selected
                    .capture(analysis, None, visibility, EditDirection::Reverse)?
                    .context("selected edit expired")?,
            };
            action.push(GitWriteAction::Patch {
                direction,
                target: PatchTarget {
                    path: file.record.path.clone(),
                    source: analysis.source().clone(),
                    edit: Box::new(edit),
                },
            });
        }
    }
    if input.action == "discard" {
        action = combine_discard(action)?;
    }
    private_path.sort_by(|left, right| left.raw().cmp(right.raw()));
    private_path.dedup();
    let expected: crate::ignored::IgnoredPathSet = private_path
        .iter()
        .filter(|path| document.ignored.contains(*path))
        .cloned()
        .collect();
    let repository = Arc::clone(&document.repository);
    let root = repository
        .identity
        .worktree_root
        .clone()
        .context("ignored paths require worktree")?;
    let directory = service
        .ignored_directory
        .lock()
        .expect("ignored directory lock")
        .clone();
    if !private_path.is_empty() {
        ensure!(
            directory.is_some(),
            "Forge ignored-path persistence is unavailable"
        );
    }
    drop(document);
    if action.is_empty() {
        if private_path.is_empty() && visibility == forge_diff::DiffVisibility::Public {
            return Ok(StatusAction::Delta(None));
        }
        ensure!(
            !private_path.is_empty(),
            "selection contains no applicable changes"
        );
        let directory = directory.context("ignored persistence unavailable")?;
        let ignored = input.action == "ignore";
        let ignored_paths = service
            .store
            .reads
            .submit(move |cancellation| {
                cancellation.check()?;
                Ok(crate::ignored::update(
                    &directory,
                    &root,
                    &expected,
                    &private_path,
                    ignored,
                ))
            })?
            .finish()
            .await??;
        let mut document = document_handle.lock().await;
        document._admission.check()?;
        // A concurrent refresh or Git write owns newer snapshots. Reconcile from disk
        // rather than applying a marker result to a different document version.
        if document.revision != input.revision || !document.pending.is_empty() {
            drop(document);
            return Ok(StatusAction::Delta(service.refresh(&input.document).await?));
        }
        // An in-flight repository refresh may still hold the previous marker set.
        repository.invalidate()?;
        let changed = document
            .ignored
            .symmetric_difference(&ignored_paths)
            .collect();
        let ids = document.affected_targets(&changed);
        let paths: HashMap<_, _> = ids
            .iter()
            .map(|id| {
                let file = &document.file[id];
                (&file.record.path, capture_path(file))
            })
            .collect();
        let paths = paths.into_values().collect::<Vec<_>>();
        document.ignored = ignored_paths;
        let delta = crate::mutation::replace_paths(&mut document, &ids, &paths)?;
        return Ok(StatusAction::Delta(Some(delta)));
    }
    if !line_path.is_empty() {
        let opaque = repository.lfs_paths(&service.store, line_path).await?;
        ensure!(
            opaque.value.is_empty(),
            "Git LFS files can only be discarded as whole files"
        );
    }
    let action = if action.len() == 1 {
        action.pop().expect("one action")
    } else {
        GitWriteAction::Batch { action }
    };
    let mut intent = service
        .writer
        .reserve_with_preconditions(repository, action)
        .await?;
    intent.validate_source_snapshots(&displayed_head, path_snapshots)?;
    if !private_path.is_empty() {
        let directory = directory.context("ignored persistence unavailable")?;
        let ignore = input.action == "ignore";
        intent.set_settlement_handler(Arc::new(move |outcome| {
            let completed: Vec<_> = private_path
                .iter()
                .filter(|path| {
                    !ignored_unstage.contains(*path)
                        || outcome.target.iter().any(|target| {
                            target.path.as_ref() == Some(*path)
                                && target.state == forge_git::writer::WriteTargetState::Completed
                        })
                })
                .cloned()
                .collect();
            if !completed.is_empty() {
                crate::ignored::settle(&directory, &root, &expected, &completed, ignore)?;
            }
            Ok(())
        }))?;
    }
    Ok(StatusAction::Write(service.writer.submit(intent)?))
}

fn selected_files(
    document: &StatusDocument,
    selection: Option<&StatusSelection>,
    target: &TargetId,
) -> Result<HashMap<TargetId, ChangeSelection>> {
    let mut selected = HashMap::new();
    if let Some(selection) = selection {
        ensure!(
            !selection.target.is_empty(),
            "invalid status selection size"
        );
        for location in &selection.target {
            let target =
                resolve_location(document, location)?.context("status selection has no target")?;
            select_target(document, &target, &mut selected);
        }
    } else {
        select_target(document, target, &mut selected);
    }
    Ok(selected)
}

fn select_target(
    document: &StatusDocument,
    target: &TargetId,
    selected: &mut HashMap<TargetId, ChangeSelection>,
) {
    if let Some(section) = section_target(target) {
        for id in document.section_files(section) {
            selected.entry(id.clone()).or_default().whole = true;
        }
    } else if document.file.contains_key(target) {
        selected.entry(target.clone()).or_default().whole = true;
    } else if let Some(hunk) = document.hunk.get(target) {
        selected
            .entry(hunk.file.clone())
            .or_default()
            .include(&hunk.raw, hunk.declaration.as_deref());
    }
}

fn section_target(target: &TargetId) -> Option<StatusSection> {
    [
        StatusSection::Staged,
        StatusSection::Unstaged,
        StatusSection::Untracked,
        StatusSection::Conflicted,
        StatusSection::Ignored,
    ]
    .into_iter()
    .find(|section| target.0 == format!("section:{section:?}"))
}

fn whole_action(
    section: StatusSection,
    path: Vec<forge_git::RepositoryPath>,
    action: &str,
) -> GitWriteAction {
    match action {
        "unstage" => GitWriteAction::Unstage { path },
        "discard" => GitWriteAction::Discard {
            path,
            source: if section == StatusSection::Staged {
                DiscardSource::Head
            } else {
                DiscardSource::Index
            },
        },
        _ => unreachable!("validated status action"),
    }
}

fn combine_discard(action: Vec<GitWriteAction>) -> Result<Vec<GitWriteAction>> {
    let mut result: Vec<GitWriteAction> = Vec::new();
    for next in action {
        let path = match &next {
            GitWriteAction::Discard { path, .. } => &path[0],
            GitWriteAction::Patch { target, .. } => &target.path,
            _ => crate::error::bail!("invalid discard action"),
        };
        let existing = result
            .last()
            .filter(|action| match action {
                GitWriteAction::Discard { path: previous, .. } => previous.first() == Some(path),
                GitWriteAction::Patch { target, .. } => target.path == *path,
                _ => false,
            })
            .map(|_| result.len() - 1);
        let Some(index) = existing else {
            result.push(next);
            continue;
        };
        let previous = result.remove(index);
        let combined = match (previous, next) {
            (
                GitWriteAction::Discard { mut path, .. },
                GitWriteAction::Discard { path: other, .. },
            ) => {
                path.extend(other);
                path.sort_by(|left, right| left.raw().cmp(right.raw()));
                path.dedup();
                GitWriteAction::Discard {
                    path,
                    source: DiscardSource::Head,
                }
            }
            (
                GitWriteAction::Patch {
                    direction: PatchDirection::DiscardStaged,
                    target: staged,
                },
                GitWriteAction::Patch {
                    direction: PatchDirection::Discard,
                    target: unstaged,
                },
            )
            | (
                GitWriteAction::Patch {
                    direction: PatchDirection::Discard,
                    target: unstaged,
                },
                GitWriteAction::Patch {
                    direction: PatchDirection::DiscardStaged,
                    target: staged,
                },
            ) => GitWriteAction::DiscardCombined { staged, unstaged },
            _ => crate::error::bail!("incompatible discard selections for one path"),
        };
        result.insert(index, combined);
    }
    Ok(result)
}
