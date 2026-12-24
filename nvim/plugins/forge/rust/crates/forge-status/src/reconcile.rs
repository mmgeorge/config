use crate::StatusSection;
use crate::document::{FileTarget, StatusDocument, context_cost, inventory};
use crate::error::{Result, ensure};
use crate::protocol::*;
use forge_git::snapshot::PathState;
use std::collections::HashSet;

pub(crate) fn reconcile(
    document: &mut StatusDocument,
    displayed_head: &forge_git::snapshot::HeadState,
    path_snapshots: &[forge_git::snapshot::PathSnapshot],
    context: Option<crate::context::StatusContext>,
    ignored: crate::ignored::IgnoredPathSet,
) -> Result<Option<StatusDelta>> {
    document._admission.check()?;
    let before = document.snapshot();
    let selection = crate::selection::SelectionVersion::capture(document);
    let mut sequence = document.sequence;
    let (order, mut file, mut retained_bytes) =
        inventory(path_snapshots, &ignored, &document.file, &mut sequence)?;
    retained_bytes += context_cost(context.as_ref())
        + document
            .local_path
            .as_ref()
            .map_or(0, |path| path.retained_bytes());
    let mut unchanged = HashSet::new();
    for (target, next) in &mut file {
        if let Some(previous) = document.file.get(target) {
            if same_source(previous, next) {
                if let Some(statistics) = previous.source_statistics {
                    next.retain_statistics(statistics);
                }
                unchanged.insert(target.clone());
                retained_bytes += previous.retained_bytes;
            } else {
                ensure!(
                    previous.generation < forge_buffer::MAX_COUNTER,
                    "body generation exhausted"
                );
                next.generation = previous.generation + 1;
            }
        }
    }
    let next_revision = document.revision.next()?;
    for (target, mut previous) in document.file.drain() {
        if let std::collections::hash_map::Entry::Occupied(mut next) = file.entry(target)
            && unchanged.contains(next.key())
        {
            previous.record = next.get().record.clone();
            previous.stamp = next.get().stamp.clone();
            previous.origin_stamp = next.get().origin_stamp.clone();
            next.insert(previous);
        }
    }
    document.file = file;
    document.order = order;
    document.sequence = sequence;
    document
        .hunk
        .retain(|_, hunk| unchanged.contains(&hunk.file));
    document.displayed_head = displayed_head.clone();
    document.context = context;
    document.ignored = ignored;
    document.retained_bytes = retained_bytes;
    let after = document.snapshot();
    if before == after {
        return Ok(None);
    }
    document.revision = next_revision;
    crate::selection::remember(document, selection);
    Ok(Some(delta(&before, &document.snapshot())))
}

pub(crate) fn delta(before: &crate::StatusSnapshot, after: &crate::StatusSnapshot) -> StatusDelta {
    let previous: std::collections::HashMap<_, _> =
        before.file.iter().map(|file| (file.id, file)).collect();
    let current: HashSet<_> = after.file.iter().map(|file| file.id).collect();
    let mut section_edit = Vec::new();
    for kind in [
        StatusSection::Unstaged,
        StatusSection::Staged,
        StatusSection::Conflicted,
        StatusSection::Ignored,
    ] {
        let members = |snapshot: &crate::StatusSnapshot| -> Vec<u64> {
            snapshot
                .section
                .iter()
                .find(|s| s.kind == kind)
                .map(|s| s.file.clone())
                .unwrap_or_default()
        };
        let old = members(before);
        let new = members(after);
        if old == new {
            continue;
        }
        let positions: std::collections::HashMap<_, _> =
            old.iter().enumerate().map(|(i, id)| (*id, i)).collect();
        let (mut left, mut right) = (0, 0);
        for (next, id) in new.iter().enumerate() {
            if let Some(&index) = positions.get(id)
                && index >= left
            {
                if left < index || right < next {
                    section_edit.push(SectionEdit {
                        kind,
                        start: left,
                        removed: index - left,
                        file: new[right..next].to_vec(),
                    });
                }
                left = index + 1;
                right = next + 1;
            }
        }
        if left < old.len() || right < new.len() {
            section_edit.push(SectionEdit {
                kind,
                start: left,
                removed: old.len() - left,
                file: new[right..].to_vec(),
            });
        }
    }
    StatusDelta {
        moved: Vec::new(),
        diff_view: (before.diff_view != after.diff_view).then_some(after.diff_view),
        document: after.document.clone(),
        base: before.revision,
        next: after.revision,
        removed: before
            .file
            .iter()
            .filter(|file| !current.contains(&file.id))
            .map(|file| file.id)
            .collect(),
        file: after
            .file
            .iter()
            .filter(|file| {
                previous
                    .get(&file.id)
                    .is_none_or(|previous| **previous != **file)
            })
            .cloned()
            .collect(),
        section: Vec::new(),
        section_edit,
        pending: after.pending.clone(),
        head: (before.head != after.head).then(|| after.head.clone()),
        context: (before.context != after.context)
            .then(|| after.context.clone())
            .flatten(),
    }
}

/// Merge sorted affected files with the existing inventory, recording base-relative runs.
fn dense_order(
    doc: &StatusDocument,
    old: &[forge_buffer::identity::TargetId],
    order: &[forge_buffer::identity::TargetId],
    files: &std::collections::HashMap<forge_buffer::identity::TargetId, FileTarget>,
) -> (Vec<forge_buffer::identity::TargetId>, Vec<SectionEdit>) {
    use crate::document::section_rank;
    use std::cmp::Ordering;
    let replaced: HashSet<_> = old.iter().collect();
    let mut merged = Vec::with_capacity(doc.order.len() - old.len() + order.len());
    let mut edits: Vec<SectionEdit> = Vec::new();
    let mut base_position = [0; 4];
    let (mut left, mut right) = (0, 0);
    while left < doc.order.len() || right < order.len() {
        let prior = doc.order.get(left);
        let next = order.get(right);
        let comparison = match (prior, next) {
            (Some(a), Some(b)) => {
                let (a, b) = (&doc.file[a], &files[b]);
                section_rank(a.section)
                    .cmp(&section_rank(b.section))
                    .then_with(|| a.record.path.raw().cmp(b.record.path.raw()))
            }
            (Some(_), None) => Ordering::Less,
            (None, Some(_)) => Ordering::Greater,
            (None, None) => break,
        };
        let take_old = comparison != Ordering::Greater;
        let take_new = comparison != Ordering::Less;
        let record = if take_old {
            &doc.file[&doc.order[left]]
        } else {
            &files[&order[right]]
        };
        let kind = if record.section == StatusSection::Untracked {
            StatusSection::Unstaged
        } else {
            record.section
        };
        let start = &mut base_position[usize::from(section_rank(kind))];
        let retained =
            prior == next || (take_old && !take_new && !replaced.contains(&doc.order[left]));
        if !retained {
            if edits
                .last()
                .is_none_or(|edit| edit.kind != kind || edit.start + edit.removed != *start)
            {
                edits.push(SectionEdit {
                    kind,
                    start: *start,
                    removed: 0,
                    file: Vec::new(),
                });
            }
            let edit = edits.last_mut().expect("active section splice");
            edit.removed += usize::from(take_old);
            if take_new {
                edit.file.push(files[&order[right]].id);
            }
        }
        if take_new {
            merged.push(order[right].clone());
            right += 1;
        } else if retained {
            merged.push(doc.order[left].clone());
        }
        if take_old {
            left += 1;
            *start += 1;
        }
    }
    (merged, edits)
}

/// Reconcile the current snapshots of known paths. Positions in the emitted edits
/// refer to the base order, even when several paths enter at the same offset.
pub(crate) fn paths(
    doc: &mut StatusDocument,
    old: &[forge_buffer::identity::TargetId],
    path_snapshots: &[forge_git::snapshot::PathSnapshot],
) -> Result<(Vec<SectionEdit>, Vec<forge_buffer::identity::TargetId>)> {
    use crate::document::{inventory_for, section_rank};
    use std::collections::BTreeMap;
    let mut sequence = doc.sequence;
    let (order, mut files, _) = inventory_for(
        path_snapshots,
        &doc.ignored,
        old.iter().map(|id| &doc.file[id]),
        &mut sequence,
    )?;
    let mut splices = BTreeMap::new();
    let dense = (old.len().max(order.len()) >= doc.order.len().div_ceil(8))
        .then(|| dense_order(doc, old, &order, &files));
    let mut unchanged = HashSet::new();
    let cost = |f: &FileTarget| {
        f.record.path.retained_bytes() * 4
            + 1024
            + f.retained_bytes
            + f.prepared.as_ref().map_or(0, |p| p.retained_bytes())
    };
    let mut bytes = doc.retained_bytes;
    for id in old {
        let previous = &doc.file[id];
        bytes = bytes.saturating_sub(cost(previous));
        if let Some(next) = files.get_mut(id) {
            if same_source(previous, next) {
                if let Some(statistics) = previous.source_statistics {
                    next.retain_statistics(statistics);
                }
                unchanged.insert(id.clone());
            } else {
                ensure!(
                    previous.generation < forge_buffer::MAX_COUNTER,
                    "body generation exhausted"
                );
                next.generation = previous.generation + 1;
            }
        } else if dense.is_none() {
            let kind = if previous.section == StatusSection::Untracked {
                StatusSection::Unstaged
            } else {
                previous.section
            };
            let start = doc
                .path_position(kind, &previous.record.path)
                .map_err(|_| crate::error::rejected!("missing ordered file"))?;
            let edit = splices
                .entry((start, section_rank(kind)))
                .or_insert_with(|| SectionEdit {
                    kind,
                    start: start - doc.section_start(kind),
                    removed: 0,
                    file: Vec::new(),
                });
            edit.removed += 1;
        }
    }
    for id in order
        .iter()
        .take(if dense.is_some() { 0 } else { order.len() })
    {
        let file = &files[id];
        if doc.file.contains_key(id) {
            continue;
        }
        let kind = if file.section == StatusSection::Untracked {
            StatusSection::Unstaged
        } else {
            file.section
        };
        let start = doc
            .path_position(kind, &file.record.path)
            .unwrap_or_else(|index| index);
        splices
            .entry((start, section_rank(kind)))
            .or_insert_with(|| SectionEdit {
                kind,
                start: start - doc.section_start(kind),
                removed: 0,
                file: Vec::new(),
            })
            .file
            .push(file.id);
    }
    for id in old {
        let mut previous = doc.file.remove(id).expect("captured file");
        if unchanged.contains(id) {
            let next = files.get_mut(id).expect("retained file");
            previous.record = next.record.clone();
            previous.stamp = next.stamp.clone();
            previous.origin_stamp = next.origin_stamp.clone();
            *next = previous;
        } else {
            for target in &previous.published_targets {
                doc.hunk.remove(target);
            }
        }
    }
    let edits = if let Some((merged, edits)) = dense {
        doc.order = merged;
        edits
    } else {
        for ((start, _), edit) in splices.iter().rev() {
            doc.order.splice(
                *start..start + edit.removed,
                edit.file.iter().copied().map(file_target),
            );
        }
        splices.into_values().collect()
    };
    doc.sequence = sequence;
    doc.retained_bytes = bytes + files.values().map(cost).sum::<usize>();
    doc.file.extend(files);
    Ok((edits, order))
}
fn same_source(previous: &FileTarget, next: &FileTarget) -> bool {
    if previous.section != next.section || previous.record.path != next.record.path {
        return false;
    }
    if previous.review.is_some()
        && (previous.record.state != next.record.state || previous.stamp != next.stamp)
    {
        return false;
    }
    if next.section != StatusSection::Staged
        && (previous.stamp == forge_git::snapshot::WorktreeStamp::Unchecked
            || next.stamp == forge_git::snapshot::WorktreeStamp::Unchecked)
    {
        return false;
    }
    match (&previous.record.state, &next.record.state, next.section) {
        (
            PathState::Tracked {
                head: previous_head,
                index: previous_index,
                ..
            },
            PathState::Tracked {
                head: next_head,
                index: next_index,
                ..
            },
            StatusSection::Staged,
        ) => {
            previous_head == next_head
                && previous_index == next_index
                && previous.record.staged == next.record.staged
        }
        (
            PathState::Tracked {
                index: previous_index,
                ..
            },
            PathState::Tracked {
                index: next_index, ..
            },
            StatusSection::Unstaged,
        ) => {
            previous_index == next_index
                && previous.stamp == next.stamp
                && previous.record.unstaged == next.record.unstaged
        }
        _ => {
            previous.record.state == next.record.state
                && previous.record.staged == next.record.staged
                && previous.record.unstaged == next.record.unstaged
                && previous.record.worktree_mode == next.record.worktree_mode
                && previous.record.submodule == next.record.submodule
                && previous.record.content == next.record.content
                && previous.stamp == next.stamp
                && previous.origin_stamp == next.origin_stamp
        }
    }
}
