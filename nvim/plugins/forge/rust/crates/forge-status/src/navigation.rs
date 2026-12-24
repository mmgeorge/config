use std::path::Path;

use crate::error::{Context, Result};
use crate::{
    BodyState, StatusSection,
    document::{FileTarget, StatusDocument},
    protocol::{StatusLocation, file_target},
};
use forge_buffer::{block::TextPosition, identity::TargetId};
use forge_diff::RawHunk;
use forge_syntax::source::SourceSide;

pub(crate) enum Destination {
    Demand(TargetId),
    Header(StatusLocation),
    End,
}

/// Identify the next body to load or the exact published row to reveal.
pub(crate) enum SourceDestination {
    Demand(u64),
    Row(StatusLocation),
    End,
}

/// Translate unchanged worktree rows through unstaged edits into index rows.
/// A row inside an unstaged addition or replacement has no index counterpart.
fn index_line(hunks: &[RawHunk], line: usize) -> Option<usize> {
    let index = hunks.partition_point(|hunk| hunk.new_lines.end <= line);
    if hunks
        .get(index)
        .is_some_and(|hunk| hunk.new_lines.contains(&line))
    {
        return None;
    }
    if index == 0 {
        return Some(line);
    }
    let previous = &hunks[index - 1];
    previous
        .old_lines
        .end
        .checked_add(line - previous.new_lines.end)
}

/// Find the changed row under a worktree coordinate, preferring the unstaged side.
pub(crate) fn source_destination(
    document: &StatusDocument,
    filename: &Path,
    line: usize,
) -> SourceDestination {
    use SourceDestination::{Demand, End};
    use StatusSection::{Conflicted, Ignored, Staged, Unstaged, Untracked};

    let Some(relative) = document
        .repository
        .identity
        .worktree_root
        .as_ref()
        .and_then(|root| filename.strip_prefix(root).ok())
        .and_then(Path::to_str)
    else {
        return End;
    };
    if document.comparison.is_some() {
        return End;
    }
    let relative = if cfg!(windows) {
        relative.replace('\\', "/").into()
    } else {
        std::borrow::Cow::Borrowed(relative)
    };
    let mut staged = None;
    let mut worktree = None;
    for file in document
        .file
        .values()
        .filter(|file| file.record.path.raw() == relative.as_bytes())
    {
        match file.section {
            Staged => staged = Some(file),
            Unstaged | Untracked => worktree = Some(file),
            Conflicted | Ignored => return End,
        }
    }
    let Some(file) = worktree else {
        return staged.map_or(End, |file| changed_destination(file, line));
    };
    let Some(analysis) = file.source_state.analysis() else {
        return match file.source_state.state() {
            BodyState::Deferred | BodyState::Loading => Demand(file.id),
            _ => End,
        };
    };
    match index_line(analysis.hunks(), line) {
        None => changed_destination(file, line),
        Some(line) => {
            // An unstaged rename compares the destination against the index's original path.
            if let Some(origin) = file.record.source_paths().nth(1) {
                staged = document.file.values().find(|candidate| {
                    candidate.section == Staged && candidate.record.path == *origin
                });
            }
            staged.map_or(End, |file| changed_destination(file, line))
        }
    }
}

/// Resolve only actual new-side edits, never context or an old-side deletion.
fn changed_destination(file: &FileTarget, line: usize) -> SourceDestination {
    use SourceDestination::{Demand, End, Row};

    if let Some(analysis) = file.source_state.analysis()
        && !analysis
            .hunks()
            .iter()
            .any(|hunk| hunk.new_lines.contains(&line))
    {
        return End;
    }
    if let Some(body) = &file.body
        && let Some((block, _)) = file
            .changed_row
            .iter()
            .find(|(_, row)| row.coordinate.side == SourceSide::New && row.coordinate.line == line)
    {
        return Row(StatusLocation::Body {
            file: file.id,
            generation: file.generation,
            revision: body.revision(),
            block: block.clone(),
            position: TextPosition { row: 0, column: 0 },
            target: None,
        });
    }
    match file.source_state.state() {
        BodyState::Deferred | BodyState::Loading | BodyState::Partial => Demand(file.id),
        BodyState::Ready | BodyState::Unavailable(_) | BodyState::Failed(_) => End,
    }
}

pub(crate) fn destination(
    document: &StatusDocument,
    origin: &StatusLocation,
    forward: bool,
) -> Result<Destination> {
    let origin_file = match origin {
        StatusLocation::File { id } => Some(file_target(*id)),
        StatusLocation::Body { file, .. } => Some(file_target(*file)),
        StatusLocation::Section { section } => document
            .order
            .iter()
            .find(|target| {
                let file = &document.file[*target];
                file.section == *section
                    || (*section == StatusSection::Unstaged
                        && file.section == StatusSection::Untracked)
            })
            .cloned(),
        _ => None,
    };
    let recent = matches!(origin, StatusLocation::Context { role } if role.starts_with("recent:"))
        || matches!(origin, StatusLocation::Boundary { after_files: true });
    if (origin_file.is_none() && recent && forward)
        || (origin_file.is_none() && !recent && !forward)
    {
        return Ok(Destination::End);
    }
    let start = origin_file
        .as_ref()
        .and_then(|target| document.order.iter().position(|entry| entry == target));
    let index: Box<dyn Iterator<Item = usize>> = if forward {
        Box::new(start.unwrap_or(0)..document.order.len())
    } else {
        Box::new((0..start.map_or(document.order.len(), |index| index + 1)).rev())
    };
    for index in index {
        let target = &document.order[index];
        let file = &document.file[target];
        let same = origin_file.as_ref() == Some(target);
        let incomplete = matches!(
            file.source_state.state(),
            BodyState::Deferred | BodyState::Loading | BodyState::Partial
        );
        let origin_body = if same {
            match origin {
                StatusLocation::Body {
                    block, position, ..
                } => Some((block, position)),
                _ => None,
            }
        } else {
            None
        };
        if !forward && same && origin_body.is_none() {
            continue;
        }
        if !forward && !same && incomplete {
            return Ok(Destination::Demand(target.clone()));
        }
        if let Some(body) = file.body.as_ref() {
            let origin_index = origin_body.and_then(|(block, _)| body.block_index(block));
            let group = file
                .group
                .values()
                .map(|group| &group.header)
                .collect::<std::collections::HashSet<_>>();
            let mut header: Vec<_> = body
                .blocks(body.revision(), 0..body.block_count())?
                .enumerate()
                .filter(|(_, block)| {
                    group.contains(&block.id)
                        || !block.metadata.section.is_empty() && !block.metadata.target.is_empty()
                })
                .collect();
            if !forward {
                header.reverse();
            }
            for (index, block) in header {
                let eligible = match origin_index {
                    Some(origin_index) if forward => index > origin_index,
                    Some(origin_index) => {
                        index < origin_index
                            || (index == origin_index
                                && origin_body.is_some_and(|(_, position)| {
                                    position.row > 0 || position.column > 0
                                }))
                    }
                    None => true,
                };
                if eligible {
                    return Ok(Destination::Header(StatusLocation::Body {
                        file: file.id,
                        generation: file.generation,
                        revision: body.revision(),
                        block: block.id.clone(),
                        position: TextPosition { row: 0, column: 0 },
                        target: Some(
                            block
                                .metadata
                                .target
                                .first()
                                .context("hunk header target missing")?
                                .id
                                .clone(),
                        ),
                    }));
                }
            }
        }
        if incomplete {
            return Ok(Destination::Demand(target.clone()));
        }
    }
    Ok(Destination::End)
}
