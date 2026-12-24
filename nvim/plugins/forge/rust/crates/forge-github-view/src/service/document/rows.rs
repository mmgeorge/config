use std::collections::BTreeMap;

use crate::error::{Context, Result, ensure};
use crate::review::section::{
    ReviewCommitPresentation, ReviewSectionItem, ReviewSectionKind, ReviewSectionState,
};
use crate::review::{ReviewDocument, ReviewMode, ReviewTarget};
use crate::service::blocks::{add_fold, fold_blocks};
use crate::service::thread_render;
use forge_buffer::block::{
    BlockMetadata, BufferBlock, Decoration, EditableRegion, TextChunk, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, EditSequence, RegionId, RegionRevision, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_diff_view::file_header::FileChange;
use forge_diff_view::presentation::file_review::{FileReviewSection, ReviewProgress};
use forge_diff_view::presentation::title_block;
use forge_markdown::markdown::MarkdownLink;
use forge_syntax::syntax::HighlightedSource;

/// Visible text and editing identity for a field.
pub(super) struct RegionPresentation {
    pub(super) region: RegionId,
    pub(super) revision: RegionRevision,
    pub(super) sequence: EditSequence,
    pub(super) text: String,
    pub(super) editable: bool,
}

/// Captured diff rows and their action targets.
pub(super) struct BodyCapture<Rows> {
    pub(super) rows: Rows,
    pub(super) targets: BTreeMap<TargetId, ReviewTarget>,
}

/// Review inputs detached from the live document before rendering.
pub(super) struct ReviewRows {
    pub(super) region: Vec<RegionPresentation>,
    pub(super) section: BTreeMap<ReviewSectionKind, ReviewSectionState>,
    pub(super) file: BTreeMap<String, BodyCapture<Vec<BufferBlock>>>,
    pub(super) commits: BTreeMap<String, BodyCapture<Vec<Vec<BufferBlock>>>>,
    pub(super) repository: String,
    pub(super) mode: ReviewMode,
    pub(super) viewed_file: ReviewProgress,
    pub(super) review_header: Option<Vec<BufferBlock>>,
}

/// Rendered rows and the new placement of captured diffs.
pub(super) struct RenderedRows {
    pub(super) block: Vec<BufferBlock>,
    pub(super) link: BTreeMap<BlockId, Vec<MarkdownLink>>,
    pub(super) target: BTreeMap<TargetId, ReviewTarget>,
    pub(super) published_file: BTreeMap<String, usize>,
    pub(super) published_commit: BTreeMap<String, Vec<usize>>,
    pub(super) detached_file: BTreeMap<String, BodyCapture<Vec<BufferBlock>>>,
    pub(super) detached_commit: BTreeMap<String, BodyCapture<Vec<Vec<BufferBlock>>>>,
}

impl ReviewRows {
    /// Render the captured review at the editor's width and retain diff placement for reflow.
    pub(super) fn render(
        self,
        width: &WidthProfile,
        body_syntax: Option<&HighlightedSource>,
    ) -> Result<RenderedRows> {
        let Self {
            region,
            section,
            mut file,
            mut commits,
            repository,
            mode,
            viewed_file,
            review_header,
        } = self;
        let mut block = review_header.unwrap_or_else(|| Vec::with_capacity(region.len() * 2));
        let mut description = Vec::new();
        let mut authored = Vec::new();
        let mut header = BTreeMap::new();
        let mut link = BTreeMap::new();
        let mut target = BTreeMap::new();
        let mut published_file = BTreeMap::new();
        let mut published_commit = BTreeMap::new();
        for region in region {
            let region_id = region.region.0.clone();
            let mut body_block = region_block(region, width, &mut link)?;
            if region_id == "body" && let Some(syntax) = body_syntax {
                // The editor draws the description's rendered-mode marks from fresh
                // styles, because marks in this snapshot would not follow local typing.
                body_block.metadata.decoration.clear();
                for row in 0..body_block.text.row_count() {
                    forge_diff_view::blocks::append_syntax_row(
                        &mut body_block.metadata,
                        syntax,
                        row,
                        row,
                        body_block.text.row(row).expect("description row"),
                    )?;
                }
            }
            if region_id == "reviewers" || crate::review::METADATA.contains(&region_id.as_str()) {
                header.insert(region_id, body_block);
                continue;
            }
            let label_block = region_label(&region_id, &body_block)?;
            if region_id == "body" {
                description.push(label_block);
                description.push(body_block);
            } else if region_id == "title" {
                block.push(body_block);
            } else {
                authored.push(label_block);
                authored.push(body_block);
            }
        }
        let reviewer = if section
            .get(&ReviewSectionKind::RequestedReviewers)
            .is_some_and(|state| state.diagnostic.is_some())
        {
            if let Some(row) = header.get_mut("reviewers") {
                row.metadata.editable_region.clear();
            }
            "Unavailable"
        } else {
            "Loading..."
        };
        let head_commit = section
            .get(&ReviewSectionKind::Overview)
            .and_then(|state| state.item.first())
            .and_then(|overview| {
                overview
                    .detail
                    .iter()
                    .find_map(|(label, value)| (label == "Head commit").then_some(value))
            })
            .and_then(|head_sha| {
                section
                    .get(&ReviewSectionKind::Commits)
                    .into_iter()
                    .flat_map(|state| &state.item)
                    .filter_map(|item| item.commit.as_ref())
                    .find(|commit| commit.sha == *head_sha)
            })
            .cloned()
            .or_else(|| {
                section
                    .get(&ReviewSectionKind::Overview)
                    .and_then(|state| state.item.first())
                    .and_then(|item| item.commit.clone())
            });
        let commit_activity = section
            .get(&ReviewSectionKind::Commits)
            .into_iter()
            .flat_map(|state| &state.item)
            .filter_map(|item| item.commit.as_ref())
            .map(|commit| commit.committed_at.clone())
            .collect::<Vec<_>>();
        let mut section: Vec<_> = section.into_iter().collect();
        section.sort_by_key(|(kind, _)| match kind {
            ReviewSectionKind::Overview => 0,
            ReviewSectionKind::RequestedReviewers => 1,
            ReviewSectionKind::Checks => 2,
            ReviewSectionKind::Reviews => 3,
            ReviewSectionKind::Conversation => 4,
            ReviewSectionKind::Files => 5,
            ReviewSectionKind::ReviewComments => 6,
            ReviewSectionKind::Threads => 7,
            ReviewSectionKind::Commits => 8,
        });
        let mut display_sections = Vec::with_capacity(section.len() + 1);
        let mut split_files = BTreeMap::new();
        for path in viewed_file.partial_files() {
            if let Some(body) = file.get(path) {
                split_files
                    .insert(path.clone(), viewed_file.split(path, body.rows.clone()));
            }
        }
        for (kind, state) in section {
            if kind == ReviewSectionKind::Files
                && mode == ReviewMode::Batched
            {
                for (section, files) in state.partition_files(&viewed_file) {
                    display_sections.push((
                        kind,
                        files,
                        format!("section:Files:{}", section.name()),
                        Some(section),
                        true,
                    ));
                }
            } else {
                display_sections.push((
                    kind,
                    state,
                    format!("section:{kind:?}"),
                    None,
                    false,
                ));
            }
        }
        for (kind, mut state, prefix, heading, keep_empty) in display_sections {
            if kind == ReviewSectionKind::Commits {
                state.item.reverse();
            }
            if kind == ReviewSectionKind::RequestedReviewers {
                continue;
            }
            if kind == ReviewSectionKind::Overview {
                if state.item.is_empty() {
                    for (name, region) in HEADER_ROWS {
                        let value = if name == "Repo" {
                            repository.as_str()
                        } else if state.diagnostic.is_some() {
                            "Unavailable"
                        } else {
                            "Loading..."
                        };
                        block.push(match header.get(region) {
                            Some(field) => field.clone(),
                            None => header_row(name, value, "ForgeStatusPR")?,
                        });
                    }
                }
                for item in &state.item {
                    block.extend(overview_blocks(
                        item,
                        &repository,
                        (mode, reviewer),
                        &header,
                        head_commit.as_ref(),
                        &commit_activity,
                        &mut target,
                    )?);
                }
                if let Some(diagnostic) = &state.diagnostic {
                    block.push(render_markdown(
                        BlockId(format!("{prefix}:diagnostic")),
                        diagnostic,
                        width,
                        &mut link,
                    )?);
                }
                append_description(&mut block, &mut description)?;
                block.append(&mut authored);
                block.push(comment_boundary()?);
                continue;
            }
            if state.complete
                && state.item.is_empty()
                && state.diagnostic.is_none()
                && kind != ReviewSectionKind::Checks
                && !keep_empty
            {
                continue;
            }
            append_description(&mut block, &mut description)?;
            block.push(title_block(format!("{prefix}:space"), "")?);
            let section_start = block.len();
            block.push(title_block(
                format!("{prefix}:heading"),
                &section_heading(kind, heading, state.item.len()),
            )?);
            if kind == ReviewSectionKind::Checks
                && state.complete
                && state.item.is_empty()
                && state.diagnostic.is_none()
            {
                let mut empty = title_block(format!("{prefix}:empty"), "No checks")?;
                empty.metadata.decoration[0].capture = "ForgeStatusDate".into();
                block.push(empty);
            }
            if !state.complete && state.item.is_empty() && state.diagnostic.is_none() {
                block.push(title_block(format!("{prefix}:loading"), "Loading...")?);
            }
            if let Some(diagnostic) = state.diagnostic {
                block.push(render_markdown(
                    BlockId(format!("{prefix}:diagnostic")),
                    &diagnostic,
                    width,
                    &mut link,
                )?);
            }
            let review_alignment = if kind == ReviewSectionKind::Reviews {
                Some(review_summary_alignment(&state.item, width)?)
            } else {
                None
            };
            let commit_alignment = if kind == ReviewSectionKind::Commits {
                Some(commit_date_alignment(&state.item, width)?)
            } else {
                None
            };
            let has_items = !state.item.is_empty();
            for item in state.item {
                use std::hash::{Hash, Hasher};
                let mut hash = std::hash::DefaultHasher::new();
                item.identity.hash(&mut hash);
                let item_prefix = if kind == ReviewSectionKind::Files {
                    "section:Files"
                } else {
                    &prefix
                };
                let mut identity = format!("{item_prefix}:{:016x}", hash.finish());
                let viewed_copy = heading == Some(FileReviewSection::Viewed)
                    && item
                        .source
                        .as_ref()
                        .is_some_and(|s| viewed_file.partial(&s.path));
                if viewed_copy {
                    identity.push_str(":review-viewed");
                }
                let item_start = block.len();
                if kind == ReviewSectionKind::Checks {
                    block.push(check_block(
                        format!("{identity}:summary"),
                        &item,
                        &mut target,
                    )?);
                    continue;
                }
                if kind == ReviewSectionKind::Commits {
                    block.push(commit_block(
                        format!("{identity}:summary"),
                        &item,
                        commit_alignment.expect("commit alignment"),
                        width,
                        &mut target,
                    )?);
                    if let Some(commit) = item.commit.as_ref()
                        && let Some(capture) = commits.remove(&commit.sha)
                    {
                        let counts = capture.rows.iter().map(Vec::len).collect();
                        block.extend(capture.rows.into_iter().flatten());
                        target.extend(capture.targets);
                        published_commit.insert(commit.sha.clone(), counts);
                    }
                    continue;
                }
                let summary = match kind {
                    ReviewSectionKind::Conversation => Some(conversation_summary_block(
                        &identity,
                        &item,
                        &mut target,
                    )?),
                    ReviewSectionKind::Reviews => Some(review_summary_block(
                        format!("{identity}:summary"),
                        &item,
                        review_alignment.expect("review alignment"),
                        width,
                    )?),
                    ReviewSectionKind::Overview
                    | ReviewSectionKind::RequestedReviewers
                    | ReviewSectionKind::Files
                    | ReviewSectionKind::Checks
                    | ReviewSectionKind::ReviewComments
                    | ReviewSectionKind::Threads
                    | ReviewSectionKind::Commits => None,
                };
                let summarized = summary.is_some();
                if let Some(summary) = summary {
                    block.push(summary);
                } else {
                    append_item_heading(&mut block, &identity, &item, heading, width, &mut target)?;
                }
                if let Some(body) = &item.body {
                    block.push(render_markdown(
                        BlockId(format!("{identity}:body")),
                        body,
                        width,
                        &mut link,
                    )?);
                }
                if summarized {
                    if item.body.is_some() {
                        fold_blocks(
                            &mut block[item_start..],
                            format!("review:item:{identity}"),
                            true,
                        );
                    }
                    continue;
                }
                if let Some(source) = &item.source {
                    if let Some(parts) = split_files.get_mut(&source.path) {
                        block.append(&mut parts[usize::from(viewed_copy)]);
                        target.extend(file[&source.path].targets.clone());
                    } else if let Some(capture) = file.remove(&source.path) {
                        published_file.insert(source.path.clone(), capture.rows.len());
                        block.extend(capture.rows);
                        target.extend(capture.targets);
                    }
                    block.push(title_block(format!("{identity}:deferred"), "")?);
                }
                if let Some(url) = &item.url {
                    block.push(browser_row(format!("{identity}:browser"), url, &mut target)?);
                }
                if let Some(thread) = &item.thread {
                    let thread_rows = thread_render::render(thread, width)?;
                    block.extend(thread_rows.block);
                    link.extend(thread_rows.link);
                    for (identity, action) in thread_rows.target {
                        ensure!(
                            target.insert(identity, action).is_none(),
                            "review target identity collision"
                        );
                    }
                }
                if block.len() > item_start + 1 {
                    fold_blocks(
                        &mut block[item_start..],
                        format!("review:item:{identity}"),
                        item.source.is_some(),
                    );
                }
            }
            if (state.loading || !state.complete)
                && (has_items || state.next_cursor.is_some())
            {
                let status = if kind == ReviewSectionKind::Checks || state.loading {
                    "Loading..."
                } else {
                    "Additional records are available"
                };
                let mut status_block = render_markdown(
                    BlockId(format!("{prefix}:page_status")),
                    status,
                    width,
                    &mut link,
                )?;
                if kind == ReviewSectionKind::Checks || state.loading {
                    status_block.metadata.decoration = vec![Decoration {
                        range: TextRange {
                            start: TextPosition { row: 0, column: 0 },
                            end: TextPosition { row: 1, column: 0 },
                        },
                        capture: "ForgeLoading".into(),
                        priority: 200,
                    }];
                }
                block.push(status_block);
            }
            if block.len() > section_start + 1 {
                fold_blocks(
                    &mut block[section_start..],
                    format!("review:{prefix}"),
                    matches!(
                        kind,
                        ReviewSectionKind::Commits
                            | ReviewSectionKind::Conversation
                    ),
                );
            }
        }
        append_description(&mut block, &mut description)?;
        Ok(RenderedRows {
            block,
            link,
            target,
            published_file,
            published_commit,
            detached_file: file,
            detached_commit: commits,
        })
    }
}

fn append_description(blocks: &mut Vec<BufferBlock>, description: &mut Vec<BufferBlock>) -> Result<()> {
    if !description.is_empty() {
        blocks.push(title_block("space:description".into(), "")?);
        blocks.append(description);
    }
    Ok(())
}

fn section_heading(
    kind: ReviewSectionKind,
    file_section: Option<FileReviewSection>,
    item_count: usize,
) -> String {
    if let Some(section) = file_section {
        return section.heading(item_count);
    }
    let label = match kind {
        ReviewSectionKind::Files => "Changes",
        ReviewSectionKind::Reviews => "Reviews",
        ReviewSectionKind::Conversation => "Comments",
        ReviewSectionKind::Commits => "Recent Commits",
        ReviewSectionKind::Overview
        | ReviewSectionKind::RequestedReviewers
        | ReviewSectionKind::Checks
        | ReviewSectionKind::ReviewComments
        | ReviewSectionKind::Threads => return format!("{}:", kind.label()),
    };
    format!("{label} ({item_count}):")
}

fn append_item_heading(
    blocks: &mut Vec<BufferBlock>,
    identity: &str,
    item: &ReviewSectionItem,
    file_section: Option<FileReviewSection>,
    width: &WidthProfile,
    targets: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<()> {
    let title = format!("{identity}:title");
    if let Some(source) = &item.source {
        let mut header = file_header(title, item, width)?;
        if file_section.is_some() {
            header.metadata.change_scope = Some(forge_buffer::change::ChangeScope {
                file: source.path.clone(),
                target: forge_buffer::change::ChangeTarget::File { total: None },
            });
        }
        let id = TargetId(format!("{identity}:open-diff"));
        targets.insert(id.clone(), ReviewTarget::FileDiff { path: source.path.clone() });
        header.metadata.target.push(forge_buffer::block::TargetRange {
            id,
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition { row: 1, column: 0 },
            },
        });
        blocks.push(header);
        return Ok(());
    }

    blocks.push(title_block(title, &item.title)?);
    if !item.detail.is_empty() {
        let detail = item
            .detail
            .iter()
            .map(|(label, value)| format!("{label}: {value}"))
            .collect::<Vec<_>>()
            .join("\n");
        blocks.push(metadata_block(format!("{identity}:detail"), &detail)?);
    }
    Ok(())
}

/// Render the label and fold for a text region.
pub(super) fn region_label(identity: &str, body: &BufferBlock) -> Result<BufferBlock> {
    let label = match identity {
        "title" => "Title".to_owned(),
        "body" => "Description".to_owned(),
        "review_summary" => "Review summary".to_owned(),
        identity => format!(
            "Comment {}",
            identity
                .strip_prefix("comment-")
                .unwrap_or(identity)
                .trim_end_matches("/body")
        ),
    };
    let mut block = title_block(format!("label:{identity}"), &format!("{label}:"))?;
    if identity == "body" {
        add_fold(&mut block, "review:description".into(), body, false);
    } else if identity.starts_with("comment-") {
        add_fold(&mut block, format!("review:comment:{identity}"), body, true);
    }
    Ok(block)
}

/// Render a field in its editing mode and retain its links.
pub(super) fn region_block(
    region: RegionPresentation,
    width: &WidthProfile,
    link: &mut BTreeMap<BlockId, Vec<MarkdownLink>>,
) -> Result<BufferBlock> {
    if let Some(block) = crate::header::scalar(
        &region.region,
        &region.text,
        region.revision,
        region.sequence,
        region.editable,
    )? {
        link.insert(block.id.clone(), Vec::new());
        return Ok(block);
    }
    let identity = BlockId(format!("region:{}", region.region.0));
    if !region.editable && region.region.0 != "body" {
        return render_markdown(identity, &region.text, width, link);
    }
    let rendered =
        forge_markdown::markdown::MarkdownRenderer::source(identity.clone(), &region.text, width)?;
    link.insert(identity, rendered.link);
    let mut block = rendered.block;
    if region.editable {
        let end_row = block.text.row_count() - 1;
        block.metadata.editable_region.push(EditableRegion {
            id: region.region,
            revision: region.revision,
            sequence: region.sequence,
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: end_row,
                    column: block.text.row(end_row).expect("last region row").len(),
                },
            },
        });
    }
    Ok(block)
}

fn file_header(
    identity: String,
    item: &ReviewSectionItem,
    width: &WidthProfile,
) -> Result<BufferBlock> {
    let source = item
        .source
        .as_ref()
        .context("file header requires source")?;
    let change = match source.status.as_str() {
        "added" => FileChange::Added,
        "removed" => FileChange::Deleted,
        "renamed" => FileChange::Renamed,
        _ => FileChange::Modified,
    };
    let mut suffix = Vec::new();
    for (field, sign, capture) in [
        ("additions", '+', "ForgeAddRange"),
        ("deletions", '-', "ForgeDeleteRange"),
    ] {
        if let Some(value) = item
            .detail
            .iter()
            .find_map(|(key, value)| (key == field).then_some(value))
        {
            suffix.push(TextChunk {
                text: " ".into(),
                capture: "ForgeStatusPath".into(),
            });
            suffix.push(TextChunk {
                text: format!("{sign}{value}"),
                capture: capture.into(),
            });
        }
    }
    let chunks = change.fitted_header(width.into(), &source.path, suffix)?;
    let mut text = String::new();
    let mut spans = Vec::new();
    for chunk in chunks {
        let start = text.len();
        text.push_str(&chunk.text);
        if chunk.capture != "ForgeStatusPath" {
            spans.push((start, text.len(), chunk.capture));
        }
    }
    let mut block = title_block(identity, &text)?;
    block.metadata.decoration[0].capture = "ForgeStatusPath".into();
    for (start, end, capture) in spans {
        block.metadata.decoration.push(Decoration {
            range: first_row(start..end),
            capture,
            priority: 110,
        });
    }
    Ok(block)
}

fn check_block(
    identity: String,
    item: &ReviewSectionItem,
    target: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<BufferBlock> {
    let check = item
        .check
        .as_ref()
        .context("check presentation is missing")?;
    let (icon, icon_capture) = match check.state.to_ascii_lowercase().as_str() {
        "success" => ("✓", "ForgeAddRange"),
        "failure" | "error" | "timed_out" | "startup_failure" | "action_required" => {
            ("✗", "ForgeDeleteRange")
        }
        "cancelled" | "skipped" | "neutral" => ("!", "ForgeStatusFetching"),
        _ => ("◷", "ForgeStatusFetching"),
    };
    let mut text = format!("{icon} {}", check.name);
    let name_start = icon.len() + 1;
    let mut decoration = vec![
        Decoration {
            range: first_row(0..icon.len()),
            capture: icon_capture.into(),
            priority: 120,
        },
        Decoration {
            range: first_row(name_start..text.len()),
            capture: "ForgeStatusPath".into(),
            priority: 110,
        },
    ];
    if let Some(workflow) = &check.workflow {
        let separator_start = text.len();
        text.push_str(" | ");
        let workflow_start = text.len();
        text.push_str(workflow);
        decoration.push(Decoration {
            range: first_row(separator_start..workflow_start),
            capture: "ForgeMuted".into(),
            priority: 100,
        });
        decoration.push(Decoration {
            range: first_row(workflow_start..text.len()),
            capture: "ForgeStatusRemote".into(),
            priority: 110,
        });
    }
    let mut metadata = BlockMetadata {
        decoration,
        ..Default::default()
    };
    if let Some(url) = &item.url {
        metadata.target.push(browser_target(
            format!("{identity}:browser"),
            url,
            text.len(),
            target,
        )?);
    }
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([text])?,
        metadata,
    })
}

fn commit_date_alignment(
    item: &[std::sync::Arc<ReviewSectionItem>],
    width: &WidthProfile,
) -> Result<usize> {
    item.iter().try_fold(0, |alignment, item| {
        let commit = item
            .commit
            .as_ref()
            .context("commit presentation is missing")?;
        Ok(alignment.max(width.cells(
            &forge_buffer::presentation_time::relative(&commit.committed_at),
            0,
        )?))
    })
}

fn commit_block(
    identity: String,
    item: &ReviewSectionItem,
    date_alignment: usize,
    width: &WidthProfile,
    target: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<BufferBlock> {
    let commit = item
        .commit
        .as_ref()
        .context("commit presentation is missing")?;
    let sha = commit.sha.get(..7).unwrap_or(&commit.sha);
    let date = forge_buffer::presentation_time::relative(&commit.committed_at);
    let date_padding = date_alignment.saturating_sub(width.cells(&date, 0)?) + 1;
    let text = format!(
        "{sha}  {date}{}{}",
        " ".repeat(date_padding),
        commit.headline
    );
    let date_start = sha.len() + 2;
    let headline_start = date_start + date.len() + date_padding;
    let target_id = TargetId(format!("{identity}:message"));
    let diff_target_id = TargetId(format!("{identity}:diff"));
    ensure!(
        target
            .insert(
                target_id.clone(),
                ReviewTarget::CommitMessage {
                    oid: commit.sha.clone(),
                },
            )
            .is_none(),
        "review target identity collision"
    );
    ensure!(
        target
            .insert(
                diff_target_id.clone(),
                ReviewTarget::CommitDiff {
                    oid: commit.sha.clone(),
                    anchor: BlockId(identity.clone()),
                },
            )
            .is_none(),
        "review target identity collision"
    );
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([text.clone()])?,
        metadata: BlockMetadata {
            decoration: vec![
                Decoration {
                    range: first_row(0..sha.len()),
                    capture: "ForgeStatusObjectId".into(),
                    priority: 110,
                },
                Decoration {
                    range: first_row(date_start..date_start + date.len()),
                    capture: "ForgeStatusDate".into(),
                    priority: 110,
                },
                Decoration {
                    range: first_row(headline_start..text.len()),
                    capture: "ForgeStatusPath".into(),
                    priority: 100,
                },
            ],
            target: vec![
                forge_buffer::block::TargetRange {
                    id: diff_target_id,
                    range: first_row(0..headline_start),
                },
                forge_buffer::block::TargetRange {
                    id: target_id,
                    range: first_row(headline_start..text.len()),
                },
            ],
            ..Default::default()
        },
    })
}

fn conversation_summary_block(
    item_id: &str,
    item: &ReviewSectionItem,
    target: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<BufferBlock> {
    if let Some((_, node_id)) = item.detail.iter().find(|(key, _)| key == "node_id")
        && let Ok(database_id) = item.identity.parse::<u64>()
    {
        target.insert(
            TargetId(format!("{item_id}:edit")),
            ReviewTarget::ConversationComment {
                node_id: node_id.clone(),
                database_id,
            },
        );
    }
    let identity = format!("{item_id}:summary");
    let timestamp = item
        .detail
        .iter()
        .find_map(|(label, value)| (label == "updated_at").then_some(value.as_str()))
        .or_else(|| {
            item.detail
                .iter()
                .find_map(|(label, value)| (label == "created_at").then_some(value.as_str()))
        })
        .unwrap_or("");
    let date = forge_buffer::presentation_time::relative(timestamp);
    let preview = item
        .body
        .as_deref()
        .unwrap_or("")
        .lines()
        .find(|line| !line.trim().is_empty())
        .unwrap_or("")
        .trim();
    let text = format!("󰅺 {} {date}  {preview}", item.title);
    let icon_end = "󰅺".len();
    let mut metadata = BlockMetadata {
        decoration: vec![
            Decoration {
                range: first_row(0..text.len()),
                capture: "ForgeStatusPath".into(),
                priority: 100,
            },
            Decoration {
                range: first_row(0..icon_end),
                capture: "ForgeStatusPR".into(),
                priority: 110,
            },
        ],
        ..Default::default()
    };
    if let Some(url) = &item.url {
        metadata.target.push(browser_target(
            format!("{identity}:browser"),
            url,
            text.len(),
            target,
        )?);
    }
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([text])?,
        metadata,
    })
}

fn review_summary_alignment(
    item: &[std::sync::Arc<ReviewSectionItem>],
    width: &WidthProfile,
) -> Result<(usize, usize)> {
    let mut author_width = 0;
    let mut date_width = 0;
    for item in item {
        let review = item
            .review
            .as_ref()
            .context("review summary presentation is missing")?;
        author_width = author_width.max(width.cells(&review.author, 0)?);
        date_width = date_width.max(width.cells(
            &forge_buffer::presentation_time::relative(&review.submitted_at),
            0,
        )?);
    }
    Ok((author_width, date_width))
}

fn review_summary_block(
    identity: String,
    item: &ReviewSectionItem,
    alignment: (usize, usize),
    width: &WidthProfile,
) -> Result<BufferBlock> {
    let review = item
        .review
        .as_ref()
        .context("review summary presentation is missing")?;
    let (icon, icon_capture) = match review.state.as_str() {
        "APPROVED" => ("✓", "ForgeAddRange"),
        "CHANGES_REQUESTED" => ("✗", "ForgeDeleteRange"),
        _ => ("󰅺", "ForgeReviewComment"),
    };
    let date = forge_buffer::presentation_time::relative(&review.submitted_at);
    let preview_block = forge_markdown::markdown::MarkdownRenderer::styled_sentence(
        BlockId(identity.clone()),
        item.body.as_deref().unwrap_or(""),
        width,
    )?;
    let preview = preview_block
        .as_ref()
        .and_then(|preview| preview.block.text.row(0))
        .unwrap_or_default();
    let mut text = format!("{icon} {}", review.author);
    let icon_end = icon.len();
    let author_start = icon_end + 1;
    text.push_str(&" ".repeat(alignment.0.saturating_sub(width.cells(&review.author, 0)?)));
    let author_end = text.len();
    let mut date_start = None;
    let mut date_end = None;
    if !date.is_empty() {
        text.push(' ');
        date_start = Some(text.len());
        text.push_str(&date);
        if !preview.is_empty() {
            text.push_str(&" ".repeat(alignment.1.saturating_sub(width.cells(&date, 0)?)));
        }
        date_end = Some(text.len());
    }
    let mut preview_start = None;
    if !preview.is_empty() {
        text.push_str("  ");
        preview_start = Some(text.len());
        text.push_str(preview);
    }
    let mut decoration = vec![
        Decoration {
            range: first_row(0..icon_end),
            capture: icon_capture.into(),
            priority: 120,
        },
        Decoration {
            range: first_row(author_start..author_end),
            capture: "ForgeReviewComment".into(),
            priority: 100,
        },
    ];
    if let (Some(start), Some(end)) = (date_start, date_end) {
        decoration.push(Decoration {
            range: first_row(start..end),
            capture: "ForgeStatusDate".into(),
            priority: 110,
        });
    }
    if let Some(start) = preview_start {
        decoration.push(Decoration {
            range: first_row(start..text.len()),
            capture: "ForgeReviewComment".into(),
            priority: 90,
        });
        if let Some(preview) = preview_block {
            decoration.extend(
                preview
                    .block
                    .metadata
                    .decoration
                    .into_iter()
                    .map(|mut span| {
                        span.range.start.column += start;
                        span.range.end.column += start;
                        span
                    }),
            );
        }
    }
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([text])?,
        metadata: BlockMetadata {
            decoration,
            ..Default::default()
        },
    })
}

fn metadata_block(identity: String, detail: &str) -> Result<BufferBlock> {
    let mut rows = Vec::new();
    let mut decoration = Vec::new();
    for detail in detail.lines() {
        let (label, value) = detail.split_once(": ").unwrap_or((detail, ""));
        let (label, value, capture) = match label {
            "Base commit" => (
                "Base",
                value.get(..7).unwrap_or(value),
                "ForgeStatusObjectId",
            ),
            "Head commit" => (
                "Head",
                value.get(..7).unwrap_or(value),
                "ForgeStatusObjectId",
            ),
            "Head" | "Base" => (label, value, "ForgeStatusBranch"),
            "State" => ("Status", value, "ForgeStatusOpen"),
            _ => (label, value, "ForgeStatusPR"),
        };
        let prefix = format!("{label}:");
        let padding = 8.max(prefix.len() + 1);
        let text = format!("{prefix:padding$}{value}");
        let row = rows.len();
        decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row,
                    column: text.len(),
                },
            },
            capture: capture.into(),
            priority: 90,
        });
        decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row,
                    column: prefix.len(),
                },
            },
            capture: "ForgeStatusLabel".into(),
            priority: 110,
        });
        rows.push(text);
    }
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows(rows)?,
        metadata: BlockMetadata {
            decoration,
            ..Default::default()
        },
    })
}

fn comment_boundary() -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId("comments:end".into()),
        text: BufferText::default(),
        metadata: BlockMetadata::default(),
    })
}

fn browser_row(
    identity: String,
    url: &str,
    targets: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<BufferBlock> {
    let label = format!("URL:     {url}");
    let target = browser_target(identity.clone(), url, label.len(), targets)?;
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([label])?,
        metadata: BlockMetadata {
            target: vec![target],
            ..BlockMetadata::default()
        },
    })
}

fn browser_target(
    identity: String,
    url: &str,
    row_end: usize,
    targets: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<forge_buffer::block::TargetRange> {
    let id = TargetId(identity);
    ensure!(
        targets.insert(id.clone(), ReviewTarget::Browser { url: url.to_owned() }).is_none(),
        "review target identity collision"
    );
    Ok(forge_buffer::block::TargetRange {
        id,
        range: first_row(0..row_end),
    })
}

/// Order the generated values and their optional editable region keys in both loading and ready views.
const HEADER_ROWS: [(&str, &str); 10] = [
    ("Repo", "repo"),
    ("Head", "head"),
    ("Base", "base"),
    ("Author", "author"),
    ("Status", "status"),
    ("Assignees", "assignees"),
    ("Reviewers", "reviewers"),
    ("Labels", "labels"),
    ("Milestone", "milestone"),
    ("Activity", "activity"),
];

/// Render generated information and placeholders before the full metadata arrives.
fn header_row(name: &str, value: &str, capture: &str) -> Result<BufferBlock> {
    let mut row = BufferBlock {
        id: BlockId(format!("overview:{name}")),
        text: BufferText::from_rows([value])?,
        metadata: BlockMetadata::default(),
    };
    if !value.is_empty() {
        row.metadata.decoration.push(Decoration {
            range: first_row(0..value.len()),
            capture: capture.into(),
            priority: 100,
        });
    }

    crate::header::label(&mut row, name);
    Ok(row)
}

/// Render the pinned comparison and saved draft status for batched review.
pub(super) fn review_header(
    document: &ReviewDocument,
    title: &str,
    base_name: Option<&str>,
    draft: &crate::review::ReviewDraftState,
) -> Result<Vec<BufferBlock>> {
    let overview = document.section.get(&ReviewSectionKind::Overview);
    let detail = |label| {
        overview
            .and_then(|section| section.item.first())
            .and_then(|item| item.detail.iter().find(|(name, _)| name == label))
            .map(|(_, value)| value.as_str())
    };
    let reference = |name: Option<&str>, commit| match (name, detail(commit)) {
        (Some(name), Some(sha)) => format!("{name}  {}", sha.get(..7).unwrap_or(sha)),
        (Some(name), None) => name.to_owned(),
        (_, Some(sha)) => sha.to_owned(),
        _ => "Unavailable".to_owned(),
    };
    let replies = draft
        .comment
        .iter()
        .filter(|comment| comment.reply_to.is_some())
        .count();
    let inline = draft.comment.len() - replies;
    let summary = if draft.summary.trim().is_empty() {
        "no final comment"
    } else {
        "final comment saved"
    };
    let mut rows = vec![
        header_row(
            "PR",
            &format!(
                "{}#{} · {title}",
                document.target.repository.repository_name(),
                document.target.number
            ),
            "ForgeStatusPR",
        )?,
        header_row(
            "Base",
            &reference(detail("Base").or(base_name), "Base commit"),
            "ForgeStatusBranch",
        )?,
        header_row(
            "Head",
            &reference(detail("Head"), "Head commit"),
            "ForgeStatusBranch",
        )?,
        header_row(
            "GitHub draft",
            &format!(
                "{inline} inline {}, {replies} {}, {summary}",
                if inline == 1 { "comment" } else { "comments" },
                if replies == 1 { "reply" } else { "replies" }
            ),
            "ForgeStatusPR",
        )?,
    ];
    if let Some(diagnostic) = overview.and_then(|section| section.diagnostic.as_deref()) {
        rows.push(header_row("Overview", diagnostic, "ForgeWarning")?);
    }
    if draft.comment.iter().any(|comment| comment.stale) {
        rows.push(header_row(
            "Warning",
            "The PR head changed. Re-anchor stale comments before submitting.",
            "ForgeWarning",
        )?);
    }
    Ok(rows)
}

/// Use complete metadata for edits, retaining the read-only overview while fields load.
fn overview_blocks(
    item: &ReviewSectionItem,
    repository: &str,
    (mode, reviewer): (ReviewMode, &str),
    header: &BTreeMap<String, BufferBlock>,
    head_commit: Option<&ReviewCommitPresentation>,
    commit_activity: &[String],
    target: &mut BTreeMap<TargetId, ReviewTarget>,
) -> Result<Vec<BufferBlock>> {
    let detail = |name: &str| {
        item.detail
            .iter()
            .find_map(|(label, value)| (label == name).then_some(value.as_str()))
            .unwrap_or("")
    };
    let state = match detail("State").to_ascii_lowercase().as_str() {
        "merged" => "Merged",
        "closed" => "Closed",
        "open" if detail("Draft") == "Yes" => "Draft",
        "open" => "Open",
        _ => "Unavailable",
    };
    let activity = forge_buffer::presentation_time::latest_activity(
        [detail("Created"), detail("Updated")]
            .into_iter()
            .chain(commit_activity.iter().map(String::as_str)),
    );
    let mut block = Vec::new();
    for (name, region) in HEADER_ROWS {
        if let Some(field) = header.get(region) {
            block.push(field.clone());
            continue;
        }
        let mut row = match name {
            "Repo" => header_row(name, repository, "ForgeStatusRemote")?,
            "Head" => {
                if let Some(commit) = head_commit {
                    head_overview_block(commit, detail("Head"))?
                } else {
                    let sha = detail("Head commit");
                    header_row(name, sha.get(..7).unwrap_or(sha), "ForgeStatusObjectId")?
                }
            }
            "Author" => {
                let login = detail("Author");
                let author = if login.is_empty() {
                    "Unavailable".into()
                } else {
                    format!("@{login}")
                };
                header_row(name, &author, "ForgeText")?
            }
            "Status" => {
                let mut row = header_row(name, state, crate::header::status_capture(state))?;
                if mode == ReviewMode::Overview
                    && state != "Merged"
                    && state != "Unavailable"
                {
                    let identity = TargetId("overview:Status".into());
                    target.insert(
                        identity.clone(),
                        ReviewTarget::Lifecycle {
                            available: available_lifecycle(&item.detail),
                        },
                    );
                    row.metadata.target.push(forge_buffer::block::TargetRange {
                        id: identity,
                        range: TextRange {
                            start: TextPosition { row: 0, column: 0 },
                            end: TextPosition { row: 1, column: 0 },
                        },
                    });
                }
                row
            }
            "Base" | "Milestone" => header_row(name, detail(name), "ForgeStatusBranch")?,
            "Reviewers" => header_row(name, reviewer, "ForgeReviewPending")?,
            "Activity" => header_row(name, &activity, "ForgeStatusDate")?,
            _ => header_row(name, "Unavailable", "ForgeText")?,
        };
        let action = match name {
            "Head" => {
                let oid =
                    head_commit.map_or_else(|| detail("Head commit"), |commit| commit.sha.as_str());
                (oid.len() == 40 && oid.bytes().all(|byte| byte.is_ascii_hexdigit())).then(|| {
                    ReviewTarget::CommitMessage {
                        oid: oid.to_owned(),
                    }
                })
            }
            "Repo" => item.url.clone().map(|url| ReviewTarget::Browser { url }),
            _ => None,
        };
        if let Some(action) = action {
            let id = TargetId(format!("overview:{name}"));
            ensure!(
                target.insert(id.clone(), action).is_none(),
                "review target identity collision"
            );
            row.metadata.target.push(forge_buffer::block::TargetRange {
                id,
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition { row: 1, column: 0 },
                },
            });
        }
        block.push(row);
    }
    Ok(block)
}

/// Render the selected pull request's head with the same styled value as Status.
fn head_overview_block(
    commit: &ReviewCommitPresentation,
    branch: &str,
) -> Result<BufferBlock> {
    let chunks = forge_diff_view::presentation::CommitSummary {
        oid: &commit.sha,
        reference: branch,
        subject: &commit.headline,
        role: forge_diff_view::presentation::CommitRole::Head,
    }
    .chunks(0);
    let mut text = String::new();
    let mut metadata = BlockMetadata::default();
    for chunk in chunks {
        let start = text.len();
        text.push_str(&chunk.text);
        metadata.decoration.push(Decoration {
            range: first_row(start..text.len()),
            capture: chunk.capture,
            priority: 110,
        });
    }
    let mut block = BufferBlock {
        id: BlockId("overview:Head".into()),
        text: BufferText::from_rows([text])?,
        metadata,
    };
    crate::header::label(&mut block, "Head");
    Ok(block)
}

fn available_lifecycle(
    detail: &[(String, String)],
) -> Vec<forge_github::pull_request::DesiredPullRequestState> {
    use forge_github::pull_request::DesiredPullRequestState;
    let state = detail
        .iter()
        .find_map(|(label, value)| (label == "State").then(|| value.to_uppercase()));
    let draft = detail
        .iter()
        .find_map(|(label, value)| (label == "Draft").then_some(value.as_str()))
        == Some("Yes");
    let current = match state.as_deref() {
        Some("CLOSED") => Some(DesiredPullRequestState::Closed),
        Some("OPEN") if draft => Some(DesiredPullRequestState::Draft),
        Some("OPEN") => Some(DesiredPullRequestState::Open),
        _ => None,
    };
    [
        DesiredPullRequestState::Draft,
        DesiredPullRequestState::Open,
        DesiredPullRequestState::Closed,
    ]
    .into_iter()
    .filter(|desired| Some(*desired) != current)
    .collect()
}

fn render_markdown(
    identity: BlockId,
    source: &str,
    width: &WidthProfile,
    link: &mut BTreeMap<BlockId, Vec<MarkdownLink>>,
) -> Result<BufferBlock> {
    let rendered = forge_markdown::markdown::MarkdownRenderer::render(
        identity.clone(),
        &source.replace("\r\n", "\n"),
        width,
    )?;
    link.insert(identity, rendered.link);
    Ok(rendered.block)
}

fn first_row(columns: std::ops::Range<usize>) -> TextRange {
    TextRange {
        start: TextPosition { row: 0, column: columns.start },
        end: TextPosition { row: 0, column: columns.end },
    }
}
