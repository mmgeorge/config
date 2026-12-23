use std::collections::{BTreeMap, BTreeSet};

use crate::error::{Context, Result, ReviewDocumentError, ensure};
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, Decoration, EditableRegion, FoldRange, TextChunk,
    TextPosition, TextRange,
};
use forge_buffer::document::{BufferDocument, LocalEditPreparation};
use forge_buffer::editable::{EditAcknowledgement, LocalEdit};
use forge_buffer::identity::{
    BlockId, DocumentId, EditSequence, FoldId, RegionId, RegionRevision, TargetId,
};
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_diff_view::file_header::FileChange;
use forge_diff_view::presentation::title_block;
use forge_syntax::workers::{WorkBudget, WorkPriority};
use serde::Serialize;

use super::{ReviewService, thread_projection::ReviewTarget};
use crate::review::ReviewDocument;
use forge_buffer::edit::RegionEdit;

#[derive(Debug, Serialize)]
pub struct ReviewEditResult {
    #[serde(flatten)]
    pub acknowledgement: EditAcknowledgement,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub patch: Option<BufferPatch>,
}

impl std::ops::Deref for ReviewEditResult {
    type Target = EditAcknowledgement;

    fn deref(&self) -> &Self::Target {
        &self.acknowledgement
    }
}

#[derive(Debug, Serialize)]
pub struct ReviewMaterializationTiming {
    pub capture_us: u64,
    pub syntax_us: u64,
    pub analysis_us: u64,
    pub publication_us: u64,
    pub total_us: u64,
}

#[derive(Debug, Serialize)]
pub struct ReviewMaterialization {
    pub diff_view: forge_diff_view::view::DiffViewOptions,
    /// The base and head of the source rows in this presentation.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub comparison: Option<super::ReviewComparisonIdentity>,
    pub field: Vec<crate::review::ReviewField>,
    pub comment: Vec<crate::review::ReviewCommentSnapshot>,
    pub inline_anchor: std::collections::BTreeMap<TargetId, crate::comments::CommentAnchor>,
    /// Durations in microseconds for the current presentation.
    pub timing: ReviewMaterializationTiming,
    pub snapshot: BufferSnapshot,
    pub patch: Option<BufferPatch>,
    /// Authored review steps for the published comparison. Absent when there are none.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub walkthrough: Option<super::WalkthroughPresentation>,
    /// Committed local draft whose cards Review draws. Absent in Overview.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub draft: Option<crate::review::ReviewDraftState>,
}

struct RegionPresentation {
    region: RegionId,
    revision: RegionRevision,
    sequence: EditSequence,
    text: String,
    editable: bool,
}

struct BodyCapture<Rows> {
    rows: Rows,
    targets: BTreeMap<TargetId, ReviewTarget>,
}

impl ReviewService {
    pub async fn materialize(
        &self,
        id: &DocumentId,
        width: WidthProfile,
    ) -> Result<ReviewMaterialization> {
        let started = std::time::Instant::now();
        width.validate()?;
        let analysis = self
            .analysis
            .as_ref()
            .context("review analysis service is unavailable")?;
        let owner = self.owner(id)?;
        let _section_projection = owner.section_projection.lock().await;
        let (
            identity,
            captured,
            region,
            section_revision,
            mut section,
            mut file,
            mut commits,
            owner_width,
            repository,
            mode,
            viewed_file,
            review_header,
            draft,
        ) = {
            let document = owner.document.lock().expect("review document poisoned");
            let owner_width = document.views.profile().cloned();
            ensure!(
                owner_width.as_ref().is_none_or(|owner| *owner == width),
                "review presentation width must follow its oldest live view"
            );
            let captured = document.capture_draft_state()?;
            let snapshot = document.snapshot()?;
            let draft = document.draft_state_cached()?;
            let review_header = draft
                .as_ref()
                .map(|draft| {
                    let title = snapshot
                        .field
                        .iter()
                        .find(|field| field.region.0 == "title")
                        .map_or("", |field| field.baseline.as_str());
                    let base_name = snapshot
                        .field
                        .iter()
                        .find(|field| field.region.0 == "base")
                        .map(|field| field.baseline.as_str())
                        .filter(|name| !name.is_empty());
                    review_header(&document, title, base_name, draft)
                })
                .transpose()?;
            let merged = snapshot.field.iter().any(|field| {
                field.region.0 == "status" && field.baseline.eq_ignore_ascii_case("merged")
            });
            let mut region: Vec<_> = snapshot
                .field
                .into_iter()
                .filter(|_| draft.is_none())
                .map(|field| RegionPresentation {
                    editable: document.header_editable(&field.region.0, merged),
                    region: field.region,
                    revision: field.revision,
                    sequence: field.sequence,
                    text: display_text(field.text),
                })
                .collect();
            let conversation: BTreeSet<_> = conversation_nodes(&document).collect();
            for (identity, record) in document.comments.records().filter(|_| draft.is_none()) {
                if record
                    .remote
                    .as_ref()
                    .is_some_and(|remote| conversation.contains(remote.node_id.as_str()))
                {
                    continue;
                }
                let comment = document.comment_snapshot(identity)?;
                if !comment.deleted && !document.comments.is_local_draft(identity) {
                    region.push(RegionPresentation {
                        region: comment.region,
                        revision: comment.revision,
                        sequence: comment.sequence,
                        text: display_text(comment.text),
                        editable: document.mode == crate::review::ReviewMode::Overview
                            && comment.viewer_did_author,
                    });
                }
            }
            (
                document.id.clone(),
                captured,
                region,
                document.section_revision,
                document.section.clone(),
                document
                    .file
                    .iter()
                    .filter(|(_, file)| document.comparison() == Some(&file.identity))
                    .map(|(path, file)| {
                        let projection = document.projection.as_ref();
                        let start = projection
                            .and_then(|projection| {
                                projection.block_index(&super::file::file_anchor(path))
                            })
                            .map(|index| index + 1);
                        Ok((
                            path.clone(),
                            BodyCapture {
                                rows: {
                                    let mut rows = file.rows.capture(projection, start)?;
                                    if document.mode == crate::review::ReviewMode::Batched {
                                        for row in &mut rows {
                                            row.metadata.change_scope =
                                                file.changes.get(&row.id).cloned();
                                        }
                                    }
                                    rows
                                },
                                targets: (*file.target).clone(),
                            },
                        ))
                    })
                    .collect::<Result<BTreeMap<_, _>>>()?,
                document
                    .commit_view
                    .iter()
                    .map(|(commit, view)| {
                        Ok((
                            commit.clone(),
                            BodyCapture {
                                rows: view.capture_rows(document.projection.as_ref())?,
                                targets: view
                                    .targets()
                                    .map(|(id, action)| (id.clone(), action.clone()))
                                    .collect(),
                            },
                        ))
                    })
                    .collect::<Result<BTreeMap<_, _>>>()?,
                owner_width,
                format!(
                    "{} #{}",
                    document.target.repository.repository_name(),
                    document.target.number
                ),
                document.mode,
                document
                    .projected_viewed_progress()
                    .cloned()
                    .unwrap_or_default(),
                review_header,
                draft,
            )
        };
        for kind in [
            super::ReviewSectionKind::Overview,
            super::ReviewSectionKind::RequestedReviewers,
            super::ReviewSectionKind::Files,
            super::ReviewSectionKind::Checks,
            super::ReviewSectionKind::Conversation,
            super::ReviewSectionKind::Commits,
        ] {
            section.entry(kind).or_default();
        }
        if review_header.is_some() {
            section.retain(|kind, _| *kind == super::ReviewSectionKind::Files);
        }
        let syntax_started = std::time::Instant::now();
        let body_syntax = if let (Some(engine), Some(body)) = (
            self.syntax.as_ref(),
            region.iter().find(|field| field.region.0 == "body"),
        ) {
            Some(
                forge_syntax::syntax::HighlightedSource::scoped(
                    engine
                        .parse(forge_syntax::syntax::ParseRequest {
                            source: forge_syntax::source::SourceVersion::new(
                                body.text.as_bytes().to_vec(),
                                forge_syntax::source::Representation::Raw,
                            )?,
                            language: forge_syntax::syntax::SyntaxLanguage::Markdown,
                            priority: WorkPriority::Visible,
                            deadline: Some(
                                std::time::Instant::now() + std::time::Duration::from_secs(10),
                            ),
                        })
                        .await
                        .map_err(ReviewDocumentError::SyntaxAnalysis)?,
                ),
            )
        } else {
            None
        };
        let syntax_us = syntax_started.elapsed().as_micros() as u64;
        let analysis_started = std::time::Instant::now();
        let input_bytes = region.iter().map(|field| field.text.len()).sum::<usize>()
            + section.values().map(|state| state.bytes).sum::<usize>()
            + file
                .values()
                .flat_map(|capture| &capture.rows)
                .map(|block| {
                    block.text.byte_count()
                        + (block.metadata.decoration.len()
                            + block.metadata.visible_decoration.len())
                            * 160
                })
                .sum::<usize>();
        let permit = analysis
            .reserve(WorkPriority::Foreground, WorkBudget::new(input_bytes, None))
            .map_err(ReviewDocumentError::AnalysisAdmission)?;
        let ticket = permit.ticket();
        let projection_width = width.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        permit.submit(move |_| {
            let result = (|| {
                let mut block = review_header.unwrap_or_else(|| Vec::with_capacity(region.len() * 2));
                let mut description = Vec::new();
                let mut authored = Vec::new();
                let mut header = BTreeMap::new();
                let mut link = std::collections::BTreeMap::new();
                let mut target = std::collections::BTreeMap::new();
                let mut published_file = BTreeMap::new();
                let mut published_commit = BTreeMap::new();
                for region in region {
                    let region_id = region.region.0.clone();
                    let mut body_block = region_block(region, &width, &mut link)?;
                    if region_id == "body"
                        && let Some(syntax) = &body_syntax
                    {
                        // The editor draws the description's rendered-mode marks from fresh
                        // styles, because marks in this snapshot would not follow local typing.
                        body_block.metadata.decoration.clear();
                        for row in 0..body_block.text.row_count() {
                            forge_diff_view::projection::append_syntax_row(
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
                    .get(&super::ReviewSectionKind::RequestedReviewers)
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
                    .get(&super::ReviewSectionKind::Overview)
                    .and_then(|state| state.item.first())
                    .and_then(|overview| {
                        overview
                            .detail
                            .iter()
                            .find_map(|(label, value)| (label == "Head commit").then_some(value))
                    })
                    .and_then(|head_sha| {
                        section
                            .get(&super::ReviewSectionKind::Commits)
                            .into_iter()
                            .flat_map(|state| &state.item)
                            .filter_map(|item| item.commit.as_ref())
                            .find(|commit| commit.sha == *head_sha)
                    })
                    .cloned()
                    .or_else(|| {
                        section
                            .get(&super::ReviewSectionKind::Overview)
                            .and_then(|state| state.item.first())
                            .and_then(|item| item.commit.clone())
                    });
                let commit_activity = section
                    .get(&super::ReviewSectionKind::Commits)
                    .into_iter()
                    .flat_map(|state| &state.item)
                    .filter_map(|item| item.commit.as_ref())
                    .map(|commit| commit.committed_at.clone())
                    .collect::<Vec<_>>();
                let mut section: Vec<_> = section.into_iter().collect();
                section.sort_by_key(|(kind, _)| match kind {
                    super::ReviewSectionKind::Overview => 0,
                    super::ReviewSectionKind::RequestedReviewers => 1,
                    super::ReviewSectionKind::Checks => 2,
                    super::ReviewSectionKind::Reviews => 3,
                    super::ReviewSectionKind::Conversation => 4,
                    super::ReviewSectionKind::Files => 5,
                    super::ReviewSectionKind::ReviewComments => 6,
                    super::ReviewSectionKind::Threads => 7,
                    super::ReviewSectionKind::Commits => 8,
                });
                let mut projected_section = Vec::with_capacity(section.len() + 1);
                let mut split_files = BTreeMap::new();
                for path in viewed_file.partial_files() {
                    if let Some(body) = file.get(path) {
                        split_files
                            .insert(path.clone(), viewed_file.split(path, body.rows.clone()));
                    }
                }
                for (kind, state) in section {
                    if kind == super::ReviewSectionKind::Files
                        && mode == crate::review::ReviewMode::Batched
                    {
                        for (section, files) in state.partition_files(&viewed_file) {
                            projected_section.push((
                                kind,
                                files,
                                format!("section:Files:{}", section.name()),
                                Some(section),
                                true,
                            ));
                        }
                    } else {
                        projected_section.push((
                            kind,
                            state,
                            format!("section:{kind:?}"),
                            None,
                            false,
                        ));
                    }
                }
                for (kind, mut state, prefix, heading, keep_empty) in projected_section {
                    if kind == super::ReviewSectionKind::Commits {
                        state.item.reverse();
                    }
                    if kind == super::ReviewSectionKind::RequestedReviewers {
                        continue;
                    }
                    if kind == super::ReviewSectionKind::Overview {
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
                                &width,
                                &mut link,
                            )?);
                        }
                        if !description.is_empty() {
                            block.push(title_block("space:description".into(), "")?);
                            block.append(&mut description);
                        }
                        block.append(&mut authored);
                        block.push(comment_boundary()?);
                        continue;
                    }
                    if state.complete
                        && state.item.is_empty()
                        && state.diagnostic.is_none()
                        && kind != super::ReviewSectionKind::Checks
                        && !keep_empty
                    {
                        continue;
                    }
                    if kind != super::ReviewSectionKind::Overview {
                        if !description.is_empty() {
                            block.push(title_block("space:description".into(), "")?);
                            block.append(&mut description);
                        }
                        block.push(title_block(format!("{prefix}:space"), "")?);
                    }
                    let section_start = block.len();
                    if kind != super::ReviewSectionKind::Overview {
                        block.push(title_block(
                            format!("{prefix}:heading"),
                            &if let Some(heading) = heading {
                                heading.heading(state.item.len())
                            } else if kind == super::ReviewSectionKind::Files {
                                format!("Changes ({}):", state.item.len())
                            } else if kind == super::ReviewSectionKind::Reviews {
                                format!("Reviews ({}):", state.item.len())
                            } else if kind == super::ReviewSectionKind::Conversation {
                                format!("Comments ({}):", state.item.len())
                            } else if kind == super::ReviewSectionKind::Commits {
                                format!("Recent Commits ({}):", state.item.len())
                            } else {
                                format!("{}:", kind.label())
                            },
                        )?);
                    }
                    if kind == super::ReviewSectionKind::Checks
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
                            &width,
                            &mut link,
                        )?);
                    }
                    let review_alignment = if kind == super::ReviewSectionKind::Reviews {
                        Some(review_summary_alignment(&state.item, &width)?)
                    } else {
                        None
                    };
                    let commit_alignment = if kind == super::ReviewSectionKind::Commits {
                        Some(commit_date_alignment(&state.item, &width)?)
                    } else {
                        None
                    };
                    let has_items = !state.item.is_empty();
                    for item in state.item {
                        use std::hash::{Hash, Hasher};
                        let mut hash = std::hash::DefaultHasher::new();
                        item.identity.hash(&mut hash);
                        let item_prefix = if kind == super::ReviewSectionKind::Files {
                            "section:Files"
                        } else {
                            &prefix
                        };
                        let mut identity = format!("{item_prefix}:{:016x}", hash.finish());
                        let viewed_copy = heading
                            == Some(
                                forge_diff_view::presentation::file_review::FileReviewSection::Viewed,
                            )
                            && item
                                .source
                                .as_ref()
                                .is_some_and(|s| viewed_file.partial(&s.path));
                        if viewed_copy {
                            identity.push_str(":review-viewed");
                        }
                        let item_start = block.len();
                        if kind == super::ReviewSectionKind::Checks {
                            block.push(check_block(
                                format!("{identity}:summary"),
                                &item,
                                &mut target,
                            )?);
                            continue;
                        }
                        if kind == super::ReviewSectionKind::Commits {
                            block.push(commit_block(
                                format!("{identity}:summary"),
                                &item,
                                commit_alignment.expect("commit alignment"),
                                &width,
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
                        if kind == super::ReviewSectionKind::Conversation {
                            if let Some((_, node_id)) = item.detail.iter().find(|(key, _)| key == "node_id")
                                && let Ok(database_id) = item.identity.parse::<u64>()
                            {
                                target.insert(
                                    TargetId(format!("{identity}:edit")),
                                    super::thread_projection::ReviewTarget::ConversationComment {
                                        node_id: node_id.clone(),
                                        database_id,
                                    },
                                );
                            }
                            let mut summary = conversation_summary_block(
                                format!("{identity}:summary"),
                                &item,
                                &mut target,
                            )?;
                            if let Some(body) = &item.body {
                                let body = render_markdown(
                                    BlockId(format!("{identity}:body")),
                                    body,
                                    &width,
                                    &mut link,
                                )?;
                                attach_fold(
                                    &mut summary,
                                    format!("review:item:{identity}"),
                                    &body,
                                    true,
                                );
                                block.push(summary);
                                block.push(body);
                            } else {
                                block.push(summary);
                            }
                            continue;
                        }
                        if kind == super::ReviewSectionKind::Reviews {
                            let mut summary = review_summary_block(
                                format!("{identity}:summary"),
                                &item,
                                review_alignment.expect("review alignment"),
                                &width,
                            )?;
                            if let Some(body) = &item.body {
                                let body = render_markdown(
                                    BlockId(format!("{identity}:body")),
                                    body,
                                    &width,
                                    &mut link,
                                )?;
                                attach_fold(
                                    &mut summary,
                                    format!("review:item:{identity}"),
                                    &body,
                                    true,
                                );
                                block.push(summary);
                                block.push(body);
                            } else {
                                block.push(summary);
                            }
                            continue;
                        }
                        if let Some(source) = &item.source {
                            let mut header =
                                file_header(format!("{identity}:title"), &item, &width)?;
                            if heading.is_some() {
                                header.metadata.change_scope =
                                    Some(forge_buffer::change::ChangeScope {
                                        file: source.path.clone(),
                                        target: forge_buffer::change::ChangeTarget::File {
                                            total: None,
                                        },
                                    });
                            }
                            let target_id = TargetId(format!("{identity}:open-diff"));
                            target.insert(
                                target_id.clone(),
                                super::thread_projection::ReviewTarget::FileDiff {
                                    path: source.path.clone(),
                                },
                            );
                            header
                                .metadata
                                .target
                                .push(forge_buffer::block::TargetRange {
                                    id: target_id,
                                    range: TextRange {
                                        start: TextPosition { row: 0, column: 0 },
                                        end: TextPosition { row: 1, column: 0 },
                                    },
                                });
                            block.push(header);
                        } else if kind != super::ReviewSectionKind::Overview {
                            block.push(title_block(format!("{identity}:title"), &item.title)?);
                        }
                        if !item.detail.is_empty() && item.source.is_none() {
                            let detail = item
                                .detail
                                .iter()
                                .map(|(label, value)| format!("{label}: {value}"))
                                .collect::<Vec<_>>()
                                .join("\n");
                            block.push(metadata_block(format!("{identity}:detail"), &detail)?);
                        }
                        if let Some(body) = &item.body {
                            block.push(render_markdown(
                                BlockId(format!("{identity}:body")),
                                body,
                                &width,
                                &mut link,
                            )?);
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
                            block.push(action_block(
                                format!("{identity}:browser"),
                                &format!("URL:     {url}"),
                                super::thread_projection::ReviewTarget::Browser {
                                    url: url.clone(),
                                },
                                &mut target,
                            )?);
                        }
                        if let Some(thread) = &item.thread {
                            let projected = super::thread_projection::render(thread, &width)?;
                            block.extend(projected.block);
                            link.extend(projected.link);
                            for (identity, action) in projected.target {
                                ensure!(
                                    target.insert(identity, action).is_none(),
                                    "review target identity collision"
                                );
                            }
                        }
                        if block.len() > item_start + 1 {
                            let endpoint =
                                block.last().expect("review item has an endpoint").clone();
                            attach_fold(
                                &mut block[item_start],
                                format!("review:item:{identity}"),
                                &endpoint,
                                item.source.is_some(),
                            );
                        }
                    }
                    if (state.loading || !state.complete)
                        && (has_items || state.next_cursor.is_some())
                    {
                        let status = if kind == super::ReviewSectionKind::Checks || state.loading {
                            "Loading..."
                        } else {
                            "Additional records are available"
                        };
                        let mut completion = render_markdown(
                            BlockId(format!("{prefix}:completion")),
                            status,
                            &width,
                            &mut link,
                        )?;
                        if kind == super::ReviewSectionKind::Checks || state.loading {
                            completion.metadata.decoration = vec![Decoration {
                                range: TextRange {
                                    start: TextPosition { row: 0, column: 0 },
                                    end: TextPosition { row: 1, column: 0 },
                                },
                                capture: "ForgeLoading".into(),
                                priority: 200,
                            }];
                        }
                        block.push(completion);
                    }
                    if block.len() > section_start + 1 {
                        let endpoint = block
                            .last()
                            .expect("review section has an endpoint")
                            .clone();
                        attach_fold(
                            &mut block[section_start],
                            format!("review:{prefix}"),
                            &endpoint,
                            matches!(
                                kind,
                                super::ReviewSectionKind::Commits
                                    | super::ReviewSectionKind::Conversation
                            ),
                        );
                    }
                }
                if !description.is_empty() {
                    block.push(title_block("space:description".into(), "")?);
                    block.append(&mut description);
                }
                Ok::<_, ReviewDocumentError>((
                    block,
                    link,
                    target,
                    published_file,
                    published_commit,
                    file,
                    commits,
                ))
            })();
            let _ = sender.send(result);
        });
        let completed = receiver
            .await
            .context("review analysis ended without a result");
        ticket.completed().await;
        let (
            block,
            link,
            target,
            mut published_file,
            mut published_commit,
            mut detached_file,
            mut detached_commit,
        ) = completed??;
        let analysis_us = analysis_started.elapsed().as_micros() as u64;
        let publication_started = std::time::Instant::now();
        let _publication = owner.publication.lock().await;
        let mut document = owner.document.lock().expect("review document poisoned");
        ensure!(
            document.stored_review()? == captured
                && document.section_revision == section_revision
                && document.views.profile() == owner_width.as_ref(),
            "review projection capture was superseded"
        );
        let patch = if let Some(projection) = document.projection.as_mut() {
            projection.edit(0..projection.block_count(), block)?
        } else {
            document.projection = Some(BufferDocument::new(identity, block)?);
            None
        };
        document.projection_link = link;
        document.projection_target = target;
        document.projection_width = Some(projection_width);
        document.projection_comparison = document.comparison().cloned();
        for (path, file) in &mut document.file {
            if let Some(count) = published_file.remove(path) {
                file.rows.publish(count);
            } else if let Some(capture) = detached_file.remove(path) {
                file.rows.detach(capture.rows);
            }
        }
        for (commit, view) in &mut document.commit_view {
            view.adopt_reflow(
                published_commit.remove(commit).unwrap_or_default(),
                detached_commit.remove(commit).map(|capture| capture.rows),
            );
        }
        Ok(ReviewMaterialization {
            diff_view: document.diff_view.committed(),
            comparison: document.projection_comparison.clone(),
            field: document.snapshot()?.field,
            inline_anchor: document.inline_anchors(document.projection_target.keys()),
            comment: document
                .comments
                .records()
                .filter(|(identity, _)| !document.comments.is_local_draft(*identity))
                .map(|(identity, _)| document.comment_snapshot(identity))
                .collect::<Result<Vec<_>>>()?,
            draft,
            timing: ReviewMaterializationTiming {
                capture_us: syntax_started.duration_since(started).as_micros() as u64,
                syntax_us,
                analysis_us,
                publication_us: publication_started.elapsed().as_micros() as u64,
                total_us: started.elapsed().as_micros() as u64,
            },
            snapshot: document
                .projection
                .as_ref()
                .expect("published projection")
                .snapshot(),
            patch,
            walkthrough: document.walkthrough_presentation(),
        })
    }
}

fn attach_fold(owner: &mut BufferBlock, identity: String, endpoint: &BufferBlock, closed: bool) {
    owner.metadata.fold.push(FoldRange {
        collapsed_suffix: None,
        heading_start: None,
        collapse_children: false,
        expand_children: false,
        heading_marker: false,
        id: FoldId(identity),
        start: TextPosition { row: 0, column: 0 },
        end: BlockAnchor {
            block: endpoint.id.clone(),
            position: TextPosition {
                row: endpoint.text.row_count(),
                column: 0,
            },
        },
        closed,
    });
}

impl ReviewDocument {
    /// Get the comment anchors for the supplied presentation targets.
    pub(super) fn inline_anchors<'a>(
        &self,
        identities: impl IntoIterator<Item = &'a TargetId>,
    ) -> std::collections::BTreeMap<TargetId, crate::comments::CommentAnchor> {
        identities
            .into_iter()
            .filter_map(|identity| {
                let Some(super::thread_projection::ReviewTarget::InlineComment { anchor }) =
                    self.projection_target.get(identity)
                else {
                    return None;
                };
                Some((identity.clone(), anchor.clone()))
            })
            .collect()
    }

    pub(crate) fn project_comment(
        &mut self,
        comment: &crate::review::ReviewCommentSnapshot,
    ) -> Result<Option<BufferPatch>> {
        if let Some(remote) = &self.comments.record(comment.comment)?.remote
            && conversation_nodes(self).any(|node| node == remote.node_id)
        {
            return Ok(None);
        }
        let Some(projection) = self.projection.as_mut() else {
            return Ok(None);
        };
        let identity = BlockId(format!("region:{}", comment.region.0));
        let width = self
            .projection_width
            .as_ref()
            .context("comment projection width is missing")?;
        let mut link = std::collections::BTreeMap::new();
        if let Some(index) = projection.block_index(&identity) {
            if comment.deleted {
                ensure!(index > 0, "comment label is missing");
                let label = BlockId(format!("label:{}", comment.region.0));
                ensure!(
                    projection.block_index(&label) == Some(index - 1),
                    "comment label is not adjacent"
                );
                let patch = projection.edit(index - 1..index + 1, Vec::new())?;
                self.projection_link.remove(&identity);
                self.projection_link.remove(&label);
                return Ok(patch);
            }
            let block = region_block(
                RegionPresentation {
                    region: comment.region.clone(),
                    revision: comment.revision,
                    sequence: comment.sequence,
                    text: display_text(comment.text.clone()),
                    editable: self.mode == crate::review::ReviewMode::Overview
                        && comment.viewer_did_author,
                },
                width,
                &mut link,
            )?;
            let label = region_label(&comment.region.0, &block)?;
            let patch = projection.edit(index - 1..index + 1, vec![label, block])?;
            self.projection_link.extend(link);
            return Ok(patch);
        }
        if comment.deleted {
            return Ok(None);
        }
        let index = projection
            .block_index(&BlockId("comments:end".into()))
            .context("comment projection boundary is missing")?;
        let body = region_block(
            RegionPresentation {
                region: comment.region.clone(),
                revision: comment.revision,
                sequence: comment.sequence,
                text: display_text(comment.text.clone()),
                editable: self.mode == crate::review::ReviewMode::Overview
                    && comment.viewer_did_author,
            },
            width,
            &mut link,
        )?;
        let label = region_label(&comment.region.0, &body)?;
        let patch = projection.edit(index..index, vec![label, body])?;
        self.projection_link.extend(link);
        Ok(patch)
    }

    pub(crate) fn projected_edit(&mut self, edit: RegionEdit) -> Result<ReviewEditResult> {
        let mut projection = self.projection.take();
        let result = (|| {
            let prepared = if let Some(projection) = projection.as_mut() {
                match projection.prepare_local_edit(LocalEdit {
                    document: edit.document.clone(),
                    region: edit.region.clone(),
                    base: edit.base,
                    sequence: edit.sequence,
                    text: BufferText::from_rows(edit.text.replace("\r\n", "\n").split('\n'))?,
                })? {
                    LocalEditPreparation::Prepared(prepared) => Some(prepared),
                    LocalEditPreparation::Rejected(result) => {
                        crate::error::bail!("review projection rejected local edit: {result:?}")
                    }
                }
            } else {
                None
            };
            let acknowledgement = self.region_edit(edit)?;
            let patch = prepared.map(|prepared| prepared.commit().patch);
            Ok(ReviewEditResult {
                acknowledgement,
                patch,
            })
        })();
        self.projection = projection;
        result
    }
}

/// Identify comments already presented in the conversation so importing their
/// editable text does not insert a second body above the section.
fn conversation_nodes(document: &ReviewDocument) -> impl Iterator<Item = &str> {
    document
        .section
        .get(&super::ReviewSectionKind::Conversation)
        .into_iter()
        .flat_map(|section| &section.item)
        .filter_map(|item| {
            item.detail
                .iter()
                .find_map(|(key, value)| (key == "node_id").then_some(value.as_str()))
        })
}

fn region_label(identity: &str, body: &BufferBlock) -> Result<BufferBlock> {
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
        attach_fold(&mut block, "review:description".into(), body, false);
    } else if identity.starts_with("comment-") {
        attach_fold(&mut block, format!("review:comment:{identity}"), body, true);
    }
    Ok(block)
}

fn display_text(source: String) -> String {
    if source.contains("\r\n") {
        source.replace("\r\n", "\n")
    } else {
        source
    }
}

fn region_block(
    region: RegionPresentation,
    width: &WidthProfile,
    link: &mut std::collections::BTreeMap<BlockId, Vec<forge_markdown::markdown::MarkdownLink>>,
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
    item: &super::ReviewSectionItem,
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
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: start,
                },
                end: TextPosition {
                    row: 0,
                    column: end,
                },
            },
            capture,
            priority: 110,
        });
    }
    Ok(block)
}

fn check_block(
    identity: String,
    item: &super::ReviewSectionItem,
    target: &mut std::collections::BTreeMap<TargetId, super::thread_projection::ReviewTarget>,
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
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: icon.len(),
                },
            },
            capture: icon_capture.into(),
            priority: 120,
        },
        Decoration {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: name_start,
                },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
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
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: separator_start,
                },
                end: TextPosition {
                    row: 0,
                    column: workflow_start,
                },
            },
            capture: "ForgeMuted".into(),
            priority: 100,
        });
        decoration.push(Decoration {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: workflow_start,
                },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
            capture: "ForgeStatusRemote".into(),
            priority: 110,
        });
    }
    let mut metadata = BlockMetadata {
        decoration,
        ..Default::default()
    };
    if let Some(url) = &item.url {
        let target_id = TargetId(format!("{identity}:browser"));
        ensure!(
            target
                .insert(
                    target_id.clone(),
                    super::thread_projection::ReviewTarget::Browser { url: url.clone() },
                )
                .is_none(),
            "review target identity collision"
        );
        metadata.target.push(forge_buffer::block::TargetRange {
            id: target_id,
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
        });
    }
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([text])?,
        metadata,
    })
}

fn commit_date_alignment(
    item: &[std::sync::Arc<super::ReviewSectionItem>],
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
    item: &super::ReviewSectionItem,
    date_alignment: usize,
    width: &WidthProfile,
    target: &mut std::collections::BTreeMap<TargetId, super::thread_projection::ReviewTarget>,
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
                super::thread_projection::ReviewTarget::CommitMessage {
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
                super::thread_projection::ReviewTarget::CommitDiff {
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
                    range: TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: 0,
                            column: sha.len(),
                        },
                    },
                    capture: "ForgeStatusObjectId".into(),
                    priority: 110,
                },
                Decoration {
                    range: TextRange {
                        start: TextPosition {
                            row: 0,
                            column: date_start,
                        },
                        end: TextPosition {
                            row: 0,
                            column: date_start + date.len(),
                        },
                    },
                    capture: "ForgeStatusDate".into(),
                    priority: 110,
                },
                Decoration {
                    range: TextRange {
                        start: TextPosition {
                            row: 0,
                            column: headline_start,
                        },
                        end: TextPosition {
                            row: 0,
                            column: text.len(),
                        },
                    },
                    capture: "ForgeStatusPath".into(),
                    priority: 100,
                },
            ],
            target: vec![
                forge_buffer::block::TargetRange {
                    id: diff_target_id,
                    range: TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: 0,
                            column: headline_start,
                        },
                    },
                },
                forge_buffer::block::TargetRange {
                    id: target_id,
                    range: TextRange {
                        start: TextPosition {
                            row: 0,
                            column: headline_start,
                        },
                        end: TextPosition {
                            row: 0,
                            column: text.len(),
                        },
                    },
                },
            ],
            ..Default::default()
        },
    })
}

fn conversation_summary_block(
    identity: String,
    item: &super::ReviewSectionItem,
    target: &mut std::collections::BTreeMap<TargetId, super::thread_projection::ReviewTarget>,
) -> Result<BufferBlock> {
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
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: 0,
                        column: text.len(),
                    },
                },
                capture: "ForgeStatusPath".into(),
                priority: 100,
            },
            Decoration {
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: 0,
                        column: icon_end,
                    },
                },
                capture: "ForgeStatusPR".into(),
                priority: 110,
            },
        ],
        ..Default::default()
    };
    if let Some(url) = &item.url {
        let target_id = TargetId(format!("{identity}:browser"));
        ensure!(
            target
                .insert(
                    target_id.clone(),
                    super::thread_projection::ReviewTarget::Browser { url: url.clone() },
                )
                .is_none(),
            "review target identity collision"
        );
        metadata.target.push(forge_buffer::block::TargetRange {
            id: target_id,
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
        });
    }
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([text])?,
        metadata,
    })
}

fn review_summary_alignment(
    item: &[std::sync::Arc<super::ReviewSectionItem>],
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
    item: &super::ReviewSectionItem,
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
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: icon_end,
                },
            },
            capture: icon_capture.into(),
            priority: 120,
        },
        Decoration {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: author_start,
                },
                end: TextPosition {
                    row: 0,
                    column: author_end,
                },
            },
            capture: "ForgeReviewComment".into(),
            priority: 100,
        },
    ];
    if let (Some(start), Some(end)) = (date_start, date_end) {
        decoration.push(Decoration {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: start,
                },
                end: TextPosition {
                    row: 0,
                    column: end,
                },
            },
            capture: "ForgeStatusDate".into(),
            priority: 110,
        });
    }
    if let Some(start) = preview_start {
        decoration.push(Decoration {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: start,
                },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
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

fn action_block(
    identity: String,
    label: &str,
    action: super::thread_projection::ReviewTarget,
    target: &mut std::collections::BTreeMap<TargetId, super::thread_projection::ReviewTarget>,
) -> Result<BufferBlock> {
    let target_id = TargetId(identity.clone());
    ensure!(
        target.insert(target_id.clone(), action).is_none(),
        "review target identity collision"
    );
    Ok(BufferBlock {
        id: BlockId(identity),
        text: BufferText::from_rows([label])?,
        metadata: BlockMetadata {
            target: vec![forge_buffer::block::TargetRange {
                id: target_id,
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: 0,
                        column: label.len(),
                    },
                },
            }],
            ..BlockMetadata::default()
        },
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
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: value.len(),
                },
            },
            capture: capture.into(),
            priority: 100,
        });
    }

    crate::header::label(&mut row, name);
    Ok(row)
}

fn review_header(
    document: &ReviewDocument,
    title: &str,
    base_name: Option<&str>,
    draft: &crate::review::ReviewDraftState,
) -> Result<Vec<BufferBlock>> {
    let overview = document.section.get(&super::ReviewSectionKind::Overview);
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
    item: &super::ReviewSectionItem,
    repository: &str,
    (mode, reviewer): (crate::review::ReviewMode, &str),
    header: &BTreeMap<String, BufferBlock>,
    head_commit: Option<&super::ReviewCommitPresentation>,
    commit_activity: &[String],
    target: &mut BTreeMap<TargetId, super::thread_projection::ReviewTarget>,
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
                if mode == crate::review::ReviewMode::Overview
                    && state != "Merged"
                    && state != "Unavailable"
                {
                    let identity = TargetId("overview:Status".into());
                    target.insert(
                        identity.clone(),
                        super::thread_projection::ReviewTarget::Lifecycle {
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
    commit: &super::ReviewCommitPresentation,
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
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: start,
                },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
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
    link: &mut std::collections::BTreeMap<BlockId, Vec<forge_markdown::markdown::MarkdownLink>>,
) -> Result<BufferBlock> {
    let rendered = forge_markdown::markdown::MarkdownRenderer::render(
        identity.clone(),
        &source.replace("\r\n", "\n"),
        width,
    )?;
    link.insert(identity, rendered.link);
    Ok(rendered.block)
}
