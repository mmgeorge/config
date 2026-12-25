use std::collections::{BTreeMap, BTreeSet};

use crate::error::{Context, GithubViewError, Result, ensure};
use crate::review::{ReviewDocument, ReviewTarget};
use forge_buffer::document::{BufferDocument, EditDecision};
use forge_buffer::edit::RegionEdit;
use forge_buffer::editable::{EditAcknowledgement, LocalEdit};
use forge_buffer::identity::{BlockId, DocumentId, TargetId};
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_syntax::workers::{WorkBudget, WorkPriority};
use serde::Serialize;

use super::ReviewService;

mod rows;
use rows::{
    BodyCapture, RegionPresentation, RenderedRows, ReviewRows, region_block, region_label,
    review_header,
};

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
    /// Time acquiring the draft lock, updating the review buffer and assembling the reply.
    #[serde(rename = "publication_us")]
    pub document_update_us: u64,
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

impl ReviewService {
    /// Render a width-specific review and publish it if the captured state still matches.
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
        let _section_render = owner.section_render.lock().await;
        let (
            identity,
            captured,
            region,
            section_revision,
            mut section,
            file,
            commits,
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
                        let buffer = document.buffer.as_ref();
                        let start = buffer
                            .and_then(|buffer| {
                                buffer.block_index(&super::file::file_anchor(path))
                            })
                            .map(|index| index + 1);
                        Ok((
                            path.clone(),
                            BodyCapture {
                                rows: {
                                    let mut rows = file.rows.capture(buffer, start)?;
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
                                rows: view.capture_rows(document.buffer.as_ref())?,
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
                    .current_review_progress()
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
            Some(forge_syntax::syntax::HighlightedSource::scoped(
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
                    .map_err(GithubViewError::SyntaxAnalysis)?,
            ))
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
            .map_err(GithubViewError::AnalysisAdmission)?;
        let ticket = permit.ticket();
        let render_width = width.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        let rows = ReviewRows {
            region,
            section,
            file,
            commits,
            repository,
            mode,
            viewed_file,
            review_header,
        };
        permit.submit(move |_| {
            let _ = sender.send(rows.render(&width, body_syntax.as_ref()));
        });
        let completed = receiver
            .await
            .context("review analysis ended without a result");
        ticket.completed().await;
        let RenderedRows {
            block,
            link,
            target,
            mut published_file,
            mut published_commit,
            mut detached_file,
            mut detached_commit,
        } = completed??;
        let analysis_us = analysis_started.elapsed().as_micros() as u64;
        let document_update_started = std::time::Instant::now();
        let _draft_write = owner.draft_write.lock().await;
        let mut document = owner.document.lock().expect("review document poisoned");
        ensure!(
            document.stored_review()? == captured
                && document.section_revision == section_revision
                && document.views.profile() == owner_width.as_ref(),
            "review render capture was superseded"
        );
        let patch = if let Some(buffer) = document.buffer.as_mut() {
            buffer.edit(0..buffer.block_count(), block)?
        } else {
            document.buffer = Some(BufferDocument::new(identity, block)?);
            None
        };
        document.rendered_links = link;
        document.rendered_targets = target;
        document.render_width = Some(render_width);
        document.rendered_comparison = document.comparison().cloned();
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
            comparison: document.rendered_comparison.clone(),
            field: document.snapshot()?.field,
            inline_anchor: document.inline_anchors(document.rendered_targets.keys()),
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
                document_update_us: document_update_started.elapsed().as_micros() as u64,
                total_us: started.elapsed().as_micros() as u64,
            },
            snapshot: document
                .buffer
                .as_ref()
                .expect("published review buffer")
                .snapshot(),
            patch,
            walkthrough: document.walkthrough_presentation(),
        })
    }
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
                let Some(ReviewTarget::InlineComment { anchor }) =
                    self.rendered_targets.get(identity)
                else {
                    return None;
                };
                Some((identity.clone(), anchor.clone()))
            })
            .collect()
    }

    /// Replace the displayed copy of a comment, or insert it before the conversation boundary.
    pub(crate) fn update_comment_rows(
        &mut self,
        comment: &crate::review::ReviewCommentSnapshot,
    ) -> Result<Option<BufferPatch>> {
        if let Some(remote) = &self.comments.record(comment.comment)?.remote
            && conversation_nodes(self).any(|node| node == remote.node_id)
        {
            return Ok(None);
        }
        let Some(buffer) = self.buffer.as_mut() else {
            return Ok(None);
        };
        let identity = BlockId(format!("region:{}", comment.region.0));
        let width = self
            .render_width
            .as_ref()
            .context("comment render width is missing")?;
        let index = buffer.block_index(&identity);
        if comment.deleted {
            let Some(index) = index else {
                return Ok(None);
            };
            let label = BlockId(format!("label:{}", comment.region.0));
            ensure!(index > 0, "comment label is missing");
            ensure!(
                buffer.block_index(&label) == Some(index - 1),
                "comment label is not adjacent"
            );
            let patch = buffer.edit(index - 1..index + 1, Vec::new())?;
            self.rendered_links.remove(&identity);
            self.rendered_links.remove(&label);
            return Ok(patch);
        }
        let range = match index {
            Some(index) => index - 1..index + 1,
            None => {
                let index = buffer
                    .block_index(&BlockId("comments:end".into()))
                    .context("comment boundary is missing")?;
                index..index
            }
        };
        let mut link = BTreeMap::new();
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
        let patch = buffer.edit(range, vec![label, body])?;
        self.rendered_links.extend(link);
        Ok(patch)
    }

    pub(crate) fn edit_buffer(&mut self, edit: RegionEdit) -> Result<ReviewEditResult> {
        let mut buffer = self.buffer.take();
        let result = (|| {
            let prepared = if let Some(buffer) = buffer.as_mut() {
                match buffer.validate_local_edit(LocalEdit {
                    document: edit.document.clone(),
                    region: edit.region.clone(),
                    base: edit.base,
                    sequence: edit.sequence,
                    text: BufferText::from_rows(edit.text.replace("\r\n", "\n").split('\n'))?,
                })? {
                    EditDecision::Ready(prepared) => Some(prepared),
                    EditDecision::Rejected(result) => {
                        crate::error::bail!("review buffer rejected local edit: {result:?}")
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
        self.buffer = buffer;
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

fn display_text(source: String) -> String {
    if source.contains("\r\n") {
        source.replace("\r\n", "\n")
    } else {
        source
    }
}
