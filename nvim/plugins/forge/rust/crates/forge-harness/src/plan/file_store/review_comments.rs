//! Track which review comments and edits prompts carried to the planner.
//!
//! When a new model revision replaces a reviewed document, sent feedback retires with its
//! revision. Unsent edits stay pending. Unsent comments move to the new revision or become
//! text when their original rows are gone.

use super::review_annotation::{ReviewAnnotation, ReviewAnnotationStore};
pub(crate) use super::super::record::ReviewCommentHistory;
use super::{PlanFileStore, PlanRecord, RenderedPlan, digest};
use crate::error::Result;
use forge_plan_review::review_annotation::AnnotationSession;
use std::fs;
use std::path::PathBuf;

fn unsent_comment(annotation: &ReviewAnnotation, history: &ReviewCommentHistory) -> bool {
    (!annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty())
        && !history.contains_comment(&annotation.id)
}

/// The saved comments of the working document a submission replaces, with the rows they name.
pub(crate) struct ReviewCommentSnapshot {
    rendered: Option<RenderedPlan>,
    annotation: Vec<ReviewAnnotation>,
}

impl ReviewCommentSnapshot {
    /// Check for a saved comment that the planner has not received.
    pub(crate) fn has_unsent_comment(&self, history: &ReviewCommentHistory) -> bool {
        self.annotation
            .iter()
            .any(|annotation| unsent_comment(annotation, history))
    }
}

impl PlanFileStore {
    /// Read which comments and edits prompts carried for the current model revision.
    pub(crate) fn review_comment_history(&self, plan: &PlanRecord) -> Result<ReviewCommentHistory> {
        let history = match fs::read(self.review_comment_history_path(plan)) {
            Ok(bytes) => super::codec::from_slice::<ReviewCommentHistory>(&bytes)?,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                return Ok(ReviewCommentHistory::default());
            }
            Err(error) => return Err(error.into()),
        };
        Ok(if history.model_revision == plan.model_revision {
            history
        } else {
            ReviewCommentHistory::default()
        })
    }

    /// Record that a prompt to the planner carried every review comment and edit now pending.
    pub(crate) fn record_sent_review(&self, plan: &PlanRecord) -> Result<()> {
        let mut history = self.review_comment_history(plan)?;
        history.record_prompt(
            plan,
            self.review_comment_snapshot(&plan.session_id, &plan.id)?
                .annotation
                .into_iter()
                .map(|annotation| annotation.id),
        );
        super::write_json_atomically(&self.review_comment_history_path(plan), &history)
    }

    /// Read the saved review annotations of the current working document and the rendered rows
    /// they name, before a submission replaces that document.
    pub(crate) fn review_comment_snapshot(
        &self,
        session_id: &str,
        plan_id: &str,
    ) -> Result<ReviewCommentSnapshot> {
        let directory = self.plan_dir(session_id, plan_id);
        let path = directory.join("working.json");
        let bytes = match fs::read(&path) {
            Ok(bytes) => bytes,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                return Ok(ReviewCommentSnapshot {
                    rendered: None,
                    annotation: Vec::new(),
                });
            }
            Err(error) => return Err(error.into()),
        };
        let annotation = ReviewAnnotationStore::open(path, digest(&bytes))?
            .annotation()
            .to_vec();
        if annotation.is_empty() {
            return Ok(ReviewCommentSnapshot {
                rendered: None,
                annotation,
            });
        }
        // The saved lines name rows of the rendering the review showed, which the working
        // Markdown and its navigation index hold.
        let rendered = RenderedPlan {
            markdown: fs::read_to_string(directory.join("working.md"))?,
            navigation: super::codec::from_slice(&fs::read(directory.join("working.index.json"))?)?,
        };
        Ok(ReviewCommentSnapshot {
            rendered: Some(rendered),
            annotation,
        })
    }

    /// Move unsent comments to the working revision and collect the text of comments without
    /// matching rows. Keep sent comments and questions with the replaced revision.
    pub(crate) fn carry_review_comments(
        &self,
        session_id: &str,
        plan_id: &str,
        previous: ReviewCommentSnapshot,
        history: &ReviewCommentHistory,
        rendered: &RenderedPlan,
        prepare_body: impl Fn(&str, Vec<crate::attachment::AttachmentSelection>) -> Result<String>,
    ) -> Result<Vec<String>> {
        let ReviewCommentSnapshot {
            rendered: previous_rendered,
            annotation,
        } = previous;
        let pending = annotation
            .into_iter()
            .filter(|annotation| unsent_comment(annotation, history))
            .collect::<Vec<_>>();
        let Some(previous_rendered) = previous_rendered.filter(|_| !pending.is_empty()) else {
            return Ok(Vec::new());
        };
        let (retained, unplaced) =
            super::review_annotation::relocate_annotations(&previous_rendered, rendered, pending);
        let unplaced = unplaced
            .into_iter()
            .map(|annotation| {
                let body = prepare_body(&annotation.source.body, annotation.attachments)?;
                Ok(match annotation.source.diff {
                    Some(diff) => diff.feedback(&body),
                    None => body,
                })
            })
            .collect::<Result<Vec<_>>>()?;
        if !retained.is_empty() {
            let path = self.plan_dir(session_id, plan_id).join("working.json");
            let mut store = ReviewAnnotationStore::open(path.clone(), digest(&fs::read(&path)?))?;
            let mut merged = store.annotation().to_vec();
            merged.extend(
                retained
                    .into_iter()
                    .filter(|carried| !merged.iter().any(|saved| saved.id == carried.id))
                    .collect::<Vec<_>>(),
            );
            store.replace(merged)?;
        }
        Ok(unplaced)
    }

    fn review_comment_history_path(&self, plan: &PlanRecord) -> PathBuf {
        self.plan_dir(&plan.session_id, &plan.id)
            .join("review-delivery.json")
    }
}
