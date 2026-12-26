//! Track which review comments and edits prompts carried to the planner.
//!
//! When a new model revision replaces a reviewed document, sent feedback retires with its
//! revision. Unsent edits stay pending. Unsent comments move to the new revision or become
//! text when their original rows are gone.

pub(crate) use super::super::record::ReviewCommentHistory;
use super::review_annotation::{
    ReviewAnnotation, ReviewAnnotationStore, RowMatch, relocate_annotations,
};
use super::{PlanFileStore, PlanFileWrite, PlanRecord, PlanRevisionWrite, RenderedPlan, digest};
use crate::error::Result;
use forge_plan_review::review_annotation::AnnotationSession;
use std::fs;
use std::path::Path;

/// The file beside a working document that records what prompts carried.
const HISTORY_FILE: &str = "review-delivery.json";

/// Read what prompts carried for the plan saved in `directory`, or nothing before the first one.
pub(super) fn read_history(directory: &Path) -> Result<ReviewCommentHistory> {
    let saved = super::read_optional_review_file(&directory.join(HISTORY_FILE))?;
    let history = saved
        .map(|bytes| super::codec::from_slice(&bytes))
        .transpose()?;
    Ok(history.unwrap_or_default())
}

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

    /// Move unsent comments to a new revision and collect the text of comments without
    /// matching rows. Keep sent comments and questions with the replaced revision.
    pub(crate) fn carry_unsent(
        mut self,
        history: &ReviewCommentHistory,
        revision: &mut PlanRevisionWrite,
        prepare_body: impl Fn(&str, Vec<crate::attachment::AttachmentSelection>) -> Result<String>,
    ) -> Result<Vec<String>> {
        self.annotation
            .retain(|annotation| unsent_comment(annotation, history));
        self.carry(revision, RowMatch::Revision)?
            .into_iter()
            .map(|annotation| {
                let body = prepare_body(&annotation.source.body, annotation.attachments)?;
                Ok(match annotation.source.diff {
                    Some(diff) => diff.feedback(&body),
                    None => body,
                })
            })
            .collect()
    }

    /// Move every comment to the rows a review edit leaves. Drop the comments of removed rows.
    pub(super) fn carry_into_edit(self, edit: &mut PlanRevisionWrite) -> Result<()> {
        self.carry(edit, RowMatch::Edit).map(drop)
    }

    /// Save the comments beside the revision and get those whose rows it no longer shows.
    fn carry(
        self,
        revision: &mut PlanRevisionWrite,
        rows: RowMatch,
    ) -> Result<Vec<ReviewAnnotation>> {
        let Some(previous) = self.rendered.filter(|_| !self.annotation.is_empty()) else {
            return Ok(Vec::new());
        };
        let (retained, unplaced) =
            relocate_annotations(&previous, &revision.rendered, self.annotation, rows);
        if !retained.is_empty() {
            save_comments(&mut revision.files, retained)?;
        }
        Ok(unplaced)
    }
}

/// Add the file that holds `comments` for the working document `files` installs.
fn save_comments(files: &mut PlanFileWrite, comments: Vec<ReviewAnnotation>) -> Result<()> {
    let working = files.working_document()?;
    let store = ReviewAnnotationStore::open(working.path.clone(), digest(&working.target))?;
    files.push(store.with_added(comments)?);
    Ok(())
}

impl PlanFileStore {
    /// Read which comments and edits prompts carried for the current model revision.
    pub(crate) fn review_comment_history(&self, plan: &PlanRecord) -> Result<ReviewCommentHistory> {
        let history = read_history(&self.plan_dir(&plan.session_id, &plan.id))?;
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
        let directory = self.plan_dir(&plan.session_id, &plan.id);
        super::write_json_atomically(&directory.join(HISTORY_FILE), &history)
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
}
