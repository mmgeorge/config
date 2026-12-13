//! Track which review comments and edits a prompt delivered to the planner.
//!
//! A review that shows one revision while acceptance applies edits recorded on another is no
//! approval gate. Every prompt to the planner while review comments or edits are pending carries
//! them, and this module records that it did. When a newer model revision replaces the reviewed
//! document, what a prompt delivered retires with the revision it applied to; a comment no prompt
//! delivered moves onto the new revision, or is reported when the new revision no longer has
//! its rows, and an edit no prompt delivered stays pending.

use super::review_annotation::{ReviewAnnotation, ReviewAnnotationStore};
use super::{PlanFileStore, PlanRecord, RenderedPlan, digest};
use crate::error::Result;
use forge_plan_review::review_annotation::AnnotationSession;
use forge_provider_api::forge::PlanEdit;
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;
use std::fs;

/// What prompts to the planner delivered of the review pending on one model revision.
#[derive(Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct ReviewDelivery {
    model_revision: u32,
    /// The edits pending when the latest prompt carried them, in their recorded order.
    edits: Vec<PlanEdit>,
    /// Saved comments any prompt carried, by annotation identity.
    comment_ids: BTreeSet<String>,
    /// Comments without rows that the latest prompt carried.
    unplaced: Vec<String>,
}

/// The saved comments of the working document a submission replaces, with the rows they name.
pub(crate) struct ReviewCommentSnapshot {
    rendered: Option<RenderedPlan>,
    annotation: Vec<ReviewAnnotation>,
}

impl ReviewCommentSnapshot {
    /// Check for a saved comment that the planner has not received.
    pub(crate) fn has_undelivered_comment(&self, delivery: &ReviewDelivery) -> bool {
        self.annotation.iter().any(|annotation| {
            (!annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty())
                && !delivery.comment_ids.contains(&annotation.id)
        })
    }
}

impl PlanFileStore {
    fn review_delivery_path(&self, plan: &PlanRecord) -> std::path::PathBuf {
        self.plan_dir(&plan.session_id, &plan.id)
            .join("review-delivery.json")
    }

    /// Read what prompts delivered of the review pending on the plan's current model revision.
    pub(crate) fn review_delivery(&self, plan: &PlanRecord) -> Result<ReviewDelivery> {
        let delivery = match fs::read(self.review_delivery_path(plan)) {
            Ok(bytes) => super::codec::from_slice::<ReviewDelivery>(&bytes)?,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                return Ok(ReviewDelivery::default());
            }
            Err(error) => return Err(error.into()),
        };
        Ok(if delivery.model_revision == plan.model_revision {
            delivery
        } else {
            ReviewDelivery::default()
        })
    }

    /// Record that a prompt to the planner carried every review comment and edit now pending.
    pub(crate) fn record_review_delivery(&self, plan: &PlanRecord) -> Result<()> {
        let mut delivery = self.review_delivery(plan)?;
        delivery.model_revision = plan.model_revision;
        delivery.edits.clone_from(&plan.manual_changes);
        delivery.unplaced.clone_from(&plan.unplaced_review_comments);
        delivery.comment_ids.extend(
            self.review_comment_snapshot(&plan.session_id, &plan.id)?
                .annotation
                .into_iter()
                .map(|annotation| annotation.id),
        );
        super::write_json_atomically(&self.review_delivery_path(plan), &delivery)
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

    /// Move the saved comments no prompt delivered onto the revision that replaced their
    /// document, now the working document, and return the text of each one whose rows that
    /// revision no longer has. Delivered comments and questions stay with the replaced revision.
    pub(crate) fn carry_review_comments(
        &self,
        session_id: &str,
        plan_id: &str,
        previous: ReviewCommentSnapshot,
        delivery: &ReviewDelivery,
        rendered: &RenderedPlan,
        prepare_body: impl Fn(&str, Vec<crate::attachment::AttachmentSelection>) -> Result<String>,
    ) -> Result<Vec<String>> {
        let ReviewCommentSnapshot {
            rendered: previous_rendered,
            annotation,
        } = previous;
        let pending = annotation
            .into_iter()
            .filter(|annotation| {
                (!annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty())
                    && !delivery.comment_ids.contains(&annotation.id)
            })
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
}

impl PlanRecord {
    /// Retire the review a prompt delivered for the revision a newer model revision replaced.
    ///
    /// The edits and row-less comments a prompt carried leave the record; the ones recorded after
    /// the latest prompt stay pending, and `unplaced` adds the carried comments the new revision
    /// has no rows for.
    pub(crate) fn retire_delivered_review(
        &mut self,
        mut delivery: ReviewDelivery,
        unplaced: Vec<String>,
    ) {
        self.manual_changes.retain(|edit| {
            match delivery
                .edits
                .iter()
                .position(|candidate| candidate == edit)
            {
                Some(index) => {
                    delivery.edits.remove(index);
                    false
                }
                None => true,
            }
        });
        self.unplaced_review_comments
            .retain(|body| !delivery.unplaced.contains(body));
        self.unplaced_review_comments.extend(unplaced);
    }
}
