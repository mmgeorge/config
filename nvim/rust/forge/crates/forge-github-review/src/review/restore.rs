use super::*;
use forge_buffer::edit::{FieldRestoration, SaveRestoration};
use serde::Deserialize;

#[derive(Serialize, serde::Deserialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub(super) struct PendingPrField {
    region: RegionId,
    capture: SaveRestoration,
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct BatchedDraft {
    mode: ReviewMode,
    summary: ReviewField,
    #[serde(rename = "viewed_file")]
    _legacy_markers: Option<serde::de::IgnoredAny>,
    #[serde(rename = "comparison")]
    _legacy_comparison: Option<serde::de::IgnoredAny>,
}

#[derive(Default, Deserialize)]
#[serde(deny_unknown_fields)]
struct SavedReviewProgress {
    progress: forge_diff_view::presentation::file_review::ReviewProgress,
    comparison: Option<crate::service::ReviewComparisonIdentity>,
}

#[derive(Deserialize)]
struct PublishedFields {
    #[serde(default, deserialize_with = "saved_fields")]
    pr_fields: Option<SavedFields>,
}

#[derive(Deserialize)]
struct SavedFields {
    field: Vec<ReviewField>,
}

/// An omitted field set means this owner has never saved. A null field set is corrupt.
fn saved_fields<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<SavedFields>, D::Error> {
    SavedFields::deserialize(input).map(Some)
}

#[derive(Deserialize)]
struct PendingChanges<'a> {
    #[serde(default)]
    pr_pending: Vec<PendingPrField>,
    pr_operation: Option<&'a str>,
}

#[derive(Deserialize)]
struct BatchedReview {
    batched: Option<BatchedDraft>,
    batched_capture: Option<ReviewMutation>,
}

#[derive(Deserialize)]
struct ViewedReview {
    review_progress_v2: Option<SavedReviewProgress>,
}

impl ReviewDocument {
    pub(crate) fn reconciled_draft(
        &self,
        observed: &BTreeMap<String, String>,
        require_submission_match: bool,
    ) -> Result<OwnedDraftPatch> {
        let mut draft = self.stored_review()?;
        draft.native_comments.retain(|entry| !entry.authored());
        for submission in &self.pending {
            let text = observed
                .get(&submission.region().0)
                .map(String::as_str)
                .context("PR reconciliation omitted captured field text")?;
            ensure!(
                !require_submission_match || text == submission.text(),
                "remote PR text no longer matches the captured operation"
            );
            let field = draft
                .pr_fields
                .field
                .iter_mut()
                .find(|field| &field.region == submission.region())
                .context("PR draft omitted captured field")?;
            field.baseline = text.to_owned();
            field.dirty = field.text != text;
            field.uncertain = false;
        }
        draft.pr_fields.saving = false;
        draft.pr_fields.uncertain = false;
        draft.pr_pending.clear();
        draft.pr_operation = None;
        draft.into_patch(DraftOwner::Published)
    }

    pub(crate) fn restore_pr_fields(&mut self, draft: &DraftFields) -> Result<()> {
        let Some(SavedFields { field: fields }) = draft.project::<PublishedFields>()?.pr_fields
        else {
            return Ok(());
        };
        ensure!(
            draft.repo.as_deref() == Some(self.target.repository.repository_name().as_str())
                && draft.number == Some(self.target.number),
            "stored PR draft belongs to another resource"
        );
        ensure!(
            (2..=3).contains(&fields.len()),
            "stored PR field set is incomplete"
        );
        let PendingChanges {
            pr_pending: pending,
            pr_operation: operation,
        } = draft.project()?;
        ensure!(pending.len() <= 2, "stored PR pending field limit exceeded");
        ensure!(
            pending.is_empty()
                || operation.is_some_and(|operation| !operation.is_empty()
                    && operation.bytes().all(|byte| byte.is_ascii_graphic())),
            "stored PR capture has no valid operation identity"
        );
        let mut capture = BTreeMap::new();
        for mut pending in pending {
            pending.capture.uncertain = true;
            ensure!(
                matches!(pending.region.0.as_str(), "title" | "body" | "reviewers")
                    && capture.insert(pending.region, pending.capture).is_none(),
                "stored PR capture region is invalid or duplicated"
            );
        }
        let mut seen = std::collections::BTreeSet::new();
        for field in fields {
            ensure!(
                matches!(field.region.0.as_str(), "title" | "body" | "reviewers")
                    && seen.insert(field.region.clone()),
                "stored PR field region is invalid or duplicated"
            );
            let observed = if field.region.0 == "reviewers" {
                self.edits.insert(
                    field.region.clone(),
                    RegionRevision(0),
                    field.baseline.clone(),
                )?;
                self.reviewers_loaded = true;
                None
            } else {
                Some(self.edits.snapshot(&field.region)?.text.to_owned())
            };
            let pending = capture.remove(&field.region);
            ensure!(
                !field.uncertain || pending.is_some(),
                "stored uncertain PR field is missing its exact capture"
            );
            let restored_pending = self.edits.restore_field(
                field.region.clone(),
                FieldRestoration {
                    revision: field.revision,
                    sequence: field.sequence,
                    text: field.text,
                    baseline: field.baseline,
                    remote: None,
                    pending,
                },
            )?;
            if let Some(pending) = restored_pending {
                self.pending.push(pending);
            } else if let Some(observed) = observed {
                self.edits.merge(&field.region, observed)?;
            }
        }
        ensure!(
            seen.contains(&RegionId("title".into()))
                && seen.contains(&RegionId("body".into()))
                && capture.is_empty(),
            "stored PR field set is incomplete"
        );
        self.pending_operation = (!self.pending.is_empty()).then(|| operation.unwrap().to_owned());
        Ok(())
    }

    pub(crate) fn restore_batched(&mut self, draft: &DraftFields) -> Result<()> {
        let operation = stored_submission_operation(draft)?;
        let BatchedReview {
            batched,
            batched_capture: capture,
        } = draft.project()?;
        let Some(stored) = batched else {
            ensure!(
                operation.is_none() && capture.is_none(),
                "stored review submission operation requires batched state"
            );
            return Ok(());
        };
        ensure!(
            stored.mode == ReviewMode::Batched,
            "stored review mode is invalid"
        );
        ensure!(
            stored.summary.region.0 == "review_summary" && !stored.summary.uncertain,
            "stored review summary is invalid"
        );
        let viewed = draft
            .project::<ViewedReview>()
            .context("decode saved PR review progress")?
            .review_progress_v2
            .unwrap_or_default();
        for path in viewed
            .progress
            .complete()
            .chain(viewed.progress.partial_files())
        {
            RepositoryPath::new(path.as_bytes().to_vec())?;
        }
        self.edits.insert(
            RegionId("review_summary".into()),
            RegionRevision(0),
            String::new(),
        )?;
        self.edits.restore_field(
            RegionId("review_summary".into()),
            FieldRestoration {
                revision: stored.summary.revision,
                sequence: stored.summary.sequence,
                text: stored.summary.text,
                baseline: stored.summary.baseline,
                remote: None,
                pending: None,
            },
        )?;
        ensure!(
            operation.is_some() == capture.is_some(),
            "stored review submission operation and capture differ"
        );
        if let (Some(operation), Some(capture)) = (operation, capture) {
            ensure!(
                !operation.is_empty() && operation.bytes().all(|byte| byte.is_ascii_graphic()),
                "stored review submission operation is invalid"
            );
            ensure!(
                matches!(capture, ReviewMutation::ReviewSubmit { .. }),
                "stored review capture is not a submission"
            );
            self.batched_operation = Some(operation.to_owned());
            self.batched_capture = Some(capture);
        }
        self.comments.set_mode(ReviewMode::Batched)?;
        self.mode = ReviewMode::Batched;
        self.viewed_file = viewed.progress;
        self.viewed_comparison = viewed.comparison;
        Ok(())
    }

    pub(super) fn pending_draft(&self) -> Vec<PendingPrField> {
        self.pending
            .iter()
            .map(|pending| PendingPrField {
                region: pending.region().clone(),
                capture: SaveRestoration {
                    revision: pending.revision(),
                    sequence: pending.sequence(),
                    text: pending.text().to_owned(),
                    uncertain: true,
                },
            })
            .collect()
    }
}
