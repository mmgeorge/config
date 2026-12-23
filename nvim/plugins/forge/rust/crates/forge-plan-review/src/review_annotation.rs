use crate::error::{Context, Result};
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ReviewAnnotation {
    pub id: String,
    /// Links a follow-up to its earlier message and inherited source range.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parent_id: Option<String>,
    pub source: PlanAnnotationInput,
    /// Ordered source paths selected for this annotation.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attachments: Vec<PathBuf>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub anchor: Option<ReviewAnnotationAnchor>,
}

/// Binds a review selection to immutable saved declaration positions.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct ReviewAnnotationAnchor {
    pub start: super::PlanReviewTarget,
    pub end: super::PlanReviewTarget,
}

use forge_plan::PlanAnnotationInput;
/// Retain the saved thread and enforce its source identity when committing changes.
pub trait AnnotationSession: Send + Sync {
    /// Borrow comments in their original order.
    fn annotation(&self) -> &[ReviewAnnotation];
    /// Recompute positions when formatting changes.
    fn reanchor(&mut self, current: &super::PlanNavigationIndex) -> Result<()>;
    /// Commit the replacement after validating its identities and ranges.
    fn replace(&mut self, annotation: Vec<ReviewAnnotation>) -> Result<()>;
    /// Resolve attachments and parent context for a selected comment.
    fn feedback_input(&self, annotation: &ReviewAnnotation) -> Result<PlanAnnotationInput>;
}
/// Resolve the saved row or a uniquely relocated semantic target.
pub fn find_target(
    index: &super::PlanNavigationIndex,
    target: &super::PlanReviewTarget,
    saved_line: u32,
) -> Option<u32> {
    let mut relocated = None;
    let mut ambiguous = false;
    for anchor in index.anchor.iter().filter(|anchor| {
        if &anchor.target == target {
            return true;
        }
        match (target, &anchor.target) {
            (
                super::PlanReviewTarget::Declaration {
                    path,
                    side,
                    line,
                    column: None,
                },
                super::PlanReviewTarget::Declaration {
                    path: current_path,
                    side: current_side,
                    line: current_line,
                    ..
                },
            ) => path == current_path && side == current_side && line == current_line,
            _ => false,
        }
    }) {
        if anchor.line == saved_line {
            return Some(saved_line);
        }
        if relocated.is_some_and(|line| line != anchor.line) {
            ambiguous = true;
        }
        relocated = Some(anchor.line);
    }
    if ambiguous { None } else { relocated }
}

/// Find the row of `after` that shows what row `line` of `before` showed.
///
/// Prose rows share their section's target, so a target names a run of rows rather than one
/// row. The row keeps its place in that run: the same rendered text nearest its old offset, or
/// the same offset when its text changed, as after a rename that rewrote it.
pub fn relocate_row<'after>(
    before: &super::RenderedPlan,
    after: &'after super::RenderedPlan,
    line: u32,
) -> Option<&'after super::PlanNavigationAnchor> {
    let previous = before.navigation.resolve_line(line)?;
    let same = |anchor: &&super::PlanNavigationAnchor| {
        anchor.target == previous.target && anchor.label == previous.label
    };
    let first_before = before
        .navigation
        .anchor
        .iter()
        .filter(same)
        .map(|anchor| anchor.line)
        .min()?;
    let candidate = after
        .navigation
        .anchor
        .iter()
        .filter(same)
        .collect::<Vec<_>>();
    let first_after = candidate.iter().map(|anchor| anchor.line).min()?;
    let expected = i64::from(first_after) + i64::from(line - first_before);
    let text = before.markdown.lines().nth(line as usize - 1);
    let after_rows = after.markdown.lines().collect::<Vec<_>>();
    candidate
        .iter()
        .filter(|anchor| after_rows.get(anchor.line as usize - 1).copied() == text)
        .min_by_key(|anchor| (i64::from(anchor.line) - expected).abs())
        .or_else(|| {
            candidate
                .iter()
                .find(|anchor| i64::from(anchor.line) == expected)
        })
        .copied()
}

/// Move saved annotations from one rendering of a plan to another.
///
/// Returns the annotations whose rows `after` still shows, with their lines and semantic anchors
/// moved, and the ones it does not. A follow-up stays only with its parent.
pub fn relocate_annotations(
    before: &super::RenderedPlan,
    after: &super::RenderedPlan,
    annotation: Vec<ReviewAnnotation>,
) -> (Vec<ReviewAnnotation>, Vec<ReviewAnnotation>) {
    let mut retained = Vec::new();
    let mut dropped = Vec::new();
    for mut item in annotation {
        let rows = (
            relocate_row(before, after, item.source.start_line),
            relocate_row(before, after, item.source.end_line),
        );
        let (Some(start), Some(end)) = rows else {
            dropped.push(item);
            continue;
        };
        if item.parent_id.as_ref().is_some_and(|parent| {
            !retained
                .iter()
                .any(|saved: &ReviewAnnotation| &saved.id == parent)
        }) {
            dropped.push(item);
            continue;
        }
        item.source.start_line = start.line.min(end.line);
        item.source.end_line = start.line.max(end.line);
        item.anchor = Some(ReviewAnnotationAnchor {
            start: start.target.clone(),
            end: end.target.clone(),
        });
        retained.push(item);
    }
    (retained, dropped)
}

pub fn resolve_annotations(
    rendered: &super::RenderedPlan,
    annotation_input: Vec<PlanAnnotationInput>,
) -> Result<Vec<super::PlanAnnotation>> {
    let source_rows = rendered.markdown.lines().count();
    let source_anchor: std::collections::BTreeMap<_, _> = rendered
        .navigation
        .anchor
        .iter()
        .map(|anchor| (anchor.line, anchor))
        .collect();
    let annotation = annotation_input
        .into_iter()
        .map(|input| {
            crate::error::ensure!(
                input.start_line > 0 && input.end_line as usize <= source_rows,
                "plan annotation range is outside the reviewed source"
            );
            crate::error::ensure!(
                !input.body.trim().is_empty() || !input.attachments.is_empty(),
                "plan annotation body cannot be empty"
            );
            crate::error::ensure!(
                input.start_line <= input.end_line,
                "plan annotation start line must not follow its end line"
            );
            let mut seen_path = std::collections::HashSet::new();
            let subject = source_anchor
                .range(input.start_line..=input.end_line)
                .map(|(_, anchor)| *anchor)
                .filter(|anchor| seen_path.insert(anchor.json_path.clone()))
                .map(|anchor| forge_plan::PlanAnnotationSubject {
                    target: anchor.target.clone(),
                    json_path: anchor.json_path.clone(),
                    label: anchor.label.clone(),
                    path: anchor.path.clone(),
                })
                .collect::<Vec<_>>();
            let (first, remaining) = subject.split_first().with_context(|| {
                format!(
                    "plan annotation lines {}-{} have no semantic render anchors",
                    input.start_line, input.end_line
                )
            })?;
            let label = if remaining.is_empty() {
                first.label.clone()
            } else {
                format!(
                    "{} through {}",
                    first.label,
                    remaining.last().unwrap_or(first).label
                )
            };
            Ok(super::PlanAnnotation {
                subject,
                label,
                body: input.body,
                review: input.review,
                diff: input.diff,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(annotation)
}
