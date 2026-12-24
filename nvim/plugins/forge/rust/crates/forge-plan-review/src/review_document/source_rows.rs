use std::collections::HashMap;

use super::{ReadOnlyPlanReview, SourceChanges, SourceRow, WalkthroughNote};

/// Counts of planned cases by change type for a section or file heading.
#[derive(Clone, Copy, Default, Eq, PartialEq, serde::Serialize)]
pub(super) struct TestChangeCounts {
    new: usize,
    modified: usize,
    removed: usize,
    reused: usize,
}

impl TestChangeCounts {
    fn add(&mut self, change: crate::PlanTestChange) {
        let count = match change {
            crate::PlanTestChange::New => &mut self.new,
            crate::PlanTestChange::Modified => &mut self.modified,
            crate::PlanTestChange::Removed => &mut self.removed,
            crate::PlanTestChange::Reused => &mut self.reused,
        };
        *count += 1;
    }
}

/// Recompute visible annotation rows and report the changes since the last response.
pub(super) fn changes(review: &mut ReadOnlyPlanReview) -> SourceChanges {
    let mut row = Vec::new();
    let mut current = HashMap::new();
    let mut row_count = 0;
    let tests = review
        .source
        .document
        .design
        .iter()
        .flat_map(|design| &design.document.tests)
        .flat_map(|file| {
            file.cases
                .iter()
                .map(move |case| ((file.file.as_str(), case.name.as_str()), case.change))
        })
        .collect::<HashMap<_, _>>();
    let mut test_summary = TestChangeCounts::default();
    let mut file_summary = HashMap::<_, TestChangeCounts>::new();
    for ((path, _), change) in &tests {
        let file = file_summary.entry(*path).or_default();
        for summary in [&mut test_summary, file] {
            summary.add(*change);
        }
    }
    let walkthrough_lines = review
        .source
        .rendered
        .navigation
        .anchor
        .iter()
        .rev()
        .take_while(|anchor| {
            matches!(anchor.target, crate::PlanReviewTarget::Walkthrough { .. })
        })
        .filter_map(|anchor| match anchor.target {
            crate::PlanReviewTarget::Walkthrough { index, .. } => Some((index, anchor.line)),
            _ => None,
        })
        .collect::<HashMap<_, _>>();
    for block in &review.document {
        let walkthrough = review.walkthrough_index(&block.id);
        let walkthrough_file = walkthrough.map(|index| &review.walkthrough[index].file);
        let walkthrough_step = walkthrough.and_then(|index| {
            review.source
                .document
                .design
                .as_ref()?
                .document
                .walkthrough
                .get(index)
        });
        let walkthrough_note = walkthrough.and_then(|index| {
            let step = walkthrough_step?;
            let title = step
                .title
                .as_deref()
                .filter(|title| !title.trim().is_empty())
                .unwrap_or("Walkthrough")
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ");
            Some(WalkthroughNote {
                heading: format!("{}/{} {title}", index + 1, review.walkthrough.len()),
                body: step.comment.clone(),
            })
        });
        let walkthrough_line = walkthrough.and_then(|index| walkthrough_lines.get(&index).copied());
        for position in 0..block.text.row_count() {
            let target = block
                .metadata
                .target
                .iter()
                .find(|target| target.range.start.row <= position && position < target.range.end.row)
                .and_then(|target| review.target.get(&target.id));
            let line = walkthrough_line
                .or_else(|| target.map(|anchor| anchor.line))
                .unwrap_or_else(|| {
                    if review.source.document.design.is_some() {
                        0
                    } else {
                        row_count + 1
                    }
                });
            let test = target.and_then(|anchor| match &anchor.target {
                crate::PlanReviewTarget::TestCase { path, name } => Some(crate::PlanTestSelection {
                    file: path.clone(),
                    name: name.clone(),
                }),
                _ => None,
            });
            let check = target.and_then(|anchor| match &anchor.target {
                crate::PlanReviewTarget::Check { id } => Some(id),
                _ => None,
            });
            let test_change = test
                .as_ref()
                .and_then(|test| tests.get(&(test.file.as_str(), test.name.as_str())))
                .copied();
            let test_file = target.and_then(|anchor| match &anchor.target {
                crate::PlanReviewTarget::Section {
                    section: crate::PlanSection::Tests,
                } => anchor.path.as_ref(),
                _ => None,
            });
            let file_path = walkthrough_step.map(|step| &step.path).or_else(|| {
                target.and_then(|anchor| match &anchor.target {
                    crate::PlanReviewTarget::File { path } => Some(path),
                    _ => None,
                })
            });
            let id = format!("{}:{}", block.id.0, position);
            let anchor = SourceRow {
                id: id.clone(),
                source_line: line,
                test,
                check: check.cloned(),
                test_change,
                test_file: test_file.cloned(),
                test_summary: (block.id.0 == "plan:section:tests")
                    .then_some(&test_summary)
                    .or_else(|| test_file.and_then(|path| file_summary.get(path.as_str())))
                    .copied(),
                walkthrough_file: walkthrough_file.cloned(),
                file_path: file_path.cloned(),
                walkthrough_note: walkthrough_note.clone(),
            };

            if review.source_anchor.get(&id) != Some(&anchor) {
                row.push(anchor.clone());
            }
            current.insert(id, anchor);
            row_count += 1;
        }
    }
    let mut removed = review
        .source_anchor
        .keys()
        .filter(|id| !current.contains_key(*id))
        .cloned()
        .collect::<Vec<_>>();
    removed.sort();
    review.source_anchor = current;
    SourceChanges {
        upsert: row,
        remove: removed,
    }
}
