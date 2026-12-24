use crate::error::{Context, Result};
use crate::session::planning::revision::DeclarationDelta;
use crate::session::planning::{PlanExecutionRecord, PlanFileStore};

/// Render progress and the difference from the original approved plan for review.
pub(super) fn render(
    files: &PlanFileStore,
    session_id: &str,
    plan_id: &str,
    execution: &PlanExecutionRecord,
) -> Result<String> {
    let mut report = format!(
        "## {}: {:?}\n\nOriginal approved revision: {}. Current accepted revision: {}.\n\n### Semantic comparison\n\n",
        "Implement", execution.state, execution.original_revision, execution.revision
    );
    for (label, paths) in [
        ("Matched", &execution.progress.matched),
        ("Missing", &execution.progress.missing),
        ("Different", &execution.progress.different),
        ("Unverified", &execution.progress.unverified),
        ("Analyzer warning", &execution.progress.warning),
    ] {
        for path in paths {
            report.push_str(&format!("- {label}: {path}\n"));
        }
    }
    if !execution.findings.is_empty() {
        report.push_str("\n### Unresolved findings\n\n");
        for finding in &execution.findings {
            report.push_str(&format!("- {finding}\n"));
        }
    }
    report.push_str("\n### Revision history\n\n");
    for revision in &execution.revision_history {
        report.push_str(&format!(
            "- Revision {} · {} approval: {}\n",
            revision.revision, revision.approval, revision.reason
        ));
    }
    if let Some(reason) = &execution.pending_revision_reason {
        report.push_str(&format!("- Awaiting review: {reason}\n"));
    }
    let original = files.read_submitted_document(session_id, plan_id, execution.original_revision)?;
    let current = files.read_submitted_document(session_id, plan_id, execution.revision)?;
    let design = current
        .design
        .as_ref()
        .context("accepted execution plan has no declaration design")?;
    let delta = DeclarationDelta::between(Some(&original), design)?;
    report.push_str("\n### Original approved to current accepted revision\n\n");
    if delta.document.is_empty() && delta.files.is_empty() {
        report.push_str("No revisions to the approved design.\n");
    } else {
        report.push_str(&format!(
            "```diff\n{}{}\n```\n",
            delta.document, delta.files
        ));
    }
    Ok(report)
}
