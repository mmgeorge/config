//! Render the recorded evidence and declaration comparisons for a plan verification.

use std::collections::{BTreeMap, HashMap};

use forge_buffer::identity::TargetId;
use forge_exchange::VerificationResult;
use forge_plan::{DeclarationMismatch, ManualCheckResult, VerificationStatus};

use crate::error::Result;
use crate::identity::EntryDisplayIds;
use crate::message::MarkdownRole;
use crate::action::TranscriptAction;

use super::changes::ChangeTree;
use super::entry::EntryDocument;
use super::whole_target;

/// Render one verification result and identify its expandable evidence and comparisons.
pub fn render(
    blocks: &mut EntryDocument<'_>,
    id: &str,
    result: &VerificationResult,
    display: &EntryDisplayIds<'_>,
    actions: &mut HashMap<TargetId, TranscriptAction>,
) -> Result<()> {
    let manual_checks = result
        .report
        .as_ref()
        .map_or(&[][..], |report| report.manual_checks.as_slice());
    if result.status == VerificationStatus::Passed && manual_checks.is_empty() {
        passed_summary(blocks, id, result.phase_summary.as_deref())?;
        return Ok(());
    }
    blocks.literal(id, &heading(result.status, manual_checks, result.declaration_findings.len()))?;
    let section = blocks.begin_section(2);
    manual_results(blocks, id, manual_checks, result, display, actions)?;
    declaration_results(blocks, id, result, actions)?;
    verification_findings(blocks, id, result, manual_checks.is_empty())?;
    blocks.finish_section(section, id, true);
    Ok(())
}

fn passed_summary(blocks: &mut EntryDocument<'_>, id: &str, summary: Option<&str>) -> Result<()> {
    let summary = summary.unwrap_or_default().split_whitespace().collect::<Vec<_>>().join(" ");
    let heading = if summary.is_empty() {
        "◇ Verification passed".to_owned()
    } else {
        format!("◇ Verification passed · {summary}")
    };
    blocks.literal(id, &heading)?;
    Ok(())
}

fn heading(status: VerificationStatus, checks: &[ManualCheckResult], findings: usize) -> String {
    let failed = checks.iter().filter(|check| check.status == VerificationStatus::Failed).count();
    let blocked = checks.iter().filter(|check| check.status == VerificationStatus::Blocked).count();
    let mut heading = format!("▸ Verification {}", status_label(status));
    let totals = [
        (failed, "failed check", "failed checks"),
        (blocked, "blocked check", "blocked checks"),
        (findings, "declaration mismatch", "declaration mismatches"),
    ]
    .into_iter()
    .filter(|(count, _, _)| *count > 0)
    .map(|(count, singular, plural)| {
        format!("{count} {}", if count == 1 { singular } else { plural })
    })
    .collect::<Vec<_>>();
    if !totals.is_empty() {
        heading.push_str(" · ");
        heading.push_str(&totals.join(", "));
    }
    heading
}

fn manual_results(
    blocks: &mut EntryDocument<'_>,
    id: &str,
    checks: &[ManualCheckResult],
    result: &VerificationResult,
    display: &EntryDisplayIds<'_>,
    actions: &mut HashMap<TargetId, TranscriptAction>,
) -> Result<()> {
    if checks.is_empty() {
        return Ok(());
    }
    let group_id = format!("{id}:Manual");
    let counts = [
        VerificationStatus::Passed,
        VerificationStatus::Failed,
        VerificationStatus::Blocked,
    ]
    .into_iter()
    .filter_map(|status| {
        let count = checks.iter().filter(|check| check.status == status).count();
        (count > 0).then(|| format!("{count} {}", status_label(status)))
    })
    .collect::<Vec<_>>()
    .join(", ");
    blocks.literal(&group_id, &format!("▸ Manual checks · {counts}"))?;
    let group = blocks.begin_section(2);
    for (index, check) in checks.iter().enumerate() {
        let id = format!("{group_id}:{index}");
        manual_check(blocks, &id, check, result, display, actions)?;
    }
    blocks.finish_section(group, &group_id, true);
    Ok(())
}

fn manual_check(
    blocks: &mut EntryDocument<'_>,
    id: &str,
    check: &ManualCheckResult,
    result: &VerificationResult,
    display: &EntryDisplayIds<'_>,
    actions: &mut HashMap<TargetId, TranscriptAction>,
) -> Result<()> {
    let status = status_label(check.status);
    let label = check.label.replace(['\r', '\n'], " ");
    blocks.literal(id, &format!("▸ {label} · {status}"))?;
    let section = blocks.begin_section(2);
    blocks.markdown(&format!("{id}:note"), check.note.trim_end(), MarkdownRole::Detail)?;
    for (index, evidence) in check.evidence.iter().enumerate() {
        let row = blocks.literal(&format!("{id}:observed_in:{index}"), "Command output")?;
        if let Some(call_id) = result.evidence_sources.get(evidence).and_then(|source| display.source_tool(source)) {
            actions.insert(whole_target(row), TranscriptAction::Tool { call_id });
        }
    }
    blocks.finish_section(section, id, true);
    Ok(())
}

fn declaration_results(
    blocks: &mut EntryDocument<'_>,
    id: &str,
    result: &VerificationResult,
    actions: &mut HashMap<TargetId, TranscriptAction>,
) -> Result<()> {
    let count = result.declaration_findings.len().max(result.declaration_changes.len());
    if count == 0 {
        return Ok(());
    }
    let id = format!("{id}:declarations");
    blocks.literal(&id, &format!("▸ Declarations · {count} {}", mismatch_label(count)))?;
    let section = blocks.begin_section(2);
    let mut files = BTreeMap::<&str, Vec<&DeclarationMismatch>>::new();
    for change in &result.declaration_changes {
        files.entry(&change.path).or_default().push(change);
    }
    for (index, (path, changes)) in files.into_iter().enumerate() {
        declaration_file(blocks, &format!("{id}:{index}"), path, &changes, actions)?;
    }
    for (index, finding) in result.declaration_findings.iter().enumerate() {
        if !result.declaration_changes.iter().any(|change| finding == &change.finding) {
            blocks.markdown(&format!("{id}:finding:{index}"), finding, MarkdownRole::Detail)?;
        }
    }
    blocks.finish_section(section, &id, true);
    Ok(())
}

fn declaration_file(
    blocks: &mut EntryDocument<'_>,
    id: &str,
    path: &str,
    changes: &[&DeclarationMismatch],
    actions: &mut HashMap<TargetId, TranscriptAction>,
) -> Result<()> {
    let count = changes.len();
    blocks.literal(id, &format!("▸ {path} · {count} {}", mismatch_label(count)))?;
    let section = blocks.begin_section(2);
    for (index, change) in changes.iter().enumerate() {
        let row = ChangeTree::verification(
            blocks.content_width(), &format!("{id}:{index}"), &change.name, &change.diff,
        )?;
        actions.extend(row.action);
        for block in row.block {
            blocks.push(block);
        }
    }
    blocks.finish_section(section, id, true);
    Ok(())
}

fn verification_findings(
    blocks: &mut EntryDocument<'_>,
    id: &str,
    result: &VerificationResult,
    no_manual_checks: bool,
) -> Result<()> {
    let findings = result.report.as_ref().map_or(result.findings.as_slice(), |report| {
        report.findings.as_slice()
    });
    if !findings.is_empty() {
        let id = format!("{id}:findings");
        blocks.literal(&id, &format!("▸ Findings · {}", findings.len()))?;
        let section = blocks.begin_section(2);
        for (index, finding) in findings.iter().enumerate() {
            blocks.markdown(&format!("{id}:{index}"), finding, MarkdownRole::Detail)?;
        }
        blocks.finish_section(section, &id, true);
    }
    if no_manual_checks && findings.is_empty() && result.declaration_findings.is_empty()
        && let Some(reason) = result.report.as_ref().and_then(|report| report.reason.as_deref())
            .or(result.phase_summary.as_deref())
    {
        blocks.markdown(&format!("{id}:reason"), reason, MarkdownRole::Detail)?;
    }
    Ok(())
}

fn status_label(status: VerificationStatus) -> &'static str {
    match status {
        VerificationStatus::Passed => "passed",
        VerificationStatus::Failed => "failed",
        VerificationStatus::Blocked => "blocked",
    }
}

fn mismatch_label(count: usize) -> &'static str {
    if count == 1 { "mismatch" } else { "mismatches" }
}
