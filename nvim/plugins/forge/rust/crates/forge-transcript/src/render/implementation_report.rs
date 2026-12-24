use forge_plan::implementation_report::{
    ImplementationFile, ImplementationReport, ImplementationReportRef, REVIEW_PREFIX,
};

use crate::error::Result;
use crate::rows::entry::EntryDocument;

use super::{EntryRenderer, MarkdownRole, TranscriptAction};

/// Open the implementation report saved with this exchange.
pub fn review_action(exchange_id: &str) -> TranscriptAction {
    TranscriptAction::Plan {
        plan_id: format!("{REVIEW_PREFIX}{exchange_id}"),
        revision: None,
    }
}

impl EntryRenderer<'_> {
    pub(super) fn implementation_report(
        &mut self,
        id: &str,
        reference: &ImplementationReportRef,
        report: Option<&ImplementationReport>,
    ) -> Result<()> {
        let action = id.strip_suffix(":implementation-report").map(review_action);
        self.literal(id, reference.summary(), action)?;
        let section = self.blocks.begin_section(2);
        if let Some(report) = report {
            report_body(&mut self.blocks, id, report)?;
        } else {
            self.blocks.markdown(
                &format!("{id}:unavailable"),
                "Report content is unavailable. The saved summary is retained.",
                MarkdownRole::Detail,
            )?;
        }
        self.blocks.finish_section(section, id, false);
        Ok(())
    }
}

/// Draw the implementation summary, verification, and known deviations.
pub(super) fn report_body(blocks: &mut EntryDocument<'_>, id: &str, report: &ImplementationReport) -> Result<()> {
    implementation_summary(blocks, id, report)?;
    if let Some(review) = &report.review {
        report_detail(
            blocks,
            &format!("{id}:verification"),
            "Verification",
            &review.verification(),
        )?;
    }
    implementation_deviations(blocks, id, report)
}

fn implementation_summary(blocks: &mut EntryDocument<'_>, id: &str, report: &ImplementationReport) -> Result<()> {
    let summary_id = format!("{id}:implementation");
    blocks.literal(&summary_id, "Implementation")?;
    let section = blocks.begin_section(2);
    if let Some(review) = &report.review {
        blocks.markdown(
            &format!("{id}:report"),
            review.markdown.trim(),
            MarkdownRole::Detail,
        )?;
    }
    blocks.markdown(
        &format!("{id}:revisions"),
        &revision_summary(report),
        MarkdownRole::Detail,
    )?;
    for (index, unavailable) in report.unavailable.iter().enumerate() {
        blocks.markdown(
            &format!("{id}:unavailable:{index}"),
            &format!("Unavailable: {unavailable}"),
            MarkdownRole::Detail,
        )?;
    }
    blocks.finish_section(section, &summary_id, true);
    Ok(())
}

fn implementation_deviations(blocks: &mut EntryDocument<'_>, id: &str, report: &ImplementationReport) -> Result<()> {
    if report.file.is_empty() {
        return Ok(());
    }
    let deviation_id = format!("{id}:deviations");
    let count = report.file.len();
    let files = if count == 1 { "file" } else { "files" };
    blocks.literal(&deviation_id, &format!("Plan deviations · {count} {files}"))?;
    let section = blocks.begin_section(2);
    let reasons = report
        .review
        .as_ref()
        .map(|review| review.reasons())
        .unwrap_or_default();
    for (index, file) in report.file.iter().enumerate() {
        let reason = reasons.get(file.path.as_str()).copied();
        report_detail(
            blocks,
            &format!("{id}:file:{index}"),
            &file.path,
            &file_details(file, reason),
        )?;
    }
    blocks.finish_section(section, &deviation_id, true);
    Ok(())
}

fn report_detail(blocks: &mut EntryDocument<'_>, id: &str, heading: &str, markdown: &str) -> Result<()> {
    blocks.literal(id, heading)?;
    let section = blocks.begin_section(2);
    blocks.markdown(&format!("{id}:details"), markdown, MarkdownRole::Detail)?;
    blocks.finish_section(section, id, true);
    Ok(())
}

fn revision_summary(report: &ImplementationReport) -> String {
    let mut revisions = vec![format!(
        "Original revision {} · accepted revision {}",
        report.original_revision, report.accepted_revision
    )];
    revisions.extend(report.revisions.iter().map(|revision| {
        format!(
            "- Revision {} ({}): {}",
            revision.revision, revision.approval, revision.reason
        )
    }));
    revisions.join("\n")
}

fn file_details(file: &ImplementationFile, reason: Option<&str>) -> String {
    let mut lines: Vec<_> = file
        .contract
        .iter()
        .map(|detail| format!("- {detail}"))
        .chain(
            file.internal
                .iter()
                .map(|helper| format!("- Internal addition: `{helper}`")),
        )
        .collect();
    if let Some(reason) = reason {
        lines.insert(0, format!("{reason}\n"));
    }
    lines.join("\n")
}
