use super::{MarkdownRole, TimelineRenderer};
use crate::error::Result;
use crate::session::planning::implementation_report::{
    ImplementationFile, ImplementationReport, ImplementationReportRef, review_action,
};

impl TimelineRenderer<'_> {
    pub(super) fn implementation_report(
        &mut self,
        id: &str,
        reference: &ImplementationReportRef,
        report: Option<&ImplementationReport>,
    ) -> Result<()> {
        let action = id.strip_suffix(":implementation-report").map(review_action);
        self.literal(id, reference.summary(), action)?;
        let section = self.begin_section(2);
        if let Some(report) = report {
            self.report_body(id, report)?;
        } else {
            self.markdown(
                &format!("{id}:unavailable"),
                "Report content is unavailable. The saved summary is retained.",
                MarkdownRole::Detail,
            )?;
        }
        self.finish_section(section, id, false);
        Ok(())
    }

    pub(super) fn report_body(&mut self, id: &str, report: &ImplementationReport) -> Result<()> {
        self.implementation_summary(id, report)?;
        if let Some(review) = &report.review {
            self.report_detail(
                &format!("{id}:verification"),
                "Verification",
                &review.verification(),
            )?;
        }
        self.implementation_deviations(id, report)
    }

    fn implementation_summary(&mut self, id: &str, report: &ImplementationReport) -> Result<()> {
        let summary_id = format!("{id}:implementation");
        self.literal(&summary_id, "Implementation", None)?;
        let section = self.begin_section(2);
        if let Some(review) = &report.review {
            self.markdown(
                &format!("{id}:report"),
                review.markdown.trim(),
                MarkdownRole::Detail,
            )?;
        }
        self.markdown(
            &format!("{id}:revisions"),
            &revision_summary(report),
            MarkdownRole::Detail,
        )?;
        for (index, unavailable) in report.unavailable.iter().enumerate() {
            self.markdown(
                &format!("{id}:unavailable:{index}"),
                &format!("Unavailable: {unavailable}"),
                MarkdownRole::Detail,
            )?;
        }
        self.finish_section(section, &summary_id, true);
        Ok(())
    }

    fn implementation_deviations(&mut self, id: &str, report: &ImplementationReport) -> Result<()> {
        if report.file.is_empty() {
            return Ok(());
        }
        let deviation_id = format!("{id}:deviations");
        let count = report.file.len();
        let files = if count == 1 { "file" } else { "files" };
        self.literal(
            &deviation_id,
            &format!("Plan deviations · {count} {files}"),
            None,
        )?;
        let section = self.begin_section(2);
        let reasons = report
            .review
            .as_ref()
            .map(|review| review.reasons())
            .unwrap_or_default();
        for (index, file) in report.file.iter().enumerate() {
            let reason = reasons.get(file.path.as_str()).copied();
            self.report_detail(
                &format!("{id}:file:{index}"),
                &file.path,
                &file_details(file, reason),
            )?;
        }
        self.finish_section(section, &deviation_id, true);
        Ok(())
    }

    fn report_detail(&mut self, id: &str, heading: &str, markdown: &str) -> Result<()> {
        self.literal(id, heading, None)?;
        let section = self.begin_section(2);
        self.markdown(&format!("{id}:details"), markdown, MarkdownRole::Detail)?;
        self.finish_section(section, id, true);
        Ok(())
    }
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
