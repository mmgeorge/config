//! Holds authored plan artifacts and derives execution inputs at submission.
//!
//! An artifact edit stores the agent's text verbatim, so every submission diagnostic names a line
//! the agent actually wrote. Submission retains the overview as Markdown and extracts manual actions.
//! An artifact without stored text renders from the document, which keeps Harness-side writers
//! consistent: the review check toggle and test removal change the document and drop the stored
//! text, and the next read renders the result in the same grammar the agent edits.

use std::collections::{BTreeMap, HashSet};
use std::ops::Range;

use crate::error::Result;
use pulldown_cmark::{Event, HeadingLevel, Parser, Tag};

use crate::declaration::{DeclarationDiagnostic, DeclarationDiagnosticKind};
use crate::design::DeclarationDesign;
use crate::design_document::DesignDocument;

mod checks;
mod test_cases;
mod walkthrough;

#[cfg(test)]
mod tests;

type ArtifactFlowBlock<'text> = (usize, &'text str, Vec<(usize, &'text str)>);

/// Names one Harness-owned plan artifact addressed by the planning directory.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub enum PlanArtifact {
    /// Holds the title and the prose sections of the overview.
    Overview,
    /// Holds runtime flows, each a short description and a Mermaid diagram.
    Flows,
    /// Holds the planned tests grouped by file.
    Tests,
    /// Holds the checks selected by the plan.
    Checks,
    /// Holds the ordered inline comments for declaration review.
    Walkthrough,
}

impl PlanArtifact {
    /// Artifacts the planning agent writes, in presentation order.
    pub const AUTHORED: [Self; 5] = [
        Self::Overview,
        Self::Flows,
        Self::Tests,
        Self::Checks,
        Self::Walkthrough,
    ];

    /// Return the reserved path that addresses this artifact.
    pub fn path(self) -> &'static str {
        match self {
            Self::Overview => "plan:overview.md",
            Self::Flows => "plan:flows.md",
            Self::Tests => "plan:tests.md",
            Self::Checks => "plan:checks.md",
            Self::Walkthrough => "plan:walkthrough.json",
        }
    }
}

/// Build one diagnostic at the start of an artifact line.
fn artifact_diagnostic(
    path: &str,
    line: usize,
    kind: DeclarationDiagnosticKind,
    reference: &str,
    reason: String,
) -> DeclarationDiagnostic {
    DeclarationDiagnostic {
        path: path.to_owned(),
        line: u32::try_from(line).unwrap_or(u32::MAX),
        column: 0,
        reference: reference.to_owned(),
        error: true,
        reason,
        kind,
    }
}

/// Collects the diagnostics of one artifact so parsers can continue past each problem.
struct ArtifactReport<'report> {
    path: &'static str,
    diagnostic: &'report mut Vec<DeclarationDiagnostic>,
}

impl ArtifactReport<'_> {
    fn syntax(&mut self, line: usize, reference: &str, reason: String) {
        self.diagnostic.push(artifact_diagnostic(
            self.path,
            line,
            DeclarationDiagnosticKind::ArtifactSyntax,
            reference,
            reason,
        ));
    }

    fn content(&mut self, line: usize, reference: &str, reason: String) {
        self.diagnostic.push(artifact_diagnostic(
            self.path,
            line,
            DeclarationDiagnosticKind::ArtifactContent,
            reference,
            reason,
        ));
    }

    fn check(&mut self, line: usize, reference: &str, reason: String) {
        self.diagnostic.push(artifact_diagnostic(
            self.path,
            line,
            DeclarationDiagnosticKind::PlanCheck,
            reference,
            reason,
        ));
    }
}

/// Get an authored artifact's current text: the agent's stored text, or the document's
/// rendering when the agent has not written it.
pub fn authored_text(
    artifact: PlanArtifact,
    title: &str,
    design: &DeclarationDesign,
) -> Result<String> {
    if let Some(text) = design.artifact_text.get(artifact.path()) {
        return Ok(text.clone());
    }
    render(artifact, title, &design.document)
}

/// Render an authored artifact from the document in the grammar the agent edits.
fn render(artifact: PlanArtifact, title: &str, document: &DesignDocument) -> Result<String> {
    Ok(match artifact {
        PlanArtifact::Overview => document
            .overview_markdown
            .clone()
            .unwrap_or_else(|| legacy_overview_text(title, document)),
        PlanArtifact::Flows => document.flows.clone(),
        PlanArtifact::Tests => test_cases::render(&document.tests),
        PlanArtifact::Checks => checks::render(document)?,
        PlanArtifact::Walkthrough => serde_json::to_string_pretty(&document.walkthrough)?,
    })
}

/// Convert CRLF and bare CR line endings to LF.
///
/// Authored text enters a plan only through this conversion, because every parser and view
/// splits rows on LF: a retained CR would make the stored text and its rendered rows disagree on
/// each row's byte length.
pub fn lf_line_endings(text: &str) -> String {
    text.replace("\r\n", "\n").replace('\r', "\n")
}

/// Drop an artifact's stored text so it renders from the document again.
pub fn revert_authored(artifact: PlanArtifact, design: &mut DeclarationDesign) {
    design.artifact_text.remove(artifact.path());
}

/// Name the authored artifacts whose text or document content differs between two designs.
pub fn changed_artifacts(
    before_title: &str,
    before: &DeclarationDesign,
    after_title: &str,
    after: &DeclarationDesign,
) -> Vec<PlanArtifact> {
    let (old, new) = (&before.document, &after.document);
    let document_changed = |artifact: PlanArtifact| match artifact {
        PlanArtifact::Overview => {
            before_title != after_title
                || old.objective != new.objective
                || old.usage != new.usage
                || old.requirements != new.requirements
                || old.background != new.background
                || old.decisions != new.decisions
                || old.design != new.design
                || old.manual_checks != new.manual_checks
                || old.overview_markdown != new.overview_markdown
        }
        PlanArtifact::Flows => old.flows != new.flows,
        PlanArtifact::Tests => old.tests != new.tests,
        PlanArtifact::Checks => {
            old.checks != new.checks
                || old.check_invocations != new.check_invocations
                || old.disabled_checks != new.disabled_checks
                || old.test_scopes != new.test_scopes
        }
        PlanArtifact::Walkthrough => old.walkthrough != new.walkthrough,
    };
    PlanArtifact::AUTHORED
        .into_iter()
        .filter(|artifact| {
            before.artifact_text.get(artifact.path()) != after.artifact_text.get(artifact.path())
                || document_changed(*artifact)
        })
        .collect()
}

/// Holds the result of parsing every authored artifact for one submission.
pub struct ParsedArtifacts {
    /// Document assembled from the artifacts, complete only when `diagnostic` has no errors.
    pub document: DesignDocument,
    /// Every problem found, each at the artifact line that caused it.
    pub diagnostic: Vec<DeclarationDiagnostic>,
}

/// Validate explicit invocations as authored, without running a discovery step.
pub(super) fn parse(
    title: &str,
    design: &DeclarationDesign,
    config: &forge_checks::CheckConfig,
    explicit: Option<&[forge_checks::explicit::Definition]>,
) -> Result<ParsedArtifacts> {
    let text = |artifact| authored_text(artifact, title, design);
    let mut diagnostic = Vec::new();
    let overview = text(PlanArtifact::Overview)?;
    if overview.trim().is_empty() {
        ArtifactReport {
            path: PlanArtifact::Overview.path(),
            diagnostic: &mut diagnostic,
        }
        .content(
            1,
            "",
            "the overview must contain non-whitespace text".into(),
        );
    }
    let mut document = if design
        .artifact_text
        .contains_key(PlanArtifact::Overview.path())
    {
        DesignDocument {
            manual_checks: manual_checks(&overview),
            overview_markdown: Some(overview),
            ..DesignDocument::default()
        }
    } else {
        design.document.clone()
    };
    document.flows = parse_flows(
        &text(PlanArtifact::Flows)?,
        &mut ArtifactReport {
            path: PlanArtifact::Flows.path(),
            diagnostic: &mut diagnostic,
        },
    );
    document.tests = test_cases::parse(
        &text(PlanArtifact::Tests)?,
        Some(config),
        &mut ArtifactReport {
            path: PlanArtifact::Tests.path(),
            diagnostic: &mut diagnostic,
        },
    );
    let checks_text = text(PlanArtifact::Checks)?;
    let mut checks_report = ArtifactReport {
        path: PlanArtifact::Checks.path(),
        diagnostic: &mut diagnostic,
    };
    checks::read(&checks_text, config, explicit, &mut document, &mut checks_report);
    let mut walkthrough_report = ArtifactReport {
        path: PlanArtifact::Walkthrough.path(),
        diagnostic: &mut diagnostic,
    };
    document.walkthrough = walkthrough::validate(
        design,
        walkthrough::parse(&text(PlanArtifact::Walkthrough)?, &mut walkthrough_report),
        &mut walkthrough_report,
    )?;
    document.disabled_checks = design
        .document
        .disabled_checks
        .iter()
        .filter(|id| explicit.is_none() && !document.checks.contains(id))
        .cloned()
        .collect();
    if explicit.is_none() {
        document.test_scopes = design.document.test_scopes.clone();
    } else {
        document.test_scopes.clear();
    }
    for id in document.test_scopes.keys() {
        if !config.definitions.iter().any(|check| {
            &check.id == id
                && check.category == forge_checks::CheckCategory::Test
                && matches!(check.runner, forge_checks::CheckRunner::Adapter(_))
        }) {
            diagnostic.push(artifact_diagnostic(
                PlanArtifact::Checks.path(),
                1,
                DeclarationDiagnosticKind::PlanCheck,
                id,
                format!("test scope requires an existing test adapter check: {id}"),
            ));
        }
    }
    Ok(ParsedArtifacts {
        document,
        diagnostic,
    })
}

/// Present the authored artifacts to a provider prompt as the text the agent edits.
///
/// Implementation prompts omit `## Manual checks` and `plan:checks.md`, which belong to Verify
/// and to Harness's Check phase.
pub fn model_artifacts(
    title: &str,
    design: &DeclarationDesign,
    include_verification: bool,
) -> Result<BTreeMap<&'static str, String>> {
    let mut artifacts = BTreeMap::new();
    for artifact in PlanArtifact::AUTHORED {
        if artifact == PlanArtifact::Checks && !include_verification {
            continue;
        }
        let text = authored_text(artifact, title, design)?;
        let text = if artifact == PlanArtifact::Overview && !include_verification {
            without_manual_checks(text)
        } else {
            text
        };
        artifacts.insert(artifact.path(), text);
    }
    Ok(artifacts)
}

/// Get the first authored top-level `# Title` heading.
pub fn overview_title(text: &str) -> Option<&str> {
    overview_headings(text)
        .filter(|(level, _)| *level == HeadingLevel::H1)
        .filter_map(|(_, range)| text[range].lines().next()?.strip_prefix("# "))
        .map(str::trim)
        .find(|heading| !heading.is_empty())
}

/// Names the overview section that lists the manual checks Verify performs.
const MANUAL_CHECKS: &str = "Manual checks";

/// Recreate the overview artifact of a revision that predates stored overview Markdown.
fn legacy_overview_text(title: &str, document: &DesignDocument) -> String {
    let mut text = format!("# {title}\n");
    for (heading, body) in [
        ("Objective", document.objective.clone()),
        ("Usage", document.usage.clone().unwrap_or_default()),
        ("Requirements", list_text(&document.requirements)),
        ("Background", document.background.clone()),
        (
            "Decisions",
            list_text(
                &document
                    .decisions
                    .iter()
                    .map(|decision| format!("**{}** {}", decision.decision, decision.rationale))
                    .collect::<Vec<_>>(),
            ),
        ),
        ("Design", document.design.clone()),
        (MANUAL_CHECKS, list_text(&document.manual_checks)),
    ] {
        let body = body.trim_matches('\n');
        if matches!(heading, "Requirements" | "Decisions") && body.trim().is_empty() {
            continue;
        }
        text.push_str(&format!("\n## {heading}\n"));
        if !body.trim().is_empty() {
            text.push_str(body);
            text.push('\n');
        }
    }
    text
}

/// Render list items as `- item`, indenting continuation lines by two spaces.
fn list_text(items: &[String]) -> String {
    items
        .iter()
        .map(|item| format!("- {}", item.replace('\n', "\n  ")))
        .collect::<Vec<_>>()
        .join("\n")
}

/// Locate top-level headings with the Markdown parser so code and quotes stay narrative.
fn overview_headings(text: &str) -> impl Iterator<Item = (HeadingLevel, Range<usize>)> + '_ {
    let mut depth = 0usize;
    Parser::new(text)
        .into_offset_iter()
        .filter_map(move |(event, range)| match event {
            Event::Start(tag) => {
                let top_level = depth == 0;
                depth += 1;
                match tag {
                    Tag::Heading { level, .. } if top_level => Some((level, range)),
                    _ => None,
                }
            }
            Event::End(_) => {
                depth -= 1;
                None
            }
            _ => None,
        })
}

/// Locate each Manual checks heading and its body up to the next peer or parent heading.
fn manual_check_sections(text: &str) -> Vec<Range<usize>> {
    let mut sections = Vec::new();
    let mut start = None;
    for (level, heading) in overview_headings(text) {
        if !matches!(level, HeadingLevel::H1 | HeadingLevel::H2) {
            continue;
        }
        if let Some(previous) = start.take() {
            sections.push(previous..heading.start);
        }
        if level == HeadingLevel::H2
            && text[heading.clone()]
                .lines()
                .next()
                .and_then(|line| line.trim_start().strip_prefix("## "))
                .is_some_and(|name| name.trim().eq_ignore_ascii_case(MANUAL_CHECKS))
        {
            start = Some(heading.start);
        }
    }
    if let Some(start) = start {
        sections.push(start..text.len());
    }
    sections
}

/// Extract top-level dash-list items as Verify actions, preserving indented continuations.
pub fn manual_checks(text: &str) -> Vec<String> {
    let mut checks = Vec::new();
    for section in manual_check_sections(text) {
        let mut depth = 0usize;
        let section = &text[section];
        for (event, range) in Parser::new(section).into_offset_iter() {
            match event {
                Event::Start(tag) => {
                    if depth == 1
                        && matches!(tag, Tag::Item)
                        && let Some(item) = section[range].strip_prefix("- ")
                    {
                        let mut lines = item.lines();
                        let mut action = lines.next().unwrap_or_default().to_owned();
                        for line in lines.filter_map(|line| line.strip_prefix("  ")) {
                            action.push('\n');
                            action.push_str(line);
                        }
                        if !action.trim().is_empty() {
                            checks.push(action);
                        }
                    }
                    depth += 1;
                }
                Event::End(_) => depth -= 1,
                _ => {}
            }
        }
    }
    checks
}

/// Remove Verify instructions while preserving every other byte of the overview.
fn without_manual_checks(mut text: String) -> String {
    for section in manual_check_sections(&text).into_iter().rev() {
        text.replace_range(section, "");
    }
    text
}

/// Join section lines verbatim after removing blank lines at either edge.
fn prose(lines: &[(usize, &str)]) -> String {
    let start = lines
        .iter()
        .position(|(_, line)| !line.trim().is_empty())
        .unwrap_or(lines.len());
    let end = lines
        .iter()
        .rposition(|(_, line)| !line.trim().is_empty())
        .map_or(start, |index| index + 1);
    lines[start..end]
        .iter()
        .map(|(_, line)| *line)
        .collect::<Vec<_>>()
        .join("\n")
}

/// Check every `## Title` flow block and return the flow Markdown unchanged.
fn parse_flows(text: &str, report: &mut ArtifactReport<'_>) -> String {
    let mut blocks: Vec<ArtifactFlowBlock<'_>> = Vec::new();
    let mut fenced = false;
    for (index, line) in text.lines().enumerate() {
        let number = index + 1;
        if !fenced && let Some(title) = line.strip_prefix("## ") {
            blocks.push((number, title.trim(), Vec::new()));
            continue;
        }
        if line.starts_with("```") {
            fenced = !fenced;
        }
        if let Some((_, _, lines)) = blocks.last_mut() {
            lines.push((number, line));
        } else if !line.trim().is_empty() {
            report.syntax(
                number,
                line.trim(),
                "each flow starts with a `## Title` heading".into(),
            );
        }
    }
    let mut titles = HashSet::new();
    for (number, title, lines) in blocks {
        check_flow(number, title, &lines, report);
        if !title.is_empty()
            && !titles.insert(title.split_whitespace().collect::<Vec<_>>().join(" "))
        {
            report.content(
                number,
                &format!("## {title}"),
                "another flow has the same title".into(),
            );
        }
    }
    text.to_owned()
}

/// Check one flow block: a description, then exactly one ```` ```mermaid ```` block whose first
/// line names an allowed diagram type.
fn check_flow(
    heading: usize,
    title: &str,
    lines: &[(usize, &str)],
    report: &mut ArtifactReport<'_>,
) {
    let reference = format!("## {title}");
    if title.is_empty() {
        report.content(heading, "##", "a flow heading needs a title".into());
    }
    let mut remaining = lines.iter().peekable();
    let description =
        std::iter::from_fn(|| remaining.next_if(|(_, line)| !line.starts_with("```")))
            .copied()
            .collect::<Vec<_>>();
    if prose(&description).trim().is_empty() {
        report.content(
            heading,
            &reference,
            "the flow needs a short description before its mermaid block".into(),
        );
    }
    let Some((fence, opening)) = remaining.next() else {
        report.content(
            heading,
            &reference,
            "the flow needs a ```mermaid block after its description".into(),
        );
        return;
    };
    if opening.trim_end() != "```mermaid" {
        report.syntax(
            *fence,
            opening.trim(),
            "flow diagrams are fenced as ```mermaid".into(),
        );
    }
    let mut first_line = None;
    let mut closed = false;
    for (number, line) in remaining.by_ref() {
        if line.trim_end() == "```" {
            closed = true;
            break;
        }
        first_line.get_or_insert((*number, *line));
    }
    if !closed {
        report.syntax(
            *fence,
            opening.trim(),
            "the mermaid block needs a closing ``` line".into(),
        );
    }
    for (number, line) in remaining.filter(|(_, line)| !line.trim().is_empty()) {
        report.syntax(
            *number,
            line.trim(),
            "a flow holds one description and one mermaid block; start another flow with `## Title`"
                .into(),
        );
    }
    let (number, line) = first_line.unwrap_or((*fence, ""));
    if !crate::design_flows::diagram_allowed(line) {
        report.content(
            number,
            line.trim(),
            format!(
                "the first line of a flow's mermaid block must start with {}",
                crate::design_flows::allowed_keywords()
            ),
        );
    }
}
