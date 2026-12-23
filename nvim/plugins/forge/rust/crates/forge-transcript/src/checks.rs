pub mod rows;

use forge_checks::results::Severity;

const SEVERITIES: [(Severity, &str, &str, &str); 4] = [
    (Severity::Error, "", "Errors", "ForgeDiagnosticError"),
    (Severity::Warning, "", "Warnings", "ForgeDiagnosticWarning"),
    (Severity::Info, "", "Information", "ForgeDiagnosticInfo"),
    (Severity::Hint, "󰌵", "Hints", "ForgeDiagnosticHint"),
];

fn diagnostic_count(count: usize) -> String {
    let mut digits = count.to_string();
    for offset in (3..digits.len()).step_by(3).rev() {
        digits.insert(digits.len() - offset, ',');
    }
    digits
}
pub mod summary;

use std::collections::BTreeMap;

use crate::error::Result;
use forge_checks::{CheckCategory, CheckState};

use crate::duration::duration_label;

/// Measurements needed to render a settled Checks heading.
pub struct SettledCheckHeading<'summary> {
    /// Latest visible check state.
    pub state: CheckState,
    /// Explanation saved with the latest state.
    pub diagnostic: Option<&'summary str>,
    /// Total duration across the displayed runs when measured.
    pub duration_ms: Option<u64>,
    /// Number of command runs displayed.
    pub run_count: u64,
    /// Latest passing definition count followed by total definitions.
    pub definitions: (u64, u64),
    /// Latest passing case count followed by total cases.
    pub cases: (u64, u64),
}

impl SettledCheckHeading<'_> {
    /// Format the heading from stored counts with the live Checks labels.
    pub fn label(&self) -> String {
        let mut sections = vec!["Checks".into()];
        sections.extend(self.duration_ms.map(duration_label));
        let state = match self.state {
            CheckState::Failed => Some("failed"),
            CheckState::Blocked if self.definitions.1 == 0 => Some("blocked"),
            CheckState::Pending
            | CheckState::Running
            | CheckState::Passed
            | CheckState::Blocked
            | CheckState::Interrupted
            | CheckState::Skipped
            | CheckState::ConfigurationError
            | CheckState::ExecutionError
            | CheckState::Stale
            | CheckState::Stopped => None,
        };
        if let Some(state) = state.filter(|_| self.definitions.1 == 0 || self.diagnostic.is_some())
        {
            sections.push(self.diagnostic.map_or_else(
                || state.to_owned(),
                |diagnostic| format!("{state} · {diagnostic}"),
            ));
        }
        if self.definitions.1 > 0 {
            sections.push(check_count_label(
                self.run_count,
                self.definitions,
                self.cases,
                SummaryLabels::Latest,
            ));
        } else if state.is_none() {
            sections.push(NO_AUTOMATIC_CHECKS.into());
        }
        sections.join(" · ")
    }
}

/// Get the stable key for a check group.
pub fn category_key(category: CheckCategory) -> &'static str {
    match category {
        CheckCategory::Format => "format",
        CheckCategory::Lint => "lint",
        CheckCategory::TypeCheck => "typecheck",
        CheckCategory::Test => "test",
        CheckCategory::Build => "build",
        CheckCategory::Custom => "custom",
    }
}

/// Get the display label for a check group.
pub fn category_label(category: CheckCategory) -> &'static str {
    match category {
        CheckCategory::Format => "Format",
        CheckCategory::Lint => "Lint",
        CheckCategory::TypeCheck => "Type checking",
        CheckCategory::Test => "Tests",
        CheckCategory::Build => "Builds",
        CheckCategory::Custom => "Custom",
    }
}

/// Reads better than a vacuous `0/0 passed` for a run that executed no command.
pub const NO_AUTOMATIC_CHECKS: &str = "No automatic checks ran";

/// Select wording for the latest result or an inline summary.
pub enum SummaryLabels {
    Compact,
    Latest,
    /// Test category totals count individual cases across runs.
    Tests,
}

/// Format command and case totals for the selected group.
pub fn check_count_label(
    runs: u64,
    (passed, definitions): (u64, u64),
    (cases_passed, cases): (u64, u64),
    labels: SummaryLabels,
) -> String {
    let noun = if runs == 1 { "run" } else { "runs" };
    let mut summary = match labels {
        SummaryLabels::Compact => format!("{runs} {noun} · {passed}/{definitions} passed"),
        SummaryLabels::Latest => format!("{runs} {noun} · {passed}/{definitions} checks passed"),
        SummaryLabels::Tests => format!("{runs} {noun}"),
    };
    if cases > 0 {
        summary.push_str(&format!(" · {cases_passed}/{cases} cases passed"));
    }
    summary
}

/// Describe an editor action owned by a rendered diagnostic or format row.
pub enum CheckAction {
    /// Navigate to a one-based file location.
    File {
        path: String,
        line: usize,
        column: Option<usize>,
    },
}

/// Place check details into the surrounding transcript without owning its document.
pub trait CheckRows {
    /// Retain the parent document's position until a nested group closes.
    type Group;

    /// Derive the same stable target key used by the parent document.
    fn source_key(source: &[u8]) -> String;

    fn item_key(check: &str, item: &str) -> serde_json::Result<String>;

    /// Measure text in the active editor's display cells.
    fn display_cells(&self, text: &str) -> usize {
        forge_buffer::width::WidthProfile::default()
            .cells(text, 0)
            .unwrap_or(text.len())
    }

    /// Attach a case or command to the document's live identity and tool-output registry.
    fn check_leaf(&mut self, leaf: &summary::CheckLeaf<'_>, label: &str) -> Result<()>;

    /// Place one row with its optional editor action.
    fn check_row(&mut self, id: &str, text: &str, action: Option<CheckAction>) -> Result<()>;

    /// Place a heading with highlights for its outcome or diagnostic severity.
    fn check_heading(&mut self, id: &str, heading: crate::heading::HeadingText) -> Result<()>;

    /// Begin a nested group at the requested indentation.
    fn begin_group(&mut self, indent: usize) -> Self::Group;

    /// Attach the completed group to its heading and set its initial fold state.
    fn finish_group(&mut self, group: Self::Group, id: &str, closed: bool);

    /// Render located diagnostics, incomplete targets, and build artifacts with their source actions.
    fn check_diagnostics(
        &mut self,
        command_id: &str,
        result: &forge_checks::results::DiagnosticResult,
        parent: &str,
    ) -> Result<()> {
        use forge_checks::results::TargetStatus;
        let prefix = format!(
            "{parent}:diagnostics:{}",
            Self::source_key(command_id.as_bytes())
        );
        let total = result.diagnostics.len() + result.truncated.values().copied().sum::<usize>();
        let diagnostics_id = format!("{prefix}:all");
        self.check_row(&diagnostics_id, &format!("Diagnostics · {total}"), None)?;
        let diagnostics_group = self.begin_group(2);
        let label_width = SEVERITIES
            .iter()
            .filter(|(severity, _, _, _)| {
                result
                    .diagnostics
                    .iter()
                    .any(|entry| entry.severity == *severity)
                    || result.truncated.get(severity).copied().unwrap_or_default() > 0
            })
            .map(|(_, _, label, _)| self.display_cells(label))
            .max()
            .unwrap_or_default();
        for (severity, icon, label, capture) in SEVERITIES {
            let mut files =
                BTreeMap::<Option<&str>, Vec<(usize, &forge_checks::results::Diagnostic)>>::new();
            for (index, diagnostic) in result
                .diagnostics
                .iter()
                .enumerate()
                .filter(|(_, diagnostic)| diagnostic.severity == severity)
            {
                files
                    .entry(diagnostic.path.as_deref())
                    .or_default()
                    .push((index, diagnostic));
            }
            let omitted = result.truncated.get(&severity).copied().unwrap_or_default();
            if files.is_empty() && omitted == 0 {
                continue;
            }
            let id = format!("{prefix}:{severity:?}");
            let count = files.values().map(Vec::len).sum::<usize>() + omitted;
            let padding = " ".repeat(label_width.saturating_sub(self.display_cells(label)));
            self.check_heading(
                &id,
                crate::heading::HeadingText {
                    text: format!("{icon} {label}{padding} · {}", diagnostic_count(count)),
                    spans: vec![(0..icon.len(), capture, 120)],
                },
            )?;
            let section = self.begin_group(2);
            for (path, diagnostics) in files {
                let file_id = format!(
                    "{id}:file:{}",
                    Self::source_key(path.unwrap_or_default().as_bytes())
                );
                self.check_row(&file_id, path.unwrap_or("No source location"), None)?;
                let file_section = self.begin_group(2);
                for (index, diagnostic) in diagnostics {
                    let location = diagnostic
                        .range
                        .map(|range| {
                            format!("{}:{}: ", range.start().line(), range.start().column())
                        })
                        .unwrap_or_default();
                    let code = diagnostic
                        .code
                        .as_ref()
                        .map(|code| format!(" [{code}]"))
                        .unwrap_or_default();
                    let action = path.map(|path| CheckAction::File {
                        path: path.to_owned(),
                        line: diagnostic.range.map_or(1, |range| {
                            usize::try_from(range.start().line()).expect("source line fits usize")
                        }),
                        column: diagnostic.range.map(|range| {
                            usize::try_from(range.start().column())
                                .expect("source column fits usize")
                        }),
                    });
                    self.check_row(
                        &format!("{prefix}:message:{index}"),
                        &format!("{location}{}{code}", diagnostic.message),
                        action,
                    )?;
                }
                self.finish_group(file_section, &file_id, false);
            }
            if omitted > 0 {
                self.check_row(
                    &format!("{id}:omitted"),
                    &format!("{omitted} additional diagnostics omitted"),
                    None,
                )?;
            }
            self.finish_group(section, &id, true);
        }
        for (index, target) in result.targets.iter().enumerate().filter(|(_, target)| {
            target
                .status
                .is_none_or(|status| status == TargetStatus::Failed)
        }) {
            let status = if target.status.is_none() {
                "Not run"
            } else {
                "Failed"
            };
            self.check_row(
                &format!("{prefix}:target:{index}"),
                &format!("{} · {status}", target.id.as_str()),
                None,
            )?;
        }
        if !result.artifacts.is_empty() {
            let id = format!("{prefix}:artifacts");
            self.check_row(
                &id,
                &format!("Artifacts · {}", result.artifacts.len()),
                None,
            )?;
            let section = self.begin_group(2);
            for (index, (path, kind)) in result.artifacts.iter().enumerate() {
                let label = kind
                    .as_ref()
                    .map_or_else(|| path.clone(), |kind| format!("{path} · {kind}"));
                self.check_row(
                    &format!("{id}:{index}"),
                    &label,
                    Some(CheckAction::File {
                        path: path.clone(),
                        line: 1,
                        column: None,
                    }),
                )?;
            }
            self.finish_group(section, &id, true);
        }
        if result.truncated_bytes > 0 {
            self.check_row(
                &format!("{prefix}:truncated"),
                &format!(
                    "{} bytes of diagnostic text omitted",
                    result.truncated_bytes
                ),
                None,
            )?;
        }
        self.finish_group(diagnostics_group, &diagnostics_id, false);
        Ok(())
    }

    /// Render formatter outcomes without treating an unknown processed set as checked files.
    fn check_format(
        &mut self,
        command_id: &str,
        result: &forge_checks::results::FormatResult,
        parent: &str,
    ) -> Result<()> {
        use forge_checks::results::FormatStatus;
        let prefix = format!(
            "{parent}:format:{}",
            Self::source_key(command_id.as_bytes())
        );
        for file in &result.files {
            let status = match file.status {
                None => "Not run",
                Some(FormatStatus::Formatted) => "Formatted",
                Some(FormatStatus::Unformatted) => "Unformatted",
                Some(FormatStatus::Changed) => "Changed",
                Some(FormatStatus::Failed) => "Failed",
            };
            let id = format!("{prefix}:{}", Self::source_key(file.path.as_bytes()));
            self.check_row(
                &id,
                &format!("{} · {status}", file.path),
                Some(CheckAction::File {
                    path: file.path.clone(),
                    line: 1,
                    column: None,
                }),
            )?;
            if file.message.is_some() || file.diff.is_some() {
                let section = self.begin_group(2);
                if let Some(message) = &file.message {
                    self.check_row(&format!("{id}:message"), message, None)?;
                }
                if let Some(diff) = &file.diff {
                    self.check_row(&format!("{id}:diff"), diff, None)?;
                }
                self.finish_group(section, &id, true);
            }
        }
        if let Some(reason) = &result.widened {
            self.check_row(&format!("{prefix}:widened"), reason, None)?;
        }
        if result.truncated_bytes > 0 {
            self.check_row(
                &format!("{prefix}:truncated"),
                &format!("{} bytes of format detail omitted", result.truncated_bytes),
                None,
            )?;
        }
        Ok(())
    }
}
