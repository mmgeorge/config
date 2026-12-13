pub mod rows;
pub mod summary;

use std::collections::BTreeMap;

use crate::error::Result;
use forge_checks::{CheckCategory, CheckState};
use serde::Serialize;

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
        CheckCategory::Format => "Formatting",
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
}

/// Format command and case totals for the selected group.
pub fn check_count_label(
    runs: u64,
    (passed, definitions): (u64, u64),
    (cases_passed, cases): (u64, u64),
    labels: SummaryLabels,
) -> String {
    let qualifier = match labels {
        SummaryLabels::Compact => "passed",
        SummaryLabels::Latest => "checks passed",
    };
    let noun = if runs == 1 { "run" } else { "runs" };
    let mut summary = format!("{runs} {noun} · {passed}/{definitions} {qualifier}");
    if cases > 0 {
        summary.push_str(&format!(" · {cases_passed}/{cases} cases passed"));
    }
    summary
}

/// Preserve diagnostic locations and severity for the editor's quickfix list.
#[derive(Clone, Debug, Serialize)]
pub struct QuickfixItem {
    pub path: String,
    pub line: Option<usize>,
    pub column: Option<usize>,
    pub message: String,
    pub severity: forge_checks::results::Severity,
}

/// Describe an editor action owned by a rendered diagnostic or format row.
pub enum CheckAction {
    /// Navigate to a one-based file location.
    File {
        path: String,
        line: usize,
        column: Option<usize>,
    },
    /// Load all located diagnostics into the editor quickfix list.
    Quickfix {
        title: String,
        items: Vec<QuickfixItem>,
    },
}

/// Place check details into the surrounding transcript without owning its document.
pub trait CheckRows {
    /// Retain the parent document's position until a nested group closes.
    type Group;

    /// Derive the same stable target key used by the parent document.
    fn source_key(source: &[u8]) -> String;

    fn item_key(check: &str, item: &str) -> serde_json::Result<String>;

    /// Attach a case or command to the document's live identity and tool-output registry.
    fn check_leaf(&mut self, leaf: &summary::CheckLeaf<'_>, label: &str) -> Result<()>;

    /// Place one row with its optional editor action.
    fn check_row(&mut self, id: &str, text: &str, action: Option<CheckAction>) -> Result<()>;

    /// Begin a nested group at the requested indentation.
    fn begin_group(&mut self, indent: usize) -> Self::Group;

    /// Attach the completed group to its heading and set its initial fold state.
    fn finish_group(&mut self, group: Self::Group, id: &str, closed: bool);

    /// Render located diagnostics, incomplete targets, and build artifacts with their source actions.
    fn check_diagnostics(
        &mut self,
        command_id: &str,
        title: &str,
        result: &forge_checks::results::DiagnosticResult,
        parent: &str,
    ) -> Result<()> {
        use forge_checks::results::{Severity, TargetStatus};
        let prefix = format!(
            "{parent}:diagnostics:{}",
            Self::source_key(command_id.as_bytes())
        );
        let items: Vec<_> = result
            .diagnostics
            .iter()
            .filter_map(|diagnostic| {
                diagnostic.path.as_ref().map(|path| QuickfixItem {
                    path: path.clone(),
                    line: diagnostic.range.map(|range| {
                        usize::try_from(range.start().line()).expect("source line fits usize")
                    }),
                    column: diagnostic.range.map(|range| {
                        usize::try_from(range.start().column()).expect("source column fits usize")
                    }),
                    message: diagnostic.code.as_ref().map_or_else(
                        || diagnostic.message.clone(),
                        |code| format!("{} [{code}]", diagnostic.message),
                    ),
                    severity: diagnostic.severity,
                })
            })
            .collect();
        if !items.is_empty() {
            self.check_row(
                &format!("{prefix}:quickfix"),
                &format!(
                    "Load diagnostics into quickfix · {} located diagnostics",
                    items.len()
                ),
                Some(CheckAction::Quickfix {
                    title: title.to_owned(),
                    items,
                }),
            )?;
        }
        for (severity, label, collapsed) in [
            (Severity::Error, "Errors", false),
            (Severity::Warning, "Warnings", false),
            (Severity::Info, "Information", true),
            (Severity::Hint, "Hints", true),
        ] {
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
            self.check_row(&id, &format!("{label} · {count}"), None)?;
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
            self.finish_group(section, &id, collapsed);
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
