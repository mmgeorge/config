use crate::error::{Result, ensure};
use serde::{Deserialize, Serialize};
use std::path::Path;

use super::request::{Arguments, Operation};

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct SourceLine {
    pub line: u32,
    pub text: String,
    #[serde(default)]
    pub hit: bool,
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Row {
    pub path: String,
    pub line: u32,
    pub column: u32,
    pub text: String,
    pub modified: Option<bool>,
    #[serde(default)]
    pub indent: usize,
    #[serde(default)]
    pub excerpt: Vec<SourceLine>,
    pub excerpt_path: Option<String>,
    pub offset: Option<u32>,
    pub section: Option<String>,
}

/// Classify the selected server's diagnostic or symbol coverage.
#[derive(Clone, Deserialize, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum CoverageState {
    /// The native workspace request completed.
    Complete,
    /// Existing reports do not establish complete workspace coverage.
    Partial,
    /// The selected acquisition failed.
    Failed,
    /// The server cannot supply the requested acquisition.
    Unsupported,
}

impl CoverageState {
    /// Get the coverage label for tool output.
    fn label(&self) -> &'static str {
        match self {
            Self::Complete => "complete",
            Self::Partial => "partial",
            Self::Failed => "failed",
            Self::Unsupported => "unsupported",
        }
    }
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Coverage {
    pub name: String,
    pub root: String,
    pub state: CoverageState,
    pub message: Option<String>,
}

#[derive(Clone, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Reply {
    pub(super) rows: Vec<Row>,
    #[serde(rename = "source")]
    _source: String,
    pub(super) next_offset: Option<u32>,
    pub(super) next_line: Option<u32>,
    pub(super) warnings: Option<Vec<String>>,
    pub(super) hover: Option<String>,
    pub(super) freshness: Option<String>,
    pub(super) message: Option<String>,
    #[serde(default)]
    pub(super) coverage: Vec<Coverage>,
    #[serde(default)]
    pub(super) omitted_visibility: Vec<Row>,
    #[serde(default)]
    pub(super) omitted_visibility_count: usize,
}

impl Reply {
    /// Report one unmodified line from an open editor buffer.
    pub fn buffer_line(path: String, line: u32, column: u32, text: impl Into<String>) -> Self {
        Self {
            rows: vec![Row {
                path,
                line,
                column,
                text: text.into(),
                modified: Some(false),
                indent: 0,
                excerpt: Vec::new(),
                excerpt_path: None,
                offset: None,
                section: None,
            }],
            _source: "buffer".into(),
            next_offset: None,
            next_line: None,
            warnings: None,
            hover: None,
            freshness: None,
            message: None,
            coverage: Vec::new(),
            omitted_visibility: Vec::new(),
            omitted_visibility_count: 0,
        }
    }
}

pub(super) fn render(reply: Reply, arguments: &Arguments, workspace: &Path) -> Result<String> {
    let maximum = (arguments.input.token_budget.unwrap_or(2000) as usize * 4).max(128);
    if arguments.operation == Operation::Paths {
        return render_paths(reply, workspace, maximum);
    }
    let mut output = String::new();
    let mut previous_path = String::new();
    let mut previous_section = String::new();
    let mut previous_signature = None;
    let mut next_offset = reply.next_offset;
    let mut next_line = reply.next_line;
    if arguments.operation != Operation::Diagnostics && !reply.coverage.is_empty() {
        let complete = reply
            .coverage
            .iter()
            .all(|coverage| coverage.state == CoverageState::Complete);
        output.push_str(if complete {
            "coverage: complete\n"
        } else {
            "coverage: partial\n"
        });
        for coverage in &reply.coverage {
            output.push_str(&format!(
                "{} [{}]: {}{}\n",
                coverage.name,
                super::service::display_path(&coverage.root, workspace),
                coverage.state.label(),
                coverage
                    .message
                    .as_ref()
                    .map(|message| format!(" — {message}"))
                    .unwrap_or_default()
            ));
        }
        output.push('\n');
    }
    if let Some(freshness) = &reply.freshness
        && arguments.operation != Operation::Diagnostics
    {
        ensure!(
            matches!(freshness.as_str(), "current" | "stale" | "unknown"),
            "invalid diagnostics freshness"
        );
        output.push_str(&format!("freshness: {freshness}\n\n"));
    }
    let call_width = reply
        .rows
        .iter()
        .map(|row| row.indent * 2 + row.text.chars().count())
        .max()
        .unwrap_or(0);
    let workspace_width = reply
        .rows
        .iter()
        .map(|row| {
            super::service::display_path(&row.path, workspace)
                .chars()
                .count()
        })
        .max()
        .unwrap_or(0);
    for (index, row) in reply.rows.iter().enumerate() {
        ensure!(
            row.line > 0 && row.column > 0 && row.indent <= 8,
            "invalid LSP result position"
        );
        let display = super::service::display_path(&row.path, workspace);
        if arguments.operation == Operation::Status {
            let (status, capabilities) = row.text.split_once('\n').unwrap_or((&row.text, ""));
            output.push_str(&format!(
                "{status}  root={}\n{capabilities}\n",
                if display == workspace.to_string_lossy() {
                    "."
                } else {
                    &display
                }
            ));
            continue;
        }
        let signature = (row.line, row.column, row.text.as_str());
        let mut block = String::new();
        let section = row.section.as_deref().unwrap_or("");
        if arguments.operation == Operation::Calls {
            let name = format!("{}{}", "  ".repeat(row.indent), row.text);
            block.push_str(&format!(
                "{name:call_width$}  {display}:{}:{}{}\n",
                row.line,
                row.column,
                if row.modified == Some(true) {
                    " (unsaved)"
                } else {
                    ""
                }
            ));
        } else if arguments.operation == Operation::WorkspaceList {
            ensure!(
                matches!(row.text.as_str(), "rust" | "typescript" | "lua"),
                "invalid workspace language"
            );
            block.push_str(&format!("{display:workspace_width$}  {}\n", row.text));
        } else {
            if section != previous_section && !section.is_empty() {
                block.push_str(&format!("\n{section}\n"));
            }
            if row.path != previous_path || section != previous_section {
                if !output.is_empty() && !output.ends_with("\n\n") {
                    block.push('\n');
                }
                if arguments.operation != Operation::Diagnostics {
                    if arguments.operation == Operation::Overview {
                        let previous = super::service::display_path(&previous_path, workspace);
                        let previous_parts: Vec<_> = previous.split('/').collect();
                        let parts: Vec<_> = display.split('/').collect();
                        for (part_index, part) in parts.iter().enumerate() {
                            if part_index + 1 == parts.len()
                                || previous_parts.get(part_index) != Some(part)
                            {
                                block.push_str(&format!(
                                    "{}{}{}\n",
                                    "  ".repeat(part_index),
                                    part,
                                    if part_index + 1 < parts.len() {
                                        "/"
                                    } else {
                                        ""
                                    }
                                ));
                            }
                        }
                    } else {
                        block.push_str(&format!(
                            "{display}{}\n",
                            if row.modified == Some(true) {
                                " (unsaved)"
                            } else {
                                ""
                            }
                        ));
                    }
                }
                previous_signature = None;
            }
            if !row.text.is_empty() && previous_signature != Some(signature) {
                block.push_str(&location(
                    row.line,
                    Some(row.column),
                    false,
                    &format!("{}{}", "  ".repeat(row.indent), row.text),
                ));
            }
            if let Some(path) = &row.excerpt_path {
                block.push_str(&format!(
                    "  call sites: {}\n",
                    super::service::display_path(path, workspace)
                ));
            }
            for line in &row.excerpt {
                let column = (arguments.operation == Operation::Context
                    && row.text.is_empty()
                    && line.line == row.line)
                    .then_some(row.column);
                block.push_str(&location(line.line, column, line.hit, &line.text));
            }
        }
        if output.len() + block.len() + 128 > maximum && !output.is_empty() {
            if arguments.operation == Operation::Context {
                if row.section.is_none() {
                    next_line = row.excerpt.first().map(|line| line.line);
                } else {
                    output.push_str("partial: related summaries exceeded token_budget\n");
                }
            } else {
                next_offset = Some(
                    row.offset
                        .unwrap_or(arguments.input.offset.unwrap_or(0) + index as u32),
                );
            }
            break;
        }
        if output.len() + block.len() + 128 > maximum {
            output.push_str("partial: Next result exceeds token_budget.\n");
            if arguments.operation == Operation::Context {
                next_line = row.excerpt.first().map(|line| line.line);
            } else {
                next_offset = Some(
                    row.offset
                        .unwrap_or(arguments.input.offset.unwrap_or(0) + index as u32),
                );
            }
            break;
        }
        output.push_str(&block);
        previous_path.clone_from(&row.path);
        previous_section = section.to_owned();
        previous_signature = Some(signature);
    }
    if let Some(hover) = reply.hover.as_ref().filter(|text| !text.is_empty())
        && output.len() + hover.len() + 128 <= maximum
    {
        output.push_str(&format!("\ntype information\n{hover}\n"));
    }
    if reply.rows.is_empty() {
        let partial = reply
            .warnings
            .as_ref()
            .is_some_and(|warnings| !warnings.is_empty())
            || reply.omitted_visibility_count > 0
            || reply
                .coverage
                .iter()
                .any(|coverage| coverage.state != CoverageState::Complete);
        let message = if arguments.operation == Operation::Diagnostics
            && reply.warnings.as_ref().is_none_or(Vec::is_empty)
        {
            "No diagnostics.\n"
        } else if partial {
            "No results returned.\n"
        } else {
            match arguments.operation {
                Operation::Definition => match arguments.input.kind.as_deref() {
                    Some("type") => "No type definitions found.\n",
                    Some("implementation") => "No implementations found.\n",
                    _ => "No definitions found.\n",
                },
                Operation::References => {
                    if arguments.input.scope.as_deref().unwrap_or("workspace") == "workspace" {
                        "No references found in workspace.\n"
                    } else {
                        "No references found.\n"
                    }
                }
                Operation::Diagnostics => "No reported diagnostics.\n",
                Operation::Status => "No project language servers.\n",
                Operation::Overview | Operation::Symbols => "No matching declarations found.\n",
                _ => "No results.\n",
            }
        };
        output.push_str(message);
    }
    if let Some(message) = &reply.message {
        let message = super::service::single_line(message, 256);
        if output.len() + message.len() < maximum {
            output.push_str(&format!("{message}\n"));
        }
    }
    if let Some(line) = next_line {
        output.push_str(&format!("truncated: next_line={line}\n"));
    }
    if let Some(offset) = next_offset {
        output.push_str(&format!("more: next_offset={offset}\n"));
    }
    append_notes(&mut output, &reply, workspace, maximum);
    Ok(output)
}

fn render_paths(reply: Reply, workspace: &Path, maximum: usize) -> Result<String> {
    let width = reply
        .rows
        .iter()
        .map(|row| row.indent * 2 + row.text.chars().count())
        .max()
        .unwrap_or(0);
    let mut output = String::new();
    let mut index = 0;
    while index < reply.rows.len() {
        let mut block = String::new();
        ensure!(
            reply.rows[index].indent == 0,
            "call path must start at its root"
        );
        for depth in 0..9 {
            let Some(row) = reply.rows.get(index) else {
                break;
            };
            if depth > 0 && row.indent == 0 {
                break;
            }
            ensure!(
                row.line > 0 && row.column > 0 && row.indent == depth,
                "invalid call path position"
            );
            let name = format!("{}{}", "  ".repeat(depth), row.text);
            block.push_str(&format!(
                "{name:width$}  {}:{}:{}{}\n",
                super::service::display_path(&row.path, workspace),
                row.line,
                row.column,
                if row.modified == Some(true) {
                    " (unsaved)"
                } else {
                    ""
                }
            ));
            index += 1;
        }
        if output.len() + block.len() + 128 > maximum {
            output.push_str("partial: Call-path output exceeds token_budget.\n");
            break;
        }
        if !output.is_empty() {
            output.push('\n');
        }
        output.push_str(&block);
    }
    if let Some(message) = &reply.message {
        let message = super::service::single_line(message, 256);
        if output.len() + message.len() < maximum {
            output.push_str(&message);
            output.push('\n');
        }
    }
    append_notes(&mut output, &reply, workspace, maximum);
    Ok(output)
}

fn append_notes(output: &mut String, reply: &Reply, workspace: &Path, maximum: usize) {
    if reply.omitted_visibility_count > 0 {
        let header = format!(
            "partial: visibility unknown for {} omitted declarations\n",
            reply.omitted_visibility_count
        );
        if output.len() + header.len() <= maximum {
            output.push_str(&header);
            let width = reply
                .omitted_visibility
                .iter()
                .map(|row| row.text.chars().count())
                .max()
                .unwrap_or(0);
            let mut shown = 0;
            for row in &reply.omitted_visibility {
                let name = super::service::single_line(&row.text, 256);
                let line = format!(
                    "  {name:width$}  {}:{}:{}\n",
                    super::service::display_path(&row.path, workspace),
                    row.line,
                    row.column
                );
                if output.len() + line.len() + 48 > maximum {
                    break;
                }
                output.push_str(&line);
                shown += 1;
            }
            if shown < reply.omitted_visibility_count {
                let remaining = format!(
                    "  {} additional declarations omitted.\n",
                    reply.omitted_visibility_count - shown
                );
                if output.len() + remaining.len() <= maximum {
                    output.push_str(&remaining);
                }
            }
        }
    }
    let warnings = reply.warnings.as_deref().unwrap_or_default();
    let mut rendered = 0;
    for warning in warnings.iter().take(8) {
        let warning = super::service::single_line(warning, 256);
        if output.len() + warning.len() + 12 <= maximum {
            output.push_str(&format!("partial: {warning}\n"));
            rendered += 1;
        }
    }
    if rendered < warnings.len() {
        let summary = "partial: Additional coverage warnings omitted.\n";
        if output.len() + summary.len() <= maximum {
            output.push_str(summary);
        }
    }
}

fn location(line: u32, column: Option<u32>, hit: bool, text: &str) -> String {
    let column = column
        .map(|column| format!(":{column:<3}"))
        .unwrap_or_else(|| "    ".into());
    format!(
        "{}{line:>5}{column}  {text}\n",
        if hit { "> " } else { "  " }
    )
}
