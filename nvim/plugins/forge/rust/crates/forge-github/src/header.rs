//! Shared issue and pull request header values.
//! Capture title, body and metadata in one queued write. Requested reviewers
//! use their own mutation group. A fresh observation can confirm a lost reply
//! or identify the remaining edits without dropping other users' changes.

use crate::error::{Result, bail, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

/// Select a field in the shared metadata write group.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum Field {
    Title,
    Body,
    Labels,
    Assignees,
    Milestone,
    Base,
    Status,
}

impl Field {
    fn parse(region: &str) -> Result<Self> {
        Ok(match region {
            "title" => Self::Title,
            "body" => Self::Body,
            "labels" => Self::Labels,
            "assignees" => Self::Assignees,
            "milestone" => Self::Milestone,
            "base" => Self::Base,
            "status" => Self::Status,
            _ => bail!("unknown GitHub field {region}"),
        })
    }

    fn validate(self, text: &str, pull: bool) -> Result<()> {
        ensure!(
            !text.contains('\0') && (self == Self::Body || !text.contains(['\n', '\r'])),
            "invalid {self:?} text"
        );
        match self {
            Self::Title => ensure!(!text.trim().is_empty(), "Title cannot be blank"),
            Self::Body | Self::Milestone => {}
            Self::Labels => {
                parse_labels(text)?;
            }
            Self::Assignees => {
                parse_assignees(text)?;
            }
            Self::Base => ensure!(
                pull && !text.trim().is_empty() && !text.chars().any(char::is_control),
                "Base must name an existing PR target branch"
            ),
            Self::Status => ensure!(
                text.eq_ignore_ascii_case("open")
                    || text.eq_ignore_ascii_case("closed")
                    || pull && text.eq_ignore_ascii_case("draft"),
                "invalid Status: {text}"
            ),
        }
        Ok(())
    }
}

/// Observe header fields as display text for an existing document.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct HeaderValues {
    /// Single-line authored title.
    pub title: String,
    /// Exact Markdown source.
    pub body: String,
    /// Lifecycle displayed in the current document.
    pub status: String,
    /// Comma-separated label names with quoted delimiters.
    pub labels: String,
    /// Comma-separated GitHub logins.
    pub assignees: String,
    /// Selected milestone title, empty when unassigned.
    pub milestone: String,
    /// Target branch, empty for issues.
    pub base: String,
}

impl HeaderValues {
    fn value(&self, field: Field) -> &str {
        match field {
            Field::Title => &self.title,
            Field::Body => &self.body,
            Field::Milestone => &self.milestone,
            Field::Status => &self.status,
            Field::Base => &self.base,
            Field::Assignees => &self.assignees,
            Field::Labels => &self.labels,
        }
    }
}

/// Capture changes to editable fields for one numbered resource.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct HeaderEdit {
    pub(crate) node_id: Option<String>,
    pub(crate) changes: Vec<Change>,
}

impl HeaderEdit {
    /// Create a capture for an issue.
    pub fn issue() -> Self {
        Self {
            node_id: None,
            changes: Vec::new(),
        }
    }

    /// Create a capture pinned to a PR node.
    pub fn pull_request(node_id: impl Into<String>) -> Self {
        Self {
            node_id: Some(node_id.into()),
            changes: Vec::new(),
        }
    }

    /// Set one changed field. Accept title, body, status, base, assignees, labels or milestone.
    pub fn set(&mut self, region: &str, baseline: &str, text: &str) -> Result<()> {
        let field = Field::parse(region)?;
        field.validate(text, self.node_id.is_some())?;
        ensure!(
            !self.changes.iter().any(|item| item.field == field),
            "duplicate header field"
        );
        self.changes.push(Change {
            field,
            baseline: baseline.to_owned(),
            text: text.to_owned(),
        });
        Ok(())
    }

    /// Determine whether the capture has no changes.
    pub fn is_empty(&self) -> bool {
        self.changes.is_empty()
    }

    /// Merge captured membership deltas into a fresh observation and reject divergent scalar edits.
    /// An empty result confirms every captured change, including a lost response.
    pub fn pending(&self, remote_fields: &HeaderValues) -> Result<Self> {
        let mut result = Self {
            node_id: self.node_id.clone(),
            changes: Vec::new(),
        };
        for change in &self.changes {
            let current = remote_fields.value(change.field);
            let desired = match change.field {
                Field::Assignees | Field::Labels => {
                    let parse = if change.field == Field::Assignees {
                        parse_assignees
                    } else {
                        parse_labels
                    };
                    let before = parse(&change.baseline)?;
                    let after = parse(&change.text)?;
                    let mut names = parse(current)?;
                    let before_keys = keys(&before);
                    let after_keys = keys(&after);
                    let current_keys = keys(&names);
                    names.retain(|name| {
                        !before_keys.contains(&name.to_lowercase())
                            || after_keys.contains(&name.to_lowercase())
                    });
                    names.extend(after.into_iter().filter(|name| {
                        !before_keys.contains(&name.to_lowercase())
                            && !current_keys.contains(&name.to_lowercase())
                    }));
                    if current_keys == keys(&names) {
                        continue;
                    }
                    if change.field == Field::Assignees {
                        names.join(", ")
                    } else {
                        labels_text(&names)
                    }
                }
                Field::Title | Field::Body | Field::Base | Field::Milestone | Field::Status => {
                    let equal = |a: &str, b: &str| {
                        if change.field == Field::Status {
                            a.eq_ignore_ascii_case(b)
                        } else {
                            a == b
                        }
                    };
                    if equal(current, &change.text) || equal(&change.baseline, &change.text) {
                        continue;
                    }
                    ensure!(
                        equal(current, &change.baseline),
                        "{:?} changed on GitHub. Refresh before saving.",
                        change.field
                    );
                    change.text.clone()
                }
            };
            result.changes.push(Change {
                field: change.field,
                baseline: current.to_owned(),
                text: desired,
            });
        }
        Ok(result)
    }

    /// Validate untrusted wire captures before any remote request.
    pub(crate) fn validate(&self) -> Result<()> {
        ensure!(
            self.node_id
                .as_ref()
                .is_none_or(|id| !id.is_empty() && id.bytes().all(|b| b.is_ascii_graphic())),
            "invalid PR node identity"
        );
        for (index, item) in self.changes.iter().enumerate() {
            ensure!(
                !self.changes[..index]
                    .iter()
                    .any(|previous| previous.field == item.field),
                "duplicate header field"
            );
            item.field.validate(&item.text, self.node_id.is_some())?;
        }
        Ok(())
    }
}

/// Retain the baseline alongside each proposed value for conflict detection.
#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Change {
    pub(crate) field: Field,
    baseline: String,
    pub(crate) text: String,
}

/// Encode label names as comma-separated text.
pub fn labels_text(names: &[String]) -> String {
    names
        .iter()
        .map(|name| {
            if name.contains([',', '"']) || name.trim() != name {
                format!("\"{}\"", name.replace('"', "\"\""))
            } else {
                name.clone()
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Parse a comma-separated list of label names.
pub fn parse_labels(text: &str) -> Result<Vec<String>> {
    ensure!(
        !text.contains(['\0', '\n', '\r']),
        "Labels must occupy one line"
    );
    let mut names = Vec::new();
    let mut seen = BTreeSet::new();
    let mut input = text.trim();
    while !input.is_empty() {
        let name = if let Some(remaining) = input.strip_prefix('"') {
            input = remaining;
            let mut name = String::new();
            loop {
                let Some((part, tail)) = input.split_once('"') else {
                    bail!("unterminated quoted label")
                };
                name.push_str(part);
                if let Some(rest) = tail.strip_prefix('"') {
                    name.push('"');
                    input = rest;
                } else {
                    input = tail.trim_start();
                    break;
                }
            }
            name
        } else {
            let (name, remaining) = input.split_at(input.find(',').unwrap_or(input.len()));
            ensure!(
                !name.contains('"'),
                "quote the whole label and double embedded quotes"
            );
            input = remaining;
            name.trim().to_owned()
        };
        ensure!(!name.is_empty(), "empty label");
        if seen.insert(name.to_lowercase()) {
            names.push(name);
        }
        if input.is_empty() {
            break;
        }
        let Some(rest) = input.strip_prefix(',') else {
            bail!("expected comma after label")
        };
        input = rest.trim_start();
        ensure!(!input.is_empty(), "expected a label after the last comma");
    }
    Ok(names)
}

/// Parse user logins without leading @ signs.
pub fn parse_assignees(text: &str) -> Result<Vec<String>> {
    ensure!(
        !text.contains(['\0', '\n', '\r']),
        "Assignees must occupy one line"
    );
    ensure!(
        text.trim().is_empty() || text.split(',').all(|group| !group.trim().is_empty()),
        "empty assignee"
    );
    let mut seen = BTreeSet::new();
    let mut names = Vec::new();
    for login in text
        .split(|ch: char| ch == ',' || ch.is_whitespace())
        .filter(|login| !login.is_empty())
    {
        let login = login.strip_prefix('@').unwrap_or(login);
        ensure!(
            !login.is_empty()
                && login.bytes().all(|byte| byte.is_ascii_alphanumeric()
                    || matches!(byte, b'-' | b'_' | b'[' | b']')),
            "invalid assignee @{login}"
        );
        if seen.insert(login.to_ascii_lowercase()) {
            names.push(login.to_owned());
        }
    }
    Ok(names)
}

/// Compare header fields using GitHub membership and status semantics.
pub fn equivalent(name: &str, left: &str, right: &str) -> Result<bool> {
    if left == right {
        return Ok(true);
    }
    let parse = match name {
        "status" => return Ok(left.eq_ignore_ascii_case(right)),
        "assignees" => parse_assignees,
        "labels" => parse_labels,
        _ => return Ok(false),
    };
    Ok(keys(&parse(left)?) == keys(&parse(right)?))
}

fn keys(names: &[String]) -> BTreeSet<String> {
    names.iter().map(|name| name.to_lowercase()).collect()
}
