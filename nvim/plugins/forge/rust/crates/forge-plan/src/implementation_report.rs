use crate::error::{Context, Result};
use forge_syntax::syntax::{DeclarationContract, DeclarationOverview};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

/// Separate report review identities from plan records and their annotations.
pub const REVIEW_PREFIX: &str = "execution-report-";

use super::DeclarationDesign;

/// Compact, durable identity for report content stored outside session snapshots.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct ImplementationReportRef {
    pub object_id: String,
    pub files: usize,
    pub helpers: usize,
    pub incomplete: bool,
}

impl ImplementationReportRef {
    /// Get the transcript heading even when report details are unavailable.
    pub fn summary(&self) -> &'static str {
        if self.incomplete {
            "Execution report (incomplete)"
        } else {
            "Execution report"
        }
    }
}

/// Source-derived details for one execution, independent of the model's final answer.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ImplementationReport {
    pub original_revision: u32,
    pub accepted_revision: u32,
    pub revisions: Vec<super::ExecutionRevision>,
    pub file: Vec<ImplementationFile>,
    pub unavailable: Vec<String>,
    /// Retain the final draft and comparison independently of the workspace.
    pub review: ExecutionReview,
}

/// Freeze the report with the verified declaration pairs and check outcomes.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ExecutionReview {
    pub markdown: String,
    pub checks: Vec<String>,
    pub deviations: Vec<Deviation>,
}

/// Preserve the declaration pair for a changed file.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Deviation {
    pub path: String,
    pub accepted: Option<String>,
    pub implemented: Option<String>,
}

impl Deviation {
    /// Omit unchanged declarations and their attached documentation before diffing the file.
    fn review_sides(&self) -> Result<(Option<String>, Option<String>)> {
        if let (Some(before), Some(after)) = (&self.accepted, &self.implemented)
            && forge_syntax::syntax::ConfigurationFormat::for_path(&self.path).is_none()
        {
            let parse = |text| super::analysis::contract(&self.path, text);
            let old = parse(before)?;
            let new = parse(after)?;
            let left = self.changed_source(before, &old, &new);
            let right = self.changed_source(after, &new, &old);
            if left != right && parse(&left).is_ok() && parse(&right).is_ok() {
                return Ok((Some(left), Some(right)));
            }
        }
        Ok((self.accepted.clone(), self.implemented.clone()))
    }

    /// Keep enclosing declarations whenever a nested signature differs on either side.
    fn changed_source(
        &self,
        text: &str,
        source: &DeclarationContract,
        other: &DeclarationContract,
    ) -> String {
        let Some(symbols) = DeclarationOverview::review_symbols(&self.path, text) else {
            return text.to_owned();
        };
        let mut different = BTreeSet::new();
        for name in source.declaration.keys().chain(other.declaration.keys()) {
            let same = source
                .declaration
                .get(name)
                .zip(other.declaration.get(name))
                .is_some_and(|(left, right)| {
                    left.iter()
                        .map(|item| &item.signature)
                        .eq(right.iter().map(|item| &item.signature))
                });
            if !same {
                let mut identity = name.as_str();
                different.insert(identity);
                while let Some((parent, _)) = identity.rsplit_once("::") {
                    different.insert(parent);
                    identity = parent;
                }
            }
        }
        let mut unchanged = BTreeSet::new();
        let mut changed = BTreeSet::new();
        for (name, items) in &source.declaration {
            let rows = if different.contains(name.as_str()) {
                &mut changed
            } else {
                &mut unchanged
            };
            rows.extend(
                items
                    .iter()
                    .filter_map(|item| item.position.map(|(row, _)| row as usize)),
            );
        }
        let mut omitted = BTreeSet::new();
        for symbol in symbols {
            if unchanged.contains(&symbol.signature)
                && changed.range(symbol.start..=symbol.end).next().is_none()
            {
                omitted.extend(symbol.start..=symbol.end);
            }
        }
        text.split_inclusive('\n')
            .enumerate()
            .filter_map(|(index, line)| (!omitted.contains(&(index + 1))).then_some(line))
            .collect()
    }
}

impl ExecutionReview {
    /// Compose the editable narrative with verification recorded by Harness.
    pub(crate) fn narrative(&self) -> String {
        let markdown = super::design_artifact::lf_line_endings(self.markdown.trim());
        format!(
            "{markdown}\n\n## Automated verification\n\n{}\n",
            self.verification()
        )
    }

    /// Describe the checks recorded for the implementation.
    pub fn verification(&self) -> String {
        if self.checks.is_empty() {
            return "No automated checks recorded for this task.".to_owned();
        }
        self.checks.join("\n")
    }
}

/// Declaration differences owned by one changed or planned file.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ImplementationFile {
    pub path: String,
    pub internal: Vec<String>,
    pub contract: Vec<String>,
}

/// Preserve both sides of each file for review.
pub struct FileDifference {
    pub file: ImplementationFile,
    pub accepted: Option<String>,
    pub implemented: Option<String>,
}

impl ImplementationReport {
    /// Freeze the accepted contract and its comparison for independent report review.
    pub fn new(
        execution: &super::PlanExecutionRecord,
        markdown: String,
        differences: Vec<FileDifference>,
        workspace_wide: bool,
    ) -> Self {
        let (file, deviations) = report_files(differences);
        let mut unavailable = Vec::new();
        if !workspace_wide {
            unavailable.push(
                "Workspace-wide comparison unavailable without an execution baseline.".into(),
            );
        }
        Self {
            original_revision: execution.original_revision,
            accepted_revision: execution.revision,
            revisions: execution.revision_history.clone(),
            file,
            unavailable,
            review: ExecutionReview {
                markdown,
                deviations,
                ..ExecutionReview::default()
            },
        }
    }


    /// Adapt frozen declaration pairs to PlanReview's usual two source sides.
    pub fn review_document(&self, id: &str) -> Result<super::PlanDocument> {
        let mut proposed = BTreeMap::new();
        let mut baseline = BTreeMap::new();
        let mut overview = format!(
            "# Execution report\n\nAccepted revision {}\n\n",
            self.accepted_revision
        );
        overview.push_str(&self.review.narrative());
        for change in &self.review.deviations {
            let (before, after) = change.review_sides()?;
            if let Some(before) = before {
                baseline.insert(
                    change.path.clone(),
                    super::DeclarationFile {
                        source_digest: super::digest(before.as_bytes()),
                        text: before,
                    },
                );
            }
            if let Some(after) = after {
                proposed.insert(change.path.clone(), after);
            }
        }
        for reason in &self.unavailable {
            overview.push_str(&format!("\nComparison unavailable — {reason}\n"));
        }
        let mut design = DeclarationDesign::scratch(proposed)?;
        design.baseline = baseline;
        let fingerprint = design.source_fingerprint()?;
        design
            .parsed
            .as_mut()
            .context("missing report declarations")?
            .source_fingerprint = fingerprint;
        design.document.overview = overview;
        design.summarize_files()?;
        Ok(super::PlanDocument {
            schema_version: super::PLAN_SCHEMA_VERSION,
            version: self.accepted_revision.into(),
            plan_id: id.to_owned(),
            title: "Execution report".into(),
            prompt: String::new(),
            design,
        })
    }
}


fn report_files(differences: Vec<FileDifference>) -> (Vec<ImplementationFile>, Vec<Deviation>) {
    differences
        .into_iter()
        .map(|difference| {
            let deviation = Deviation {
                path: difference.file.path.clone(),
                accepted: difference.accepted,
                implemented: difference.implemented,
            };
            (difference.file, deviation)
        })
        .unzip()
}
