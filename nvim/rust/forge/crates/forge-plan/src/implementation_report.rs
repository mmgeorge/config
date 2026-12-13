use crate::error::{Context, Result, ensure};
use forge_syntax::syntax::{DeclarationContract, DeclarationOverview};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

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
    pub fn summary(&self) -> String {
        format!(
            "Execution report{} · Plan deviations · {} files · {} internal additions",
            if self.incomplete { " (incomplete)" } else { "" },
            self.files,
            self.helpers
        )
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub review: Option<ExecutionReview>,
}

/// Collect a reason once for one or more current differences.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Explanation {
    pub ids: Vec<String>,
    pub reason: String,
}

/// Freeze the report with the verified declaration pairs and check outcomes.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ExecutionReview {
    pub markdown: String,
    pub checks: Vec<String>,
    pub deviations: Vec<Deviation>,
    pub explanations: Vec<Explanation>,
}

/// Bind a file's reason to its exact accepted and implemented declarations.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Deviation {
    pub id: String,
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
    /// Require exact, nonoverlapping coverage of the current comparison.
    pub fn validate(&self) -> Result<()> {
        ensure!(
            !self.markdown.trim().is_empty(),
            "implementation.md is empty"
        );
        let mut remaining = self
            .deviations
            .iter()
            .map(|item| &item.id)
            .collect::<BTreeSet<_>>();
        ensure!(
            remaining.len() == self.deviations.len(),
            "duplicate deviation identity"
        );
        for group in &self.explanations {
            ensure!(
                !group.ids.is_empty() && !group.reason.trim().is_empty(),
                "Each explanation needs IDs and a nonblank reason"
            );
            for id in &group.ids {
                ensure!(
                    remaining.remove(id),
                    "Stale, unknown or repeated deviation ID {id}"
                );
            }
        }
        ensure!(remaining.is_empty(), "Unexplained plan deviations");
        Ok(())
    }

    /// Compose the editable narrative with verification recorded by Harness.
    pub fn narrative(&self) -> String {
        let checks = if self.checks.is_empty() {
            "No automated checks recorded for this task.".to_owned()
        } else {
            self.checks.join("\n")
        };
        let markdown = super::design_artifact::lf_line_endings(self.markdown.trim());
        format!("{markdown}\n\n## Automated verification\n\n{checks}\n")
    }
}

/// Declaration differences owned by one changed or planned file.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ImplementationFile {
    pub path: String,
    pub internal: Vec<String>,
    pub contract: Vec<String>,
}

impl ImplementationReport {
    /// Adapt frozen declaration pairs to PlanReview's usual two source sides.
    pub fn review_document(&self, id: &str) -> Result<super::PlanDocument> {
        let mut proposed = BTreeMap::new();
        let mut baseline = BTreeMap::new();
        let mut walkthrough = Vec::new();
        let mut overview = format!(
            "# Execution report\n\nAccepted revision {}\n\n",
            self.accepted_revision
        );
        if let Some(review) = &self.review {
            review.validate()?;
            overview.push_str(&review.narrative());
            let reasons = review
                .explanations
                .iter()
                .flat_map(|group| group.ids.iter().map(|id| (id, &group.reason)))
                .collect::<BTreeMap<_, _>>();
            for change in &review.deviations {
                let (before, after) = change.review_sides()?;
                if let Some(before) = before {
                    baseline.insert(
                        change.path.clone(),
                        super::DeclarationFile {
                            text: before.clone(),
                            source_digest: super::digest(before.as_bytes()),
                            editable_text: before,
                        },
                    );
                }
                if let Some(after) = after {
                    proposed.insert(change.path.clone(), after);
                }
                walkthrough.push(super::DesignWalkthroughComment {
                    path: change.path.clone(),
                    symbol: change.path.clone(),
                    title: Some("Plan deviation".into()),
                    comment: super::design_artifact::lf_line_endings(reasons[&change.id]),
                });
            }
        } else {
            overview.push_str("This saved report contains only the recorded findings.\n");
            for file in &self.file {
                overview.push_str(&format!("\n### {}\n\n", file.path));
                for detail in file.contract.iter().chain(&file.internal) {
                    overview.push_str(&format!("- {detail}\n"));
                }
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
        design.document.overview_markdown = Some(overview.clone());
        design.document.walkthrough = walkthrough;
        design.summarize_files()?;
        Ok(super::PlanDocument {
            schema_version: super::PLAN_SCHEMA_VERSION,
            version: self.accepted_revision.into(),
            plan_id: id.to_owned(),
            title: "Execution report".into(),
            prompt: String::new(),
            overview,
            design: Some(design),
            usage: None,
            entity_changes: Vec::new(),
            dependencies: Vec::new(),
            flows: Vec::new(),
            stages: Vec::new(),
            assumptions: Vec::new(),
        })
    }
}
