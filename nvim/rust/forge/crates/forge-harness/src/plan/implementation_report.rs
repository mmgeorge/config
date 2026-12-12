use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

use anyhow::{Context, Result, ensure};
use forge_diff::syntax::{DeclarationContract, DeclarationOverview};
use serde::{Deserialize, Serialize};

use super::{DeclarationDesign, PlanExecutionRecord};
use crate::checkpoint::CheckpointRecord;
use crate::storage::objects::ObjectStore;

/// Separate report review identities from UUID plan records and their annotations.
const REVIEW_PREFIX: &str = "execution-report-";

/// Open the same PlanReview action from live and saved timeline rows.
pub(crate) fn review_action(exchange_id: &str) -> crate::buffer::projection::TranscriptAction {
    crate::buffer::projection::TranscriptAction::Plan {
        plan_id: format!("{REVIEW_PREFIX}{exchange_id}"),
        revision: None,
    }
}

/// Identify a report by the exchange that committed it.
pub(crate) fn report_exchange(id: &str) -> Option<&str> {
    id.strip_prefix(REVIEW_PREFIX)
}

/// Compact, durable identity for report content stored outside session snapshots.
#[derive(Clone, Debug, Deserialize, Serialize)]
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
    pub revisions: Vec<super::execution::ExecutionRevision>,
    pub file: Vec<ImplementationFile>,
    pub unavailable: Vec<String>,
    /// Retain the final draft and comparison independently of the workspace.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub review: Option<ExecutionReview>,
}

/// Collect a reason once for one or more current differences.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Explanation {
    ids: Vec<String>,
    reason: String,
}

/// Freeze the report with the verified declaration pairs and check outcomes.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct ExecutionReview {
    pub markdown: String,
    pub checks: Vec<String>,
    pub deviations: Vec<Deviation>,
    pub(crate) explanations: Vec<Explanation>,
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
            && forge_diff::syntax::ConfigurationFormat::for_path(&self.path).is_none()
        {
            let parse = |text| DeclarationContract::parse(&self.path, text)
                .map_err(|error| anyhow::anyhow!("{error:?}"));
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
            let same = source.declaration.get(name).zip(other.declaration.get(name))
                .is_some_and(|(left, right)| {
                    left.iter().map(|item| &item.signature)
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
            let rows = if different.contains(name.as_str()) { &mut changed } else { &mut unchanged };
            rows.extend(items.iter().filter_map(|item| item.position.map(|(row, _)| row as usize)));
        }
        let mut omitted = BTreeSet::new();
        for symbol in symbols {
            if unchanged.contains(&symbol.signature)
                && changed.range(symbol.start..=symbol.end).next().is_none()
            {
                omitted.extend(symbol.start..=symbol.end);
            }
        }
        text.split_inclusive('\n').enumerate()
            .filter_map(|(index, line)| (!omitted.contains(&(index + 1))).then_some(line))
            .collect()
    }
}

impl ExecutionReview {
    /// Require exact, nonoverlapping coverage of the current comparison.
    pub(crate) fn validate(&self) -> Result<()> {
        ensure!(!self.markdown.trim().is_empty(), "implementation.md is empty");
        let mut remaining = self.deviations.iter().map(|item| &item.id).collect::<BTreeSet<_>>();
        ensure!(remaining.len() == self.deviations.len(), "duplicate deviation identity");
        for group in &self.explanations {
            ensure!(!group.ids.is_empty() && !group.reason.trim().is_empty(),
                "Each explanation needs IDs and a nonblank reason");
            for id in &group.ids {
                ensure!(remaining.remove(id), "Stale, unknown or repeated deviation ID {id}");
            }
        }
        ensure!(remaining.is_empty(), "Unexplained plan deviations");
        Ok(())
    }

    /// Compose the editable narrative with verification recorded by Harness.
    pub(crate) fn narrative(&self) -> String {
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
    pub fn new(execution: &PlanExecutionRecord) -> Self {
        Self {
            original_revision: execution.original_revision,
            accepted_revision: execution.revision,
            revisions: execution.revision_history.clone(),
            file: Vec::new(),
            unavailable: Vec::new(),
            review: Some(ExecutionReview::default()),
        }
    }

    /// Adapt frozen declaration pairs to PlanReview's usual two source sides.
    pub(super) fn review_document(&self, id: &str) -> Result<super::PlanDocument> {
        let mut proposed = BTreeMap::new();
        let mut baseline = BTreeMap::new();
        let mut walkthrough = Vec::new();
        let mut overview = format!("# Execution report\n\nAccepted revision {}\n\n", self.accepted_revision);
        if let Some(review) = &self.review {
            review.validate()?;
            overview.push_str(&review.narrative());
            let reasons = review.explanations.iter().flat_map(|group| {
                group.ids.iter().map(|id| (id, &group.reason))
            }).collect::<BTreeMap<_, _>>();
            for change in &review.deviations {
                let (before, after) = change.review_sides()?;
                if let Some(before) = before {
                    baseline.insert(change.path.clone(), super::DeclarationFile {
                        text: before.clone(),
                        source_digest: super::digest(before.as_bytes()),
                        editable_text: before,
                    });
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
        design.parsed.as_mut().context("missing report declarations")?.source_fingerprint = fingerprint;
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

    /// Inspect checkpoint changes in report fixtures.
    #[cfg(test)]
    pub fn capture(
        self,
        original: &DeclarationDesign,
        initial: Option<&CheckpointRecord>,
        current: Option<&CheckpointRecord>,
        objects: &ObjectStore,
        workspace: &Path,
    ) -> Result<(Self, BTreeMap<String, String>)> {
        let paths = match (initial, current) {
            (Some(initial), Some(current)) => initial.changed_paths(current)?.into_iter().collect(),
            _ => BTreeSet::new(),
        };
        self.inspect(
            original,
            initial,
            objects,
            workspace,
            paths,
            |path| match current {
                Some(current) => current
                    .read(objects, path)
                    .and_then(|bytes| bytes.map(String::from_utf8).transpose().map_err(Into::into)),
                None => super::workspace_source(workspace, path),
            },
        )
    }

    /// Build the report from the same path inventory as conformance.
    pub(crate) fn inspect(
        mut self,
        original: &DeclarationDesign,
        initial: Option<&CheckpointRecord>,
        objects: &ObjectStore,
        workspace: &Path,
        changed_paths: BTreeSet<String>,
        source_at: impl Fn(&str) -> Result<Option<String>>,
    ) -> Result<(Self, BTreeMap<String, String>)> {
        let parsed = original.parsed()?;
        let mut paths = parsed.proposed.keys().chain(original.baseline.keys())
            .cloned().collect::<BTreeSet<_>>();
        paths.extend(changed_paths);
        if initial.is_none() {
            self.unavailable.push(
                "Workspace-wide comparison unavailable without an execution baseline.".into(),
            );
        }
        let mut digests = BTreeMap::new();
        for path in paths {
            if !DeclarationOverview::supports(&path) {
                continue;
            }
            let source = source_at(&path)?;
            digests.insert(path.clone(), source.as_deref().map_or_else(
                || "absent".into(), |text| super::digest(text.as_bytes()),
            ));
            let configuration = forge_diff::syntax::ConfigurationFormat::for_path(&path).is_some();
            let project = |text: &str| -> Result<String> {
                if configuration {
                    return Ok(super::design_artifact::lf_line_endings(text));
                }
                DeclarationOverview::extract(&path, text)
                    .map_err(|error| anyhow::anyhow!("{error:?}"))
            };
            let accepted = if let Some(expected) = parsed.proposed.get(&path) {
                Some(expected.clone())
            } else if original.baseline.contains_key(&path) {
                None
            } else {
                initial.map(|checkpoint| checkpoint.read(objects, &path)).transpose()?
                    .flatten().map(|bytes| project(std::str::from_utf8(&bytes)?)).transpose()?
            };
            let implemented = source.as_deref().map(project).transpose()?;
            if accepted == implemented {
                continue;
            }
            let mut file = ImplementationFile {
                path: path.clone(),
                internal: Vec::new(),
                contract: Vec::new(),
            };
            match (&accepted, &implemented) {
                (None, Some(_)) => file.contract.push("Added file".into()),
                (Some(_), None) => file.contract.push("Removed file".into()),
                (Some(before), Some(after)) if configuration => {
                    if !super::conformance::compare(&path, before, after)?.is_empty() {
                        file.contract.push("Configuration changed".into());
                    }
                }
                _ => {}
            }
            if !configuration {
                let planned = DeclarationContract::parse(&path, accepted.as_deref().unwrap_or(""))
                    .map_err(|error| anyhow::anyhow!("{error:?}"))?;
                let actual = super::conformance::contract(
                    workspace, &path, implemented.as_deref().unwrap_or(""),
                )?;
                for change in planned.changes(&actual) {
                    let detail = if change.expected.is_empty() {
                        format!("Added {}", change.identity)
                    } else if change.observed.is_empty() {
                        format!("Removed {}", change.identity)
                    } else {
                        format!("{} → {}", change.expected.trim(), change.observed.trim())
                    };
                    file.contract.push(detail);
                }
                for (identity, declarations) in &actual.declaration {
                    if declarations.iter().all(|item| !item.exposed)
                        && planned.declaration.get(identity).is_none_or(|items| items.len() < declarations.len())
                    {
                        file.internal.push(identity.clone());
                    }
                }
            }
            if file.internal.is_empty() && file.contract.is_empty() {
                continue;
            }
            let fingerprint = serde_json::to_vec(&(
                self.accepted_revision, &path, &accepted, &implemented,
            ))?;
            self.review.as_mut().context("missing execution report")?.deviations.push(Deviation {
                id: super::digest(&fingerprint)[..16].to_owned(),
                path,
                accepted,
                implemented,
            });
            self.file.push(file);
        }
        Ok((self, digests))
    }

    /// Publish immutable report bytes before their reference joins the execution transaction.
    pub fn save(&self, objects: &ObjectStore, incomplete: bool) -> Result<ImplementationReportRef> {
        Ok(ImplementationReportRef {
            object_id: objects.put(&serde_json::to_vec(self)?)?,
            files: self.file.len(),
            helpers: self.file.iter().map(|file| file.internal.len()).sum(),
            incomplete: incomplete || !self.unavailable.is_empty(),
        })
    }

    pub fn load(objects: &ObjectStore, reference: &ImplementationReportRef) -> Result<Self> {
        serde_json::from_slice(&objects.get(&reference.object_id)?).map_err(Into::into)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn report() -> ImplementationReport {
        ImplementationReport {
            original_revision: 1,
            accepted_revision: 2,
            review: Some(ExecutionReview::default()),
            revisions: Vec::new(),
            file: Vec::new(),
            unavailable: Vec::new(),
        }
    }

    /// Cover grouped reasons, stale or duplicate IDs and conforming sibling declarations.
    #[test]
    fn execution_report_requires_current_explanations_and_projects_only_deviations() -> Result<()> {
        let mut report = report();
        let review = report.review.as_mut().unwrap();
        assert!(review.validate().is_err());
        review.markdown = "## Implementation\n\nUpdated the cache.".into();
        review.validate()?;
        for (id, path, before, after) in [
            ("changed", "src/cache.rs",
                Some("pub fn same();\npub fn load() -> u32;\n"),
                Some("pub fn same();\npub fn load() -> u64;\n")),
            ("removed", "src/old.rs", Some("pub fn removed();\n"), None),
            ("new", "src/new.rs", None, Some("pub fn added();\n")),
            ("config", "config.json", Some(r#"{"size":1}"#), Some(r#"{"size":2}"#)),
        ] {
            review.deviations.push(Deviation {
                id: id.into(), path: path.into(),
                accepted: before.map(str::to_owned), implemented: after.map(str::to_owned),
            });
        }
        assert!(review.validate().is_err());
        review.explanations.push(Explanation {
            ids: vec!["changed".into(), "new".into(), "removed".into(), "config".into()],
            reason: " ".into(),
        });
        assert!(review.validate().is_err());
        review.explanations[0].reason = "Cache sizes need wider counters.".into();
        review.explanations[0].ids.push("new".into());
        assert!(review.validate().is_err());
        *review.explanations[0].ids.last_mut().unwrap() = "stale".into();
        assert!(review.validate().is_err());
        review.explanations[0].ids.pop();
        review.validate()?;
        let document = report.review_document("execution-report-1")?;
        let design = document.design.as_ref().unwrap();
        assert_eq!(design.document.walkthrough.len(), 4);
        assert!(!design.baseline["src/cache.rs"].text.contains("same"));
        assert!(!design.proposed_source["src/cache.rs"].contains("same"));
        assert!(design.proposed_source["src/cache.rs"].contains("u64"));
        assert!(design.baseline["src/cache.rs"].text.contains("u32"));
        assert!(!design.proposed_source.contains_key("src/old.rs"));
        assert!(!design.baseline.contains_key("src/new.rs"));
        let rendered = crate::plan::design_review::render(&document)?;
        assert!(rendered.markdown.contains("Plan deviations"));
        assert!(rendered.markdown.contains("config.json"));
        Ok(())
    }

    #[test]
    fn checkpoint_comparison_includes_deletions_and_new_files_without_attributing_existing_edits() {
        use crate::checkpoint::CheckpointFile;
        let workspace = tempfile::tempdir().unwrap();
        let data = tempfile::tempdir().unwrap();
        let objects = ObjectStore::open(data.path()).unwrap();
        let mut initial = CheckpointRecord {
            id: "before".into(),
            session_id: "s".into(),
            workspace: workspace.path().to_string_lossy().into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: BTreeMap::new(),
            excluded: Default::default(),
            created_at_ms: 0,
        };
        for (path, source) in [
            ("existing.rs", "fn user_edit() {}"),
            ("removed.rs", "fn removed() {}"),
        ] {
            initial.file.push(CheckpointFile {
                path: path.into(),
                object_id: objects.put(source.as_bytes()).unwrap(),
                mode: 0o100644,
            });
        }
        let mut current = initial.clone();
        current.file.retain(|file| file.path != "removed.rs");
        current.file.push(CheckpointFile {
            path: "added.rs".into(),
            object_id: objects.put(b"fn added() {}").unwrap(),
            mode: 0o100644,
        });
        assert_eq!(
            initial.changed_paths(&current).unwrap(),
            ["added.rs", "removed.rs"]
        );
        let (report, _) = report()
            .capture(
                &DeclarationDesign::scratch(BTreeMap::new()).unwrap(),
                Some(&initial),
                Some(&current),
                &objects,
                workspace.path(),
            )
            .unwrap();
        assert!(!report.file.iter().any(|file| file.path == "existing.rs"));
        assert!(
            report
                .file
                .iter()
                .any(|file| file.path == "added.rs" && file.internal.len() == 1)
        );
        assert!(report.file.iter().any(|file| file.path == "removed.rs"));
    }
}
