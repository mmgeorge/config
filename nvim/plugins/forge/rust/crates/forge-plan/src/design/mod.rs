pub mod artifact;
pub mod document;
pub mod flows;
pub(crate) mod source_edit;
pub mod test_selection;
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Component, Path};
use std::sync::Arc;
use forge_syntax::source::SourceSide;

use super::design_document::DesignDocument;
use crate::error::{Context, Result, ensure};
use forge_syntax::syntax::DeclarationOverview;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// A selectable check in a plan review, bound to its captured configuration.
#[derive(Serialize)]
pub struct CheckOption {
    pub id: String,
    name: String,
    pub enabled: bool,
    available: bool,
    #[serde(flatten)]
    selection: CheckSelection,
}

#[derive(Serialize)]
#[serde(untagged)]
enum CheckSelection {
    Invocation {
        stage: forge_checks::explicit::Operation,
        invocation: forge_protocol::checks::Invocation,
        reason: String,
    },
    Category {
        stage: forge_checks::CheckCategory,
        test_scope: Option<super::PlanTestScope>,
        reason: Option<String>,
    },
}

/// Identify captured workspace evidence that submission can refresh before a retry.
#[derive(Debug, thiserror::Error)]
#[error("{}: {origin} changed since extraction.", paths.join(", "))]
pub struct SourceChangedError {
    pub paths: Vec<String>,
    origin: String,
}

/// Records changed captures and occupied destinations against one source snapshot.
pub struct PlanSourceDrift {
    origin: &'static str,
    changed: Vec<String>,
    occupied: Vec<String>,
}

impl PlanSourceDrift {
    /// Get every stale workspace path in display order.
    pub fn paths(&self) -> Vec<String> {
        let mut paths = self.changed.clone();
        paths.extend_from_slice(&self.occupied);
        paths.sort_unstable();
        paths
    }

    /// Require captured sources to match, preserving the reason for any drift.
    pub fn require_fresh(self) -> Result<()> {
        let Self {
            origin,
            changed,
            occupied,
        } = self;
        if !changed.is_empty() {
            return Err(SourceChangedError {
                paths: changed,
                origin: origin.into(),
            }
            .into());
        }
        ensure!(
            occupied.is_empty(),
            "{}: proposed destination already exists in the {origin}. Start a fresh design baseline.",
            occupied.join(", ")
        );
        Ok(())
    }
}

/// Retains the immutable declaration source and workspace content identity.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
pub struct DeclarationFile {
    pub text: String,
    pub source_digest: String,
    /// Captured declarations and function sections used to seed the editable file. A proposal
    /// with the same text leaves this baseline unchanged.
    pub editable_text: String,
}

impl DeclarationFile {
    /// Create a baseline file whose editable text shows `calls` beneath their signatures.
    pub fn new(
        path: &str,
        text: String,
        source_digest: String,
        calls: &[super::FunctionBody],
    ) -> Result<Self> {
        let editable_text = super::calls::combined(path, &text, calls)?;
        Ok(Self {
            text,
            source_digest,
            editable_text,
        })
    }
}

/// Borrow the original and proposed paths while owning the computed change list.
#[derive(Serialize)]
pub struct DesignFiles<'a> {
    paths: BTreeSet<&'a String>,
    changed_paths: Vec<String>,
}

#[cfg(test)]
fn review_check(
    id: &str,
    name: &str,
    category: forge_checks::CheckCategory,
) -> forge_checks::CheckDefinition {
    use forge_checks::{
        CheckRunner,
        adapter::{AdapterConfig, ScriptAdapterConfig},
    };
    forge_checks::CheckDefinition {
        id: id.into(),
        name: name.into(),
        category,
        enabled: true,
        auto: false,
        area: ".".into(),
        trigger: forge_checks::CheckTrigger::AnyChange,
        scope: match category {
            forge_checks::CheckCategory::Test => forge_checks::CheckScope::Tests,
            forge_checks::CheckCategory::Custom => forge_checks::CheckScope::All,
            _ => forge_checks::CheckScope::Paths,
        },
        directory: ".".into(),
        depends_on: Vec::new(),
        runner: if category == forge_checks::CheckCategory::Custom {
            CheckRunner::Command(forge_checks::CheckOperation {
                edits_sources: false,
                command: "unused".into(),
                args: Some(Vec::new()),
                inputs: None,
            })
        } else {
            CheckRunner::Adapter(AdapterConfig::Script(ScriptAdapterConfig {
                command: vec!["unused".into()],
            }))
        },
    }
}

/// Owns baseline declarations and the agent's proposed file contents.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
pub struct DeclarationDesign {
    /// Static test observations saved by earlier submissions. New revisions omit this field.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub submission_warnings: Option<crate::SubmissionWarnings>,
    /// Bind a submitted planning directory to its immutable raw input snapshot.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub authoring_fingerprint: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// Proposed check commands, distinct from executed verification evidence.
    pub check_preview: Vec<forge_checks::CheckPreview>,
    #[serde(default, skip_serializing_if = "String::is_empty")]
    /// Input identity preventing edited plans from displaying obsolete commands.
    pub check_preview_source: String,
    /// Captures read-only project checks displayed with a submitted design.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub check_configuration: Option<forge_checks::ConfigSnapshot>,
    /// Retains dependency selection independently of subsequent checkout edits.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub cargo_lock: BTreeMap<String, String>,
    #[serde(default)]
    pub document: DesignDocument,
    /// Holds the agent's text for each authored `plan:` artifact it has edited, keyed by
    /// artifact path. Submission saves the accepted overview and derives execution inputs in
    /// `document`. An artifact without an entry renders from `document`.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub artifact_text: BTreeMap<String, String>,
    #[serde(default = "default_line_width")]
    pub line_width: usize,
    pub baseline: BTreeMap<String, DeclarationFile>,
    pub moved: BTreeMap<String, String>,
    /// Function metadata captured with each source baseline, retaining reference extraction order.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub baseline_calls: BTreeMap<String, Vec<super::FunctionBody>>,
    /// Holds the text of every proposed project file, keyed by proposed path, as the last plan
    /// edit or review rename left it. Source files contain declarations and function sections;
    /// configuration files contain complete contents.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub proposed_source: BTreeMap<String, String>,
    /// Holds the structure that the last submission parsed from `proposed_source`. Drafts have
    /// none, and every effective plan edit removes it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub parsed: Option<ParsedDeclarations>,
}

/// Holds declarations and function bodies derived from one exact `proposed_source`.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
pub struct ParsedDeclarations {
    /// Identifies the plan inputs this structure was derived from.
    pub source_fingerprint: String,
    /// Declarations of each proposed file without function sections, keyed by proposed path.
    pub proposed: BTreeMap<String, String>,
    /// Function changes and reference relationships accompanying proposed declarations.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub proposed_calls: BTreeMap<String, Vec<super::FunctionBody>>,
    /// Whole-file statistics generated for this revision. Older revisions carry no entries.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub file_summary: BTreeMap<String, PlanFileSummary>,
    /// Reference evidence generated for exactly this structure.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub validation: Option<crate::declaration::DeclarationValidation>,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "unit", rename_all = "snake_case")]
pub enum PlanFileSummary {
    Delta(DeclarationDelta),
    Unavailable,
    /// Original summaries included documentation and fell back to lines for mixed changes.
    Declarations(DeclarationDelta),
    Lines,
}

#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
pub struct DeclarationDelta {
    pub added: usize,
    pub modified: usize,
    pub removed: usize,
}

impl ParsedDeclarations {
    /// Preserve the first behavior for each owner, matching the original lookup order.
    pub fn bodies_by_owner(&self, path: &str) -> BTreeMap<&str, &super::FunctionBody> {
        let mut bodies = BTreeMap::new();
        for body in self.proposed_calls.get(path).into_iter().flatten() {
            bodies.entry(body.owner.as_str()).or_insert(body);
        }
        bodies
    }

    /// Preserve missing entries and reclassify legacy summaries using the revision's saved sources.
    pub fn review_delta(
        &self,
        design: &DeclarationDesign,
        before: &str,
        after: &str,
    ) -> Option<DeclarationDelta> {
        match self.file_summary.get(after)? {
            PlanFileSummary::Delta(delta) => Some(*delta),
            PlanFileSummary::Unavailable => None,
            PlanFileSummary::Declarations(_) | PlanFileSummary::Lines => {
                DeclarationDelta::compare(design, self, before, after)
            }
        }
    }
}

impl PlanFileSummary {
    fn compare(
        design: &DeclarationDesign,
        parsed: &ParsedDeclarations,
        before: &str,
        after: &str,
    ) -> Self {
        DeclarationDelta::compare(design, parsed, before, after)
            .map_or(Self::Unavailable, Self::Delta)
    }
}

impl DeclarationDelta {
    fn compare(
        design: &DeclarationDesign,
        parsed: &ParsedDeclarations,
        before: &str,
        after: &str,
    ) -> Option<Self> {
        use forge_syntax::syntax::ReviewDeclarationInventory;
        let declarations =
            |path: &str, text: Option<&str>, bodies: Option<&Vec<super::FunctionBody>>| {
                let Some(text) = text else {
                    return Some(ReviewDeclarationInventory::default());
                };
                if forge_syntax::syntax::ConfigurationFormat::for_path(path).is_some() {
                    return None;
                }
                let behaviors = bodies
                    .into_iter()
                    .flatten()
                    .filter_map(|body| {
                        let behavior = body.behavior.as_ref()?;
                        Some((body.owner.as_str(), (behavior.label(), behavior.text())))
                    })
                    .collect();
                ReviewDeclarationInventory::parse(path, text, behaviors)
            };
        let counts = declarations(
            before,
            design.baseline.get(before).map(|file| file.text.as_str()),
            design.baseline_calls.get(before),
        )
        .zip(declarations(
            after,
            parsed.proposed.get(after).map(String::as_str),
            parsed.proposed_calls.get(after),
        ))
        .and_then(|(old, new)| old.counts(&new));
        counts.map(|[added, modified, removed]| Self {
            added,
            modified,
            removed,
        })
    }
}

fn default_line_width() -> usize {
    80
}

impl Default for DeclarationDesign {
    fn default() -> Self {
        Self {
            submission_warnings: None,
            authoring_fingerprint: None,
            check_preview: Vec::new(),
            check_preview_source: String::new(),
            check_configuration: None,
            cargo_lock: BTreeMap::new(),
            document: DesignDocument::default(),
            artifact_text: BTreeMap::new(),
            line_width: default_line_width(),
            baseline: BTreeMap::new(),
            moved: BTreeMap::new(),
            baseline_calls: BTreeMap::new(),
            proposed_source: BTreeMap::new(),
            parsed: None,
        }
    }
}

#[derive(Debug)]
pub struct ValidatedDesign {
    design: DeclarationDesign,
    report: crate::declaration::DeclarationValidation,
}

impl ValidatedDesign {
    pub fn warnings(&self) -> Vec<super::PlanViolation> {
        self.report.warnings()
    }

    pub fn into_design(mut self) -> DeclarationDesign {
        self.design.submission_warnings = None;
        self.design
            .parsed
            .as_mut()
            .expect("validated_revision stores the parsed declarations it validated")
            .validation = Some(self.report);
        self.design
    }
    /// Borrow the validated proposal for workspace check selection.
    pub fn design(&self) -> &DeclarationDesign {
        &self.design
    }
    /// Store the check preview and the fingerprint of its inputs.
    pub fn set_check_preview(&mut self, preview: Vec<forge_checks::CheckPreview>) -> Result<()> {
        let fingerprint = self.design.check_preview_fingerprint()?;
        self.design.check_preview = preview;
        self.design.check_preview_source = fingerprint;
        Ok(())
    }
}
impl DeclarationDesign {
    /// Collect every rule the planning model must satisfy in authored declarations: comment
    /// wording and documentation. The design keeps the agent's layout, so every
    /// position names a line the agent can read and patch.
    pub fn authored_diagnostics(
        &self,
        workspace: &Path,
    ) -> Result<Vec<crate::declaration::DeclarationDiagnostic>> {
        let index = super::references::PlanReferenceIndex::from_design(self, workspace, false)?;
        let mut authored = super::comment_lint::diagnostics(self)?;
        authored.extend(super::documentation::diagnostics(self, &index)?);
        Ok(authored)
    }

    /// Resolve the captured declarations on the read-only processing worker.
    pub fn resolve_declarations(
        self,
        workspace: &Path,
        title: &str,
        read_source: impl Fn(&str) -> Result<Option<String>>,
        load: impl FnOnce() -> Result<forge_checks::ConfigSnapshot>,
    ) -> Result<ValidatedDesign> {
        self.validate()?;
        let mut design = self;
        let (parsed, structure) = design.derive_parsed()?;
        design.parsed = Some(parsed);
        let configuration = load()?;
        let artifacts = super::design_artifact::parse(
            title,
            &design,
            &configuration.config,
            configuration.explicit.as_deref(),
        )?;
        if !structure.is_empty() {
            crate::declaration::DeclarationValidationError::ensure_empty(
                structure
                    .into_iter()
                    .chain(artifacts.diagnostic.iter().cloned())
                    .collect(),
            )?;
        }
        let artifact_errors = artifacts
            .diagnostic
            .iter()
            .any(|diagnostic| diagnostic.error);
        if !artifact_errors {
            design.document = artifacts.document;
            if design.authoring_fingerprint.is_none() {
                super::design_artifact::revert_authored(
                    super::PlanArtifact::Walkthrough,
                    &mut design,
                );
            }
        }
        configuration
            .config
            .validate_selection(&design.document.checks)?;
        for id in &design.document.disabled_checks {
            crate::error::ensure!(
                configuration
                    .config
                    .definitions
                    .iter()
                    .any(|check| &check.id == id),
                "unknown disabled planned check: {id}"
            );
        }
        design.check_configuration = Some(configuration);
        // Authored-rule diagnostics wait for the resolver so one rejection reports them with
        // every declaration failure instead of one rule family per submission.
        let mut authored = design.authored_diagnostics(workspace)?;
        authored.extend(artifacts.diagnostic);
        let paths = design
            .proposed_source
            .keys()
            .filter(|path| path.ends_with(".rs") || path.ends_with("Cargo.toml"))
            .cloned()
            .collect::<Vec<_>>();
        for path in paths {
            super::resolution_deadline::ResolutionDeadline::check()?;
            for directory in Path::new(&path).ancestors().skip(1) {
                let lock = directory
                    .join("Cargo.lock")
                    .to_string_lossy()
                    .replace('\\', "/");
                if !design.cargo_lock.contains_key(&lock)
                    && let Some(text) = read_source(&lock)?
                {
                    toml::from_str::<toml::Value>(&text)
                        .with_context(|| format!("parse {lock}"))?;
                    design.cargo_lock.insert(lock, text);
                }
            }
        }
        design.validate_document()?;
        design.validate_parsed()?;
        let mut resolver =
            crate::declaration::DeclarationResolver::planned(workspace, &design, false)?;
        authored.extend(super::calls::validate_behaviors(&design)?);
        let report = resolver.validate(&design)?;
        crate::declaration::DeclarationValidationError::ensure_empty(
            report.diagnostic.iter().cloned().chain(authored).collect(),
        )?;
        design.summarize_files()?;
        Ok(ValidatedDesign { design, report })
    }

    /// Generate the same per-file change counts for plan and report comparisons.
    pub fn summarize_files(&mut self) -> Result<()> {
        let destinations = self.moved.values().collect::<BTreeSet<_>>();
        let parsed = self.parsed()?;
        let mut summaries = BTreeMap::new();
        for before in self.changed_paths() {
            if destinations.contains(&before) {
                continue;
            }
            super::resolution_deadline::ResolutionDeadline::check()?;
            let after = self.moved.get(&before).unwrap_or(&before);
            summaries.insert(
                after.clone(),
                PlanFileSummary::compare(self, parsed, &before, after),
            );
        }
        self.parsed_mut()?.file_summary = summaries;
        Ok(())
    }

    /// Identifies only the planned inputs that determine check selection.
    pub fn check_preview_fingerprint(&self) -> Result<String> {
        let manifests: BTreeMap<_, _> = self
            .proposed_source
            .iter()
            .filter(|(path, _)| {
                path.ends_with("Cargo.toml")
                    || path.ends_with("package.json")
                    || path.ends_with("pnpm-workspace.yaml")
            })
            .collect();
        Ok(crate::digest_serialized(&(
            "named checks and declared prerequisites",
            &self.check_configuration,
            self.changed_paths(),
            &self.document.tests,
            &self.document.checks,
            &self.document.check_invocations,
            &self.document.disabled_checks,
            &self.document.test_scopes,
            manifests,
        ))?)
    }

    /// List the check choices for the plan review.
    pub fn check_options(&self) -> Result<Vec<CheckOption>> {
        if let Some(snapshot) = &self.check_configuration
            && let Some(definitions) = &snapshot.explicit
        {
            use forge_protocol::checks::{Invocation, Selector};
            let selected = &self.document.check_invocations;
            let mut rows = Vec::new();
            let mut append = |invocation: &Invocation, enabled| -> Result<()> {
                let definition = definitions
                    .iter()
                    .find(|item| item.name() == invocation.check)
                    .context("reviewed check is missing its definition")?;
                rows.push(CheckOption {
                    id: definition.name().to_owned(),
                    name: definition.name().to_owned(),
                    enabled,
                    available: true,
                    selection: CheckSelection::Invocation {
                        stage: definition.default_operation(),
                        invocation: invocation.clone(),
                        reason: serde_json::to_string(&invocation.select)?,
                    },
                });
                Ok(())
            };
            for invocation in selected {
                append(invocation, true)?;
            }
            for definition in definitions {
                let full = Invocation {
                    check: definition.name().to_owned(),
                    operation: definition.default_operation(),
                    select: Selector::All,
                };
                if !selected.contains(&full) {
                    append(&full, false)?;
                }
            }
            return Ok(rows);
        }
        let preview = if self.check_preview_current()? {
            self.check_preview.as_slice()
        } else {
            &[]
        };
        Ok(self
            .check_configuration
            .as_ref()
            .map(|snapshot| {
                snapshot
                    .config
                    .definitions
                    .iter()
                    .map(|check| {
                        let enabled = check.enabled
                            && !self.document.disabled_checks.contains(&check.id)
                            && (self.document.checks.contains(&check.id)
                                || self.document.test_scopes.get(&check.id)
                                    == Some(&super::PlanTestScope::WholeSuite)
                                || preview
                                    .iter()
                                    .any(|preview| preview.id == check.id && preview.selected));
                        CheckOption {
                            id: check.id.clone(),
                            name: check.name.clone(),
                            enabled,
                            available: check.enabled,
                            selection: CheckSelection::Category {
                                stage: check.category,
                                test_scope: (check.category == forge_checks::CheckCategory::Test)
                                    .then(|| {
                                        self.document
                                            .test_scopes
                                            .get(&check.id)
                                            .copied()
                                            .unwrap_or_default()
                                    }),
                                reason: preview
                                    .iter()
                                    .find(|preview| preview.id == check.id)
                                    .map(|preview| preview.reason.clone()),
                            },
                        }
                    })
                    .collect()
            })
            .unwrap_or_default())
    }

    /// Rejects cached command previews after selection inputs change.
    pub fn check_preview_current(&self) -> Result<bool> {
        Ok(!self.check_preview.is_empty()
            && self.check_preview_source == self.check_preview_fingerprint()?)
    }

    /// Extract one file's baseline declarations from its source text.
    ///
    /// Planning-time capture and Resolve-phase recapture from an execution checkpoint both use
    /// this, so their baselines agree. A baseline holds no behavior blocks, so its function
    /// list is empty.
    pub fn capture_baseline(
        &self,
        path: &str,
        source: &str,
    ) -> Result<(DeclarationFile, Vec<super::FunctionBody>)> {
        Ok((
            Self::capture_file(path, source, self.line_width)?,
            Vec::new(),
        ))
    }

    /// Format a capture using the width pinned when the draft was opened.
    pub fn capture_file(path: &str, source: &str, line_width: usize) -> Result<DeclarationFile> {
        let source_digest = super::digest(source.as_bytes());
        let text = super::analysis::formatted(path, source, line_width)?;
        DeclarationFile::new(path, text, source_digest, &[])
    }

    /// Validate every proposed overview before exposing a persisted revision.
    pub fn validate(&self) -> Result<()> {
        self.validate_document()?;
        for (path, text) in &self.cargo_lock {
            validate_relative_path(path)?;
            ensure!(
                Path::new(path)
                    .file_name()
                    .is_some_and(|name| name == "Cargo.lock"),
                "invalid Cargo lockfile path: {path}"
            );
            toml::from_str::<toml::Value>(text).with_context(|| format!("parse {path}"))?;
        }
        for (path, file) in &self.baseline {
            validate_path(path)?;
            super::analysis::validated(path, &file.text)
                .with_context(|| format!("validate baseline {path}"))?;
        }
        for path in self.proposed_source.keys() {
            validate_path(path)?;
        }
        for (path, calls) in &self.baseline_calls {
            let text = &self
                .baseline
                .get(path)
                .with_context(|| format!("call metadata has no declaration file: {path}"))?
                .text;
            validate_calls(path, text, calls)?;
        }
        for (from, to) in &self.moved {
            ensure!(
                self.baseline.contains_key(from)
                    && self.proposed_source.contains_key(to)
                    && !self.proposed_source.contains_key(from),
                "invalid declaration move {from} → {to}"
            );
        }
        self.validate_parsed()
    }

    fn validate_document(&self) -> Result<()> {
        self.document.validate()?;
        if let Some(configuration) = &self.check_configuration {
            DesignDocument::validate_test_scopes(
                &configuration.config,
                &self.document.test_scopes,
            )?;
        }
        Ok(())
    }

    fn validate_parsed(&self) -> Result<()> {
        if let Some(parsed) = &self.parsed {
            ensure!(
                parsed.source_fingerprint == self.source_fingerprint()?,
                "parsed declarations do not match the proposed source"
            );
            ensure!(
                parsed.proposed.keys().eq(self.proposed_source.keys()),
                "parsed declarations do not cover the proposed files"
            );
            for (path, text) in &parsed.proposed {
                super::analysis::validated(path, text)
                    .with_context(|| format!("validate {path}"))?;
            }
            for (path, calls) in &parsed.proposed_calls {
                let text = parsed
                    .proposed
                    .get(path)
                    .with_context(|| format!("call metadata has no declaration file: {path}"))?;
                validate_calls(path, text, calls)?;
            }
        }
        Ok(())
    }

    /// Format a captured declaration and its call text for a review or saved session.
    pub fn declaration(
        &self,
        path: &str,
        side: SourceSide,
    ) -> Result<Option<Arc<crate::calls::CallPresentation>>> {
        let (text, calls) = match side {
            SourceSide::Old => (self.baseline.get(path).map(|file| &file.text), &self.baseline_calls),
            SourceSide::New => {
                let parsed = self.parsed()?;
                (parsed.proposed.get(path), &parsed.proposed_calls)
            }
        };
        text.map(|text| {
            crate::calls::present(path, text, calls.get(path).map(Vec::as_slice).unwrap_or_default())
        }).transpose()
    }

    /// Get the structure the last submission parsed from the proposed source.
    pub fn parsed(&self) -> Result<&ParsedDeclarations> {
        self.parsed
            .as_ref()
            .context("plan has no submitted declaration structure; submit it first")
    }

    /// Get mutable access to the submitted structure for edits that keep it current.
    pub fn parsed_mut(&mut self) -> Result<&mut ParsedDeclarations> {
        self.parsed
            .as_mut()
            .context("plan has no submitted declaration structure; submit it first")
    }

    /// Store one file's parsed declarations and regenerate its proposed source from them.
    ///
    /// Review edits that change parsed structure directly, such as a symbol rename, use this so
    /// the proposed source and the parsed structure keep describing each other. Every other
    /// proposed file must already be parsed. The validation report no longer applies.
    pub fn parsed_insert(
        &mut self,
        path: &str,
        declarations: String,
        calls: Vec<super::FunctionBody>,
    ) -> Result<()> {
        let text = super::calls::combined(path, &declarations, &calls)?;
        self.proposed_source.insert(path.into(), text);
        let mut parsed = self.parsed.take().unwrap_or_default();
        parsed.proposed.insert(path.into(), declarations);
        if calls.is_empty() {
            parsed.proposed_calls.remove(path);
        } else {
            parsed.proposed_calls.insert(path.into(), calls);
        }
        parsed.validation = None;
        if parsed.file_summary.contains_key(path) {
            let before = self
                .moved
                .iter()
                .find(|(_, after)| after.as_str() == path)
                .map_or(path, |(before, _)| before);
            let summary = PlanFileSummary::compare(self, &parsed, before, path);
            parsed.file_summary.insert(path.to_owned(), summary);
        }
        parsed.source_fingerprint = self.source_fingerprint()?;
        self.parsed = Some(parsed);
        Ok(())
    }

    /// Identify the plan inputs that parsed declarations are derived from.
    pub fn source_fingerprint(&self) -> Result<String> {
        Ok(crate::digest_serialized(&(
            &self.proposed_source,
            &self.moved,
            &self.baseline,
            &self.baseline_calls,
        ))?)
    }

    /// Create a design whose proposed source and parsed declarations are the given texts, for
    /// callers that need a design only as input to declaration indexing.
    pub fn scratch(proposed: BTreeMap<String, String>) -> Result<Self> {
        let mut design = Self {
            proposed_source: proposed.clone(),
            ..Self::default()
        };
        design.parsed = Some(ParsedDeclarations {
            source_fingerprint: design.source_fingerprint()?,
            proposed,
            ..ParsedDeclarations::default()
        });
        Ok(design)
    }

    /// Parse every proposed file against its baseline evidence.
    ///
    /// Each file is matched against the function metadata captured from its original path, so
    /// captured source positions survive any sequence of edits that keeps a reference. A file
    /// whose structure does not parse becomes a diagnostic at its line, and the returned
    /// structure omits it.
    fn derive_parsed(
        &self,
    ) -> Result<(
        ParsedDeclarations,
        Vec<crate::declaration::DeclarationDiagnostic>,
    )> {
        let mut parsed = ParsedDeclarations {
            source_fingerprint: self.source_fingerprint()?,
            ..ParsedDeclarations::default()
        };
        let mut diagnostic = Vec::new();
        for (path, text) in &self.proposed_source {
            super::resolution_deadline::ResolutionDeadline::check()?;
            match super::calls::parse(path, text) {
                Ok((declarations, calls)) => {
                    parsed.proposed.insert(path.clone(), declarations);
                    if !calls.is_empty() {
                        parsed.proposed_calls.insert(path.clone(), calls);
                    }
                }
                Err(error) => {
                    let (line, reason) = match error.kind() {
                        crate::PlanError::Structure(structure) => {
                            (structure.line, structure.message.clone())
                        }
                        _ => (1, format!("{error:#}")),
                    };
                    diagnostic.push(crate::declaration::DeclarationDiagnostic {
                        path: path.clone(),
                        line: u32::try_from(line)?,
                        column: 0,
                        reference: text
                            .lines()
                            .nth(line.saturating_sub(1))
                            .unwrap_or_default()
                            .trim()
                            .into(),
                        error: true,
                        reason,
                        kind: crate::declaration::DeclarationDiagnosticKind::DeclarationStructure,
                    });
                }
            }
        }
        Ok((parsed, diagnostic))
    }

    /// Return original paths whose declaration content or location changed.
    pub fn changed_paths(&self) -> Vec<String> {
        self.changed_path_refs().map(str::to_owned).collect()
    }

    /// Iterate changed file paths in lexical order without copying path text.
    pub fn changed_path_refs(&self) -> impl Iterator<Item = &str> {
        self.baseline
            .keys()
            .chain(self.proposed_source.keys())
            .map(String::as_str)
            .collect::<BTreeSet<_>>()
            .into_iter()
            .filter(move |path| {
                self.baseline
                    .get(*path)
                    .map(|file| file.editable_text.as_str())
                    != self.proposed_source.get(*path).map(String::as_str)
            })
    }

    /// Compare plan baselines and destinations against the sources `read` returns.
    pub fn baseline_drift<E: From<crate::PlanError>>(
        &self,
        origin: &'static str,
        read: impl Fn(&str) -> Result<Option<Vec<u8>>, E>,
    ) -> Result<PlanSourceDrift, E> {
        let paths = if self.authoring_fingerprint.is_some() {
            self.baseline
                .keys()
                .chain(self.proposed_source.keys())
                .cloned()
                .collect::<BTreeSet<_>>()
        } else {
            self.changed_paths().into_iter().collect()
        };
        let mut changed = Vec::new();
        let mut occupied = Vec::new();
        for path in paths {
            super::resolution_deadline::ResolutionDeadline::check()?;
            let source = read(&path)?;
            match self.baseline.get(&path) {
                Some(before) => {
                    if source
                        .as_ref()
                        .is_none_or(|source| super::digest(source) != before.source_digest)
                    {
                        changed.push(path);
                    }
                }
                None => {
                    if source.is_some() {
                        occupied.push(path);
                    }
                }
            }
        }
        Ok(PlanSourceDrift {
            origin,
            changed,
            occupied,
        })
    }

    /// List project files represented by the plan without exposing internal metadata paths.
    pub fn files(&self) -> DesignFiles<'_> {
        let paths = self
            .baseline
            .keys()
            .chain(self.proposed_source.keys())
            .collect::<BTreeSet<_>>();
        DesignFiles {
            paths,
            changed_paths: self.changed_paths(),
        }
    }
}

/// Check that captured or parsed function metadata belongs to exactly the callables of `text`.
fn validate_calls(path: &str, text: &str, calls: &[super::FunctionBody]) -> Result<()> {
    let combined = super::calls::combined(path, text, calls)?;
    let (_, parsed) = super::calls::parse(path, &combined)?;
    ensure!(
        parsed.len() == calls.len(),
        "call metadata has an absent or ambiguous callable: {path}"
    );
    Ok(())
}

pub fn validate_path(path: &str) -> Result<()> {
    validate_relative_path(path)?;
    ensure!(
        DeclarationOverview::supports(path),
        "unsupported declaration path: {path}. Supported files are .rs, .ts, .tsx, .lua, JSON/JSONC, TOML, YAML, XML, and .gitignore configuration."
    );
    Ok(())
}

/// Rejects absolute and escaping paths before accessing project-relative plan data.
pub fn validate_relative_path(path: &str) -> Result<()> {
    ensure!(
        !path.is_empty()
            && !path.contains(['\\', ':', '\n', '\r', '\0'])
            && path
                .split('/')
                .all(|part| !part.is_empty() && part != "." && part != ".."),
        "expected a project-relative declaration path: {path}"
    );
    ensure!(
        Path::new(path)
            .components()
            .all(|part| matches!(part, Component::Normal(_))),
        "path escapes declaration proposal: {path}"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    const GAME: &str = "/// Help once.\nfn helper() {}\n/// Run the helper.\nfn run() {\n    helper();\n}\n/// Walk with the helper.\nfn walk() {\n    helper();\n}\n";

    #[test]
    fn capture_preserves_the_baseline_and_accepts_only_authored_behaviors() {
        let design = captured();
        assert!(design.changed_paths().is_empty());
        assert_eq!(
            design.proposed_source["Game.rs"],
            design.baseline["Game.rs"].editable_text
        );
        let (parsed, diagnostic) = design.derive_parsed().unwrap();
        assert!(diagnostic.is_empty());
        assert_eq!(parsed.proposed["Game.rs"], design.baseline["Game.rs"].text);
        assert!(!parsed.proposed_calls.contains_key("Game.rs"));
        assert!(!design.baseline_calls.contains_key("Game.rs"));
        let mut changed = design.clone();
        let text = changed.proposed_source.get_mut("Game.rs").unwrap();
        *text = text.replace(
            "fn run();\n",
            "fn run();\nChange\n  # repeat the helper\n    helper()\n  + helper()\n",
        );
        let (parsed, diagnostic) = changed.derive_parsed().unwrap();
        assert!(diagnostic.is_empty());
        let [run] = &parsed.proposed_calls["Game.rs"][..] else {
            panic!("{:?}", parsed.proposed_calls["Game.rs"]);
        };
        assert_eq!(run.owner, "run");
        assert!(matches!(
            run.behavior,
            Some(super::super::FunctionBehavior::Change(_))
        ));
        let mut written = design;
        let text = written.proposed_source.get_mut("Game.rs").unwrap();
        *text = text.replace("fn run();\n", "fn run();\nCalls\n  helper\n");
        let (_, diagnostic) = written.derive_parsed().unwrap();
        assert_eq!(diagnostic.len(), 1, "{diagnostic:?}");
        assert!(
            diagnostic[0]
                .reason
                .contains("Calls sections are not written in plans"),
            "{}",
            diagnostic[0].reason
        );
    }

    #[test]
    fn stale_parsed_structure_is_rejected() {
        let mut design = captured();
        let (parsed, _) = design.derive_parsed().unwrap();
        design.parsed = Some(parsed);
        design.validate().unwrap();
        design
            .proposed_source
            .get_mut("Game.rs")
            .unwrap()
            .push_str("/// Added later.\nfn later();\n");
        let error = design.validate().unwrap_err();
        assert!(
            format!("{error:#}").contains("parsed declarations do not match the proposed source"),
            "{error:#}"
        );
    }

    #[test]
    fn review_rename_regenerates_the_renamed_proposed_source() {
        let workspace = tempfile::tempdir().unwrap();
        let mut design = DeclarationDesign {
            proposed_source: BTreeMap::from([(
                "Rounds.rs".into(),
                "/// Score one round.\nfn score(round: u32) -> u32;\nAlgorithm\n  return round\n\n/// Play every round.\nfn play(rounds: u32);\nAlgorithm\n  for each round in rounds\n    score(round)\n".into(),
            )]),
            ..DeclarationDesign::default()
        };
        let (parsed, diagnostic) = design.derive_parsed().unwrap();
        assert!(diagnostic.is_empty());
        design.parsed = Some(parsed);
        let mut document = crate::test_fixture("plan", "Rounds");
        document.design = Some(design.clone());
        let index =
            super::super::references::PlanReferenceIndex::planned(&document, workspace.path())
                .unwrap();
        let score_line = u32::try_from(
            design.parsed().unwrap().proposed["Rounds.rs"]
                .lines()
                .position(|line| line.starts_with("fn score("))
                .unwrap()
                + 1,
        )
        .unwrap();
        let identity = index
            .definition
            .iter()
            .find(|((path, line, _), _)| path == "Rounds.rs" && *line == score_line)
            .map(|(_, (identity, _))| identity.clone())
            .unwrap();

        let renamed = index.renamed(&document, &identity, "tally").unwrap();
        let renamed = renamed.design.unwrap();
        renamed.validate().unwrap();
        let parsed = renamed.parsed().unwrap();
        assert!(parsed.validation.is_none());
        let text = &renamed.proposed_source["Rounds.rs"];
        assert_eq!(
            *text,
            super::super::calls::combined(
                "Rounds.rs",
                &parsed.proposed["Rounds.rs"],
                &parsed.proposed_calls["Rounds.rs"],
            )
            .unwrap()
        );
        assert!(text.contains("fn tally(round: u32)"), "{text}");
    }

    fn captured() -> DeclarationDesign {
        let mut design = DeclarationDesign::default();
        let (file, _) = design.capture_baseline("Game.rs", GAME).unwrap();
        design
            .proposed_source
            .insert("Game.rs".into(), file.editable_text.clone());
        design.baseline.insert("Game.rs".into(), file);
        design
    }
}
