//! Compare one accepted revision against a single observation of workspace sources.

use super::DeclarationDesign;
use super::conformance::{self, declaration_mismatch};
use super::execution::SemanticProgress;
use super::implementation_report::ImplementationFile;
use crate::checkpoint::CheckpointRecord;
use crate::error::Result;
use crate::storage::objects::ObjectStore;
use forge_syntax::syntax::{ConfigurationFormat, DeclarationOverview};
use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

/// Hold progress and report inputs from the same source observation.
#[derive(Default)]
pub(crate) struct ExecutionComparison {
    pub progress: SemanticProgress,
    pub digests: BTreeMap<String, String>,
    pub(super) differences: Vec<FileDifference>,
    pub(super) workspace_wide: bool,
}

/// Preserve both sides for review and deviation identity.
pub(super) struct FileDifference {
    pub file: ImplementationFile,
    pub accepted: Option<String>,
    pub implemented: Option<String>,
}

struct Completion<'a> {
    initial: Option<&'a CheckpointRecord>,
    objects: &'a ObjectStore,
    candidates: BTreeSet<String>,
}

/// Pair the expected contents with the observed workspace source for one path.
struct FileComparison<'a> {
    path: &'a str,
    planned: bool,
    accepted: Option<String>,
    source: Option<&'a str>,
}

impl ExecutionComparison {
    /// Compare accepted and checkpoint paths for an implementation completion request.
    pub(crate) fn collect(
        design: &DeclarationDesign,
        initial: Option<&CheckpointRecord>,
        objects: &ObjectStore,
        workspace: &Path,
        candidates: BTreeSet<String>,
        source_at: impl Fn(&str) -> Result<Option<String>>,
    ) -> Result<Self> {
        let completion = Completion {
            initial,
            objects,
            candidates,
        };
        Self::scan(design, workspace, Some(completion), source_at)
    }

    /// Read each relevant file once, including sources requested by export resolution.
    fn scan(
        design: &DeclarationDesign,
        workspace: &Path,
        completion: Option<Completion<'_>>,
        read: impl Fn(&str) -> Result<Option<String>>,
    ) -> Result<Self> {
        let parsed = design.parsed()?;
        let mut result = Self::default();
        let mut paths = parsed
            .proposed
            .keys()
            .chain(design.baseline.keys())
            .cloned()
            .collect::<BTreeSet<_>>();
        if let Some(context) = &completion {
            paths.extend(context.candidates.iter().cloned());
            result.workspace_wide = context.initial.is_some();
        }
        // Export resolution can request a root before its own comparison, including
        // negative lookups. Bind all consumers to the first observed bytes.
        let sources = RefCell::new(BTreeMap::<String, Option<String>>::new());
        let source_at = |path: &str| -> Result<Option<String>> {
            if let Some(source) = sources.borrow().get(path) {
                return Ok(source.clone());
            }
            let source = read(path)?;
            sources.borrow_mut().insert(path.into(), source.clone());
            Ok(source)
        };
        for path in paths {
            let expected = parsed.proposed.get(&path);
            let planned = expected.is_some() || design.baseline.contains_key(&path);
            if !planned && !DeclarationOverview::supports(&path) {
                continue;
            }
            let source = match source_at(&path) {
                Ok(source) => source,
                Err(error) => {
                    result
                        .progress
                        .unverified
                        .push(format!("{path}: {error:#}"));
                    continue;
                }
            };
            let accepted = if planned {
                expected.cloned()
            } else if let Some(Completion {
                initial: Some(initial),
                objects,
                ..
            }) = &completion
            {
                let before = initial.read(objects, &path)?;
                if before.as_deref() == source.as_deref().map(str::as_bytes) {
                    continue;
                }
                before
                    .map(|bytes| projection(&path, std::str::from_utf8(&bytes)?))
                    .transpose()?
            } else {
                continue;
            };
            result
                .progress
                .source_digest
                .insert(path.clone(), digest(source.as_deref()));
            let comparison = FileComparison {
                path: &path,
                planned,
                accepted,
                source: source.as_deref(),
            };
            if let Err(error) =
                result.inspect(workspace, comparison, &source_at, completion.is_some())
            {
                result
                    .progress
                    .unverified
                    .push(format!("{path}: {error:#}"));
            }
        }
        if completion.is_some() {
            result.digests = result.progress.source_digest.clone();
            for (path, source) in sources.into_inner() {
                result
                    .digests
                    .entry(path)
                    .or_insert_with(|| digest(source.as_deref()));
            }
        }
        Ok(result)
    }

    /// Derive progress and optional report differences from a single file pair.
    fn inspect(
        &mut self,
        workspace: &Path,
        comparison: FileComparison<'_>,
        source_at: &impl Fn(&str) -> Result<Option<String>>,
        reporting: bool,
    ) -> Result<()> {
        let FileComparison {
            path,
            planned,
            accepted,
            source,
        } = comparison;
        let configuration = ConfigurationFormat::for_path(path).is_some();
        let mut file = ImplementationFile {
            path: path.into(),
            internal: Vec::new(),
            contract: Vec::new(),
        };
        let progress = &mut self.progress;
        match (accepted.as_deref(), source) {
            (None, None) => {
                progress.matched.push(path.into());
                return Ok(());
            }
            (None, Some(_)) => {
                file.contract.push("Added file".into());
                if planned {
                    progress
                        .different
                        .push(format!("{path}: planned deletion still exists"));
                } else if configuration {
                    progress
                        .warning
                        .push(format!("{path}: additional configuration artifact"));
                }
            }
            (Some(expected), None) => {
                file.contract.push("Removed file".into());
                if planned {
                    progress.declaration_changes.push(declaration_mismatch(
                        path,
                        "Missing file",
                        expected,
                        "",
                        "missing planned file",
                    )?);
                    progress.missing.push(path.into());
                } else {
                    progress
                        .different
                        .push(format!("{path}: unplanned deletion"));
                }
            }
            (Some(expected), Some(source)) if configuration => {
                let differences = conformance::compare(path, expected, source)?;
                if let Some(message) = differences.first() {
                    progress.declaration_changes.push(declaration_mismatch(
                        path,
                        "Configuration",
                        expected,
                        source,
                        message,
                    )?);
                    progress.different.push(format!("{path}: {message}"));
                    file.contract.push("Configuration changed".into());
                } else if planned {
                    progress.matched.push(path.into());
                }
            }
            _ => {}
        }
        let compare_contract = source.is_some() && (!planned || accepted.is_some());
        if !reporting && (configuration || !compare_contract) {
            return Ok(());
        }
        let implemented = source.map(|text| projection(path, text)).transpose()?;
        if !configuration {
            let delta = conformance::delta(
                workspace,
                path,
                accepted.as_deref().unwrap_or(""),
                implemented.as_deref().unwrap_or(""),
                &|path| {
                    source_at(path)
                        .map_err(|error| forge_plan::PlanError::Callback(Box::new(error)))
                },
            )?;
            if compare_contract {
                if planned && delta.changes.is_empty() {
                    progress.matched.push(path.into());
                }
                for change in &delta.changes {
                    progress
                        .different
                        .push(format!("{path}: {}", change.message));
                    progress.declaration_changes.push(declaration_mismatch(
                        path,
                        &change.identity,
                        &change.expected,
                        &change.observed,
                        &change.message,
                    )?);
                }
            }
            if reporting {
                file.internal = delta.internal;
                for change in delta.changes {
                    file.contract.push(if change.expected.is_empty() {
                        format!("Added {}", change.identity)
                    } else if change.observed.is_empty() {
                        format!("Removed {}", change.identity)
                    } else {
                        format!("{} → {}", change.expected.trim(), change.observed.trim())
                    });
                }
            }
        }
        if reporting
            && accepted != implemented
            && (!file.internal.is_empty() || !file.contract.is_empty())
        {
            self.differences.push(FileDifference {
                file,
                accepted,
                implemented,
            });
        }
        Ok(())
    }
}

/// Scan only accepted paths for periodic progress updates.
pub(super) fn progress(
    design: &DeclarationDesign,
    workspace: &Path,
    read: impl Fn(&str) -> Result<Option<String>>,
) -> Result<SemanticProgress> {
    Ok(ExecutionComparison::scan(design, workspace, None, read)?.progress)
}

/// Encode an observed source or its absence for final verification.
pub(crate) fn digest(source: Option<&str>) -> String {
    source.map_or_else(
        || "absent".into(),
        |source| super::digest(source.as_bytes()),
    )
}

/// Keep full configuration contents and declaration-only source text.
fn projection(path: &str, source: &str) -> Result<String> {
    if ConfigurationFormat::for_path(path).is_some() {
        return Ok(super::design_artifact::lf_line_endings(source));
    }
    Ok((*super::analysis::overview(path, source)?).clone())
}

/// A failed stamp check disables retry reuse without affecting the comparison.
#[derive(Default)]
pub(crate) struct Observations {
    files: BTreeMap<String, Option<crate::storage::objects::FileStamp>>,
    unstable: bool,
}

impl Observations {
    /// Remember a file version only if it was stable across the read.
    pub(crate) fn read(&mut self, workspace: &Path, path: &str) -> Result<Option<String>> {
        super::design::validate_relative_path(path)?;
        let before = stamp(workspace, path);
        let source = super::workspace_source(workspace, path)?;
        match before {
            Ok(before)
                if before.is_some() == source.is_some()
                    && stamp(workspace, path).is_ok_and(|after| after == before) =>
            {
                self.files.insert(path.into(), before);
            }
            _ => self.unstable = true,
        }
        Ok(source)
    }

    /// Verify every observed version, including paths that did not exist.
    pub(crate) fn current(&self, workspace: &Path) -> bool {
        !self.unstable
            && self.files.iter().all(|(path, expected)| {
                stamp(workspace, path).is_ok_and(|current| current == *expected)
            })
    }
}

/// Distinguish a missing candidate from a failed or unsafe observation.
fn stamp(workspace: &Path, path: &str) -> Result<Option<crate::storage::objects::FileStamp>> {
    let target = workspace.join(path);
    match std::fs::symlink_metadata(&target) {
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error.into()),
        Ok(metadata) => {
            crate::error::ensure!(
                metadata.is_file()
                    && target
                        .canonicalize()?
                        .starts_with(workspace.canonicalize()?),
                "invalid comparison source"
            );
            crate::storage::objects::source_stamp(&target)
                .map(Some)
                .map_err(crate::HarnessError::from)
        }
    }
}
