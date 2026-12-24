use super::{DraftInputs, PlanFileStore, checked_destination};
use crate::error::{Context, Result, ensure};
use crate::session::planning::{
    DeclarationDesign, DeclarationFile, PlanDocument, analysis::PlanAnalysisCache, design, digest,
    resolution_deadline::ResolutionDeadline, workspace_source,
};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// Bind ordinary planning tools to one authenticated plan and its version lease.
#[derive(Clone)]
pub(crate) struct PlanAuthoringScope {
    files: Arc<PlanFileStore>,
    report_directory: Option<PathBuf>,
    capture_width: Option<usize>,
    session_id: String,
    plan_id: String,
    write_scope: crate::session::WriteScope,
    baseline: Option<
        Arc<(
            crate::session::checkpoints::CheckpointRecord,
            crate::history::objects::ObjectStore,
        )>,
    >,
}

impl PlanAuthoringScope {
    /// Get the shared cache for this scope's plan analysis.
    pub(crate) fn analysis(&self) -> Arc<PlanAnalysisCache> {
        self.files.analysis.clone()
    }

    /// Get the data root for check selection during plan validation.
    pub(crate) fn settings_root(&self) -> &Path {
        self.files.settings_root()
    }

    /// Get the plan this scope authorizes.
    pub(crate) fn plan_id(&self) -> &str {
        &self.plan_id
    }

    /// Get read-only comparison resources without granting writes to host storage.
    pub(crate) fn readable_directory(&self) -> PathBuf {
        self.files.plan_dir(&self.session_id, &self.plan_id)
    }

    /// Create an invocation capability without granting access to another plan's files.
    pub(crate) fn new(
        files: Arc<PlanFileStore>,
        session_id: String,
        plan_id: String,
        write_scope: crate::session::WriteScope,
        capture_width: Option<usize>,
    ) -> Self {
        Self {
            files,
            capture_width,
            report_directory: None,
            session_id,
            plan_id,
            write_scope,
            baseline: None,
        }
    }

    /// Open the editable amendment and its private capture records for one accepted revision.
    pub(crate) fn amendment(
        files: Arc<PlanFileStore>,
        session_id: &str,
        plan_id: &str,
        revision: u32,
        execution_id: &str,
        baseline: Option<(
            crate::session::checkpoints::CheckpointRecord,
            crate::history::objects::ObjectStore,
        )>,
        write_scope: crate::session::WriteScope,
    ) -> Result<Self> {
        let document = files.read_submitted_document(session_id, plan_id, revision)?;
        let namespace = format!("{session_id}/amendments/{revision}");
        let gate = files.working_document_gate(&namespace, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("amendment gate poisoned"))?;
        if !files
            .authoring_directory(&namespace, plan_id)
            .try_exists()?
        {
            files.write_working_document_locked(&namespace, plan_id, &document)?;
            files.authoring_create(&namespace, &document)?;
        } else {
            files.authoring_capture_recover(&namespace, plan_id)?;
        }
        let report = files.report_directory(session_id, execution_id);
        fs::create_dir_all(&report)?;
        let width = document.design.as_ref().map(|design| design.line_width);
        let mut scope = Self::new(files, namespace, plan_id.into(), write_scope, width);
        scope.report_directory = Some(report);
        scope.baseline = baseline.map(Arc::new);
        Ok(scope)
    }

    /// Get the sole planning authoring root.
    pub(crate) fn directory(&self) -> PathBuf {
        self.files
            .authoring_directory(&self.session_id, &self.plan_id)
    }

    /// Locate the report independently of the revision's amendment draft.
    pub(crate) fn report_directory(&self) -> Option<&Path> {
        self.report_directory.as_deref()
    }

    /// Include this amendment in a resolved workspace policy without altering saved grants.
    pub(crate) fn include_amendment(&self, access: &mut crate::session::AccessPolicy) {
        if access.write_access == crate::session::WriteScope::Workspace
            && access.effective_write_roots.is_none()
        {
            for path in std::iter::once(self.directory()).chain(self.report_directory.clone()) {
                let directory = path.display().to_string();
                if !access.writable_directory.contains(&directory) {
                    access.writable_directory.push(directory);
                }
            }
        }
    }

    /// Prepare declarations before the task authority fences publication.
    pub(crate) fn prepare_capture<'a>(
        &'a self,
        path: &'a str,
    ) -> Result<impl FnOnce() -> Result<PathBuf> + 'a> {
        ensure!(
            self.write_scope != crate::session::WriteScope::Off,
            "planning file capture requires writes to be enabled"
        );
        self.files.prepare_capture(
            &self.session_id,
            &self.plan_id,
            path,
            self.baseline.as_deref(),
            self.capture_width
                .context("capture requires a declaration design")?,
        )
    }

    /// Get the captured original text for read-only comparison and restoration.
    pub(crate) fn baseline_path(&self, path: &str) -> PathBuf {
        self.files
            .plan_dir(&self.session_id, &self.plan_id)
            .join("baseline")
            .join(path)
    }

    /// Resolve a supported source for permission evaluation without reading its contents.
    pub(crate) fn source_path(&self, path: &str) -> Result<PathBuf> {
        design::validate_path(path)?;
        checked_destination(&dunce::canonicalize(&self.files.workspace)?, path)
    }

    /// Import the current editable tree without modifying either the draft or saved revision.
    pub(crate) fn snapshot(&self) -> Result<(PlanDocument, PlanDocument)> {
        let original = self
            .files
            .read_working_document(&self.session_id, &self.plan_id)?;
        let document =
            self.files
                .import_draft(&self.session_id, &original, Some(&self.files.analysis))?;
        Ok((original, document))
    }

    /// Extract all changed captures from the workspace snapshot for a submission retry.
    pub(crate) fn baseline_changes(
        &self,
        design: &DeclarationDesign,
        paths: &[String],
    ) -> Result<BaselineChanges> {
        let mut changes = BaselineChanges::default();
        for path in paths {
            let previous = design
                .baseline
                .get(path)
                .context("missing captured baseline")?;
            ResolutionDeadline::check()?;
            self.source_path(path)?;
            let source = workspace_source(&self.files.workspace, path)?;
            if source
                .as_ref()
                .is_some_and(|source| digest(source.as_bytes()) == previous.source_digest)
            {
                continue;
            }
            let current = source
                .map(|source| design.capture_baseline(path, &source).map(|(file, _)| file))
                .transpose()?;
            let text = current
                .as_ref()
                .map_or("", |file| file.editable_text.as_str());
            let diff = similar::TextDiff::from_lines(&previous.editable_text, text)
                .unified_diff()
                .header("previous baseline", "current baseline")
                .to_string();
            changes.report.push_str(&format!("\n{path}\n"));
            if current.is_none() {
                changes
                    .report
                    .push_str("The captured file was removed from the workspace. Keeping its proposal will plan to create it again.\n");
            }
            if diff.is_empty() {
                changes.report.push_str("Source changed. No changes to captured declarations or configuration values.\n");
            } else {
                changes.report.push_str(&diff);
            }
            changes.files.insert(path.clone(), current);
        }
        Ok(changes)
    }

    /// Publish the refreshed capture records while preserving every editable proposal.
    pub(crate) fn baseline_refresh(
        &self,
        document: &PlanDocument,
        changes: &BaselineChanges,
    ) -> Result<()> {
        let gate = self
            .files
            .working_document_gate(&self.session_id, &self.plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
        self.files
            .authoring_capture_recover(&self.session_id, &self.plan_id)?;
        self.files
            .authoring_require_current(&self.session_id, document)?;
        self.files
            .captures(&self.session_id, &self.plan_id)
            .refresh(&changes.files)
    }

    /// Save a validated submission's exact authored inputs outside the editable directory.
    pub(crate) fn snapshot_save(&self, document: &PlanDocument) -> Result<String> {
        self.files
            .authoring_snapshot_save(&self.session_id, document)
    }

    /// Describe draft identity and inventory without exposing host-owned storage.
    pub(crate) fn status(&self) -> Result<String> {
        let original = self
            .files
            .read_working_document(&self.session_id, &self.plan_id)?;
        let snapshot = self.files.observe_draft(
            &self.session_id,
            &self.plan_id,
            Some(&self.files.analysis),
        )?;
        let previous = original
            .design
            .as_ref()
            .context("planning requires a declaration design")?;
        let dirty = previous.authoring_fingerprint.as_ref() != Some(&snapshot.fingerprint()?);
        let inputs = DraftInputs::parse(&snapshot.directory, snapshot.contents)?;
        let baseline = snapshot.baseline;
        let revision = if crate::history::state::database(&self.files.root).exists() {
            crate::history::ReadStore::current(&self.files.root)?
                .load_plan(&self.plan_id)?
                .filter(|plan| plan.session_id == self.session_id && plan.model_revision > 0)
                .map(|plan| plan.model_revision.to_string())
                .unwrap_or_else(|| "none".into())
        } else {
            "none".into()
        };
        let inventory = baseline
            .keys()
            .chain(inputs.proposals.keys())
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .map(|path| {
                let state = match (baseline.get(path), inputs.proposals.get(path)) {
                    (_, None) => "deletion",
                    (None, Some(_)) => "addition",
                    (Some(baseline), Some(proposed)) if &baseline.editable_text == proposed => {
                        "unchanged"
                    }
                    (Some(_), Some(_)) => "modified",
                };
                format!("  files/{path} ({state})")
            })
            .collect::<Vec<_>>()
            .join("\n");
        Ok(format!(
            "Plan {} | planning\nDirectory: {}\nSubmitted revision: {revision}\nDraft: {}\nProposal files:\n{inventory}",
            self.plan_id,
            self.directory().display(),
            if dirty {
                "changed since the saved snapshot"
            } else {
                "matches the saved snapshot"
            },
        ))
    }
}

/// Hold replacement capture evidence and the corresponding old-to-new diff until publication.
#[derive(Default)]
pub(crate) struct BaselineChanges {
    files: BTreeMap<String, Option<DeclarationFile>>,
    pub(crate) report: String,
}
