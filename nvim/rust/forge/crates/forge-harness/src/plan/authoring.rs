//! Own the editable planning directory separately from trusted capture and review records.

use super::{DeclarationFile, PlanArtifact, PlanDocument, PlanFileStore};
use anyhow::{Context, Result, ensure};
use super::capture_store::{CAPTURE, CaptureRecord};
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Component, Path, PathBuf};
use std::sync::Arc;

/// Name of the state directory that holds every session's plan authoring trees.
pub(crate) const AUTHORING_ROOT: &str = "plan-workspaces";

/// Get whether `path` lies in a plan authoring tree of this executable's state directory.
///
/// A planner writes its design and proposed files there rather than in the workspace, so a
/// count of the workspace files an exchange changed leaves these paths out.
pub(crate) fn is_authoring_path(path: &str) -> bool {
    authoring_suffix(&path.replace('\\', "/")).is_some()
}

/// Get the display path of a file in the owning session's editable plan workspace.
pub(crate) fn authoring_edit_label(path: &str, session_id: &str) -> Option<String> {
    let normalized = path.replace('\\', "/");
    let session = authoring_suffix(&normalized)?
        .strip_prefix(session_id)?
        .strip_prefix('/')?;
    if let Some(report) = session.strip_prefix("executions/") {
        let (id, name) = report.split_once('/')?;
        return (!id.is_empty() && name == "implementation.md")
            .then(|| format!("<session>/{name}"));
    }
    let plan = match session.strip_prefix("amendments/") {
        Some(amendment) => amendment.split_once('/')?.1,
        None => session,
    };
    let (plan_id, relative) = plan.split_once('/')?;
    if plan_id.is_empty() || !(relative.starts_with("docs/") || relative.starts_with("files/")) {
        return None;
    }
    Some(format!("<session>/{relative}"))
}

fn authoring_suffix(path: &str) -> Option<&str> {
    let marker = format!(
        "/state/v{}/{AUTHORING_ROOT}/",
        crate::storage::state::VERSION
    );
    path.split_once(&marker).map(|(_, suffix)| suffix)
}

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
            crate::checkpoint::CheckpointRecord,
            crate::storage::objects::ObjectStore,
        )>,
    >,
}

impl PlanAuthoringScope {
    pub(crate) fn analysis(&self) -> Arc<super::analysis::PlanAnalysisCache> {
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
            crate::checkpoint::CheckpointRecord,
            crate::storage::objects::ObjectStore,
        )>,
        write_scope: crate::session::WriteScope,
    ) -> Result<Self> {
        let document = files.read_submitted_document(session_id, plan_id, revision)?;
        let namespace = format!("{session_id}/amendments/{revision}");
        let gate = files.working_document_gate(&namespace, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("amendment gate poisoned"))?;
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
        super::design::validate_path(path)?;
        checked_destination(&dunce::canonicalize(&self.files.workspace)?, path)
    }

    /// Import the current editable tree without modifying either the draft or saved revision.
    pub(crate) fn snapshot(&self) -> Result<(PlanDocument, PlanDocument)> {
        let original = self
            .files
            .read_working_document(&self.session_id, &self.plan_id)?;
        let document = self.files.import_draft(
            &self.session_id,
            &original,
            Some(&self.files.analysis),
        )?;
        Ok((original, document))
    }

    /// Extract all changed captures from the workspace snapshot for a submission retry.
    pub(crate) fn baseline_changes(
        &self,
        design: &super::DeclarationDesign,
        paths: &[String],
    ) -> Result<BaselineChanges> {
        let mut changes = BaselineChanges::default();
        for path in paths {
            let previous = design
                .baseline
                .get(path)
                .context("missing captured baseline")?;
            super::resolution_deadline::ResolutionDeadline::check()?;
            self.source_path(path)?;
            let source = super::workspace_source(&self.files.workspace, path)?;
            if source
                .as_ref()
                .is_some_and(|source| super::digest(source.as_bytes()) == previous.source_digest)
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
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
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
        let original = self.files.read_working_document(&self.session_id, &self.plan_id)?;
        let snapshot = self.files.observe_draft(
            &self.session_id, &self.plan_id, Some(&self.files.analysis),
        )?;
        let previous = original.design.as_ref().context("planning requires a declaration design")?;
        let dirty = previous.authoring_fingerprint.as_ref() != Some(&snapshot.fingerprint()?);
        let inputs = DraftInputs::parse(&snapshot.directory, snapshot.contents)?;
        let baseline = snapshot.baseline;
        let revision = if crate::storage::state::database(&self.files.root).exists() {
            crate::storage::HistoryReader::current(&self.files.root)?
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

/// Carry one verified authored-file replacement into the recoverable artifact transaction.
pub(super) struct AuthoringFileImage {
    path: String,
    prior: Vec<u8>,
    target: Vec<u8>,
}

impl AuthoringFileImage {
    /// Consume the image into its relative path and original/replacement bytes.
    pub(super) fn into_parts(self) -> (String, Vec<u8>, Vec<u8>) {
        (self.path, self.prior, self.target)
    }
}

impl PlanFileStore {
    /// Rebuild read-only baseline copies from the committed records after an interrupted refresh.
    pub(crate) fn restore_baseline_copies(&self, session_id: &str, plan_id: &str) -> Result<()> {
        if !self.authoring_directory(session_id, plan_id).try_exists()? {
            return Ok(());
        }
        let gate = self.working_document_gate(session_id, plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        self.authoring_capture_recover(session_id, plan_id)?;
        let captures = self.captures(session_id, plan_id);
        let directory = self.plan_dir(session_id, plan_id);
        for (path, file) in &captures.all()? {
            let destination = checked_destination(&directory.join("baseline"), path)?;
            match fs::read(&destination) {
                Ok(bytes) if bytes == file.editable_text.as_bytes() => continue,
                Ok(_) => {}
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(error).with_context(|| format!("read baseline {path}")),
            }
            captures.copy(path, &file.editable_text)?;
        }
        Ok(())
    }

    /// Copy unfinished authoring inputs and capture evidence without linking writable files.
    pub(super) fn authoring_copy(
        &self,
        source_session_id: &str,
        source_plan_id: &str,
        target_session_id: &str,
        target: &PlanDocument,
    ) -> Result<()> {
        let source_root = self.authoring_directory(source_session_id, source_plan_id);
        if !source_root.try_exists()? {
            return Ok(());
        }
        let gate = self.working_document_gate(source_session_id, source_plan_id)?;
        let _guard = gate
            .lock()
            .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
        ensure!(
            !self
                .plan_dir(source_session_id, source_plan_id)
                .join(CAPTURE)
                .exists(),
            "recover the interrupted capture before forking its planning directory"
        );
        let source = directory_contents(&source_root)?;
        let baseline = self.captures(source_session_id, source_plan_id).all()?;
        self.create_draft(target_session_id, target, &baseline)?;
        let target_root = self.authoring_directory(target_session_id, &target.plan_id);
        for path in directory_contents(&target_root)?.keys() {
            if !source.contains_key(path) {
                fs::remove_file(checked_destination(&target_root, path)?)?;
            }
        }
        for (path, text) in &source {
            let destination = checked_destination(&target_root, path)?;
            fs::create_dir_all(
                destination
                    .parent()
                    .context("forked proposal has no parent")?,
            )?;
            super::write_text_atomically(&destination, text)?;
        }
        ensure!(
            directory_contents(&source_root)? == source,
            "source planning directory changed during fork"
        );
        Ok(())
    }

    /// Locate the writable report draft for a single execution across its amendments.
    pub(crate) fn report_directory(&self, session_id: &str, execution_id: &str) -> PathBuf {
        self.authoring_directory(session_id, "executions").join(execution_id)
    }

    /// Get the authoring root, which contains no host-owned metadata or snapshots.
    pub(crate) fn authoring_directory(&self, session_id: &str, plan_id: &str) -> PathBuf {
        self.state_root
            .join(AUTHORING_ROOT)
            .join(session_id)
            .join(plan_id)
    }

    /// Detect saved design content beyond the files generated for a new plan.
    pub(crate) fn authoring_has_draft(&self, session_id: &str, plan_id: &str) -> Result<bool> {
        let directory = self.authoring_directory(session_id, plan_id);
        if !directory.try_exists()? {
            return Ok(false);
        }
        let contents = self.observe_contents(session_id, plan_id, &directory, Some(&self.analysis))?;
        for artifact in [
            PlanArtifact::Overview,
            PlanArtifact::Flows,
            PlanArtifact::Tests,
            PlanArtifact::Walkthrough,
        ] {
            let path = artifact_file(artifact)?;
            if contents.get(&path).is_some_and(|text| {
                let text = text.trim();
                !text.is_empty() && (artifact != PlanArtifact::Walkthrough || text != "[]")
            }) {
                return Ok(true);
            }
        }
        let baseline = self.captures(session_id, plan_id).baseline(Some(&self.analysis))?;
        let changed_proposal = contents.iter().any(|(path, text)| {
            path.strip_prefix("files/").is_some_and(|path| {
                baseline
                    .get(path)
                    .is_none_or(|file| file.editable_text != *text)
            })
        });
        let planned_deletion = baseline
            .keys()
            .any(|path| !contents.contains_key(&format!("files/{path}")));
        Ok(changed_proposal || planned_deletion)
    }

    /// Remove the editable tree of a rejected plan while retaining submitted revisions.
    pub(crate) fn authoring_remove(&self, session_id: &str, plan_id: &str) -> Result<()> {
        let directory = self.authoring_directory(session_id, plan_id);
        match std::fs::remove_dir_all(&directory) {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
            Err(error) => {
                Err(error).with_context(|| format!("remove plan workspace {}", directory.display()))
            }
        }
    }

    /// Create the initial editable tree without replacing an existing draft.
    pub(crate) fn authoring_create(&self, session_id: &str, document: &PlanDocument) -> Result<()> {
        let Some(design) = &document.design else {
            return Ok(());
        };
        self.create_draft(session_id, document, &design.baseline)
    }

    fn create_draft(
        &self,
        session_id: &str,
        document: &PlanDocument,
        baseline: &BTreeMap<String, DeclarationFile>,
    ) -> Result<()> {
        let design = document.design.as_ref().context("draft requires a design")?;
        let destination = self.authoring_directory(session_id, &document.plan_id);
        ensure!(
            !destination.exists(),
            "planning directory already exists: {}",
            destination.display()
        );
        let parent = destination
            .parent()
            .context("planning directory has no parent")?;
        fs::create_dir_all(parent)?;
        let temporary = tempfile::Builder::new()
            .prefix("creating-")
            .tempdir_in(parent)?;
        let directory = temporary.path();
        fs::create_dir_all(directory.join("docs"))?;
        fs::create_dir_all(directory.join("files"))?;
        for artifact in PlanArtifact::AUTHORED {
            super::write_text_atomically(
                &directory.join(artifact_file(artifact)?),
                &super::design_artifact_text(artifact, &document.title, design)?,
            )?;
        }
        for (path, text) in &design.proposed_source {
            let destination = checked_destination(&directory.join("files"), path)?;
            fs::create_dir_all(destination.parent().context("proposal has no parent")?)?;
            super::write_text_atomically(&destination, text)?;
        }
        self.captures(session_id, &document.plan_id).seed(baseline)?;
        fs::rename(directory, destination)?;
        self.authoring_progress(session_id, document)?;
        Ok(())
    }

    /// Observe ordinary file progress once and determine whether review needs resubmission.
    pub(crate) fn authoring_progress(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<(bool, bool)> {
        let directory = self.authoring_directory(session_id, &document.plan_id);
        if !directory.try_exists()? {
            ensure!(
                document
                    .design
                    .as_ref()
                    .is_none_or(|design| design.authoring_fingerprint.is_none()),
                "submitted planning directory is missing"
            );
            return Ok((false, false));
        }
        let fingerprint = self.observe_draft(session_id, &document.plan_id, Some(&self.analysis))?
            .fingerprint()?;
        let path = self
            .plan_dir(session_id, &document.plan_id)
            .join("draft-observation.json");
        let previous: Option<String> = match fs::read(&path) {
            Ok(bytes) => Some(super::codec::from_slice(&bytes)?),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
            Err(error) => return Err(error).context("read planning progress"),
        };
        let changed = previous.as_ref() != Some(&fingerprint);
        if changed {
            super::write_json_atomically(&path, &fingerprint)?;
        }
        let dirty = document
            .design
            .as_ref()
            .and_then(|design| design.authoring_fingerprint.as_ref())
            != Some(&fingerprint);
        Ok((changed, dirty))
    }

    /// Read immutable amendment evidence or extract the current workspace file off the gates.
    fn prepare_capture<'a>(
        &'a self,
        session_id: &'a str,
        plan_id: &'a str,
        path: &'a str,
        checkpoint: Option<&(
            crate::checkpoint::CheckpointRecord,
            crate::storage::objects::ObjectStore,
        )>,
        width: usize,
    ) -> Result<impl FnOnce() -> Result<PathBuf> + 'a> {
        super::design::validate_path(path)?;
        let from_workspace = checkpoint.is_none();
        let captures = self.captures(session_id, plan_id);
        let candidate = if captures.get(path)?.is_some() {
            None
        } else {
            let root = self.authoring_directory(session_id, plan_id).join("files");
            ensure!(
                !checked_destination(&root, path)?.try_exists()?
                    || self.plan_dir(session_id, plan_id).join(CAPTURE).try_exists()?,
                "{path}: an uncaptured proposal already exists; capture never overwrites it"
            );
            let source = if let Some((snapshot, objects)) = checkpoint {
                String::from_utf8(snapshot.read(objects, path)?.with_context(|| {
                    format!(
                        "{path}: absent from implementation baseline. Add its proposal as a new file"
                    )
                })?)?
            } else {
                let source = checked_destination(&dunce::canonicalize(&self.workspace)?, path)?;
                ensure!(
                    fs::symlink_metadata(&source)?.is_file(),
                    "{path}: capture requires a regular source file"
                );
                fs::read_to_string(source).with_context(|| format!("read capture source {path}"))?
            };
            Some(super::DeclarationDesign::capture_file(path, &source, width)?)
        };
        Ok(move || {
            // Only immutable bytes may precede the plan lock. If publication loses a race,
            // the idle collector can reclaim any unreferenced object.
            let prepared = candidate.as_ref().map(|file| captures.record(path, file)).transpose()?;
            let gate = self.working_document_gate(session_id, plan_id)?;
            let _guard = gate
                .lock()
                .map_err(|_| anyhow::anyhow!("plan mutation gate poisoned"))?;
            self.authoring_capture_recover(session_id, plan_id)?;
            let existing = captures.get(path)?;
            let digest = existing
                .as_ref()
                .map(|record| &record.source_digest)
                .or_else(|| candidate.as_ref().map(|file| &file.source_digest))
                .context("capture changed during preparation, retry capture")?;
            if from_workspace {
                let source = checked_destination(&dunce::canonicalize(&self.workspace)?, path)?;
                ensure!(
                    fs::symlink_metadata(&source)?.is_file()
                        && super::digest(&fs::read(source)?) == *digest,
                    "{path}: repository source changed since capture; the original baseline was preserved"
                );
            }
            let root = self.authoring_directory(session_id, plan_id).join("files");
            let destination = checked_destination(&root, path)?;
            if existing.is_none() {
                ensure!(
                    !destination.try_exists()?,
                    "{path}: an uncaptured proposal already exists; capture never overwrites it"
                );
                let file = candidate.context("missing prepared capture")?;
                let journal = prepared.context("missing prepared capture record")?;
                let directory = self.plan_dir(session_id, plan_id);
                super::write_json_atomically(&directory.join(CAPTURE), &journal)?;
                self.publish_capture(session_id, plan_id, journal, &file.editable_text)?;
            }
            Ok(destination)
        })
    }

    /// Finish only the identified capture, refusing to overwrite newer ordinary edits.
    fn authoring_capture_recover(&self, session_id: &str, plan_id: &str) -> Result<()> {
        let directory = self.plan_dir(session_id, plan_id);
        let journal_path = directory.join(CAPTURE);
        self.captures(session_id, plan_id).recover_refresh()?;
        let journal: CaptureRecord = match fs::read(&journal_path) {
            Ok(bytes) => super::codec::from_slice(&bytes)?,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(()),
            Err(error) => return Err(error).context("read capture recovery"),
        };
        if let Some(committed) = self.captures(session_id, plan_id).get(&journal.path)? {
            ensure!(committed == journal, "conflicting committed capture for {}", journal.path);
            // Publication succeeded before cleanup. A later edit or deletion belongs to the user.
            return Ok(fs::remove_file(journal_path)?);
        }
        let file = journal.load(&self.objects)?;
        self.publish_capture(session_id, plan_id, journal, &file.editable_text)
    }

    fn publish_capture(
        &self,
        session_id: &str,
        plan_id: &str,
        journal: CaptureRecord,
        editable: &str,
    ) -> Result<()> {
        let directory = self.plan_dir(session_id, plan_id);
        let destination = checked_destination(
            &self.authoring_directory(session_id, plan_id).join("files"),
            &journal.path,
        )?;
        fs::create_dir_all(destination.parent().context("proposal has no parent")?)?;
        if destination.try_exists()? {
            ensure!(
                fs::read_to_string(&destination)? == editable,
                "{}: interrupted capture conflicts with a newer proposal",
                journal.path
            );
        } else {
            use std::io::Write;
            let mut file = fs::OpenOptions::new()
                .create_new(true)
                .write(true)
                .open(&destination)?;
            file.write_all(editable.as_bytes())?;
            file.sync_all()?;
            self.analysis.remember_write(&destination, &file, editable);
        }
        self.captures(session_id, plan_id).publish(&journal, editable)?;
        fs::remove_file(directory.join(CAPTURE))?;
        Ok(())
    }

    /// Read every editable input and bind its raw bytes to a deterministic fingerprint.
    pub(crate) fn authoring_import(
        &self,
        session_id: &str,
        original: &PlanDocument,
    ) -> Result<PlanDocument> {
        self.import_draft(session_id, original, None)
    }

    fn observe_contents(
        &self,
        session_id: &str,
        plan_id: &str,
        directory: &Path,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<BTreeMap<String, String>> {
        ensure!(
            !self
                .plan_dir(session_id, plan_id)
                .join(CAPTURE)
                .exists(),
            "an interrupted capture must recover before the planning directory can be submitted"
        );
        read_directory(directory, cache)
    }

    fn observe_draft(
        &self,
        session_id: &str,
        plan_id: &str,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<DraftSnapshot> {
        let directory = self.authoring_directory(session_id, plan_id);
        let contents = self.observe_contents(session_id, plan_id, &directory, cache)?;
        let baseline = self.captures(session_id, plan_id).baseline(cache)?;
        Ok(DraftSnapshot { directory, contents, baseline })
    }

    fn import_draft(
        &self,
        session_id: &str,
        original: &PlanDocument,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<PlanDocument> {
        let snapshot = self.observe_draft(session_id, &original.plan_id, cache)?;
        let fingerprint = snapshot.fingerprint()?;
        let baseline = snapshot.baseline;
        let DraftInputs { artifacts, proposals } =
            DraftInputs::parse(&snapshot.directory, snapshot.contents)?;
        let previous = original
            .design
            .as_ref()
            .context("planning requires a declaration design")?;
        let unchanged = previous.authoring_fingerprint.as_ref() == Some(&fingerprint);
        let mut design = super::DeclarationDesign {
            submission_warnings: previous.submission_warnings.clone(),
            authoring_fingerprint: Some(fingerprint),
            check_preview: previous.check_preview.clone(),
            check_preview_source: previous.check_preview_source.clone(),
            check_configuration: previous.check_configuration.clone(),
            cargo_lock: previous.cargo_lock.clone(),
            document: previous.document.clone(),
            artifact_text: artifacts,
            line_width: previous.line_width,
            baseline,
            moved: BTreeMap::new(),
            baseline_calls: BTreeMap::new(),
            proposed_source: proposals,
            parsed: None,
        };
        if !design.artifact_text.contains_key(PlanArtifact::Walkthrough.path()) {
            design.document.walkthrough.clear();
        }
        let title = super::design_artifact::overview_title(
            &design.artifact_text[PlanArtifact::Overview.path()],
        )
        .unwrap_or(&original.title)
        .to_owned();
        let version = if unchanged {
            original.version
        } else {
            original
                .version
                .checked_add(1)
                .context("plan version exhausted")?
        };
        Ok(PlanDocument {
            schema_version: original.schema_version,
            version,
            plan_id: original.plan_id.clone(),
            title,
            prompt: original.prompt.clone(),
            overview: original.overview.clone(),
            design: Some(design),
            usage: original.usage.clone(),
            entity_changes: original.entity_changes.clone(),
            dependencies: original.dependencies.clone(),
            flows: original.flows.clone(),
            stages: original.stages.clone(),
            assumptions: original.assumptions.clone(),
        })
    }

    /// Preserve exact validated authored inputs in a host-owned immutable snapshot.
    pub(crate) fn authoring_snapshot_save(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<String> {
        self.authoring_require_current(session_id, document)?;
        let fingerprint = super::digest(&super::codec::to_vec(document)?);
        let directory = self
            .plan_dir(session_id, &document.plan_id)
            .join("authoring-snapshots")
            .join(&fingerprint);
        if directory.try_exists()? {
            let saved: PlanDocument =
                super::codec::from_slice(&fs::read(directory.join("document.json"))?)?;
            ensure!(
                saved == *document,
                "snapshot identity was reused for different content"
            );
            return Ok(fingerprint);
        }
        let parent = directory.parent().context("snapshot has no parent")?;
        fs::create_dir_all(parent)?;
        let staging = tempfile::Builder::new()
            .prefix("pending-")
            .tempdir_in(parent)?;
        let temporary = staging.path();
        let design = document
            .design
            .as_ref()
            .context("snapshot requires semantic structure")?;
        for artifact in PlanArtifact::AUTHORED {
            let path = temporary.join(artifact_file(artifact)?);
            if artifact == PlanArtifact::Walkthrough
                && !design.artifact_text.contains_key(artifact.path())
            {
                continue;
            }
            fs::create_dir_all(path.parent().context("artifact has no parent")?)?;
            super::write_text_atomically(&path, &design.artifact_text[artifact.path()])?;
        }
        fs::create_dir_all(temporary.join("files"))?;
        for (path, text) in &design.proposed_source {
            let path = checked_destination(&temporary.join("files"), path)?;
            fs::create_dir_all(path.parent().context("snapshot file has no parent")?)?;
            super::write_text_atomically(&path, text)?;
        }
        super::write_json_atomically(&temporary.join("document.json"), document)?;
        self.authoring_require_current(session_id, document)?;
        fs::rename(temporary, directory)?;
        Ok(fingerprint)
    }

    /// Load only a host-owned snapshot addressed by a verified content digest.
    pub(crate) fn authoring_snapshot_read(
        &self,
        session_id: &str,
        plan_id: &str,
        fingerprint: &str,
    ) -> Result<PlanDocument> {
        ensure!(
            fingerprint.len() == 64 && fingerprint.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "invalid authoring snapshot identity"
        );
        let path = self
            .plan_dir(session_id, plan_id)
            .join("authoring-snapshots")
            .join(fingerprint)
            .join("document.json");
        let document: PlanDocument = super::codec::from_slice(&fs::read(path)?)?;
        ensure!(
            document.plan_id == plan_id
                && super::digest(&super::codec::to_vec(&document)?) == fingerprint,
            "authoring snapshot belongs to another submission"
        );
        self.authoring_require_current(session_id, &document)?;
        Ok(document)
    }

    /// Reject acceptance or publication when editable bytes no longer match their snapshot.
    pub(crate) fn authoring_require_current(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<()> {
        let Some(expected) = document
            .design
            .as_ref()
            .and_then(|design| design.authoring_fingerprint.as_ref())
        else {
            return Ok(());
        };
        let current = self.observe_draft(session_id, &document.plan_id, None)?;
        let fingerprint = current.fingerprint()?;
        DraftInputs::parse(&current.directory, current.contents)?;
        ensure!(
            &fingerprint == expected,
            "planning directory changed; submit the current draft before review or acceptance"
        );
        Ok(())
    }

    /// Bind reviewer edits to raw authored files without replacing concurrent ordinary edits.
    pub(super) fn authoring_review_prepare(
        &self,
        session_id: &str,
        document: &mut PlanDocument,
    ) -> Result<()> {
        let Some(fingerprint) = document
            .design
            .as_ref()
            .and_then(|design| design.authoring_fingerprint.clone())
        else {
            return Ok(());
        };
        let original = self.read_working_document(session_id, &document.plan_id)?;
        if original
            .design
            .as_ref()
            .and_then(|design| design.authoring_fingerprint.as_ref())
            != Some(&fingerprint)
        {
            self.authoring_require_current(session_id, document)?;
            return Ok(());
        }
        self.authoring_require_current(session_id, &original)?;
        let walkthrough_exists = self
            .authoring_directory(session_id, &document.plan_id)
            .join(artifact_file(PlanArtifact::Walkthrough)?)
            .try_exists()?;
        let inventory = authored_inputs(document, walkthrough_exists)?;
        let design = document
            .design
            .as_mut()
            .context("review requires semantic structure")?;
        design.authoring_fingerprint = Some(authoring_fingerprint(&inventory, &design.baseline)?);
        Ok(())
    }

    /// Prepare file images for the existing recoverable review transaction.
    pub(super) fn authoring_review_images(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<Vec<AuthoringFileImage>> {
        if document
            .design
            .as_ref()
            .is_none_or(|design| design.authoring_fingerprint.is_none())
        {
            return Ok(Vec::new());
        }
        let original = self.read_working_document(session_id, &document.plan_id)?;
        let root = self.authoring_directory(session_id, &document.plan_id);
        let current = directory_contents(&root)?;
        let desired = authored_inputs(
            document,
            current.contains_key(&artifact_file(PlanArtifact::Walkthrough)?),
        )?;
        let current_fingerprint = authoring_fingerprint(
            &current,
            &self.captures(session_id, &document.plan_id).all()?,
        )?;
        ensure!(
            [&original, document].into_iter().any(|candidate| candidate
                .design
                .as_ref()
                .and_then(|design| design.authoring_fingerprint.as_ref())
                == Some(&current_fingerprint)),
            "planning directory changed before the reviewer edit"
        );
        ensure!(
            current.keys().eq(desired.keys()),
            "review edits cannot silently add or remove proposal paths"
        );
        Ok(desired
            .into_iter()
            .filter_map(|(path, target)| {
                let prior = &current[&path];
                (prior != &target).then(|| AuthoringFileImage {
                    path,
                    prior: prior.as_bytes().to_vec(),
                    target: target.into_bytes(),
                })
            })
            .collect())
    }
}

/// One observation of directory membership and trusted captures. Never reused across requests.
struct DraftSnapshot {
    directory: PathBuf,
    contents: BTreeMap<String, String>,
    baseline: BTreeMap<String, DeclarationFile>,
}

impl DraftSnapshot {
    fn fingerprint(&self) -> Result<String> {
        authoring_fingerprint(&self.contents, &self.baseline)
    }
}

struct DraftInputs {
    artifacts: BTreeMap<String, String>,
    proposals: BTreeMap<String, String>,
}

impl DraftInputs {
    fn parse(directory: &Path, mut inventory: BTreeMap<String, String>) -> Result<Self> {
        let mut artifacts = BTreeMap::new();
        let mut proposals = BTreeMap::new();
        for artifact in PlanArtifact::AUTHORED {
            super::resolution_deadline::ResolutionDeadline::check()?;
            let relative = artifact_file(artifact)?;
            if artifact == PlanArtifact::Walkthrough && !inventory.contains_key(&relative) {
                continue;
            }
            let text = inventory.remove(&relative).with_context(|| {
                format!(
                    "{}: required planning artifact is missing",
                    directory.join(&relative).display()
                )
            })?;
            let text = if text.contains('\r') {
                super::design_artifact::lf_line_endings(&text)
            } else {
                text
            };
            artifacts.insert(artifact.path().into(), text);
        }
        for (path, text) in inventory {
            super::resolution_deadline::ResolutionDeadline::check()?;
            let relative = path.strip_prefix("files/").with_context(|| {
                format!(
                    "{path}: only authored docs and proposed files belong in the planning directory"
                )
            })?;
            super::design::validate_path(relative)?;
            proposals.insert(relative.into(), text);
        }
        Ok(Self { artifacts, proposals })
    }
}

/// Fingerprint what the planner authored: each file's text with LF line endings, and the
/// captured baselines.
///
/// Providers on Windows may write CRLF files, and Harness rewrites the directory in its own LF
/// form, so raw bytes would differ while the plan stays the same. Every side of the comparison,
/// submission, settlement, and review, uses this one form.
fn authoring_fingerprint(
    inventory: &BTreeMap<String, String>,
    baseline: &BTreeMap<String, DeclarationFile>,
) -> Result<String> {
    let authored = inventory
        .iter()
        .map(|(path, text)| {
            let text = if text.contains('\r') {
                Cow::Owned(super::design_artifact::lf_line_endings(text))
            } else {
                Cow::Borrowed(text.as_str())
            };
            (path, text)
        })
        .collect::<BTreeMap<_, _>>();
    Ok(super::digest(&super::codec::to_vec(&(
        &authored, baseline,
    ))?))
}

/// Render only authored inputs, preserving text overrides and keeping host data outside the draft.
fn authored_inputs(
    document: &PlanDocument,
    walkthrough_exists: bool,
) -> Result<BTreeMap<String, String>> {
    let design = document
        .design
        .as_ref()
        .context("authoring requires semantic structure")?;
    let mut inputs = BTreeMap::new();
    for artifact in PlanArtifact::AUTHORED {
        if artifact == PlanArtifact::Walkthrough
            && !walkthrough_exists
            && design.document.walkthrough.is_empty()
        {
            continue;
        }
        inputs.insert(
            artifact_file(artifact)?,
            super::design_artifact_text(artifact, &document.title, design)?,
        );
    }
    inputs.extend(
        design
            .proposed_source
            .iter()
            .map(|(path, text)| (format!("files/{path}"), text.clone())),
    );
    Ok(inputs)
}

/// Map a planning artifact to its editable path.
fn artifact_file(artifact: PlanArtifact) -> Result<String> {
    ensure!(
        artifact.authored(),
        "execution artifacts are not planning files"
    );
    Ok(format!(
        "docs/{}",
        artifact.path().trim_start_matches("plan:")
    ))
}

/// Resolve a portable relative file path without traversing links.
pub(super) fn checked_destination(root: &Path, relative: &str) -> Result<PathBuf> {
    ensure!(
        !relative.is_empty() && !relative.contains(['\\', ':']),
        "invalid relative planning path: {relative}"
    );
    let path = Path::new(relative);
    ensure!(
        path.components()
            .all(|component| matches!(component, Component::Normal(_))),
        "planning paths must be repository-relative without traversal: {relative}"
    );
    let mut resolved = root.to_path_buf();
    for ancestor in root.ancestors() {
        match fs::symlink_metadata(ancestor) {
            Ok(metadata) => ensure!(
                !metadata.file_type().is_symlink(),
                "planning root traverses a symbolic link: {}",
                ancestor.display()
            ),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(error).context("inspect planning root"),
        }
    }
    for component in path.components() {
        resolved.push(component);
        match fs::symlink_metadata(&resolved) {
            Ok(metadata) => ensure!(
                !metadata.file_type().is_symlink(),
                "planning path traverses a symbolic link: {}",
                resolved.display()
            ),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => {
                return Err(error).with_context(|| format!("inspect {}", resolved.display()));
            }
        }
    }
    let root = crate::permissions::directory::resolve_path(root, root)?;
    let resolved = crate::permissions::directory::resolve_path(&resolved, &root)?;
    ensure!(
        crate::permissions::matcher::path_starts_with(&resolved, &root),
        "planning path escapes its owning directory: {relative}"
    );
    Ok(resolved)
}

/// Inventory all regular files, rejecting unsupported entries rather than silently skipping them.
fn directory_contents(root: &Path) -> Result<BTreeMap<String, String>> {
    read_directory(root, None)
}

fn read_directory(
    root: &Path,
    cache: Option<&super::analysis::PlanAnalysisCache>,
) -> Result<BTreeMap<String, String>> {
    ensure!(
        fs::symlink_metadata(root)?.is_dir(),
        "planning directory is missing or not a directory"
    );
    let mut pending = vec![root.to_path_buf()];
    let mut contents = BTreeMap::new();
    while let Some(directory) = pending.pop() {
        for entry in fs::read_dir(&directory)? {
            super::resolution_deadline::ResolutionDeadline::check()?;
            let entry = entry?;
            let path = entry.path();
            let relative = path
                .strip_prefix(root)?
                .components()
                .map(|component| {
                    component
                        .as_os_str()
                        .to_str()
                        .context("planning path is not UTF-8")
                })
                .collect::<Result<Vec<_>>>()?
                .join("/");
            ensure!(
                relative == "docs"
                    || relative == "files"
                    || relative.starts_with("docs/")
                    || relative.starts_with("files/"),
                "{relative}: planning directory contains only docs/ and files/"
            );
            let path = checked_destination(root, &relative)?;
            let kind = entry.file_type()?;
            if kind.is_dir() {
                ensure!(
                    !relative.starts_with("docs/"),
                    "{relative}: design artifacts cannot be nested"
                );
                pending.push(path);
            } else {
                ensure!(
                    kind.is_file(),
                    "{relative}: planning inputs must be regular files"
                );
                contents.insert(
                    relative,
                    match cache {
                        Some(cache) => cache.read_draft(&path),
                        None => fs::read_to_string(&path).map_err(anyhow::Error::from),
                    }
                    .with_context(|| format!("read {}", path.display()))?,
                );
            }
        }
    }
    ensure!(
        root.join("docs").is_dir() && root.join("files").is_dir(),
        "planning directory requires docs/ and files/"
    );
    Ok(contents)
}

impl PlanFileStore {
    /// Read the inline review comments saved on the reviewed working document.
    ///
    /// Every acceptance source reads them here: a decision from the review, automatic
    /// acceptance, and the continuation after acceptance questions. A saved comment turns the
    /// acceptance into a revision first. Questions and blank comments are not revision feedback,
    /// and a follow-up carries its conversation so the planner sees what it answers.
    pub(crate) fn saved_review_comments(
        &self,
        reviewed: &super::review_source::PlanReviewSource,
    ) -> Result<Vec<super::PlanAnnotationInput>> {
        let mut store = super::review_annotation::ReviewAnnotationStore::open(
            reviewed.path.with_extension("json"),
            reviewed.saved_digest.clone(),
        )?;
        if reviewed.document.design.is_some() {
            store.reanchor(&reviewed.rendered.navigation)?;
        }
        store
            .annotation()
            .iter()
            .filter(|annotation| {
                !annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty()
            })
            .map(|annotation| store.feedback_input(annotation))
            .collect()
    }
}

/// Capture real workspace evidence for an authoring fixture before admitting its task.
#[cfg(test)]
pub(crate) fn capture_fixture_source(
    files: &PlanFileStore,
    session_id: &str,
    plan_id: &str,
    path: &str,
) -> Result<()> {
    let design = files.read_working_document(session_id, plan_id)?.design.unwrap();
    files.prepare_capture(session_id, plan_id, path, None, design.line_width)?()?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve the uploaded Markdown in review and reject a whitespace-only draft.
    #[tokio::test]
    async fn overview_needs_only_non_whitespace_text() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let plan = files
            .prepare_entry("session", "Write a plan.".into(), None, 1)?
            .record;
        let overview = files
            .authoring_directory("session", &plan.id)
            .join("docs/overview.md");
        let original = files.read_working_document("session", &plan.id)?;
        for text in [
            " \t\n",
            "Free-form text.",
            "# Authored title\n\n## Design\nDesign first.\n\n## Anything\nNotes.\n\n## Anything\nMore notes.\n\n```text\n## Objective\n```\n\n## Background\nBackground last.\n\n## Manual checks\n- Open the view.\n",
        ] {
            fs::write(&overview, text)?;
            let document = files.authoring_import("session", &original)?;
            let design = document.design.unwrap();
            let result = design.validated(root.path(), &document.title).await;
            if text.trim().is_empty() {
                assert!(
                    result
                        .err()
                        .context("blank overview passed")?
                        .to_string()
                        .contains("non-whitespace")
                );
            } else {
                let mut submitted = original.clone();
                submitted.title = document.title;
                submitted.design = Some(result?.into_design());
                submitted.validate_for_submission()?;
                let rendered = files.render_review(&submitted)?;
                assert!(rendered.markdown.starts_with(text));
                assert!(!rendered.markdown.contains("None specified."));
                assert_eq!(
                    rendered.markdown.matches("## Manual checks").count(),
                    usize::from(text.contains("## Manual checks"))
                );
                assert!(
                    rendered
                        .markdown
                        .lines()
                        .any(|line| line.trim() == "Checks")
                );
                let (blocks, targets) = super::super::design_review::project(
                    &submitted,
                    &Default::default(),
                    super::super::design_review::ReviewAnnotationView {
                        annotation: &[],
                        revision: &Default::default(),
                        focused: None,
                    },
                    &Default::default(),
                    None,
                    None,
                    super::super::design_review::ReviewSelection {
                        filter: Default::default(),
                        revealed: &Default::default(),
                        body: None,
                    },
                )?;
                for (index, _) in text.lines().enumerate() {
                    let id = format!("plan:metadata:overview_markdown:{index}");
                    let block = blocks
                        .iter()
                        .find(|block| block.id.0 == id)
                        .with_context(|| format!("missing overview block {id}"))?;
                    assert!(
                        block
                            .metadata
                            .target
                            .iter()
                            .any(|target| { targets[&target.id].line as usize == index + 1 }),
                        "overview block {id} has no authored line anchor"
                    );
                }
                if text.starts_with("# Authored title") {
                    assert_eq!(blocks[0].text.row(0), Some("Authored title"));
                    assert!(
                        blocks[0]
                            .metadata
                            .decoration
                            .iter()
                            .any(|span| span.capture == "RenderMarkdownH1")
                    );
                }
                if let Some(fenced_heading) = blocks
                    .iter()
                    .find(|block| block.text.row(0) == Some("## Objective"))
                {
                    assert!(
                        fenced_heading
                            .metadata
                            .decoration
                            .iter()
                            .any(|decoration| decoration.capture == "RenderMarkdownCode")
                    );
                }
                let design = submitted
                    .design
                    .as_ref()
                    .context("missing submitted design")?;
                let (reverted, title) = design.patch(
                    root.path(),
                    &Default::default(),
                    "*** Begin Patch\n*** Add File: plan:overview.md\n+Temporary text.\n*** Revert File: plan:overview.md\n*** End Patch",
                    &submitted.title,
                )?;
                assert_eq!(
                    super::super::design_artifact_text(PlanArtifact::Overview, &title, &reverted,)?,
                    text
                );
            }
        }
        Ok(())
    }

    /// Reassess source evidence for a new plan without discarding the seeded proposal.
    #[test]
    fn replanned_files_capture_current_sources_without_overwriting_proposals() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        fs::write(
            temporary.path().join("source.rs"),
            "pub fn source() { previous(); }\n",
        )?;
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let first = files.prepare_entry("session", "Revise source.".into(), None, 1)?;
        let overview = files
            .authoring_directory("session", &first.record.id)
            .join("docs/overview.md");
        assert_eq!(fs::read(&overview)?, b"");
        let authored = "# Source revision\n\n## Objective\nPreserve the caller contract.\n";
        fs::write(overview, authored)?;
        capture_fixture_source(&files, "session", &first.record.id, "source.rs")?;
        let proposed = "pub fn source();\nChange\n  + record_source()\n";
        fs::write(
            files
                .authoring_directory("session", &first.record.id)
                .join("files/source.rs"),
            proposed,
        )?;
        let mut seed = files.authoring_import(
            "session",
            &files.read_working_document("session", &first.record.id)?,
        )?;
        seed.plan_id = "replanned".into();
        seed.version = 1;
        let current = "pub fn source() { current(); }\n";
        fs::write(temporary.path().join("source.rs"), current)?;
        files.prepare_entry("session", "Reassess source.".into(), Some(seed), 2)?;
        assert_eq!(
            fs::read_to_string(
                files
                    .authoring_directory("session", "replanned")
                    .join("docs/overview.md")
            )?,
            authored
        );
        let replanned = files.authoring_import(
            "session",
            &files.read_working_document("session", "replanned")?,
        )?;
        let design = replanned.design.unwrap();
        assert_eq!(design.proposed_source["source.rs"], proposed);
        assert_eq!(
            design.baseline["source.rs"].source_digest,
            super::super::digest(current.as_bytes())
        );
        design.check_workspace(temporary.path())?;
        Ok(())
    }

    /// Measure comparable captures without a timing threshold. The assertion concerns
    /// content identity, independent of the filesystem and build configuration.
    #[test]
    fn capture_scaling_and_shared_declaration_identity() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let id = files.prepare_entry("session", "Capture.".into(), None, 1)?.record.id;
        let directory = files.plan_dir("session", &id).join("captures");
        let mut identity = None;
        let mut seed: Option<CaptureRecord> = None;
        for index in 1..=100 {
            let path = format!("source{index}.rs");
            if matches!(index, 1 | 10 | 50 | 100) {
                fs::write(root.path().join(&path), format!("pub fn same() -> u32 {{ {index} }}"))?;
                let start = std::time::Instant::now();
                files.prepare_capture("session", &id, &path, None, 80)?()?;
                let elapsed = start.elapsed();
                seed = files.captures("session", &id).get(&path)?;
                let record: serde_json::Value = super::super::codec::from_slice(
                    &fs::read(directory.join(format!("{path}.json")))?,
                )?;
                let object = record["declaration_object_id"].as_str().context("missing object")?;
                assert_eq!(identity.get_or_insert_with(|| object.to_owned()).as_str(), object);
                let start = std::time::Instant::now();
                let baseline = files.captures("session", &id).all()?;
                let read = start.elapsed();
                assert_eq!(baseline.len(), index);
                let bytes = super::super::codec::to_vec_pretty(&baseline)?;
                let comparison = root.path().join("comparison.json");
                fs::write(&comparison, bytes)?;
                let start = std::time::Instant::now();
                let decoded: BTreeMap<String, DeclarationFile> =
                    super::super::codec::from_slice(&fs::read(comparison)?)?;
                eprintln!("files={index} capture={elapsed:?} baseline={read:?} single_json={:?}", start.elapsed());
                assert_eq!(decoded.len(), index);
            } else {
                // Seed intervening records directly so setup doesn't perform 96 full
                // journaled publications just to measure the four selected positions.
                let record = seed.as_mut().context("missing capture fixture")?;
                record.path.clone_from(&path);
                fs::write(
                    directory.join(format!("{path}.json")),
                    super::super::codec::to_vec_pretty(record)?,
                )?;
            }
        }
        Ok(())
    }

    /// A single capture must not decode or rewrite another file's record or working design.
    #[test]
    fn capture_reads_only_the_requested_record() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let id = files.prepare_entry("session", "Capture.".into(), None, 1)?.record.id;
        let directory = files.plan_dir("session", &id);
        let first = directory.join("captures/first.rs.json");
        for path in ["first.rs", "second.rs"] {
            fs::write(root.path().join(path), "pub fn same() {}")?;
        }
        files.prepare_capture("session", &id, "first.rs", None, 80)?()?;
        let original = fs::read(&first)?;
        fs::write(&first, "unreadable record")?;
        fs::write(directory.join("working.json"), "unreadable design")?;
        files.prepare_capture("session", &id, "second.rs", None, 80)?()?;
        assert_eq!(fs::read_to_string(&first)?, "unreadable record");
        let captures = files.captures("session", &id);
        assert!(captures.all().is_err());
        fs::write(&first, original)?;
        assert_eq!(captures.all()?.len(), 2);
        assert!(!directory.join("capture-ledger.json").exists());
        Ok(())
    }

    /// Publication checks both inputs again after off-lock formatting.
    #[test]
    fn capture_rechecks_source_and_proposal_before_publication() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let id = files.prepare_entry("session", "Capture.".into(), None, 1)?.record.id;
        let source = root.path().join("source.rs");
        let proposal = files.authoring_directory("session", &id).join("files/source.rs");
        fs::write(&source, "pub fn original() {}")?;
        let publish = files.prepare_capture("session", &id, "source.rs", None, 80)?;
        fs::write(&source, "pub fn newer() {}")?;
        assert!(publish().unwrap_err().to_string().contains("source changed"));
        assert!(!proposal.exists());
        let publish = files.prepare_capture("session", &id, "source.rs", None, 80)?;
        fs::write(&proposal, "pub fn draft();")?;
        assert!(publish().unwrap_err().to_string().contains("uncaptured proposal"));
        assert_eq!(fs::read_to_string(proposal)?, "pub fn draft();");
        assert!(files.captures("session", &id).all()?.is_empty());
        Ok(())
    }

    /// Keep a fork's unfinished files independent and recover a precisely identified capture.
    #[test]
    fn interrupted_capture_and_fork_preserve_owned_files() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let prepared = files.prepare_entry("session", "Capture.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let original = files.read_working_document("session", &plan_id)?;
        let (baseline, _) = original
            .design
            .as_ref()
            .unwrap()
            .capture_baseline("source.rs", "pub fn original() {}\n")?;
        super::super::write_json_atomically(
            &files
                .plan_dir("session", &plan_id)
                .join(CAPTURE),
            &files.captures("session", &plan_id).record("source.rs", &baseline)?,
        )?;
        assert!(files.authoring_import("session", &original).is_err());
        files.authoring_capture_recover("session", &plan_id)?;
        let source_root = files.authoring_directory("session", &plan_id);
        fs::write(source_root.join("files/source.rs"), "pub fn changed();\n")?;
        // Simulate interruption after publication but before removing the journal.
        let directory = files.plan_dir("session", &plan_id);
        fs::copy(directory.join("captures/source.rs.json"), directory.join(CAPTURE))?;
        files.authoring_capture_recover("session", &plan_id)?;
        files.copy_plan("session", &plan_id, "fork", "fork-plan")?;
        let fork_root = files.authoring_directory("fork", "fork-plan");
        assert_eq!(
            fs::read_to_string(fork_root.join("files/source.rs"))?,
            "pub fn changed();\n"
        );
        fs::write(fork_root.join("files/source.rs"), "pub fn independent();\n")?;
        assert_eq!(
            fs::read_to_string(source_root.join("files/source.rs"))?,
            "pub fn changed();\n"
        );
        assert!(
            files
                .captures("fork", "fork-plan").all()?
                .contains_key("source.rs")
        );
        Ok(())
    }

    /// Restore the committed baseline after a refresh is interrupted before publication.
    #[test]
    fn interrupted_refresh_restores_copies_without_recreating_deleted_proposals() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        fs::write(root.path().join("source.rs"), "pub fn existing() {}\n")?;
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let plan = files
            .prepare_entry("session", "Revise the callable.".into(), None, 1)?
            .record;
        capture_fixture_source(&files, "session", &plan.id, "source.rs")?;
        let baseline = files
            .plan_dir("session", &plan.id)
            .join("baseline/source.rs");
        let committed = fs::read(&baseline)?;
        let proposal = files
            .authoring_directory("session", &plan.id)
            .join("files/source.rs");
        fs::remove_file(&proposal)?;
        let directory = files.plan_dir("session", &plan.id);
        let captures = files.captures("session", &plan.id);
        let undo = BTreeMap::from([("source.rs", captures.get("source.rs")?)]);
        super::super::write_json_atomically(&directory.join("refresh-recovery.json"), &undo)?;
        fs::remove_file(directory.join("captures/source.rs.json"))?;
        assert!(captures.all().is_err());
        fs::write(&baseline, "pub fn newer();\n")?;
        files.restore_baseline_copies("session", &plan.id)?;
        assert!(captures.all()?.contains_key("source.rs"));
        assert_eq!(fs::read(&baseline)?, committed);
        assert!(!proposal.exists());
        Ok(())
    }

    /// A planned-test deletion recomputes the check preview the tests feed and persists the full
    /// render of the edited document, so the review captured from the draft opens again.
    #[tokio::test]
    async fn deleted_test_leaves_a_draft_review_that_opens() -> Result<()> {
        use super::super::design_review::{self, ReviewAnnotationView, ReviewSelection};
        use forge_buffer::width::WidthProfile;

        let temporary = tempfile::tempdir()?;
        fs::write(
            temporary.path().join(".forge.json"),
            r#"{"checks":[{"name":"test","builtin":"rust-nextest"},{"name":"vitest","builtin":"vitest"}]}"#,
        )?;
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let prepared = files.prepare_entry("session", "Document a plan.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        fs::write(
            directory.join("docs/overview.md"),
            "# Plan\n\n## Objective\nKeep state.\n\n## Background\nNo changes yet.\n\n## Design\nRetain the public contract.\n",
        )?;
        fs::write(
            directory.join("docs/tests.md"),
            "## tests.rs\n- new `checks_state`: State stays independent.\n- new `checks_order`: Order stays stable.\n",
        )?;
        fs::write(
            directory.join("docs/checks.md"),
            concat!(
                r#"{"check":"test","operation":"run","select":{"type":"all"}}"#,
                "\n",
                r#"{"check":"vitest","operation":"run","select":{"type":"file","path":"packages/core-packages/core/tests/integration/src/layers/ParquetLayer.spec.ts"}}"#,
            ),
        )?;
        let original = files.read_working_document("session", &plan_id)?;
        let mut document = files.authoring_import("session", &original)?;
        let validated = document
            .design
            .as_ref()
            .unwrap()
            .validated(temporary.path(), &document.title)
            .await?;
        document.design = Some(validated.into_design());
        assert!(document.design.as_ref().unwrap().check_preview_current()?);
        let project_checks = |columns| -> Result<Vec<String>> {
            let (blocks, _) = design_review::project(
                &document,
                &WidthProfile {
                    columns,
                    ..WidthProfile::default()
                },
                ReviewAnnotationView {
                    annotation: &[],
                    revision: &Default::default(),
                    focused: None,
                },
                &Default::default(),
                None,
                None,
                ReviewSelection {
                    filter: Default::default(),
                    revealed: &Default::default(),
                    body: None,
                },
            )?;
            Ok(blocks
                .iter()
                .filter(|block| block.id.0.starts_with("plan:configured-checks:"))
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect())
        };
        let narrow = project_checks(68)?;
        assert_eq!(
            narrow[0].split('│').map(str::trim).collect::<Vec<_>>(),
            ["Stage", "Name", "Select"]
        );
        assert_eq!(narrow[2], "Test  │ test   │ All");
        assert_eq!(narrow[3], "Test  │ vitest │ File");
        assert_eq!(
            narrow[4],
            "      │        │   • …/integration/src/layers/ParquetLayer.spec.ts"
        );
        let wide = project_checks(120)?;
        assert!(wide[4].ends_with(
            "• packages/core-packages/core/tests/integration/src/layers/ParquetLayer.spec.ts"
        ));
        let (_, _, checksum) = files.submit_validated_document_revision_if_unchanged(
            "session",
            &plan_id,
            1,
            original.version,
            &original,
            document.clone(),
        )?;
        let (reviewed, _, checksum) = files
            .remove_tests(
                "session",
                &plan_id,
                document.version,
                &checksum,
                &[super::super::DesignTestSelection {
                    file: "tests.rs".into(),
                    name: "checks_state".into(),
                }],
                None,
            )
            .await?;
        assert!(reviewed.design.as_ref().unwrap().check_preview_current()?);
        assert_eq!(
            fs::read_to_string(files.plan_dir("session", &plan_id).join("working.md"))?,
            files.render_review(&reviewed)?.markdown
        );
        files.capture_review_source("session", &plan_id, None, &checksum)?;
        Ok(())
    }

    /// Reject edits to reviewed drafts instead of accepting an obsolete snapshot.
    #[tokio::test]
    async fn review_updates_authored_tests_without_overwriting_newer_edits() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let prepared = files.prepare_entry("session", "Document a plan.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        fs::write(
            directory.join("docs/overview.md"),
            "# Plan\n\n## Objective\nKeep state.\n\n## Background\nNo changes yet.\n\n## Design\nRetain the public contract.\n",
        )?;
        fs::write(
            directory.join("docs/tests.md"),
            "## tests.rs\n- new `checks_state`: State stays independent.\n",
        )?;
        let original = files.read_working_document("session", &plan_id)?;
        let mut document = files.authoring_import("session", &original)?;
        let validated = document
            .design
            .as_ref()
            .unwrap()
            .validated(temporary.path(), &document.title)
            .await?;
        document.design = Some(validated.into_design());
        let (_, _, checksum) = files.submit_validated_document_revision_if_unchanged(
            "session",
            &plan_id,
            1,
            original.version,
            &original,
            document.clone(),
        )?;
        assert_eq!(
            files.authoring_progress("session", &document)?,
            (true, false)
        );
        assert_eq!(
            files.authoring_progress("session", &document)?,
            (false, false)
        );
        let (reviewed, _, _) = files
            .remove_tests(
                "session",
                &plan_id,
                document.version,
                &checksum,
                &[super::super::DesignTestSelection {
                    file: "tests.rs".into(),
                    name: "checks_state".into(),
                }],
                None,
            )
            .await?;
        assert!(fs::read_to_string(directory.join("docs/tests.md"))?.is_empty());
        files.authoring_require_current("session", &reviewed)?;
        assert_eq!(
            files.authoring_progress("session", &reviewed)?,
            (true, false)
        );
        let mut edited = reviewed.clone();
        edited.version += 1;
        edited.design.as_mut().unwrap().artifact_text.insert(
            "plan:tests.md".into(),
            "## tests.rs\n- new `checks_state`: State stays independent.\n".into(),
        );
        files.authoring_review_prepare("session", &mut edited)?;
        let images = files.authoring_review_images("session", &edited)?;
        assert_eq!(images.len(), 1);
        assert_eq!(images[0].path, "docs/tests.md");
        fs::write(directory.join("docs/tests.md"), "newer ordinary edit\n")?;
        assert_eq!(
            files.authoring_progress("session", &reviewed)?,
            (true, true)
        );
        assert_eq!(
            files.authoring_progress("session", &reviewed)?,
            (false, true)
        );
        assert!(files.authoring_review_images("session", &edited).is_err());
        assert!(
            files
                .authoring_require_current("session", &reviewed)
                .is_err()
        );
        assert_eq!(
            files.read_submitted_document("session", &plan_id, 1)?,
            document
        );
        Ok(())
    }

    /// Exercise ordinary edits, deletion, restart, and capture without a virtual patch tool.
    #[test]
    fn capture_preserves_edits_and_deletions_across_restart() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        let workspace = temporary.path().join("repository");
        fs::create_dir_all(workspace.join("src"))?;
        crate::checks::configure_fixture(&workspace);
        fs::write(
            workspace.join("src/original.rs"),
            "/// Original callable.\npub fn original() {}\n",
        )?;
        let files = PlanFileStore::new(temporary.path().join("state-owner"), &workspace)?;
        let prepared = files.prepare_entry("session", "Revise the original.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        capture_fixture_source(&files, "session", &plan_id, "src/original.rs")?;
        let directory = files.authoring_directory("session", &plan_id);
        let path = directory.join("files/src/original.rs");
        fs::write(
            &path,
            "/// Original callable.\npub fn original();\nChange\n  + record_source_identity()\n",
        )?;
        capture_fixture_source(&files, "session", &plan_id, "src/original.rs")?;
        assert!(fs::read_to_string(&path)?.contains("Change"));
        let original = files.read_working_document("session", &plan_id)?;
        let proposal = files.authoring_import("session", &original)?;
        assert_eq!(
            proposal.design.as_ref().unwrap().changed_paths(),
            ["src/original.rs"]
        );
        fs::remove_file(&path)?;
        drop(files);
        let files = PlanFileStore::new(temporary.path().join("state-owner"), &workspace)?;
        capture_fixture_source(&files, "session", &plan_id, "src/original.rs")?;
        assert!(!path.exists());
        let proposal = files.authoring_import("session", &original)?;
        assert!(proposal.design.unwrap().proposed_source.is_empty());
        assert!(!directory.join("capture-ledger.json").exists());
        assert!(!directory.join("working.json").exists());
        Ok(())
    }

    /// Bind snapshots to exact input bytes while leaving a failed submission's draft untouched.
    #[tokio::test]
    async fn snapshots_stay_outside_draft_and_reject_later_edits() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        let workspace = temporary.path().join("repository");
        fs::create_dir_all(&workspace)?;
        crate::checks::configure_fixture(&workspace);
        let files = PlanFileStore::new(temporary.path().join("state-owner"), &workspace)?;
        let prepared = files.prepare_entry("session", "Create a callable.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        fs::write(
            directory.join("docs/overview.md"),
            "# Callable\n\n## Objective\nCreate a callable.\n\n## Background\nNo existing callable.\n\n## Design\nAdd the declaration.\n",
        )?;
        fs::write(
            directory.join("files/new.rs"),
            "/// Create a callable.\npub fn created();\n",
        )?;
        let original = files.read_working_document("session", &plan_id)?;
        let mut proposal = files.authoring_import("session", &original)?;
        let validated = proposal
            .design
            .as_ref()
            .unwrap()
            .validated(&workspace, &proposal.title)
            .await?;
        proposal.design = Some(validated.into_design());
        let snapshot = files.authoring_snapshot_save("session", &proposal)?;
        assert_eq!(
            files.authoring_snapshot_read("session", &plan_id, &snapshot)?,
            proposal
        );
        assert_eq!(fs::read_dir(&directory)?.count(), 2);
        fs::write(directory.join("files/new.rs"), "pub fn changed();\n")?;
        assert!(
            files
                .authoring_require_current("session", &proposal)
                .is_err()
        );
        assert!(
            files
                .authoring_snapshot_read("session", &plan_id, &snapshot)
                .is_err()
        );
        assert_eq!(
            fs::read_to_string(directory.join("files/new.rs"))?,
            "pub fn changed();\n"
        );
        assert_eq!(files.read_working_document("session", &plan_id)?, original);
        Ok(())
    }

    /// Reject traversal and capture collisions without overwriting authored content.
    #[test]
    fn capture_rejects_escape_and_uncaptured_proposal() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        fs::write(temporary.path().join("source.rs"), "pub fn source() {}\n")?;
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let prepared = files.prepare_entry("session", "Capture.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        fs::write(directory.join("files/source.rs"), "pub fn proposed();\n")?;
        for path in ["source.rs", "../source.rs", "/source.rs", "C:\\source.rs"] {
            assert!(
                capture_fixture_source(&files, "session", &plan_id, path).is_err(),
                "{path}"
            );
        }
        assert_eq!(
            fs::read_to_string(directory.join("files/source.rs"))?,
            "pub fn proposed();\n"
        );
        #[cfg(unix)]
        {
            fs::create_dir(directory.join("files/nested"))?;
            fs::write(directory.join("files/nested/alias.rs"), "pub fn alias();\n")?;
            fs::write(
                directory.join("files/nested\\alias.rs"),
                "pub fn distinct();\n",
            )?;
            let original = files.read_working_document("session", &plan_id)?;
            assert!(files.authoring_import("session", &original).is_err());
        }
        Ok(())
    }

    /// Import authored docs written with CRLF as LF text, while the fingerprint still binds the
    /// raw directory bytes.
    #[test]
    fn import_stores_authored_docs_with_lf_line_endings() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let prepared = files.prepare_entry("session", "Document a flow.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        fs::write(
            directory.join("docs/flows.md"),
            "## Flow\r\nRuns once.\r\n\r\n```mermaid\r\nflowchart TD\r\n  a --> b\r\n```\r\n",
        )?;
        let original = files.read_working_document("session", &plan_id)?;
        let document = files.authoring_import("session", &original)?;
        let design = document.design.as_ref().unwrap();
        assert_eq!(
            design.artifact_text[PlanArtifact::Flows.path()],
            "## Flow\nRuns once.\n\n```mermaid\nflowchart TD\n  a --> b\n```\n"
        );
        files.authoring_require_current("session", &document)?;
        Ok(())
    }

    /// A provider that writes CRLF plan files on Windows submits the same plan that Harness's
    /// LF rewrite of the directory then holds, so settlement must not find the draft changed.
    #[tokio::test]
    async fn line_endings_alone_leave_a_submitted_draft_current() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let prepared = files.prepare_entry("session", "Document a plan.".into(), None, 1)?;
        let plan_id = prepared.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        let overview = "# Plan\n\n## Objective\nKeep state.\n\n## Background\nNo changes yet.\n\n## Design\nRetain the public contract.\n";
        let tests = "## tests.rs\n- new `checks_state`: State stays independent.\n";
        fs::write(
            directory.join("docs/overview.md"),
            overview.replace('\n', "\r\n"),
        )?;
        fs::write(directory.join("docs/tests.md"), tests.replace('\n', "\r\n"))?;
        let original = files.read_working_document("session", &plan_id)?;
        let mut document = files.authoring_import("session", &original)?;
        let validated = document
            .design
            .as_ref()
            .unwrap()
            .validated(temporary.path(), &document.title)
            .await?;
        document.design = Some(validated.into_design());
        files.submit_validated_document_revision_if_unchanged(
            "session",
            &plan_id,
            1,
            original.version,
            &original,
            document.clone(),
        )?;
        fs::write(directory.join("docs/overview.md"), overview)?;
        fs::write(directory.join("docs/tests.md"), tests)?;
        let (_, dirty) = files.authoring_progress("session", &document)?;
        assert!(
            !dirty,
            "rewriting the same plan with LF line endings marked the draft changed"
        );
        files.authoring_require_current("session", &document)?;
        Ok(())
    }

    #[tokio::test]
    async fn walkthrough_authoring_keeps_the_draft_current_and_accepts_legacy_inventory()
    -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::checks::configure_fixture(temporary.path());
        let files = PlanFileStore::new(temporary.path().join("storage"), temporary.path())?;
        let entry = files.prepare_entry("session", "Plan a worker.".into(), None, 1)?;
        let plan_id = entry.record.id;
        let directory = files.authoring_directory("session", &plan_id);
        let walkthrough = directory.join("docs/walkthrough.json");
        assert_eq!(fs::read_to_string(&walkthrough)?, "[]");
        fs::remove_file(&walkthrough)?;
        fs::write(
            directory.join("docs/overview.md"),
            "# Worker\n\nRegister the worker.",
        )?;
        fs::write(
            directory.join("files/worker.rs"),
            "\
/// Owns queued work.
pub struct Worker;

impl Worker {
    /// Start processing pending jobs.
    pub fn start(&self);
}
",
        )?;
        let original = files.read_working_document("session", &plan_id)?;
        let legacy = files.authoring_import("session", &original)?;
        assert!(
            legacy
                .design
                .as_ref()
                .unwrap()
                .document
                .walkthrough
                .is_empty()
        );
        files.authoring_snapshot_save("session", &legacy)?;
        fs::write(
            &walkthrough,
            r#"[{"path":"worker.rs","symbol":"start","comment":"Acquire the lease first."}]"#,
        )?;
        let mut document = files.authoring_import("session", &original)?;
        let validated = document
            .design
            .as_ref()
            .unwrap()
            .validated(temporary.path(), &document.title)
            .await?;
        document.design = Some(validated.into_design());
        assert_eq!(
            document.design.as_ref().unwrap().document.walkthrough[0].symbol,
            "Worker::start"
        );
        let snapshot = files.authoring_snapshot_save("session", &document)?;
        assert_eq!(
            files.authoring_snapshot_read("session", &plan_id, &snapshot)?,
            document
        );
        assert!(!files.authoring_progress("session", &document)?.1);
        Ok(())
    }
}
