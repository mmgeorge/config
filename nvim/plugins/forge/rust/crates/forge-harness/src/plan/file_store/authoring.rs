//! Own the editable planning directory separately from trusted capture and review records.

use super::file_write::FileReplacement;
use super::{DeclarationFile, PlanArtifact, PlanDocument, PlanFileStore};
use crate::error::{Context, Result, ensure};
use forge_plan_review::review_annotation::AnnotationSession;
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fs;
use std::path::{Component, Path, PathBuf};

pub(crate) use forge_exchange::change::AUTHORING_ROOT;

mod scope;
pub(crate) use scope::PlanAuthoringScope;

impl PlanFileStore {
    /// Locate the writable report draft for a single execution across its amendments.
    pub(crate) fn report_directory(&self, session_id: &str, execution_id: &str) -> PathBuf {
        self.authoring_directory(session_id, "executions")
            .join(execution_id)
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
        let contents = read_directory(&directory, Some(&self.analysis))?;
        for artifact in [
            PlanArtifact::Overview,
            PlanArtifact::Flows,
            PlanArtifact::Tests,
            PlanArtifact::Walkthrough,
        ] {
            let path = artifact_file(artifact);
            if contents.get(&path).is_some_and(|text| {
                let text = text.trim();
                !text.is_empty() && (artifact != PlanArtifact::Walkthrough || text != "[]")
            }) {
                return Ok(true);
            }
        }
        let baseline = self
            .captures(session_id, plan_id)
            .baseline(Some(&self.analysis))?;
        let changed_proposal = contents.iter().any(|(path, text)| {
            path.strip_prefix("files/")
                .is_some_and(|path| baseline.get(path).is_none_or(|file| file.text != *text))
        });
        let planned_deletion = baseline
            .keys()
            .any(|path| !contents.contains_key(&format!("files/{path}")));
        Ok(changed_proposal || planned_deletion)
    }

    /// Create the initial editable tree without replacing an existing draft.
    pub(crate) fn authoring_create(&self, session_id: &str, document: &PlanDocument) -> Result<()> {
        let design = &document.design;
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
                &directory.join(artifact_file(artifact)),
                &super::design_artifact_text(artifact, design)?,
            )?;
        }
        for (path, text) in &design.proposed_source {
            let destination = checked_destination(&directory.join("files"), path)?;
            fs::create_dir_all(destination.parent().context("proposal has no parent")?)?;
            super::write_text_atomically(&destination, text)?;
        }
        self.captures(session_id, &document.plan_id)
            .seed(&design.baseline)?;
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
                document.design.authoring_fingerprint.is_none(),
                "submitted planning directory is missing"
            );
            return Ok((false, false));
        }
        let fingerprint = self
            .observe_draft(session_id, &document.plan_id, Some(&self.analysis))?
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
        let dirty = document.design.authoring_fingerprint.as_ref() != Some(&fingerprint);
        Ok((changed, dirty))
    }

    /// Read immutable amendment evidence or extract the current workspace file off the gates.
    fn prepare_capture<'a>(
        &'a self,
        session_id: &'a str,
        plan_id: &'a str,
        path: &'a str,
        checkpoint: Option<&(
            forge_checkpoint::CheckpointRecord,
            forge_checkpoint::ObjectStore,
        )>,
        width: usize,
    ) -> Result<impl FnOnce() -> Result<PathBuf> + 'a> {
        super::design::validate_path(path)?;
        let from_workspace = checkpoint.is_none();
        let captures = self.captures(session_id, plan_id);
        let candidate = if captures.get(path)?.is_some() {
            None
        } else {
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
            let file = super::DeclarationDesign::capture_file(path, &source, width)?;
            self.require_uncaptured(session_id, plan_id, path, &file.text)?;
            Some(file)
        };
        Ok(move || {
            // Only immutable bytes may precede the plan lock. If publication loses a race,
            // the idle collector can reclaim any unreferenced object.
            let prepared = candidate
                .as_ref()
                .map(|file| captures.record(path, file))
                .transpose()?;
            let gate = self.working_document_gate(session_id, plan_id)?;
            let _guard = gate
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("plan mutation gate poisoned"))?;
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
            if existing.is_some() {
                let root = self.authoring_directory(session_id, plan_id).join("files");
                return checked_destination(&root, path);
            }
            let file = candidate.context("missing prepared capture")?;
            let record = prepared.context("missing prepared capture record")?;
            let destination = self.require_uncaptured(session_id, plan_id, path, &file.text)?;
            if !destination.try_exists()? {
                self.create_proposal(&destination, &file.text)?;
            }
            // The record commits the capture, so it is written after both files it describes.
            captures.publish(&record, &file.text)?;
            Ok(destination)
        })
    }

    /// Get the proposal path of a new capture, refusing to replace a different proposal.
    ///
    /// An identical file is what an interrupted capture left behind.
    fn require_uncaptured(
        &self,
        session_id: &str,
        plan_id: &str,
        path: &str,
        text: &str,
    ) -> Result<PathBuf> {
        let root = self.authoring_directory(session_id, plan_id).join("files");
        let destination = checked_destination(&root, path)?;
        ensure!(
            super::read_optional_review_file(&destination)?
                .is_none_or(|proposal| proposal == text.as_bytes()),
            "{path}: an uncaptured proposal already exists; capture never overwrites it"
        );
        Ok(destination)
    }

    fn create_proposal(&self, destination: &Path, text: &str) -> Result<()> {
        use std::io::Write;
        fs::create_dir_all(destination.parent().context("proposal has no parent")?)?;
        let mut file = fs::OpenOptions::new()
            .create_new(true)
            .write(true)
            .open(destination)?;
        file.write_all(text.as_bytes())?;
        file.sync_all()?;
        self.analysis.remember_write(destination, &file, text);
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

    fn observe_draft(
        &self,
        session_id: &str,
        plan_id: &str,
        cache: Option<&super::analysis::PlanAnalysisCache>,
    ) -> Result<DraftSnapshot> {
        let directory = self.authoring_directory(session_id, plan_id);
        let contents = read_directory(&directory, cache)?;
        let baseline = self.captures(session_id, plan_id).baseline(cache)?;
        Ok(DraftSnapshot {
            directory,
            contents,
            baseline,
        })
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
        let DraftInputs {
            artifacts,
            proposals,
        } = DraftInputs::parse(&snapshot.directory, snapshot.contents)?;
        let previous = &original.design;
        let unchanged = previous.authoring_fingerprint.as_ref() == Some(&fingerprint);
        let mut design = super::DeclarationDesign {
            authoring_fingerprint: Some(fingerprint),
            check_preview: previous.check_preview.clone(),
            check_preview_source: previous.check_preview_source.clone(),
            check_configuration: previous.check_configuration.clone(),
            document: previous.document.clone(),
            artifact_text: artifacts,
            line_width: previous.line_width,
            baseline,
            proposed_source: proposals,
            parsed: None,
        };
        if !design
            .artifact_text
            .contains_key(PlanArtifact::Walkthrough.path())
        {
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
            design,
        })
    }

    /// Reject acceptance or publication when editable bytes no longer match their snapshot.
    pub(crate) fn authoring_require_current(
        &self,
        session_id: &str,
        document: &PlanDocument,
    ) -> Result<()> {
        if document.design.authoring_fingerprint.is_none() {
            return Ok(());
        }
        self.observe_draft(session_id, &document.plan_id, None)?
            .require_matches(document)
    }

    /// Give an edited document the fingerprint its authored files will have after the edit.
    pub(super) fn authoring_review_prepare(
        &self,
        session_id: &str,
        document: &mut PlanDocument,
    ) -> Result<()> {
        if document.design.authoring_fingerprint.is_none() {
            return Ok(());
        }
        let walkthrough_exists = self
            .authoring_directory(session_id, &document.plan_id)
            .join(artifact_file(PlanArtifact::Walkthrough))
            .try_exists()?;
        let authored = authored_inputs(document, walkthrough_exists)?;
        let design = &mut document.design;
        design.authoring_fingerprint = Some(authoring_fingerprint(&authored, &design.baseline)?);
        Ok(())
    }

    /// Get the authored files that must change to match `document`.
    ///
    /// Refuse when the planning directory no longer holds the draft that `draft` was read from.
    pub(super) fn authoring_replacements(
        &self,
        session_id: &str,
        draft: &PlanDocument,
        document: &PlanDocument,
    ) -> Result<Vec<FileReplacement>> {
        if document.design.authoring_fingerprint.is_none() {
            return Ok(Vec::new());
        }
        let current = self.observe_draft(session_id, &document.plan_id, None)?;
        current.require_matches(draft)?;
        let walkthrough = artifact_file(PlanArtifact::Walkthrough);
        let desired = authored_inputs(document, current.contents.contains_key(&walkthrough))?;
        ensure!(
            current.contents.keys().eq(desired.keys()),
            "review edits cannot silently add or remove proposal paths"
        );
        desired
            .into_iter()
            .zip(current.contents.values())
            .filter(|((_, target), prior)| target != *prior)
            .map(|((path, target), prior)| {
                Ok(FileReplacement {
                    path: checked_destination(&current.directory, &path)?,
                    prior: Some(prior.as_bytes().to_vec()),
                    target: target.into_bytes(),
                })
            })
            .collect()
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

    /// Reject a draft that changed after `document` was imported from it.
    fn require_matches(&self, document: &PlanDocument) -> Result<()> {
        ensure!(
            document.design.authoring_fingerprint.as_ref() == Some(&self.fingerprint()?),
            "planning directory changed; submit the current draft before review or acceptance"
        );
        Ok(())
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
            let relative = artifact_file(artifact);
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
        Ok(Self {
            artifacts,
            proposals,
        })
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
    Ok(forge_plan::digest_serialized(&(&authored, baseline))?)
}

/// Render only authored inputs, preserving text overrides and keeping host data outside the draft.
fn authored_inputs(
    document: &PlanDocument,
    walkthrough_exists: bool,
) -> Result<BTreeMap<String, String>> {
    let design = &document.design;
    let mut inputs = BTreeMap::new();
    for artifact in PlanArtifact::AUTHORED {
        if artifact == PlanArtifact::Walkthrough
            && !walkthrough_exists
            && design.document.walkthrough.is_empty()
        {
            continue;
        }
        inputs.insert(
            artifact_file(artifact),
            super::design_artifact_text(artifact, design)?,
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
fn artifact_file(artifact: PlanArtifact) -> String {
    format!("docs/{}", artifact.path().trim_start_matches("plan:"))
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
    let root = forge_permissions::directory::resolve_path(root, root)?;
    let resolved = forge_permissions::directory::resolve_path(&resolved, &root)?;
    ensure!(
        forge_permissions::matcher::path_starts_with(&resolved, &root),
        "planning path escapes its owning directory: {relative}"
    );
    Ok(resolved)
}

/// Read all regular files, rejecting unsupported entries rather than silently skipping them.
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
                        None => fs::read_to_string(&path).map_err(crate::error::HarnessError::from),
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
        let store = super::review_annotation::ReviewAnnotationStore::open(
            reviewed.path.with_extension("json"),
            reviewed.saved_digest.clone(),
        )?;
        store
            .annotation()
            .iter()
            .filter(|annotation| {
                !annotation.source.body.trim().is_empty() || !annotation.attachments.is_empty()
            })
            .map(|annotation| {
                store
                    .feedback_input(annotation)
                    .map_err(crate::HarnessError::from)
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::WorkspaceDesign;

    /// Recheck both inputs after formatting and before writing the capture.
    #[test]
    fn capture_rechecks_source_and_proposal_before_writing() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::settings::checks::configure_fixture(root.path());
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let id = files
            .prepare_entry("session", "Capture.".into(), None, 1)?
            .record
            .id;
        let source = root.path().join("source.rs");
        let proposal = files
            .authoring_directory("session", &id)
            .join("files/source.rs");
        fs::write(&source, "pub fn original() {}")?;
        let save_capture = files.prepare_capture("session", &id, "source.rs", None, 80)?;
        fs::write(&source, "pub fn newer() {}")?;
        assert!(
            save_capture()
                .unwrap_err()
                .to_string()
                .contains("source changed")
        );
        assert!(!proposal.exists());
        let save_capture = files.prepare_capture("session", &id, "source.rs", None, 80)?;
        fs::write(&proposal, "pub fn draft();")?;
        assert!(
            save_capture()
                .unwrap_err()
                .to_string()
                .contains("uncaptured proposal")
        );
        assert!(
            files
                .prepare_capture("session", &id, "source.rs", None, 80)
                .err()
                .context("replaced a newer proposal")?
                .to_string()
                .contains("uncaptured proposal")
        );
        for path in ["source.rs", "../source.rs", "/source.rs", "C:\\source.rs"] {
            assert!(
                files
                    .prepare_capture("session", &id, path, None, 80)
                    .is_err(),
                "{path}"
            );
        }
        assert_eq!(fs::read_to_string(proposal)?, "pub fn draft();");
        assert!(files.captures("session", &id).baseline(None)?.is_empty());
        Ok(())
    }

    /// A crash before the capture record leaves files that the next capture must accept.
    #[test]
    fn capture_retry_accepts_the_proposal_an_interrupted_capture_wrote() -> Result<()> {
        let root = tempfile::tempdir()?;
        crate::settings::checks::configure_fixture(root.path());
        let files = PlanFileStore::new(root.path().join("storage"), root.path())?;
        let id = files
            .prepare_entry("session", "Capture.".into(), None, 1)?
            .record
            .id;
        fs::write(root.path().join("source.rs"), "pub fn original() {}\n")?;
        let proposal = files.prepare_capture("session", &id, "source.rs", None, 80)?()?;
        let captured = fs::read_to_string(&proposal)?;
        let directory = files.plan_dir("session", &id);
        fs::remove_file(directory.join("captures/source.rs.json"))?;

        assert_eq!(
            files.prepare_capture("session", &id, "source.rs", None, 80)?()?,
            proposal
        );
        assert_eq!(fs::read_to_string(&proposal)?, captured);
        assert!(
            files
                .captures("session", &id)
                .baseline(None)?
                .contains_key("source.rs")
        );

        // Capturing again must keep the edits made since the first capture.
        fs::write(&proposal, "pub fn changed();\n")?;
        files.prepare_capture("session", &id, "source.rs", None, 80)?()?;
        assert_eq!(fs::read_to_string(&proposal)?, "pub fn changed();\n");
        Ok(())
    }

    /// Reject edits to reviewed drafts instead of accepting an obsolete snapshot.
    #[tokio::test]
    async fn review_updates_authored_tests_without_overwriting_newer_edits() -> Result<()> {
        let temporary = tempfile::tempdir()?;
        crate::settings::checks::configure_fixture(temporary.path());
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
            .validated_with_preferences(temporary.path(), Some(files.settings_root()))
            .await?;
        document.design = validated.into_design();
        let prepared =
            files.prepare_submission("session", 1, original.clone(), document.clone())?;
        let submitted = files.save_submission(prepared)?;
        submitted.files.write()?;
        let checksum = submitted.digest;
        assert_eq!(
            files.authoring_progress("session", &document)?,
            (true, false)
        );
        fs::write(directory.join("docs/overview.md"), overview)?;
        fs::write(directory.join("docs/tests.md"), tests)?;
        files.authoring_require_current("session", &document)?;
        assert_eq!(
            files.authoring_progress("session", &document)?,
            (false, false)
        );
        let edit = files
            .remove_tests(
                "session",
                &plan_id,
                document.version,
                &checksum,
                &[super::super::PlanTestSelection {
                    file: "tests.rs".into(),
                    name: "checks_state".into(),
                }],
            )
            .await?;
        assert_eq!(
            fs::read_to_string(directory.join("docs/tests.md"))?,
            tests,
            "an edit must not touch files before its commit"
        );
        edit.files.write()?;
        let reviewed = edit.document;
        assert!(fs::read_to_string(directory.join("docs/tests.md"))?.is_empty());
        files.authoring_require_current("session", &reviewed)?;
        assert_eq!(
            files.authoring_progress("session", &reviewed)?,
            (true, false)
        );
        let mut edited = reviewed.clone();
        edited.version += 1;
        edited.design.artifact_text.insert(
            "plan:tests.md".into(),
            "## tests.rs\n- new `checks_state`: State stays independent.\n".into(),
        );
        files.authoring_review_prepare("session", &mut edited)?;
        let replacements = files.authoring_replacements("session", &reviewed, &edited)?;
        assert_eq!(replacements.len(), 1);
        assert!(replacements[0].path.ends_with("docs/tests.md"));
        fs::write(directory.join("docs/tests.md"), "newer ordinary edit\n")?;
        assert_eq!(
            files.authoring_progress("session", &reviewed)?,
            (true, true)
        );
        assert_eq!(
            files.authoring_progress("session", &reviewed)?,
            (false, true)
        );
        assert!(
            files
                .authoring_replacements("session", &reviewed, &edited)
                .is_err()
        );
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
}
