//! Recover working-plan file changes across the separate artifact and SQLite commits.

use super::*;

/// Retain both complete file images until SQLite proves which view owns the plan.
#[derive(Serialize, Deserialize)]
struct ArtifactJournal {
    prior: PlanRecord,
    target: Option<PlanRecord>,
    files: Vec<ArtifactImage>,
}

#[derive(Serialize, Deserialize)]
struct ArtifactImage {
    path: ArtifactPath,
    prior: Option<Vec<u8>>,
    target: Vec<u8>,
}

/// Restrict replay to recognized working and submitted artifact paths.
#[derive(Serialize, Deserialize)]
enum ArtifactPath {
    Authoring { path: String },
    Working { extension: String },
    Submitted { revision: u32, extension: String },
}

impl ArtifactPath {
    /// Resolve only known artifact names under the selected plan directory.
    fn resolve(&self, directory: &Path) -> Result<PathBuf> {
        if let Self::Authoring { path } = self {
            let plan = directory
                .file_name()
                .context("plan directory has no identity")?;
            let session = directory
                .parent()
                .and_then(Path::file_name)
                .context("plan directory has no session")?;
            let state = directory
                .ancestors()
                .nth(3)
                .context("plan directory has no state root")?;
            return super::authoring::checked_destination(
                &state
                    .join(super::authoring::AUTHORING_ROOT)
                    .join(session)
                    .join(plan),
                path,
            );
        }
        let extension = match self {
            Self::Working { extension } | Self::Submitted { extension, .. } => extension,
            Self::Authoring { .. } => unreachable!("authoring paths were resolved above"),
        };
        crate::error::ensure!(
            ["json", "md", "index.json"].contains(&extension.as_str()),
            "invalid artifact journal file"
        );
        Ok(match self {
            Self::Authoring { .. } => unreachable!("authoring paths were resolved above"),
            Self::Working { extension } => directory.join(format!("working.{extension}")),
            Self::Submitted {
                revision,
                extension,
            } => directory
                .join("revisions")
                .join(format!("submitted-{revision:04}.{extension}")),
        })
    }
}

impl PlanFileStore {
    /// Reclaim a submitted revision proven unreachable by deletion's owned history snapshot.
    /// Keep the revision available if an artifact journal still owns its file state.
    pub(crate) fn remove_unreachable_submitted_revision(
        &self,
        session_id: &str,
        plan_id: &str,
        revision: u32,
    ) -> Result<bool> {
        for identity in [session_id, plan_id] {
            let path = Path::new(identity);
            crate::error::ensure!(
                !identity.contains(['/', '\\', ':'])
                    && !identity.ends_with(['.', ' '])
                    && matches!(
                        path.components().next(),
                        Some(std::path::Component::Normal(_))
                    ),
                "invalid submitted revision owner"
            );
        }
        let directory = self.plan_dir(session_id, plan_id);
        let mut ancestor = self.state_root.clone();
        for component in ["plans", session_id, plan_id, "revisions"] {
            ancestor.push(component);
            match fs::symlink_metadata(&ancestor) {
                Ok(metadata) => crate::error::ensure!(
                    metadata.is_dir() && !crate::storage::layout::is_link(&ancestor)?,
                    "submitted revision directory is not a plain directory: {}",
                    ancestor.display()
                ),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(true),
                Err(error) => {
                    return Err(error).with_context(|| format!("inspect {}", ancestor.display()));
                }
            }
        }
        match fs::symlink_metadata(directory.join("artifact-recovery.json")) {
            Ok(_) => return Ok(false),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => (),
            Err(error) => {
                return Err(error).context("inspect submitted revision's artifact journal");
            }
        }
        for extension in ["json", "md", "index.json"] {
            let path = ArtifactPath::Submitted {
                revision,
                extension: extension.into(),
            }
            .resolve(&directory)?;
            match fs::symlink_metadata(&path) {
                Ok(metadata) => crate::error::ensure!(
                    metadata.is_file() && !crate::storage::layout::is_link(&path)?,
                    "submitted revision artifact is not a regular file: {}",
                    path.display()
                ),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => continue,
                Err(error) => {
                    return Err(error).with_context(|| format!("inspect {}", path.display()));
                }
            }
            fs::remove_file(&path)
                .with_context(|| format!("reclaim submitted revision {}", path.display()))?;
        }
        Ok(true)
    }

    /// Journal a live working edit until the matching plan metadata commits.
    pub(crate) fn write_working_mutation_guarded(
        &self,
        prior: &PlanRecord,
        expected: &PlanDocument,
        target: &PlanDocument,
    ) -> Result<()> {
        crate::error::ensure!(
            expected.plan_id == prior.id && target.plan_id == prior.id,
            "working document plan id mismatch"
        );
        crate::error::ensure!(
            expected.version == prior.document_version,
            "working document metadata changed before mutation"
        );
        self.review_cache.validate(target, false)?;
        let gate = self.working_document_gate(&prior.session_id, &prior.id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("plan mutation gate poisoned")))?;
        self.reconcile_artifact_locked(prior)?;
        crate::error::ensure!(
            self.read_working_document(&prior.session_id, &prior.id)? == *expected,
            WorkingDocumentChanged
        );
        // Working drafts may be incomplete; preserve the original JSON-only edit contract.
        let directory = self.plan_dir(&prior.session_id, &prior.id);
        let json_path = directory.join("working.json");
        let journal = ArtifactJournal {
            prior: prior.clone(),
            target: None,
            files: vec![ArtifactImage {
                path: ArtifactPath::Working {
                    extension: "json".into(),
                },
                prior: Some(fs::read(json_path)?),
                target: crate::plan::codec::to_vec_pretty(target)?,
            }],
        };
        let journal_path = directory.join("artifact-recovery.json");
        write_json_atomically(&journal_path, &journal)?;
        fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(journal_path)?
            .sync_all()?;
        self.apply_artifact_images(&directory, &journal, true)
    }

    /// Restore a selected accepted revision while retaining rollback evidence until the domain commit.
    pub(crate) fn restore_revision_guarded(
        &self,
        prior: &PlanRecord,
        target: &PlanRecord,
        revision: u32,
        reviewed: &review_source::PlanReviewSource,
    ) -> Result<PlanDocument> {
        crate::error::ensure!(
            prior.id == target.id && prior.session_id == target.session_id,
            "artifact restoration cannot change plan identity"
        );
        crate::error::ensure!(
            artifact_proof(prior) != artifact_proof(target),
            "artifact restoration requires distinct database commit evidence"
        );
        let gate = self.working_document_gate(&prior.session_id, &prior.id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("plan mutation gate poisoned")))?;
        self.reconcile_artifact_locked(prior)?;
        let checksum = forge_plan::digest_serialized(&reviewed.document)?;
        let captured = self.capture_review_source(&prior.session_id, &prior.id, None, &checksum)?;
        crate::error::ensure!(
            captured.rendered == self.render_review(&captured.document)?
                && captured.document == reviewed.document
                && captured.saved_digest == reviewed.saved_digest,
            "working plan changed before artifact restoration"
        );
        let current = self.read_working_document(&prior.session_id, &prior.id)?;
        crate::error::ensure!(
            current.version == prior.document_version,
            "working plan changed before artifact restoration"
        );
        let document = self.read_submitted_document(&prior.session_id, &prior.id, revision)?;
        crate::error::ensure!(
            document.version == target.document_version,
            "accepted revision changed before artifact restoration"
        );
        let directory = self.plan_dir(&prior.session_id, &prior.id);
        let mut files = Vec::new();
        for extension in ["json", "md", "index.json"] {
            files.push(ArtifactImage {
                path: ArtifactPath::Working {
                    extension: extension.into(),
                },
                prior: Some(fs::read(directory.join(format!("working.{extension}")))?),
                target: fs::read(
                    directory
                        .join("revisions")
                        .join(format!("submitted-{revision:04}.{extension}")),
                )?,
            });
        }
        let journal = ArtifactJournal {
            prior: prior.clone(),
            target: Some(target.clone()),
            files,
        };
        let path = directory.join("artifact-recovery.json");
        write_json_atomically(&path, &journal)?;
        // Windows durability flushes require write access; opening does not create or truncate the file.
        fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(&path)?
            .sync_all()?;
        self.apply_artifact_images(&directory, &journal, true)?;
        Ok(document)
    }

    /// Journal submitted and working artifact images before admitting any filesystem replacement.
    pub(crate) fn submit_reviewed_revision_guarded(
        &self,
        prior: &PlanRecord,
        revision: u32,
        reviewed: &review_source::PlanReviewSource,
    ) -> Result<()> {
        let gate = self.working_document_gate(&prior.session_id, &prior.id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("plan mutation gate poisoned")))?;
        self.reconcile_artifact_locked(prior)?;
        let checksum = forge_plan::digest_serialized(&reviewed.document)?;
        let current = self.capture_review_source(&prior.session_id, &prior.id, None, &checksum)?;
        crate::error::ensure!(
            current.rendered == self.render_review(&current.document)?
                && current.document == reviewed.document
                && current.saved_digest == reviewed.saved_digest,
            "working plan changed before the review decision"
        );
        self.journal_revision_locked(
            prior,
            Some(revision),
            &reviewed.document,
            &reviewed.rendered,
        )
    }

    /// Retain working and immutable revision images under the held plan mutation gate.
    pub(super) fn journal_revision_locked(
        &self,
        prior: &PlanRecord,
        revision: Option<u32>,
        document: &PlanDocument,
        rendered: &RenderedPlan,
    ) -> Result<()> {
        let directory = self.plan_dir(&prior.session_id, &prior.id);
        let contents = [
            ("json", crate::plan::codec::to_vec_pretty(document)?),
            ("md", rendered.markdown.as_bytes().to_vec()),
            (
                "index.json",
                crate::plan::codec::to_vec_pretty(&rendered.navigation)?,
            ),
        ];
        let mut files = Vec::new();
        for image in self.authoring_review_images(&prior.session_id, document)? {
            let (path, prior, target) = image.into_parts();
            files.push(ArtifactImage {
                path: ArtifactPath::Authoring { path },
                prior: Some(prior),
                target,
            });
        }
        for (extension, target) in contents {
            let mut paths = vec![ArtifactPath::Working {
                extension: extension.into(),
            }];
            if let Some(revision) = revision {
                paths.push(ArtifactPath::Submitted {
                    revision,
                    extension: extension.into(),
                });
            }
            for path in paths {
                let resolved = path.resolve(&directory)?;
                let prior = match fs::read(&resolved) {
                    Ok(bytes) => Some(bytes),
                    Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
                    Err(error) => return Err(error.into()),
                };
                if matches!(&path, ArtifactPath::Submitted { .. }) {
                    crate::error::ensure!(
                        prior.as_ref().is_none_or(|bytes| bytes == &target),
                        "submitted plan revision already has different contents"
                    );
                }
                files.push(ArtifactImage {
                    path,
                    prior,
                    target: target.clone(),
                });
            }
        }
        if files
            .iter()
            .all(|file| file.prior.as_ref() == Some(&file.target))
        {
            return Ok(());
        }
        let journal = ArtifactJournal {
            prior: prior.clone(),
            target: None,
            files,
        };
        let journal_path = directory.join("artifact-recovery.json");
        write_json_atomically(&journal_path, &journal)?;
        fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(journal_path)?
            .sync_all()?;
        self.apply_artifact_images(&directory, &journal, true)
    }

    /// Claim only a file-revision change for sealing; unrelated task metadata leaves live journals alone.
    pub(crate) fn claim_plan_artifacts(&self, target: &PlanRecord) -> Result<bool> {
        let gate = self.working_document_gate(&target.session_id, &target.id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("plan mutation gate poisoned")))?;
        self.claim_plan_artifacts_locked(target)
    }

    /// Claim a journal while the caller already owns the working-document lock.
    pub(super) fn claim_plan_artifacts_locked(&self, target: &PlanRecord) -> Result<bool> {
        let path = self
            .plan_dir(&target.session_id, &target.id)
            .join("artifact-recovery.json");
        let journal: ArtifactJournal = match fs::read(path) {
            Ok(bytes) => serde_json::from_slice(&bytes)?,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(false),
            Err(error) => return Err(error.into()),
        };
        if journal
            .target
            .as_ref()
            .is_some_and(|recorded| artifact_proof(recorded) == artifact_proof(target))
        {
            self.seal_plan_artifacts_locked(target)?;
            return Ok(true);
        }
        // Receipt acknowledgments, task status, and question metadata do not authorize file recovery.
        if target.document_version == journal.prior.document_version
            && target.model_revision == journal.prior.model_revision
            && target.submitted_version == journal.prior.submitted_version
        {
            return Ok(false);
        }
        self.seal_plan_artifacts_locked(target)?;
        Ok(true)
    }

    /// Seal the exact target database record after preparation and before the owner can commit it.
    pub(crate) fn seal_plan_artifacts(&self, target: &PlanRecord) -> Result<()> {
        let gate = self.working_document_gate(&target.session_id, &target.id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("plan mutation gate poisoned")))?;
        self.seal_plan_artifacts_locked(target)
    }

    /// Seal artifacts while the caller retains the exact working-document lock.
    pub(super) fn seal_plan_artifacts_locked(&self, target: &PlanRecord) -> Result<()> {
        let directory = self.plan_dir(&target.session_id, &target.id);
        let path = directory.join("artifact-recovery.json");
        if !path.exists() {
            return Ok(());
        }
        let mut journal: ArtifactJournal = serde_json::from_slice(&fs::read(&path)?)?;
        crate::error::ensure!(
            journal.prior.id == target.id && journal.prior.session_id == target.session_id,
            "artifact target identity changed"
        );
        crate::error::ensure!(
            artifact_proof(&journal.prior) != artifact_proof(target),
            "artifact preparation requires distinct database commit evidence"
        );
        if let Some(recorded) = &journal.target {
            crate::error::ensure!(
                artifact_proof(recorded) == artifact_proof(target),
                "artifact target changed after preparation"
            );
        } else {
            let working = journal
                .files
                .iter()
                .find_map(|file| match &file.path {
                    ArtifactPath::Working { extension } if extension == "json" => {
                        Some(&file.target)
                    }
                    ArtifactPath::Working { .. }
                    | ArtifactPath::Submitted { .. }
                    | ArtifactPath::Authoring { .. } => None,
                })
                .context("artifact journal has no target document")?;
            let document: PlanDocument = crate::plan::codec::from_slice(working)?;
            crate::error::ensure!(
                document.plan_id == target.id && document.version == target.document_version,
                "database target does not authorize the prepared document"
            );
        }
        journal.target = Some(target.clone());
        write_json_atomically(&path, &journal)?;
        fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(path)?
            .sync_all()?;
        Ok(())
    }

    /// Reconcile an interrupted file operation using the atomically committed plan record as proof.
    pub(crate) fn reconcile_plan_artifacts(&self, committed: &PlanRecord) -> Result<()> {
        let gate = self.working_document_gate(&committed.session_id, &committed.id)?;
        let _guard = gate
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("plan mutation gate poisoned")))?;
        self.reconcile_artifact_locked(committed)
    }

    /// Block ordinary file mutations until retained database/file evidence has been reconciled.
    pub(super) fn require_reconciled_artifacts(
        &self,
        session_id: &str,
        plan_id: &str,
    ) -> Result<()> {
        crate::error::ensure!(
            !self
                .plan_dir(session_id, plan_id)
                .join("artifact-recovery.json")
                .exists(),
            "plan artifact recovery must complete before another mutation"
        );
        Ok(())
    }

    /// Resolve a retained journal without overwriting a file edited outside this operation.
    pub(super) fn reconcile_artifact_locked(&self, committed: &PlanRecord) -> Result<()> {
        let directory = self.plan_dir(&committed.session_id, &committed.id);
        let path = directory.join("artifact-recovery.json");
        if !path.exists() {
            return Ok(());
        }
        let journal: ArtifactJournal = serde_json::from_slice(&fs::read(&path)?)?;
        let committed = artifact_proof(committed);
        let target = if journal
            .target
            .as_ref()
            .is_some_and(|target| artifact_proof(target) == committed)
        {
            true
        } else if committed == artifact_proof(&journal.prior) {
            false
        } else {
            crate::error::bail!("plan artifact recovery requires its recorded database revision")
        };
        self.apply_artifact_images(&directory, &journal, target)?;
        self.review_cache.invalidate()?;
        fs::remove_file(path)?;
        Ok(())
    }

    /// Validate every file before changing any, and permit only the journal's original or replacement bytes.
    fn apply_artifact_images(
        &self,
        directory: &Path,
        journal: &ArtifactJournal,
        target: bool,
    ) -> Result<()> {
        for file in &journal.files {
            let path = file.path.resolve(directory)?;
            let current = match fs::read(&path) {
                Ok(bytes) => Some(bytes),
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
                Err(error) => return Err(error.into()),
            };
            crate::error::ensure!(
                current == file.prior || current.as_deref() == Some(file.target.as_slice()),
                "working plan has intervening edits; artifact recovery retained"
            );
        }
        for file in &journal.files {
            let path = file.path.resolve(directory)?;
            let expected = if target {
                Some(&file.target)
            } else {
                file.prior.as_ref()
            };
            match expected {
                Some(bytes) => {
                    if let Some(parent) = path.parent() {
                        fs::create_dir_all(parent)?;
                    }
                    write_bytes_atomically(&path, bytes)?;
                    fs::OpenOptions::new()
                        .read(true)
                        .write(true)
                        .open(path)?
                        .sync_all()?;
                }
                None if path.exists() => fs::remove_file(path)?,
                None => {}
            }
        }
        Ok(())
    }
}

#[derive(PartialEq, Eq)]
struct ArtifactProof<'a> {
    id: &'a str,
    session_id: &'a str,
    state: PlanState,
    title: &'a str,
    document_version: u64,
    model_revision: u32,
    user_revision: u32,
    submitted_version: Option<u64>,
    review_digest: Option<&'a str>,
    accepted_revision: Option<u32>,
    accepted_digest: Option<&'a str>,
}

/// Bind file authority while allowing independent answer and question-ledger transactions to advance.
fn artifact_proof(plan: &PlanRecord) -> ArtifactProof<'_> {
    ArtifactProof {
        id: &plan.id,
        session_id: &plan.session_id,
        state: plan.state,
        title: &plan.title,
        document_version: plan.document_version,
        model_revision: plan.model_revision,
        user_revision: plan.user_revision,
        submitted_version: plan.submitted_version,
        review_digest: plan.review_digest.as_deref(),
        accepted_revision: plan.accepted_revision,
        accepted_digest: plan.accepted_digest.as_deref(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Recovery selects only an exact database endpoint and preserves intervening user edits.
    #[test]
    fn artifact_recovery_uses_commit_proof_and_refuses_unowned_bytes() -> Result<()> {
        let root = tempfile::tempdir()?;
        let store = PlanFileStore::new(root.path(), root.path()).unwrap();
        let prior = PlanRecord {
            state: PlanState::AwaitingReview,
            document_version: 2,
            model_revision: 2,
            review_digest: Some("pending".into()),
            ..crate::plan::fixture_plan("plan", "Review")
        };
        let mut target = prior.clone();
        target.state = PlanState::Accepted;
        target.document_version = 1;
        target.review_digest = Some("accepted".into());
        let directory = store.plan_dir("session", "plan");
        fs::create_dir_all(&directory)?;
        let journal = ArtifactJournal {
            prior: prior.clone(),
            target: Some(target.clone()),
            files: vec![ArtifactImage {
                path: ArtifactPath::Working {
                    extension: "md".into(),
                },
                prior: Some(b"proposal".to_vec()),
                target: b"accepted".to_vec(),
            }],
        };
        let journal_path = directory.join("artifact-recovery.json");
        write_json_atomically(&journal_path, &journal)?;
        fs::write(directory.join("working.md"), b"accepted")?;
        store.reconcile_plan_artifacts(&prior)?;
        assert_eq!(fs::read(directory.join("working.md"))?, b"proposal");
        assert!(!journal_path.exists());

        write_json_atomically(&journal_path, &journal)?;
        fs::write(directory.join("working.md"), b"proposal")?;
        let mut independently_updated = target.clone();
        independently_updated.updated_at_ms = 9;
        store.reconcile_plan_artifacts(&independently_updated)?;
        assert_eq!(fs::read(directory.join("working.md"))?, b"accepted");

        write_json_atomically(&journal_path, &journal)?;
        fs::write(directory.join("working.md"), b"new user edit")?;
        assert!(store.reconcile_plan_artifacts(&target).is_err());
        assert!(journal_path.exists());
        assert_eq!(fs::read(directory.join("working.md"))?, b"new user edit");
        fs::remove_file(&journal_path)?;
        let revision_path = directory.join("revisions/submitted-0003.json");
        fs::create_dir_all(revision_path.parent().unwrap())?;
        fs::write(&revision_path, b"new revision")?;
        let pending = ArtifactJournal {
            prior: prior.clone(),
            target: None,
            files: vec![ArtifactImage {
                path: ArtifactPath::Submitted {
                    revision: 3,
                    extension: "json".into(),
                },
                prior: None,
                target: b"new revision".to_vec(),
            }],
        };
        write_json_atomically(&journal_path, &pending)?;
        store.reconcile_plan_artifacts(&prior)?;
        assert!(
            !revision_path.exists(),
            "uncommitted immutable artifacts must not survive recovery"
        );
        write_json_atomically(&journal_path, &journal)?;
        let mut unrelated = target;
        unrelated.document_version = 3;
        assert!(store.reconcile_plan_artifacts(&unrelated).is_err());
        assert!(journal_path.exists());
        Ok(())
    }
}
