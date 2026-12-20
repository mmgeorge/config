//! Status admission for stash reads and writes.

use std::sync::{Arc, OnceLock};

use crate::error::{Result, ensure};
use forge_buffer::identity::DocumentId;
use forge_diff_view::view::DiffViewOptions;
use forge_git::{
    repository::RepositoryState,
    revision::comparison::{ComparisonRequest, observe_stash},
    stash::{self, StashDestination, StashEntry, StashSide, StashTarget, StashWrite},
    writer::{GitWriteAction, TargetCompletion},
};
use serde::{Deserialize, Serialize};

use crate::{
    StatusInput, StatusSelection, StatusService, StatusSnapshot, document::StatusDocument,
};

/// Input captured from one current Status comparison.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StashCapture {
    pub input: StatusInput,
    pub selection: Option<StatusSelection>,
}

/// One editor command involving a saved or active stash.
#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
pub enum StashAction {
    Apply {
        target: StashTarget,
        pop: bool,
    },
    Drop {
        target: Vec<StashTarget>,
    },
    Save {
        target: Option<StashTarget>,
        message: Option<String>,
        capture: StashCapture,
    },
    Restore {
        target: StashTarget,
        capture: Vec<StashCapture>,
    },
}

/// Updated stash identity and any diagnostic after native settlement.
#[derive(Serialize)]
pub struct StashResult {
    pub updated: Option<StashEntry>,
    pub diagnostic: Option<String>,
}

impl StatusService {
    /// List the current Git stash stack for the owning Status repository.
    pub async fn stash_list(&self, document: &DocumentId) -> Result<Vec<StashEntry>> {
        Ok(stash::list(&self.store, self.stash_repository(document).await?).await?)
    }

    /// Open one immutable stash layer with the normal Status file body machinery.
    pub async fn stash_open(
        &self,
        parent: &DocumentId,
        id: DocumentId,
        target: StashTarget,
        side: StashSide,
        options: DiffViewOptions,
    ) -> Result<StatusSnapshot> {
        id.validate()?;
        let repository = self.stash_repository(parent).await?;
        let admission = self.admitted.admit(id.clone())?;
        let observation =
            observe_stash(&self.store, Arc::clone(&repository), target.clone(), side).await?;
        let comparison = ComparisonRequest {
            reference: observation.commit.to_string(),
            head: None,
            worktree: false,
            path: None,
        };
        let mut document = StatusDocument::comparison(
            id,
            repository,
            &observation,
            comparison,
            admission,
            "Stash".to_owned(),
        )?;
        document.stash = Some((target, side));
        let request = document
            .diff_view
            .request_options(options)
            .map_err(|error| crate::StatusError::external("prepare stash diff options", error))?;
        ensure!(
            document.diff_view.commit(request),
            "stash diff options superseded"
        );
        self.register_document(document).await
    }

    /// Validate editor identities, reserve a repository write, and wait for settlement.
    pub async fn stash_write(
        &self,
        document: &DocumentId,
        action: StashAction,
    ) -> Result<StashResult> {
        let repository = self.stash_repository(document).await?;
        let updated = Arc::new(OnceLock::new());
        let mut expected = None;
        let action = match action {
            StashAction::Apply { target, pop } => StashWrite::Apply { target, pop },
            StashAction::Drop { target } => StashWrite::Drop { target },
            StashAction::Save {
                target,
                message,
                capture,
            } => {
                ensure!(
                    capture.input.document == *document,
                    "stash selection belongs to another document"
                );
                let (path, head, observation) =
                    self.stash_paths(&repository, capture, None).await?;
                expected = Some((head, observation));
                let destination = match (target, message) {
                    (Some(target), None) => StashDestination::Saved(target),
                    (None, Some(message)) => StashDestination::New { message },
                    _ => crate::error::bail!("select one stash destination"),
                };
                StashWrite::Save {
                    destination,
                    path,
                    updated: Arc::clone(&updated),
                }
            }
            StashAction::Restore { target, capture } => {
                ensure!(!capture.is_empty(), "select changes within the stash");
                let mut path = Vec::new();
                for capture in capture {
                    path.extend(
                        self.stash_paths(&repository, capture, Some(&target))
                            .await?
                            .0,
                    );
                }
                StashWrite::Restore {
                    target,
                    path,
                    updated: Arc::clone(&updated),
                }
            }
        };
        let intent = self
            .writer
            .reserve(repository, GitWriteAction::Stash(Box::new(action)))?;
        if let Some((head, observation)) = expected {
            intent.validate_observed_sources(&head, observation)?;
        }
        let ticket = self.writer.submit(intent)?;
        let outcome = ticket.finish().await?;
        self.writer.acknowledge(outcome.operation);
        let diagnostic = outcome
            .target
            .iter()
            .find_map(|target| {
                (target.completion != TargetCompletion::Completed).then(|| {
                    target
                        .diagnostic
                        .clone()
                        .unwrap_or_else(|| "stash operation did not complete".into())
                })
            })
            .or_else(|| outcome.settlement_diagnostic.clone());
        Ok(StashResult {
            updated: updated.get().cloned(),
            diagnostic,
        })
    }

    async fn stash_repository(&self, document: &DocumentId) -> Result<Arc<RepositoryState>> {
        let owner = self.get(document)?;
        let document = owner.lock().await;
        document._admission.check()?;
        ensure!(
            document.comparison.is_none() && document.local_path.is_none(),
            "stash commands require ForgeStatus"
        );
        Ok(Arc::clone(&document.repository))
    }
}
