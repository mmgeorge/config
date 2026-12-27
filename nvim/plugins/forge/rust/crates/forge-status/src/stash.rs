//! Status admission for stash reads and writes.

use std::sync::{Arc, OnceLock};

use crate::error::{Result, ensure};
use forge_buffer::identity::DocumentId;
use forge_git::{
    repository::RepositoryState,
    stash::{StashDestination, StashEntry, StashTarget, StashWrite},
    writer::{GitWriteAction, WriteTargetState},
};
use serde::{Deserialize, Serialize};

use crate::{StatusInput, StatusSelection, StatusService};

/// Input captured from one current Status comparison.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct StashCapture {
    pub(crate) input: StatusInput,
    pub(crate) selection: Option<StatusSelection>,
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
    pub(crate) updated: Option<StashEntry>,
    pub(crate) diagnostic: Option<String>,
}

/// Reserve a stash write and report its settled identity.
pub(crate) async fn write(
    service: &StatusService,
    document: &DocumentId,
    repository: Arc<RepositoryState>,
    action: StashAction,
) -> Result<StashResult> {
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
            let (path, head, snapshot) = crate::mutation::stash_paths(service, &repository, capture, None).await?;
            expected = Some((head, snapshot));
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
                    crate::mutation::stash_paths(service, &repository, capture, Some(&target))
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
    let intent = service
        .writer
        .reserve(repository, GitWriteAction::Stash(Box::new(action)))?;
    if let Some((head, snapshot)) = expected {
        intent.validate_source_snapshots(&head, snapshot)?;
    }
    let outcome = service.writer.submit(intent)?.finish().await?;
    let diagnostic = outcome
        .target
        .iter()
        .find_map(|target| {
            (target.state != WriteTargetState::Completed).then(|| {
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
