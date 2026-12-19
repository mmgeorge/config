use std::path::Path;

use crate::error::{Context, Result};
use forge_harness_storage::tool::changes::{self, ChangeFacts};
use forge_provider_api::ProviderChangeSet;

use crate::exchange::ProviderDiffBuilder;

use super::super::{
    artifact::record::ArtifactId, checkpoint::EditsSummary, exchange::host_effect,
    notice::NoticeKind, projection::display,
};

/// Pin an individual operation or the reconstructed edits of one visible exchange.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct IndexedFileChanges {
    session_id: String,
    address: ChangeAddress,
}

#[derive(Clone, Debug, Eq, PartialEq)]
enum ChangeAddress {
    Plan {
        exchange_id: i64,
        revision: Option<usize>,
    },
    Reported {
        exchange_id: i64,
        object_id: String,
    },
    SavedHost {
        notice_id: i64,
        artifact_id: ArtifactId,
    },
    SavedTool(i64),
}

impl IndexedFileChanges {
    /// Address a root exchange's recorded plan patches and pin the live publication revision.
    pub(crate) fn plan(session_id: &str, exchange_id: i64, revision: Option<usize>) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::Plan {
                exchange_id,
                revision,
            },
        }
    }

    /// Bind an immutable net patch to the session currently displaying it.
    pub(in crate::storage::event_store) fn reported(
        session_id: &str,
        exchange_id: i64,
        object_id: String,
    ) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::Reported {
                exchange_id,
                object_id,
            },
        }
    }

    /// Pin host operations from a visible display record or fork snapshot.
    pub(in crate::storage::event_store) fn saved_host(
        session_id: &str,
        notice_id: i64,
        artifact_id: ArtifactId,
    ) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::SavedHost {
                notice_id,
                artifact_id,
            },
        }
    }

    /// Pin the original visible tool call.
    pub(in crate::storage::event_store) fn saved_tool(session_id: &str, id: i64) -> Self {
        Self {
            session_id: session_id.to_owned(),
            address: ChangeAddress::SavedTool(id),
        }
    }

    /// Load the operations pinned by the saved display record.
    #[expect(
        clippy::disallowed_methods,
        reason = "read a saved tool artifact without opening a live session"
    )]
    pub(crate) fn load(&self, root: &Path) -> Result<String> {
        let history = crate::storage::database::HistoryConnection::read_only(root)?;
        let snapshot = history.unchecked_transaction()?;
        let changes = match &self.address {
            ChangeAddress::Plan { exchange_id, .. } => {
                let objects = crate::storage::objects::open(root)?;
                let patch = forge_harness_storage::projection::plan_edits::patch(
                    &snapshot,
                    &objects,
                    &self.session_id,
                    *exchange_id,
                )?;
                crate::error::ensure!(
                    !patch.is_empty(),
                    "reported plan edits are no longer visible"
                );
                snapshot.commit()?;
                return Ok(patch);
            }
            ChangeAddress::Reported {
                exchange_id,
                object_id,
            } => {
                use forge_exchange::change::replay::EditRecord;
                use forge_harness_storage::{fork_lineage, projection::exchange};

                let inherited = fork_lineage::inherited_exchange_ids(&snapshot, &self.session_id)?;
                let owner = exchange::saved_exchange(
                    &snapshot,
                    &self.session_id,
                    *exchange_id,
                    &inherited,
                )?
                .and_then(|owner| owner.summary)
                .context("reported edits are no longer visible")?;
                crate::error::ensure!(
                    owner.edit_object_id.as_ref() == Some(object_id),
                    "reported edits changed since the heading was loaded"
                );
                let objects = crate::storage::objects::open(root)?;
                let bytes = objects.get(object_id)?;
                let record: EditRecord = serde_json::from_slice(&bytes)?;
                crate::error::ensure!(
                    record.exchange_id == exchange_id.to_string()
                        && owner.file_checkpoint_before_id.as_ref() == Some(&record.baseline_id),
                    "reported edits do not belong to the selected exchange and baseline"
                );
                snapshot.commit()?;
                return Ok(record.patch);
            }
            ChangeAddress::SavedTool(id) => changes::saved(&snapshot, &self.session_id, *id)?,
            ChangeAddress::SavedHost {
                notice_id,
                artifact_id,
            } => {
                let objects = crate::storage::objects::open(root)?;
                let retained = display::visible_notice(&snapshot, &self.session_id, *notice_id)?;
                crate::error::ensure!(
                    retained.is_some_and(
                        |notice| notice.kind == NoticeKind::HostFileChange(*artifact_id)
                    ),
                    "saved host change lost its original notice",
                );
                host_effect::read_saved(&snapshot, &objects, *artifact_id)?
            }
        };
        let patch = ProviderDiffBuilder::build_changes(&changes)
            .context("saved provider changes have no patch")?;
        snapshot.commit()?;
        Ok(patch)
    }
}

/// Capture display counts from the original reported operations.
pub(super) fn capture(changes: &ProviderChangeSet) -> Result<ChangeFacts> {
    let summary = ProviderDiffBuilder::build_changes(changes)
        .as_deref()
        .map(EditsSummary::from_patch);
    let (files, additions, deletions) = match summary {
        Some(EditsSummary::Compared {
            files,
            additions,
            deletions,
        }) => (
            Some(u64::try_from(files)?),
            Some(u64::try_from(additions)?),
            Some(u64::try_from(deletions)?),
        ),
        Some(EditsSummary::Unavailable { .. }) | None => (None, None, None),
    };
    Ok(ChangeFacts {
        files,
        additions,
        deletions,
    })
}
