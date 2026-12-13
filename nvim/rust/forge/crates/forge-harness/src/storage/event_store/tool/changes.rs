use std::path::Path;

use anyhow::{Context, Result};
use forge_harness_storage::tool::changes::{self, ChangeFacts};
use forge_provider_api::ProviderChangeSet;

use crate::exchange::ProviderDiffBuilder;

use super::super::{
    artifact::record::ArtifactId, checkpoint::EditsSummary, exchange::host_effect,
    notice::NoticeKind, projection::display,
};
#[cfg(test)]
use super::ToolOwner;

#[cfg(test)]
mod tests;

/// Pin the reported patch of one displayed operation.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct IndexedFileChanges {
    session_id: String,
    address: ChangeAddress,
}

#[derive(Clone, Debug, Eq, PartialEq)]
enum ChangeAddress {
    SavedHost {
        notice_id: i64,
        artifact_id: ArtifactId,
    },
    SavedTool(i64),
}

impl IndexedFileChanges {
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
            ChangeAddress::SavedTool(id) => changes::saved(&snapshot, &self.session_id, *id)?,
            ChangeAddress::SavedHost {
                notice_id,
                artifact_id,
            } => {
                let objects = crate::storage::objects::open(root)?;
                let retained = display::visible_notice(&snapshot, &self.session_id, *notice_id)?;
                anyhow::ensure!(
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
