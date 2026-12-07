use anyhow::Result;
use forge_buffer::width::WidthProfile;
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use super::super::{
    checkpoint::EditsSummary,
    exchange::{
        ExchangeOwner,
        host_effect::{self, DisplayFacts},
    },
    transcript::SourcePosition,
};
use crate::{buffer::projection::ProjectedEntry, storage::IndexedFileChanges};

/// Retain one callback heading and the immutable address of its reported patch.
#[derive(Debug, Deserialize, Serialize)]
pub(super) struct SettledHostChange {
    event_id: i64,
    exchange_id: String,
    display: DisplayFacts,
}

impl SettledHostChange {
    /// Capture the host callbacks rendered outside Activity in this conversation section.
    pub(super) fn capture(
        connection: &Connection,
        owner: ExchangeOwner<'_>,
        cutoff: i64,
        after: SourcePosition,
        before: Option<SourcePosition>,
        first: bool,
        split: bool,
    ) -> Result<Vec<Self>> {
        let mut changes = Vec::new();
        for (event_id, display, native_opening) in host_effect::display(connection, owner, cutoff)?
        {
            if matches!(display.summary, EditsSummary::Compared { files: 0, .. }) {
                continue;
            }
            if split {
                let placed = match native_opening {
                    Some(opening) => {
                        let position = SourcePosition::at(opening);
                        after < position && before.is_none_or(|before| position < before)
                    }
                    None => first,
                };
                if !placed {
                    continue;
                }
            }
            changes.push(Self {
                event_id,
                exchange_id: owner.exchange_id.to_owned(),
                display,
            });
        }
        Ok(changes)
    }

    /// Render only the heading and route patch activation to its original callback.
    pub(super) fn render(
        &self,
        width: &WidthProfile,
        session_id: &str,
        section_id: &str,
    ) -> Result<ProjectedEntry> {
        ProjectedEntry::retained_host_file_changes(
            width,
            section_id,
            self.display.identity.clone(),
            self.display.summary.clone(),
            IndexedFileChanges::host(session_id, &self.exchange_id, self.event_id),
        )
    }
}

#[cfg(test)]
mod tests {
    use anyhow::Context;
    use forge_buffer::identity::TargetId;
    use forge_provider_api::{ProviderChangeKind, ProviderFileChange, control::ToolCallId};

    use crate::{
        buffer::projection::TranscriptAction,
        exchange::{ExchangeOutcome, ProviderDiffBuilder},
        session::SessionStore,
        storage::{
            SqliteStore,
            test::{running_exchange, seed_event_turn_request, session},
        },
        tools::lsp::HostFileChange,
    };

    use super::*;

    #[test]
    fn closed_host_callback_keeps_its_heading_and_defers_the_exact_patch() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let mut store = SqliteStore::open_event_history(directory.path())?;
        store.save_session(&session("session", "/workspace"))?;
        let mut exchange = running_exchange("exchange");
        store.save_event_exchange_opening(&exchange)?;
        let address = crate::turn::test_support::address(&exchange, "callback-turn");
        seed_event_turn_request(&store, &address.scope, 10)?;
        let callback = HostFileChange {
            reservation: None,
            scope: address.scope,
            call_id: ToolCallId::new("host-callback")?,
            native_item_id: None,
            changes: vec![ProviderFileChange {
                path: "callback.txt".into(),
                move_path: None,
                kind: ProviderChangeKind::Update,
                diff: "@@ -1 +1 @@\n-unique-old-patch\n+unique-new-patch\n".into(),
            }]
            .into(),
        };
        assert!(
            exchange.commit_host_file_change(&callback, |current, edit| {
                store.save_addressed_host_file_change(current, edit, false)
            })?
        );
        exchange.cancellation_requested = true;
        exchange.finish(ExchangeOutcome::Cancelled, 20)?;
        store.save_event_stopped_exchange(&exchange)?;

        let root = directory.path();
        let reopened = SqliteStore::open_event_history(root)?;
        let width = WidthProfile::default();
        let summary = reopened
            .indexed_transcript_summary("session", &exchange.id, &width)?
            .context("settled exchange lost its summary")?;
        let heading_id = callback.heading_id()?;
        let heading = summary
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == heading_id)
            .context("settled exchange lost the live callback heading")?;
        assert!(
            heading
                .text
                .row(0)
                .is_some_and(|row| row.contains("Host file changes 1 file +1 -1"))
        );
        let Some(TranscriptAction::ProviderChanges { source }) =
            summary.action.get(&TargetId(heading_id))
        else {
            anyhow::bail!("settled host changes lost their exact patch address");
        };
        let expected = ProviderDiffBuilder::build_changes(&callback.changes)
            .context("fixture has no patch")?;
        assert_eq!(source.load(root)?, expected);
        let json: String = reopened.connection().query_row(
            "SELECT summary FROM exchange_summary WHERE exchange_id = ?1",
            [&exchange.id],
            |row| row.get(0),
        )?;
        assert!(!json.contains("unique-new-patch"));
        Ok(())
    }
}
