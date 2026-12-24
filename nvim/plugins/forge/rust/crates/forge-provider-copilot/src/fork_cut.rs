//! Translate a Forge checkpoint to the exclusive boundary used by Copilot fork.

use crate::error::native_failure;
use crate::failure::Result;
use copilot_sdk::rpc::{EventsCursorStatus, EventsReadResult};
use forge_provider_api::{CheckpointId, ProviderError, ProviderErrorKind, ProviderOperation};
use std::collections::HashSet;

/// Translate an inclusive Forge checkpoint into Copilot's exclusive fork boundary.
pub(super) enum ForkCut {
    Before(CheckpointId),
    Tip,
}

/// Find the event immediately after a verified root checkpoint.
pub(super) async fn resolve_fork_cut<F>(
    checkpoint: &CheckpointId,
    operation: ProviderOperation,
    mut read_page: impl FnMut(Option<String>) -> F,
) -> Result<Option<ForkCut>, ProviderError>
where
    F: Future<Output = Result<EventsReadResult, ProviderError>> + Send,
{
    let mut cursor = None;
    let mut cursors = HashSet::new();
    let mut found = false;
    loop {
        let page = read_page(cursor).await?;
        if page.cursor_status != EventsCursorStatus::Ok {
            return Err(native_failure(
                operation,
                ProviderErrorKind::HistoryConflict,
            ));
        }
        for event in page
            .events
            .into_iter()
            .filter(|event| event.ephemeral != Some(true))
        {
            if found {
                if event.id == checkpoint.as_str() {
                    return Err(native_failure(
                        operation,
                        ProviderErrorKind::HistoryConflict,
                    ));
                }
                let successor = CheckpointId::new(event.id)
                    .map_err(|_| native_failure(operation, ProviderErrorKind::Protocol))?;
                return Ok(Some(ForkCut::Before(successor)));
            }
            found = event.agent_id.is_none() && event.id == checkpoint.as_str();
        }
        if !page.has_more {
            return Ok(found.then_some(ForkCut::Tip));
        }
        if !cursors.insert(page.cursor.clone()) {
            return Err(native_failure(
                operation,
                ProviderErrorKind::HistoryConflict,
            ));
        }
        cursor = Some(page.cursor);
    }
}

