use crate::error::Result;
use rusqlite::Connection;

use crate::checkpoint::CheckpointRecord;
use crate::exchange::Exchange;

use super::event_store::{
    SettlementPayload,
    checkpoint::{ClosingCapture, capture_final},
};
use super::{ForegroundCloseCheckpoint, SettledObservedChild, SqliteStore};

impl SqliteStore {
    /// Write the closing checkpoint and exchange through the caller's transaction.
    pub(super) fn write_indexed_foreground_close(
        connection: &Connection,
        root: &std::path::Path,
        objects: &super::objects::ObjectStore,
        exchange: &Exchange,
        checkpoint: Option<&ForegroundCloseCheckpoint<'_>>,
        payload: &SettlementPayload<'_>,
    ) -> Result<()> {
        if let Some(closing) = checkpoint
            && matches!(
                capture_final(
                    connection,
                    objects,
                    exchange,
                    closing.checkpoint,
                    closing.previous_before,
                    closing.previous_after,
                )?,
                ClosingCapture::AlreadyCommitted
            )
        {
            return Ok(());
        }
        Self::write_event_exchange_close_with_settlement(
            connection, root, objects, exchange, payload,
        )
    }

    /// Commit the closing workspace boundary, exchange contents, and observed children in one transaction.
    pub(crate) fn save_event_final_checkpoint_with_children(
        &mut self,
        checkpoint: &CheckpointRecord,
        exchange: &Exchange,
        previous_before: Option<&str>,
        previous_after: Option<&str>,
        observed_children: &[SettledObservedChild<'_>],
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let writer = self.connection.writer(&self.data_root)?;
        let payload = self.settlement_payload(&exchange.id, observed_children);
        writer
            .commit_borrowed(
                super::writer::WriteScope::Session(exchange.session_id.clone()),
                |transaction| {
                    Self::write_indexed_foreground_close(
                        transaction,
                        &self.data_root,
                        &self.objects,
                        exchange,
                        Some(&ForegroundCloseCheckpoint {
                            checkpoint,
                            previous_before,
                            previous_after,
                        }),
                        &payload,
                    )
                    .map_err(forge_harness_storage::StorageError::from)
                },
            )
            .map_err(crate::HarnessError::from)?;
        self.clear_deferred_settlement(&exchange.id);
        Ok(())
    }

    /// Recognize only the manifest write error returned directly by its transaction owner.
    pub(crate) fn closing_manifest_unavailable(error: &crate::HarnessError) -> bool {
        use forge_harness_storage::StorageError;

        matches!(
            error,
            crate::HarnessError::StorageError(error)
                if matches!(error.as_ref(), StorageError::Owner(source)
                    if source.is::<forge_harness_storage::checkpoint::ClosingManifestWrite>())
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::{ExchangeOutcome, ExchangeState};
    use crate::session::SessionStore;
    use crate::storage::test::{running_exchange, session};

    #[test]
    fn closing_checkpoint_and_summary_rollback_together() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session("session", "D:/work"))?;
        let mut exchange = running_exchange("provisional");
        store.save_allocated_exchange_opening(&mut exchange, None, None)?;
        let mut before = CheckpointRecord {
            id: String::new(),
            session_id: exchange.session_id.clone(),
            workspace: "D:/work".into(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: Vec::new(),
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 11,
        };
        before.id = store.save_initial_checkpoint(&before, &exchange, "check-owner")?;
        exchange.checkpoint_before = Some(before.id.clone());
        exchange.check_owner = Some("check-owner".into());
        exchange.commit_begin_finalization(ExchangeOutcome::Complete, 20, |staged, _| {
            store.save_event_finalization(staged, 20)
        })?;

        let after = CheckpointRecord {
            id: String::new(),
            head: "new-head".into(),
            created_at_ms: 21,
            ..before.clone()
        };
        let after_id = store.checkpoint_identity(&after)?;
        exchange.checkpoint_after = Some(after_id.clone());
        store.connection().execute_batch(
            "CREATE TRIGGER reject_summary BEFORE UPDATE ON exchange_summary
             BEGIN SELECT RAISE(ABORT, 'summary refused'); END;",
        )?;
        let error = exchange
            .commit_finish(ExchangeOutcome::Complete, 22, |staged, _| {
                store.save_event_final_checkpoint_with_children(
                    &after,
                    staged,
                    Some(&before.id),
                    None,
                    &[],
                )
            })
            .expect_err("summary failure must abort close");
        assert!(crate::storage::distinct_cause_message(&error).contains("summary refused"));
        assert!(!SqliteStore::closing_manifest_unavailable(&error));
        assert_eq!(exchange.state(), ExchangeState::Finalizing);
        assert!(store.load_checkpoint(&after_id)?.is_none());
        assert!(!store.has_exchange_summary(&exchange.session_id, &exchange.id)?);
        assert!(store.connection().query_row(
            "SELECT close_intent_json IS NOT NULL AND closing_checkpoint_id IS NULL AND state = 1
             FROM exchange WHERE session_id = ?1 AND id = ?2",
            rusqlite::params![exchange.session_id, exchange.id],
            |row| row.get::<_, bool>(0),
        )?);

        store
            .connection()
            .execute_batch("DROP TRIGGER reject_summary;")?;
        exchange.commit_finish(ExchangeOutcome::Complete, 22, |staged, _| {
            store.save_event_final_checkpoint_with_children(
                &after,
                staged,
                Some(&before.id),
                None,
                &[],
            )
        })?;
        assert!(store.load_checkpoint(&after_id)?.is_some());
        assert!(store.has_exchange_summary(&exchange.session_id, &exchange.id)?);
        let (baseline, closing, intent): (String, String, Option<String>) =
            store.connection().query_row(
                "SELECT baseline_checkpoint_id, closing_checkpoint_id, close_intent_json
             FROM exchange WHERE session_id = ?1 AND id = ?2",
                rusqlite::params![exchange.session_id, exchange.id],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?;
        assert_eq!((baseline, closing, intent), (before.id, after_id, None));
        Ok(())
    }
}
