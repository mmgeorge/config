use anyhow::Result;

use crate::exchange::{ChecklistSnapshot, Exchange};
use crate::provider::{ProviderChecklistUpdate, TurnAddress};

/// A historical checklist revision committed under its original running turn.
pub(crate) struct CommittedChecklist {
    pub(crate) exchange_id: String,
    pub(crate) turn_id: String,
    pub(crate) previous_revision: Option<u64>,
    pub(crate) snapshot: ChecklistSnapshot,
    pub(crate) elapsed_ms: u64,
}

impl super::SqliteStore {
    /// Commit native checklist evidence without writing the original turn's other records.
    pub(crate) fn save_checklist_update(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        snapshot: &ChecklistSnapshot,
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        self.save_event_checklist_update(exchange, address, snapshot)
    }

    /// Resolve an older running turn without hydrating its exchange history.
    pub(crate) fn save_retained_checklist(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        update: &ProviderChecklistUpdate,
    ) -> Result<Option<CommittedChecklist>> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        self.save_event_retained_checklist(session_id, address, update)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use anyhow::Context;

    fn save_running_checklist_exchange(
        store: &mut crate::storage::SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
        {
            use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

            store.save_event_exchange_opening(exchange)?;
            crate::storage::test::seed_event_turn_request(store, &address.scope, 29)?;
            let start = exchange
                .observe_provider_evidence(
                    &address.scope.clone().into(),
                    &ProviderEvent::Turn {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        event: TurnEvent::Started(TurnStarted::new(30)),
                    },
                    30,
                    Vec::new(),
                )?
                .turn_start
                .context("checklist fixture has no native start")?;
            assert!(store.save_native_turn_start(exchange, &start, &[])?);
        }
        Ok(())
    }

    #[test]
    fn addressed_checklist_commits_original_turn_revision_and_elapsed_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        save_running_checklist_exchange(&mut store, &mut exchange, &address)?;
        let prior_elapsed = exchange.metrics.observed_elapsed_ms;
        exchange.metrics.observe_elapsed(25);
        let snapshot = ChecklistSnapshot {
            revision: 1,
            scope_id: "native".to_owned(),
            ..Default::default()
        };
        let reject_timing = {
            "CREATE TEMP TRIGGER reject_checklist_timing BEFORE UPDATE OF observed_elapsed_ms ON exchange
             BEGIN SELECT RAISE(ABORT,'checklist timing unavailable'); END;"
        };
        store.connection().execute_batch(reject_timing)?;
        let error = store
            .save_checklist_update(&exchange, &address, &snapshot)
            .unwrap_err();
        assert!(format!("{error:#}").contains("checklist timing unavailable"));
        let rejected = store
            .load_exchange(&exchange.id)?
            .context("retained checklist owner")?;
        assert!(rejected.checklist.is_none());
        assert_eq!(rejected.metrics.observed_elapsed_ms, prior_elapsed);

        store
            .connection()
            .execute_batch("DROP TRIGGER reject_checklist_timing")?;
        let reject_turn_rewrite = {
            "CREATE TEMP TRIGGER reject_turn_rewrite BEFORE UPDATE ON turn
             BEGIN SELECT RAISE(ABORT,'checklist rewrote its turn'); END;"
        };
        store.connection().execute_batch(reject_turn_rewrite)?;
        store.save_checklist_update(&exchange, &address, &snapshot)?;
        let error = store
            .save_checklist_update(&exchange, &address, &snapshot)
            .unwrap_err();
        assert!(format!("{error:#}").contains("checklist predecessor changed"));
        let other = crate::storage::test::indexed_turn_address(&exchange, "99");
        assert!(
            store
                .save_checklist_update(&exchange, &other, &snapshot)
                .is_err()
        );
        let reopened = super::super::SqliteStore::read_only(root.path())?;
        let retained = reopened
            .load_exchange(&exchange.id)?
            .context("committed checklist")?;
        assert_eq!(retained.checklist, Some(snapshot));
        assert_eq!(retained.metrics.observed_elapsed_ms, 25);
        Ok(())
    }

    #[test]
    fn tool_admission_and_output_commit_checklist_attribution_atomically() -> Result<()> {
        use crate::exchange::{ChecklistAttribution, ChecklistTracker};
        use forge_provider_api::{
            ChecklistStatus, InspectableArguments, ItemEvent, ItemId, ItemStart,
            ProviderChecklistEntry, ProviderChecklistUpdate, ProviderEvent, TextUpdate,
            ToolDescriptor, ToolItemEvent,
        };

        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("1");
        let address = crate::storage::test::indexed_turn_address(&exchange, "1");
        save_running_checklist_exchange(&mut store, &mut exchange, &address)?;
        let mut tracker = ChecklistTracker::default();
        tracker.replace(&ProviderChecklistUpdate {
            scope_id: "plan".into(),
            name: None,
            complete: false,
            replace_entries: true,
            entry_list: vec![ProviderChecklistEntry {
                provider_id: None,
                content: "run tests".into(),
                priority: None,
                status: ChecklistStatus::InProgress,
                provider_ordinal: 0,
            }],
        });
        let target = tracker
            .attribution_target()
            .context("active checklist step")?
            .to_owned();
        store.save_checklist_update(&exchange, &address, tracker.snapshot())?;
        exchange.checklist = Some(tracker.snapshot().clone());
        tracker.mark_attributed(&target);
        let attributed = tracker.snapshot().clone();
        let tool_start = || {
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "test".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::Value::Null),
            }))
        };
        let observe = |exchange: &mut Exchange, item_id, event| {
            exchange.observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id,
                    event,
                },
                40,
                Vec::new(),
            )
        };
        let first = ItemId::new("first")?;
        let evidence = observe(&mut exchange, first.clone(), tool_start())?;
        let admission = evidence.tool_lifecycle.context("admitted first tool")?;
        let attribution = ChecklistAttribution {
            call: admission.call.clone(),
            target: target.clone(),
            snapshot: attributed.clone(),
        };
        let writer = crate::storage::writer::HistoryWriter::for_root(root.path())?;
        let reject_checklist = {
            "CREATE TEMP TRIGGER refuse_tool_checklist BEFORE UPDATE OF attributed ON checklist_item
             BEGIN SELECT RAISE(ABORT,'tool checklist unavailable'); END;"
        };
        writer.connection()?.execute_batch(reject_checklist)?;
        let error = store
            .save_checklist_tool_admission(&exchange, &admission, &attribution)
            .unwrap_err();
        assert!(format!("{error:#}").contains("tool checklist unavailable"));
        let rejected = store
            .load_exchange(&exchange.id)?
            .context("original tool owner")?;
        assert!(rejected.tool_history_record(&attribution.call).is_none());
        assert_eq!(rejected.checklist, exchange.checklist);
        writer
            .connection()?
            .execute_batch("DROP TRIGGER refuse_tool_checklist")?;
        assert!(store.save_checklist_tool_admission(&exchange, &admission, &attribution)?);
        exchange.checklist = Some(attributed.clone());
        let turn = exchange
            .turn_by_address(&address)
            .context("original tool turn")?
            .id()
            .to_owned();
        assert!(exchange.attribute_tool(&turn, &first, &target)?);

        let second = ItemId::new("second")?;
        let evidence = observe(&mut exchange, second.clone(), tool_start())?;
        let admission = evidence.tool_lifecycle.context("admitted second tool")?;
        assert!(store.save_addressed_item_admission(&exchange, None, Some(&admission))?);
        let output = observe(
            &mut exchange,
            second,
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("done".into())),
            },
        )?
        .tool_output
        .context("appended tool output")?;
        let attribution = ChecklistAttribution {
            call: output.call.clone(),
            target,
            snapshot: attributed,
        };
        writer.connection()?.execute_batch(reject_checklist)?;
        let error = store
            .save_checklist_tool_append(&exchange, &output, &attribution)
            .unwrap_err();
        assert!(format!("{error:#}").contains("tool checklist unavailable"));
        let rejected = store
            .load_exchange(&exchange.id)?
            .context("retained tool owner")?;
        let (_, tool, _) = rejected
            .tool_history_record(&attribution.call)
            .context("retained tool")?;
        assert_eq!(tool.output.len(), 0);
        assert!(tool.checklist_item_id.is_none());

        writer
            .connection()?
            .execute_batch("DROP TRIGGER refuse_tool_checklist")?;
        store.save_checklist_tool_append(&exchange, &output, &attribution)?;
        let reopened = super::super::SqliteStore::read_only(root.path())?;
        let retained = reopened
            .load_exchange(&exchange.id)?
            .context("committed attributed tool")?;
        let (_, tool, _) = retained
            .tool_history_record(&attribution.call)
            .context("committed tool")?;
        assert_eq!(tool.output, "done");
        assert_eq!(
            tool.checklist_item_id.as_deref(),
            Some(attribution.target.as_str())
        );
        assert_eq!(retained.checklist, Some(attribution.snapshot));
        Ok(())
    }
}
