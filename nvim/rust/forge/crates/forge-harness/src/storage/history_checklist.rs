use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::exchange::{
    ChecklistAttribution, ChecklistSnapshot, ChecklistTracker, Exchange, ToolClock,
};
use crate::provider::{ProviderChecklistUpdate, ScopeOwner, TurnAddress};

/// A historical checklist revision committed under its original running turn.
pub(crate) struct CommittedChecklist {
    pub(crate) exchange_id: String,
    pub(crate) turn_id: String,
    pub(crate) previous_revision: Option<u64>,
    pub(crate) snapshot: ChecklistSnapshot,
    pub(crate) elapsed_ms: u64,
}

fn write(
    connection: &Connection,
    exchange_id: &str,
    turn_id: &str,
    address: &TurnAddress,
    previous_revision: Option<u64>,
    snapshot: &ChecklistSnapshot,
) -> Result<()> {
    let owner = address.scope.owner();
    let updated = connection.execute(
        "UPDATE exchange_record SET payload=json_set(payload,'$.checklist',json(?4))
         WHERE id=?1 AND session_id=?2 AND agent_id=?3 AND (payload -> '$.checklist.revision') IS ?5
           AND EXISTS(
               SELECT 1 FROM exchange_turn_address AS owner
               WHERE owner.exchange_id=?1 AND owner.session_id=?2 AND owner.agent_id=?3
                 AND owner.turn_id=?6 AND owner.invocation_thread=?7
                 AND owner.invocation_exchange=?8 AND owner.invocation_turn=?9
                 AND owner.native_thread=?10 AND owner.native_turn=?11 AND owner.settled=0
           )",
        params![
            exchange_id,
            owner.session_id().as_str(),
            owner.agent_id().as_str(),
            super::encode(snapshot)?,
            previous_revision.map(|revision| revision.to_string()),
            turn_id,
            address.scope.thread_id.as_str(),
            address.scope.exchange_id.as_str(),
            address.scope.turn_id.as_str(),
            address.thread_id.as_str(),
            address.turn_id.as_str()
        ],
    )?;
    ensure!(
        updated == 1,
        "checklist predecessor or original durable turn changed"
    );
    Ok(())
}

/// Attach a tool to its retained checklist in the transaction that writes its owning evidence.
pub(super) fn write_attribution(
    connection: &Connection,
    exchange: &Exchange,
    attribution: &ChecklistAttribution,
) -> Result<()> {
    let (turn_id, tool, _) = exchange
        .tool_history_record(&attribution.call)
        .context("attributed checklist tool has no canonical owner")?;
    let updated = connection.execute(
        "UPDATE tool_output_owner SET projection=json_set(projection,'$.checklist_item_id',?4)
         WHERE exchange_id=?1 AND turn_id=?2 AND tool_id=?3
           AND json_extract(projection,'$.checklist_item_id') IS NULL",
        params![exchange.id, turn_id, tool.id, attribution.target],
    )?;
    ensure!(
        updated == 1,
        "tool checklist attribution changed its committed predecessor"
    );
    write(
        connection,
        &exchange.id,
        turn_id,
        &attribution.call.turn,
        Some(attribution.snapshot.revision),
        &attribution.snapshot,
    )?;
    Ok(())
}

impl super::SqliteStore {
    /// Commit native checklist evidence without writing the original turn's other records.
    pub(crate) fn save_checklist_update(
        &mut self,
        exchange: &Exchange,
        address: &TurnAddress,
        snapshot: &ChecklistSnapshot,
    ) -> Result<()> {
        let previous_revision = exchange
            .checklist
            .as_ref()
            .map(|snapshot| snapshot.revision);
        ensure!(
            snapshot.revision == previous_revision.unwrap_or_default().saturating_add(1),
            "checklist update does not advance its original revision"
        );
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_checklist_update(exchange, address, snapshot);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let turn = exchange
            .turn_by_address(address)
            .context("checklist has no original turn")?;
        write(
            &transaction,
            &exchange.id,
            turn.id(),
            address,
            previous_revision,
            snapshot,
        )?;
        super::history_order::advance_observed_elapsed(
            &transaction,
            &exchange.id,
            exchange.metrics.observed_elapsed_ms,
        )?;
        transaction.commit()?;
        Ok(())
    }

    /// Resolve an older running turn without hydrating its exchange history.
    pub(crate) fn save_retained_checklist(
        &mut self,
        session_id: &str,
        address: &TurnAddress,
        update: &ProviderChecklistUpdate,
        now_ms: i64,
    ) -> Result<Option<CommittedChecklist>> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        if self.uses_event_history() {
            return self.save_event_retained_checklist(session_id, address, update, now_ms);
        }
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(owner) =
            super::history_turn_metadata::load_owner(&transaction, session_id, address)?
        else {
            return Ok(None);
        };
        ensure!(!owner.settled, "completed turn rejects checklist updates");

        let previous: Option<String> = transaction.query_row(
            "SELECT json_extract(payload,'$.checklist') FROM exchange_record WHERE id=?1",
            [&owner.exchange_id],
            |row| row.get(0),
        )?;
        let previous = previous
            .as_deref()
            .map(super::decode::<ChecklistSnapshot>)
            .transpose()?;
        let previous_revision = previous.as_ref().map(|snapshot| snapshot.revision);
        let mut tracker = previous
            .map(ChecklistTracker::from_snapshot)
            .unwrap_or_default();
        let snapshot = tracker.replace(update).clone();
        let clock: ToolClock = super::decode(
            owner
                .clock
                .as_deref()
                .context("checklist owner has no clock")?,
        )?;
        let elapsed_ms = clock.elapsed(now_ms);
        write(
            &transaction,
            &owner.exchange_id,
            &owner.turn_id,
            address,
            previous_revision,
            &snapshot,
        )?;
        super::history_order::advance_observed_elapsed(
            &transaction,
            &owner.exchange_id,
            elapsed_ms,
        )?;
        transaction.commit()?;
        Ok(Some(CommittedChecklist {
            exchange_id: owner.exchange_id,
            turn_id: owner.turn_id,
            previous_revision,
            snapshot,
            elapsed_ms,
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;

    fn save_running_checklist_exchange(
        store: &mut crate::storage::SqliteStore,
        exchange: &mut Exchange,
        address: &TurnAddress,
    ) -> Result<()> {
        if store.uses_event_history() {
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
            assert!(store.save_native_turn_start(exchange, &start)?);
        } else {
            exchange.start_turn(address.clone(), 30)?;
            store.save_exchange(exchange)?;
        }
        Ok(())
    }

    #[test]
    fn addressed_checklist_commits_original_turn_revision_and_elapsed_atomically() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("checklist");
        let address = crate::turn::test_support::address(&exchange, "turn");
        save_running_checklist_exchange(&mut store, &mut exchange, &address)?;
        let prior_elapsed = exchange.metrics.observed_elapsed_ms;
        exchange.metrics.observe_elapsed(25);
        let snapshot = ChecklistSnapshot {
            revision: 1,
            scope_id: "native".to_owned(),
            ..Default::default()
        };
        let reject_timing = if store.uses_event_history() {
            "CREATE TEMP TRIGGER reject_checklist_timing BEFORE INSERT ON session_event
             WHEN NEW.kind = 'exchange_clock_changed'
             BEGIN SELECT RAISE(ABORT,'checklist timing unavailable'); END;"
        } else {
            "CREATE TEMP TRIGGER reject_checklist_timing BEFORE UPDATE ON exchange_tool_timing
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
        let reject_turn_rewrite = if store.uses_event_history() {
            "CREATE TEMP TRIGGER reject_turn_rewrite BEFORE UPDATE ON session_event
             WHEN OLD.kind IN ('turn_requested', 'turn_resolved', 'turn_timing')
             BEGIN SELECT RAISE(ABORT,'checklist rewrote its turn'); END;"
        } else {
            "CREATE TEMP TRIGGER reject_turn_rewrite BEFORE UPDATE ON exchange_turn_header
             BEGIN SELECT RAISE(ABORT,'checklist rewrote its turn'); END;"
        };
        store.connection().execute_batch(reject_turn_rewrite)?;
        store.save_checklist_update(&exchange, &address, &snapshot)?;
        let error = store
            .save_checklist_update(&exchange, &address, &snapshot)
            .unwrap_err();
        assert!(format!("{error:#}").contains("checklist predecessor"));
        let other = crate::turn::test_support::address(&exchange, "other");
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
        use crate::exchange::ChecklistTracker;
        use forge_provider_api::{
            ChecklistStatus, InspectableArguments, ItemEvent, ItemId, ItemStart,
            ProviderChecklistEntry, ProviderChecklistUpdate, ProviderEvent, TextUpdate,
            ToolDescriptor, ToolItemEvent,
        };

        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
        let mut exchange = super::super::test::running_exchange("tool-checklist");
        let address = crate::turn::test_support::address(&exchange, "turn");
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
        let reject_checklist = if store.uses_event_history() {
            "CREATE TEMP TRIGGER refuse_tool_checklist BEFORE INSERT ON session_event
             WHEN NEW.kind = 'tool_checklist_attributed'
             BEGIN SELECT RAISE(ABORT,'tool checklist unavailable'); END;"
        } else {
            "CREATE TEMP TRIGGER refuse_tool_checklist BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'tool checklist unavailable'); END;"
        };
        store.connection().execute_batch(reject_checklist)?;
        let error = store
            .save_checklist_tool_admission(&exchange, &admission, &attribution)
            .unwrap_err();
        assert!(format!("{error:#}").contains("tool checklist unavailable"));
        let rejected = store
            .load_exchange(&exchange.id)?
            .context("original tool owner")?;
        assert!(rejected.tool_history_record(&attribution.call).is_none());
        assert_eq!(rejected.checklist, exchange.checklist);
        store
            .connection()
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
        store.connection().execute_batch(reject_checklist)?;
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

        store
            .connection()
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
