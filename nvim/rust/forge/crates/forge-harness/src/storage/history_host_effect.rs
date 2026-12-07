use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior, params};

use crate::exchange::{Exchange, HostFileChangeEdit};
use crate::provider::ScopeOwner;
use crate::tools::lsp::HostFileChange;

impl super::SqliteStore {
    /// Persist the staged callback against its durable owner and exact predecessor.
    pub(crate) fn save_addressed_host_file_change(
        &mut self,
        exchange: &Exchange,
        edit: HostFileChangeEdit,
        retain_completion: bool,
    ) -> Result<()> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        let indexed = self.uses_event_history();
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if indexed {
            // The native terminal transaction already owns checkpoint and clock evidence.
            super::event_store::record_host_file_change(
                &transaction,
                exchange,
                edit,
                crate::provider::retry::now_ms(),
            )?;
            transaction.commit()?;
            return Ok(());
        }
        let checkpoint = retain_completion
            .then_some(exchange.provider_checkpoint_id.as_deref())
            .flatten();
        write_file_change(
            &transaction,
            exchange,
            edit,
            exchange.host_file_changes.len(),
            checkpoint,
        )?;
        if retain_completion {
            let updated = transaction.execute(
                "UPDATE exchange_tool_timing SET clock=json_set(clock,'$.clock',json(?2)) WHERE exchange_id=?1",
                params![exchange.id, super::encode(&exchange.clock)?],
            )?;
            ensure!(
                updated == 1,
                "host file completion has no durable exchange clock"
            );
        }
        transaction.commit()?;
        Ok(())
    }
}

/// Persist the named callbacks with their owner's managed completion.
pub(super) fn write_completion_file_changes(
    connection: &Connection,
    exchange: &Exchange,
    edits: &[HostFileChangeEdit],
) -> Result<()> {
    let appended = |edit: &HostFileChangeEdit| matches!(edit, HostFileChangeEdit::Append { .. });
    let previous_count = exchange
        .host_file_changes
        .len()
        .checked_sub(edits.iter().filter(|edit| appended(edit)).count())
        .context("invalid host file completion boundary")?;
    // Correlate the retained prefix first so each append compares its final predecessor.
    for edit in edits
        .iter()
        .filter(|edit| !appended(edit))
        .chain(edits.iter().filter(|edit| appended(edit)))
    {
        write_file_change(connection, exchange, *edit, previous_count, None)?;
    }
    Ok(())
}

fn write_file_change(
    connection: &Connection,
    exchange: &Exchange,
    edit: HostFileChangeEdit,
    correlation_count: usize,
    provider_checkpoint: Option<&str>,
) -> Result<()> {
    let change = exchange
        .host_file_changes
        .get(edit.position())
        .context("missing staged host file change")?;
    check_file_change_owner(connection, exchange, change)?;
    let (path, compare, length) = match edit {
        HostFileChangeEdit::Append { position } => {
            let predecessor = position.checked_sub(1);
            (
                "$.host_file_changes[#]".to_owned(),
                format!("$.host_file_changes[{}]", predecessor.unwrap_or(0)),
                position,
            )
        }
        HostFileChangeEdit::Correlate { position } => {
            ensure!(
                change.native_item_id.is_some(),
                "missing staged native file correlation"
            );
            let path = format!("$.host_file_changes[{position}]");
            (path.clone(), path, correlation_count)
        }
    };
    let length = i64::try_from(length)?;
    let (count, prior): (i64, Option<String>) = connection
        .query_row(
            "SELECT json_array_length(payload,'$.host_file_changes'),json_extract(payload,?4)
         FROM exchange_record WHERE id=?1 AND session_id=?2 AND agent_id=?3
           AND json_type(payload,'$.host_file_changes')='array'",
            params![exchange.id, exchange.session_id, exchange.agent_id, compare],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .context("host file effect has no durable exchange owner")?;
    let retained = prior
        .as_deref()
        .map(super::decode::<HostFileChange>)
        .transpose()?;
    let matches = match edit {
        HostFileChangeEdit::Append { position } => {
            let previous = position
                .checked_sub(1)
                .map(|index| &exchange.host_file_changes[index]);
            retained.as_ref() == previous
        }
        HostFileChangeEdit::Correlate { .. } => retained.is_some_and(|previous| {
            previous.scope == change.scope
                && previous.call_id == change.call_id
                && previous.changes == change.changes
                && previous.native_item_id.is_none()
        }),
    };
    ensure!(
        count == length && matches,
        "durable host file effect predecessor changed"
    );
    let updated = connection.execute(
        "UPDATE exchange_record
         SET payload=json_set(
             CASE WHEN ?8 IS NULL THEN payload ELSE json_set(payload,'$.provider_checkpoint_id',?8) END,
             ?4,json(?5))
         WHERE id=?1 AND session_id=?2 AND agent_id=?3
           AND json_array_length(payload,'$.host_file_changes')=?6 AND json_extract(payload,?7) IS ?9",
        params![exchange.id, exchange.session_id, exchange.agent_id, path,
            super::encode(change)?, length, compare, provider_checkpoint, prior],
    )?;
    ensure!(
        updated == 1,
        "durable host file effect changed before staging"
    );
    Ok(())
}

fn check_file_change_owner(
    connection: &Connection,
    exchange: &Exchange,
    change: &HostFileChange,
) -> Result<()> {
    let scope = &change.scope;
    let owner = scope.owner();
    ensure!(
        owner.session_id().as_str() == exchange.session_id
            && owner.agent_id().as_str() == exchange.agent_id,
        "host file effect crosses original exchange ownership"
    );
    if scope.exchange_id.as_str() == exchange.id && change.native_item_id.is_none() {
        return Ok(());
    }
    let native = change.native_item_id.as_ref().map(|item| item.as_str());
    let admitted: bool = connection.query_row(
        "SELECT EXISTS(
             SELECT 1 FROM exchange_turn_address AS owner
             WHERE owner.exchange_id=?1 AND owner.session_id=?2 AND owner.agent_id=?3
               AND owner.invocation_thread=?4 AND owner.invocation_exchange=?5 AND owner.invocation_turn=?6
               AND (?7 IS NULL OR EXISTS(
                   SELECT 1 FROM exchange_turn_item AS item
                   WHERE item.exchange_id=owner.exchange_id AND item.turn_id=owner.turn_id
                     AND item.kind='tool' AND item.local_id=?7))
         )",
        params![exchange.id, exchange.session_id, exchange.agent_id, scope.thread_id.as_str(),
            scope.exchange_id.as_str(), scope.turn_id.as_str(), native],
        |row| row.get(0),
    )?;
    ensure!(
        admitted,
        "host file effect lost its original durable invocation or native item"
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use forge_provider_api::{
        InspectableArguments, ItemId, ItemStart, ToolDescriptor, control::ToolCallId,
    };

    #[test]
    fn native_file_correlation_changes_only_its_original_callback() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;
        let indexed = store.uses_event_history();
        let mut exchange = super::super::test::running_exchange("file-effects");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let effect = |call_id| -> Result<HostFileChange> {
            Ok(HostFileChange {
                reservation: None,
                scope: address.scope.clone(),
                call_id: ToolCallId::new(call_id)?,
                native_item_id: None,
                changes: Default::default(),
            })
        };
        let first = effect("first")?;
        let last = effect("last")?;
        let record = |exchange: &mut Exchange,
                      store: &mut super::super::SqliteStore,
                      change: &HostFileChange|
         -> Result<()> {
            assert!(exchange.commit_host_file_change(change, |current, edit| {
                store.save_addressed_host_file_change(current, edit, false)
            })?);
            Ok(())
        };
        let scope = address.scope.clone().into();
        let descriptor = ToolDescriptor {
            name: "exec".into(),
            title: "command".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(serde_json::Value::Null),
        };
        if indexed {
            store.save_event_exchange_opening(&exchange)?;
            let error = exchange
                .commit_host_file_change(&first, |current, edit| {
                    store.save_addressed_host_file_change(current, edit, false)
                })
                .unwrap_err();
            assert!(format!("{error:#}").contains("no original admitted invocation"));
            assert!(exchange.host_file_changes.is_empty());
            super::super::test::seed_event_turn_request(&store, &address.scope, 29)?;
            record(&mut exchange, &mut store, &first)?;
            let start = exchange
                .observe_provider_evidence(
                    &scope,
                    &forge_provider_api::ProviderEvent::Turn {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        event: forge_provider_api::TurnEvent::Started(
                            forge_provider_api::turn::TurnStarted::new(30),
                        ),
                    },
                    30,
                    Vec::new(),
                )?
                .turn_start
                .context("fixture turn did not start")?;
            assert!(store.save_native_turn_start(&exchange, &start)?);
            let tool = exchange
                .observe_provider_evidence(
                    &scope,
                    &forge_provider_api::ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: ItemId::new("native")?,
                        event: forge_provider_api::ItemEvent::Started(ItemStart::CommandExecution(
                            descriptor,
                        )),
                    },
                    40,
                    Vec::new(),
                )?
                .tool_lifecycle
                .context("fixture tool did not start")?;
            assert!(store.save_addressed_item_admission(&exchange, None, Some(&tool))?);
        } else {
            store.save_agent_run(&crate::agent::Agent::primary("session", 0))?;
            exchange.start_turn(address.clone(), 30)?;
            crate::turn::test_support::tool(
                &mut exchange,
                &address,
                "native",
                ItemStart::CommandExecution(descriptor),
                [],
                40,
            )?;
            store.save_exchange(&exchange)?;
            record(&mut exchange, &mut store, &first)?;
        }
        record(&mut exchange, &mut store, &last)?;
        let mut correlated = first.clone();
        correlated.native_item_id = Some(ItemId::new("native")?);
        store.connection().execute_batch(if indexed {
            "CREATE TEMP TRIGGER reject_file_correlation BEFORE INSERT ON session_event
             WHEN NEW.kind = 'host_file_correlated'
             BEGIN SELECT RAISE(ABORT,'file correlation unavailable'); END;"
        } else {
            "CREATE TEMP TRIGGER reject_file_correlation BEFORE UPDATE ON exchange_record
             BEGIN SELECT RAISE(ABORT,'file correlation unavailable'); END;"
        })?;
        let error = exchange
            .commit_host_file_change(&correlated, |current, edit| {
                store.save_addressed_host_file_change(current, edit, false)
            })
            .unwrap_err();
        assert!(format!("{error:#}").contains("file correlation unavailable"));
        assert_eq!(exchange.host_file_changes, [first.clone(), last.clone()]);
        let retained = store
            .load_exchange(&exchange.id)?
            .context("retained original effects")?;
        assert_eq!(retained.host_file_changes, exchange.host_file_changes);

        store
            .connection()
            .execute_batch("DROP TRIGGER reject_file_correlation")?;
        assert!(
            exchange.commit_host_file_change(&correlated, |current, edit| {
                store.save_addressed_host_file_change(current, edit, false)
            })?
        );
        let reopened = super::super::SqliteStore::read_only(root.path())?;
        let retained = reopened
            .load_exchange(&exchange.id)?
            .context("retained correlated effects")?;
        assert_eq!(retained.host_file_changes, [correlated, last]);
        assert_eq!(retained.source_node_count(), exchange.source_node_count());
        Ok(())
    }
}
