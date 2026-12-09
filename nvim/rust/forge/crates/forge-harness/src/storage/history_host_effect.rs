use anyhow::Result;
use rusqlite::TransactionBehavior;

use crate::exchange::{Exchange, HostFileChangeEdit};

impl super::SqliteStore {
    /// Persist the staged callback against its durable owner and exact predecessor.
    pub(crate) fn save_addressed_host_file_change(
        &mut self,
        exchange: &Exchange,
        edit: HostFileChangeEdit,
        _retain_completion: bool,
    ) -> Result<()> {
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }

        let writer = self.connection.writer(&self.data_root)?.clone();
        writer.exclusive(|_| {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            // The native terminal transaction already owns checkpoint and clock evidence.
            super::event_store::record_host_file_change(
                &transaction,
                &self.objects,
                exchange,
                edit,
                crate::provider::retry::now_ms(),
            )?;
            transaction.commit()?;
            writer.publish_commit();
            Ok(())
        })?
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;
    use crate::tools::lsp::HostFileChange;
    use anyhow::Context;
    use forge_provider_api::{
        InspectableArguments, ItemId, ItemStart, ProviderChangeKind, ProviderFileChange,
        ToolDescriptor, TurnId, control::ToolCallId,
    };
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    #[test]
    fn native_file_correlation_changes_only_its_original_callback() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;

        let mut exchange = super::super::test::running_exchange("1");
        let mut address = crate::turn::test_support::address(&exchange, "turn");
        address.scope.turn_id = TurnId::new("1")?;
        address.turn_id = address.scope.turn_id()?;
        let effect = |call_id| -> Result<HostFileChange> {
            Ok(HostFileChange {
                reservation: None,
                scope: address.scope.clone(),
                call_id: ToolCallId::new(call_id)?,
                native_item_id: None,
                changes: vec![ProviderFileChange {
                    path: "callback.txt".into(),
                    kind: ProviderChangeKind::Update,
                    move_path: None,
                    diff: "@@ -1 +1 @@\n-before\n+after\n".into(),
                }]
                .into(),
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
        {
            store.save_event_exchange_opening(&exchange)?;
            let error = exchange
                .commit_host_file_change(&first, |current, edit| {
                    store.save_addressed_host_file_change(current, edit, false)
                })
                .unwrap_err();
            assert!(format!("{error:#}").contains("no original admitted invocation"));
            assert!(exchange.host_file_changes.is_empty());
            super::super::test::seed_event_turn_request(&store, &address.scope, 29)?;
            deny_selects(&store)?;
            record(&mut exchange, &mut store, &first)?;
            allow_selects(&store)?;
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
            assert!(store.save_native_turn_start(&exchange, &start, &[])?);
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
        }
        record(&mut exchange, &mut store, &last)?;
        let mut correlated = first.clone();
        correlated.native_item_id = Some(ItemId::new("native")?);
        store.connection().execute_batch({
            "CREATE TEMP TRIGGER reject_file_correlation BEFORE UPDATE OF details ON artifact_reference
             WHEN OLD.owner_kind = 'exchange' AND OLD.role = 'host_file_change'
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
        deny_selects(&store)?;
        assert!(
            exchange.commit_host_file_change(&correlated, |current, edit| {
                store.save_addressed_host_file_change(current, edit, false)
            })?
        );
        allow_selects(&store)?;
        let reopened = super::super::SqliteStore::read_only(root.path())?;
        let retained = reopened
            .load_exchange(&exchange.id)?
            .context("retained correlated effects")?;
        assert_eq!(retained.host_file_changes, [correlated, last]);
        assert_eq!(retained.source_node_count(), exchange.source_node_count());
        let notices: (i64, i64) = reopened.connection().query_row(
            "SELECT count(*), count(DISTINCT artifact_id) FROM notice
             WHERE exchange_id = 1 AND kind = 16 AND retired_at_ms IS NULL",
            [],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(notices, (2, 2));
        Ok(())
    }

    fn deny_selects(store: &super::super::SqliteStore) -> Result<()> {
        store.connection().flush_prepared_statement_cache();
        store
            .connection()
            .authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        Ok(())
    }

    fn allow_selects(store: &super::super::SqliteStore) -> Result<()> {
        store
            .connection()
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        Ok(())
    }
}
