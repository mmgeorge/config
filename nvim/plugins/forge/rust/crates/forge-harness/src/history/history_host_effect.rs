#[cfg(test)]
mod tests {
    use crate::error::Context;
    use crate::error::Result;
    use crate::session::tools::lsp::HostFileChange;
    use crate::session::{Exchange, ExchangeOutcome};
    use forge_provider_api::{
        InspectableArguments, ItemId, ItemStart, ProviderChangeKind, ProviderFileChange,
        ToolDescriptor, TurnId, control::ToolCallId,
    };

    #[test]
    fn native_file_correlation_changes_only_its_original_callback() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = super::super::SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "."))?;

        let mut exchange = super::super::test::running_exchange("1");
        let mut address = crate::session::turn_fixtures::address(&exchange, "turn");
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
        let record = |exchange: &mut Exchange, change: &HostFileChange| {
            exchange.commit_host_file_change(change, |_, _| Ok::<_, crate::HarnessError>(()))
        };
        let scope = address.scope.clone().into();
        let descriptor = ToolDescriptor {
            name: "exec".into(),
            title: "command".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        };
        {
            store.save_event_exchange_opening(&exchange)?;
            super::super::test::seed_event_turn_request(&store, &address.scope, 29)?;
            assert!(record(&mut exchange, &first)?);
            let start = crate::session::fixture::start(
                &mut exchange,
                &scope,
                &forge_provider_api::ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: forge_provider_api::TurnEvent::Started(
                        forge_provider_api::turn::TurnStarted::new(30),
                    ),
                },
            )?
            .context("fixture turn did not start")?;
            assert!(
                store
                    .stage_root_native_turn_start(&mut exchange, &start, &[], None, None)?
                    .0
            );
            exchange.observe_provider_evidence(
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
            )?;
        }
        assert!(record(&mut exchange, &last)?);
        let mut correlated = first;
        correlated.native_item_id = Some(ItemId::new("native")?);
        assert!(record(&mut exchange, &correlated)?);
        let result = forge_provider_api::TurnResult::new(
            forge_exchange::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            42,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let completed =
            crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &completed, 42)?
            .context("terminal evidence")?;
        exchange.apply_terminal_turn(&terminal);
        exchange.finish(ExchangeOutcome::Complete, 43)?;
        store.save_event_exchange_close(&exchange)?;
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
}
