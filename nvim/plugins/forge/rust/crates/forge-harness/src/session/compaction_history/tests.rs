use super::*;
use forge_exchange::RunningTurn;
use forge_exchange::metrics::context::{ContextObservation, ContextTurn};

fn progress(root: &ThreadIdentity) -> Compaction {
    Compaction {
        id: "compact".into(),
        thread_id: root.thread_id().to_string(),
        state: CompactionState::Running,
        manual: false,
        started_at_ms: Some(50),
        completed_at_ms: None,
        result: Default::default(),
    }
}

#[test]
fn compaction_context_tracks_only_the_current_root_turn() -> Result<()> {
    let mut exchange = crate::history::test::running_exchange("1");
    let root = ThreadIdentity::root(&exchange.session_id);
    let address = crate::session::turn_fixtures::address(&exchange, "current");
    exchange.start_turn(address.clone(), 40)?;
    let prior = crate::session::turn_fixtures::address(&exchange, "prior");
    let mut update = progress(&root);
    let target = |address, update: &Compaction| {
        compaction_target(Some(&exchange), address, update, &root)
    };
    assert_eq!(
        target(None, &update),
        CompactionTarget::Running(address.clone())
    );
    assert_eq!(
        target(Some(&address), &update),
        CompactionTarget::Running(address.clone())
    );
    assert_eq!(
        compaction_target(None, None, &update, &root),
        CompactionTarget::BetweenTurns
    );
    update.state = CompactionState::Completed;
    assert_eq!(target(Some(&prior), &update), CompactionTarget::Ignore);
    assert_eq!(
        compaction_target(None, Some(&prior), &update, &root),
        CompactionTarget::Ignore
    );
    update.manual = true;
    assert_eq!(target(None, &update), CompactionTarget::Ignore);
    let mut child = progress(&ThreadIdentity::root("child"));
    fill_context_before(&mut child, &root, Some(900));
    assert_eq!(child.result.context_tokens_before, None);
    assert_eq!(target(None, &child), CompactionTarget::Ignore);
    assert_eq!(
        compaction_target(None, None, &child, &root),
        CompactionTarget::Ignore
    );
    Ok(())
}

#[tokio::test]
async fn compaction_updates_context_only_after_commit_and_keeps_one_row() -> Result<()> {
    use crate::history::test::{
        fixture_connection, next_indexed_turn_address, seed_turn_request,
    };
    use forge_provider_api::{TurnEvent, turn::TurnStarted};

    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    let root = ThreadIdentity::root(&live.info.id);
    let mut exchange = crate::history::test::running_exchange("foreground");
    exchange.session_id.clone_from(&live.info.id);
    exchange.agent_id = forge_thread_identity::primary_agent_id(&live.info.id);
    live
        .store
        .save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = next_indexed_turn_address(&live.store, &exchange)?;
    seed_turn_request(&live.store, &address.scope, 39)?;
    let start = crate::session::fixture::start(
        &mut exchange,
        &address.scope.clone().into(),
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(40)),
        },
    )?
    .context("missing turn start")?;
    assert!(
        live
            .store
            .stage_root_native_turn_start(&mut exchange, &start, &[], None, None)?
            .0
    );
    live.context_growth.observe(
        ContextTurn {
            exchange_id: "prior".into(),
            turn_id: "prior".into(),
        },
        None,
        ContextObservation::Measured(500),
    );
    let measure = |exchange: &mut Exchange, live: &mut Session, used| {
        RunningTurn::current(exchange, &address.scope, &address.thread_id)
            .unwrap()
            .observe_context(
                &mut live.context_growth,
                ContextObservation::Measured(used),
            )
    };
    assert!(measure(&mut exchange, &mut live, 800));
    let mut active = ActiveExchange::new(exchange);
    let mut update = progress(&root);
    fill_context_before(&mut update, &root, Some(900));
    assert_eq!(update.result.context_tokens_before, Some(900));
    assert_eq!(update.result.pre_compaction_tokens, None);

    fixture_connection(&live.store).execute_batch(
        "CREATE TEMP TRIGGER refuse_compaction BEFORE INSERT ON compaction
         BEGIN SELECT RAISE(ABORT,'rejected compaction'); END;",
    )?;
    let error =
        live.record_root_compaction(&mut active, &update, 50, None, &root)
            .unwrap_err();
    assert!(crate::error::display_error_chain(&error).contains("rejected compaction"));
    assert_eq!(active.record().compactions().count(), 0);
    assert_eq!(active.record().context_endpoints(), (Some(500), Some(800)));
    fixture_connection(&live.store).execute_batch("DROP TRIGGER refuse_compaction")?;

    let mut failed = update.clone();
    failed.id = "failed".into();
    failed.state = CompactionState::Failed;
    live.record_root_compaction(&mut active, &failed, 50, None, &root)?;
    assert_eq!(
        active.record().compactions().next().unwrap().state,
        CompactionState::Failed
    );
    assert_eq!(active.record().context_endpoints(), (Some(500), Some(800)));
    live.record_root_compaction(&mut active, &update, 51, None, &root)?;
    assert_eq!(active.record().context_endpoints(), (Some(500), None));
    update.result.pre_compaction_tokens = Some(850);
    live.record_root_compaction(
        &mut active,
        &update,
        52,
        Some(&address),
        &root,
    )?;
    update.state = CompactionState::Completed;
    live.record_root_compaction(&mut active, &update, 53, None, &root)?;
    assert_eq!(
        active.record()
            .compactions()
            .filter(|row| row.id == update.id)
            .count(),
        1
    );
    let estimate = forge_provider_api::context::ContextUsage::reported(90, 4000)
        .unwrap()
        .estimate();
    live.record_context_usage(ContextUsage::from_report(&estimate))?;
    assert_eq!(
        live.info.context_usage.as_ref().unwrap().used,
        90
    );
    assert_eq!(active.record().context_endpoints(), (Some(500), None));
    assert!(measure(active.record_mut(), &mut live, 100));
    assert_eq!(active.record().context_endpoints(), (Some(500), Some(100)));
    assert_eq!(active.record().metrics.context.compacted(), Some(750));
    live.record_root_compaction(&mut active, &update, 54, None, &root)?;
    assert_eq!(active.record().context_endpoints(), (Some(500), Some(100)));
    Ok(())
}
