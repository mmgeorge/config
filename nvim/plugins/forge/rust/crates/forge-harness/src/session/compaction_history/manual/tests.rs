use super::*;
use forge_exchange::metrics::context::{ContextObservation, ContextTurn};

fn measure_successor(
    live: &mut Session,
    exchange: &str,
    used: u64,
) -> Option<u64> {
    live
        .context_growth
        .observe(
            ContextTurn {
                exchange_id: exchange.into(),
                turn_id: exchange.into(),
            },
            None,
            ContextObservation::Measured(used),
        )
        .before
}

/// Guard the private writer and reader connections against SELECTs during live compaction.
#[tokio::test]
async fn compaction_preserves_capabilities_and_rejects_unconfirmed_evidence() -> Result<()> {
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let workspace = crate::session::test::repository();
    let data = tempfile::tempdir()?;
    let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
    live.capability.native_compact = true;
    live.info.native_compact = true;
    live.info.provider_session_id = Some("context-thread".into());
    live.info.context_usage = ContextUsage::reported(900, 4000);
    assert_eq!(
        measure_successor(&mut live, "before-manual", 900),
        None
    );
    let capability = live.capability.clone();
    let resolved_model = live.info.resolved_model.clone();
    let document = DocumentId("live-compaction".into());
    {
        live
            .observer.timeline
            .lock()
            .unwrap()
            .open_with_history(
                &live.store,
                document.clone(),
                ViewId("compaction-view".into()),
                WidthProfile::default(),
            )?;
    }
    let writer = crate::history::writer::HistoryWriter::for_root(data.path())?;
    let reader = crate::history::ReadStore::current(data.path())?;
    let install = |connection: &rusqlite::Connection| -> Result<()> {
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        Ok(())
    };
    install(crate::history::test::fixture_connection(
        &live.store,
    ))?;
    install(crate::history::test::fixture_connection(&reader))?;
    {
        let connection = writer.connection()?;
        install(&connection)?;
    }
    let settlement = (|| -> Result<_> {
        let (job, _started) = live.begin_manual_compaction(None)?;
        let mut completed = job.state.compaction.clone();
        completed.state = crate::session::provider::CompactionState::Completed;
        completed.result.context_tokens_after = Some(100);
        live.save_manual_compaction_result(&CompactionResult {
            state: job.state,
            output: Ok(completed),
        })
    })();
    crate::history::test::fixture_connection(&live.store)
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    crate::history::test::fixture_connection(&reader)
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    writer
        .connection()?
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let (_terminal, failure) = settlement?;
    assert!(failure.is_none());
    assert_eq!(live.capability, capability);
    assert!(live.info.native_compact);
    assert_eq!(live.info.resolved_model, resolved_model);
    assert_eq!(
        live.info.context_usage.as_ref().unwrap().used,
        100
    );
    assert_eq!(
        measure_successor(&mut live, "after-manual", 100),
        None
    );
    {
        let attached = live
            .observer.timeline
            .lock()
            .unwrap()
            .snapshot(&document)?;
        let compacted = |snapshot: &forge_buffer::patch::BufferSnapshot| {
            snapshot
                .block
                .iter()
                .filter(|block| {
                    block
                        .text
                        .rows()
                        .any(|row| row.contains("Context compacted"))
                })
                .map(|block| block.id.clone())
                .collect::<Vec<_>>()
        };
        let mut reopened = crate::session::timeline::SessionTimeline::new(
            live.info.id.clone(),
        );
        let cold = reopened
            .open_with_history(
                &live.store,
                document.clone(),
                ViewId("cold-compaction-view".into()),
                WidthProfile::default(),
            )?
            .transcript;
        assert_eq!(compacted(&attached).len(), 1);
        assert_eq!(compacted(&attached), compacted(&cold));
    }
    let (job, _started) = live.begin_manual_compaction(None)?;
    let mut unconfirmed = job.state.compaction.clone();
    unconfirmed.state = crate::session::provider::CompactionState::Unconfirmed;
    unconfirmed.result.context_tokens_after = Some(1);
    let (terminal, failure) = live.save_manual_compaction_result(&CompactionResult {
        state: job.state,
        output: Ok(unconfirmed),
    })?;
    assert!(matches!(
        failure.as_ref().map(|error| error.kind()),
        Some(crate::error::HarnessError::CompactionEvidenceError(
            CompactionEvidenceError::Unconfirmed
        ))
    ));
    assert!(
        !terminal
            .into_updates()
            .iter()
            .any(|update| matches!(update, SessionUpdate::ContextCompacted { .. }))
    );
    assert_eq!(
        live.info.context_usage.as_ref().unwrap().used,
        100
    );
    assert_eq!(live.capability, capability);
    Ok(())
}
