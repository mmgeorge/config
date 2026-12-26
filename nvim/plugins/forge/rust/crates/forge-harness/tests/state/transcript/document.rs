use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::Result;
use forge_harness::session::timeline::SessionTimeline;
use forge_harness::session::timeline::TimelineEntry;

#[test]
fn transcript_sync_replays_multiple_revisions_into_the_current_document() -> Result<()> {
    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize_with_status(vec![interaction_entry("first")], None)?;
    let document = DocumentId("retained-patches".into());
    let opened = timeline.open(
        document.clone(),
        ViewId("retained-patches".into()),
        WidthProfile::default(),
    )?;
    timeline.reconcile(
        vec![interaction_entry("first"), interaction_entry("second")],
        None,
    )?;
    timeline.sync(&document, opened.transcript.revision)?;
    timeline.reconcile(
        vec![
            interaction_entry("first"),
            interaction_entry("second"),
            interaction_entry("third"),
        ],
        None,
    )?;

    let earlier = opened.transcript.revision;
    let response = timeline.sync(&document, earlier)?;
    let current = timeline.snapshot(&document)?;
    assert!(response.snapshot.is_none());
    assert_eq!(response.patch.len(), 2);
    let snapshot = response
        .patch
        .into_iter()
        .try_fold(opened.transcript, |snapshot, patch| {
            forge_test_support::replica::apply_snapshot_reference(&snapshot, &patch)
        })?;
    assert_eq!(snapshot, current);

    Ok(())
}

fn interaction_entry(id: &str) -> TimelineEntry {
    let mut exchange = forge_exchange::test_support::running_exchange(id);
    exchange.prompt = format!("Prompt {id}");
    exchange.opening = forge_exchange::ExchangeOpening::user_text(exchange.prompt.clone());
    exchange
        .finish(forge_exchange::ExchangeOutcome::Complete, 100)
        .unwrap();
    TimelineEntry::Exchange {
        id: id.into(),
        created_at_ms: exchange.created_at_ms,
        exchange: exchange.into(),
        agent_summaries: Default::default(),
    }
}
