use forge_buffer::{
    block::BufferBlock,
    document::BufferDocument,
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::{Context, Result};
use forge_harness::session::presentation::session::SessionPresentation;
use forge_harness::session::state_machine::{SessionPhase, WorkflowActivity};
use forge_harness::session::updates::TimelineEntry;

/// Mark the predicted hand-off so the editor can tell it from ordinary work.
///
/// The hand-off reads `Working` with no clock: its successor may be a new exchange whose
/// clock starts at zero or an open exchange that continues its own, as a plan revision
/// does, and a guessed `0s` jumped to the continued exchange's total a moment later. The
/// flag tells the editor that the exchange that just settled is followed by a queued turn,
/// which keeps the editor from revealing the finished exchange a moment before the
/// successor's output replaces it.
#[test]
fn hand_off_reads_working_without_a_clock_and_carries_the_hand_off_flag() -> Result<()> {
    let render = |activity| -> Result<BufferBlock> {
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: None,
            activity,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        phase_status(status)
    };
    let hand_off = render(WorkflowActivity::HandingOff)?;
    let working = render(WorkflowActivity::Working)?;
    assert_eq!(hand_off.text.wire_rows(), ["Working"]);
    assert_eq!(working.text.wire_rows(), ["Working · 0s"]);
    assert!(hand_off.metadata.status.as_ref().unwrap().handoff);
    assert!(!working.metadata.status.as_ref().unwrap().handoff);
    let document = BufferDocument::new(DocumentId("status-handoff:status".into()), vec![hand_off])?;
    forge_test_support::protocol::assert_matches_recording(
        "status-handoff.json",
        &document.snapshot(),
    );
    Ok(())
}
/// Read the phase as the editor receives it when opening a document.
fn phase_status(status: SessionPhase) -> Result<forge_buffer::block::BufferBlock> {
    let mut owner = SessionPresentation::new("session".into());
    owner.initialize_with_status(
        Vec::new(),
        Some(forge_harness::session::updates::StatusState {
            id: "status".into(),
            status,
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }),
    )?;
    owner
        .open(
            DocumentId("transcript".into()),
            ViewId("view".into()),
            WidthProfile::default(),
        )?
        .status
        .block
        .into_iter()
        .next()
        .context("missing status row")
}

#[test]
fn transcript_sync_replays_multiple_revisions_into_the_current_document() -> Result<()> {
    let mut owner = SessionPresentation::new("session".into());
    owner.initialize(vec![interaction_entry("first")])?;
    let document = DocumentId("retained-patches".into());
    let opened = owner.open(
        document.clone(),
        ViewId("retained-patches".into()),
        WidthProfile::default(),
    )?;
    owner.reconcile(vec![
        interaction_entry("first"),
        interaction_entry("second"),
    ])?;
    owner.reconcile(vec![
        interaction_entry("first"),
        interaction_entry("second"),
        interaction_entry("third"),
    ])?;

    let earlier = opened.transcript.revision;
    let current = owner.snapshot(&document)?;
    let response = owner.sync(&document, earlier)?;
    assert!(response.snapshot.is_none());
    let replica = response
        .patch
        .into_iter()
        .try_fold(opened.transcript, |replica, patch| {
            forge_buffer::patch::apply_snapshot_reference(&replica, patch)
        })?;
    assert_eq!(replica, current);

    Ok(())
}

fn interaction_entry(id: &str) -> TimelineEntry {
    let mut exchange = forge_exchange::test_support::running_exchange(id);
    exchange.prompt = format!("Prompt {id}");
    exchange.opening = forge_exchange::task::ExchangeOpening::user_text(exchange.prompt.clone());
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
