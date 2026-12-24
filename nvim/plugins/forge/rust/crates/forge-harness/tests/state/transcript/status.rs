use forge_buffer::{
    block::BufferBlock,
    document::BufferDocument,
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::{Context, Result};
use forge_harness::session::ExchangeCollection;
use forge_harness::session::timeline::SessionTimeline;
use forge_harness::session::phase::{SessionPhase, WorkflowActivity};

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

#[test]
fn only_active_declaration_comparisons_add_transcript_content() -> Result<()> {
    use forge_harness::session::phase::ExecutionStatus;

    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize(Vec::new())?;
    let document = DocumentId("comparison".into());
    let opened = timeline.open(
        document.clone(),
        ViewId("comparison".into()),
        WidthProfile::default(),
    )?;
    timeline.update_live(None, SessionPhase::Idle, false)?;
    timeline.sync(&document, opened.transcript.revision)?;
    assert_eq!(
        timeline.snapshot(&document)?.revision,
        opened.transcript.revision
    );
    let working = SessionPhase::Working {
        duration_ms: 0,
        started_at_ms: None,
        activity: WorkflowActivity::Implementing,
        reasoning_summary: None,
        running_tool: None,
        execution: Some(Box::new(ExecutionStatus::new(
            "execution".into(),
            0,
            forge_plan::SemanticProgress {
                missing: vec!["src/main.rs: entry point".into()],
                ..Default::default()
            },
        ))),
    };
    timeline.update_live(None, working, false)?;
    timeline.sync(&document, opened.transcript.revision)?;
    let comparison = timeline.snapshot(&document)?;
    assert!(
        comparison
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Declaration comparison"))
    );
    timeline.update_live(None, SessionPhase::Idle, false)?;
    timeline.sync(&document, comparison.revision)?;
    assert!(timeline.snapshot(&document)?.block.is_empty());
    Ok(())
}

/// Show the outcome from acknowledgement onward, including while the provider collects work.
#[test]
fn pending_and_settling_turns_show_the_same_outcome() -> Result<()> {
    for collection in [ExchangeCollection::Pending, ExchangeCollection::Settling] {
        for (cancelled, label) in [(true, "Stopped"), (false, "Working")] {
            let block = phase_status(SessionPhase::Stopping {
                collection,
                cancelled,
            })?;
            assert_eq!(block.text.wire_rows(), [label]);
            assert_eq!(block.metadata.status.unwrap().animated, !cancelled);
        }
    }
    let timeout = phase_status(SessionPhase::Stopping {
        collection: ExchangeCollection::TimedOut,
        cancelled: true,
    })?;
    assert_eq!(
        timeout.text.wire_rows(),
        ["Cleanup timed out - provider state uncertain"]
    );
    assert!(!timeout.metadata.status.unwrap().animated);
    Ok(())
}

#[test]
fn blocked_tasks_offer_no_interrupt_hint() -> Result<()> {
    let block = phase_status(SessionPhase::Blocked {
        reason: "5 consecutive turns changed no files".into(),
    })?;
    assert_eq!(
        block.text.wire_rows(),
        ["Blocked · 5 consecutive turns changed no files · /task resume · /task clear"],
    );
    let status = block.metadata.status.context("missing status metadata")?;
    assert!(!status.animated);
    assert!(status.hint.is_none());
    Ok(())
}

/// Read the phase as the editor receives it when opening a document.
fn phase_status(status: SessionPhase) -> Result<BufferBlock> {
    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize_with_status(
        Vec::new(),
        Some(forge_harness::session::timeline::StatusState {
            id: "status".into(),
            status,
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }),
    )?;
    timeline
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
