use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::{Context, Result};
use forge_harness::session::ExchangeCollection;
use forge_harness::session::presentation::session::SessionPresentation;
use forge_harness::session::state_machine::SessionPhase;

#[test]
fn only_active_declaration_comparisons_add_transcript_content() -> Result<()> {
    use forge_harness::session::state_machine::{ExecutionStatus, WorkflowActivity};

    let mut owner = SessionPresentation::new("session".into());
    owner.initialize(Vec::new())?;
    let document = DocumentId("comparison".into());
    let opened = owner.open(
        document.clone(),
        ViewId("comparison".into()),
        WidthProfile::default(),
    )?;
    owner.update_live(None, SessionPhase::Idle, false)?;
    owner.sync(&document, opened.transcript.revision)?;
    assert_eq!(
        owner.snapshot(&document)?.revision,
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
    owner.update_live(None, working, false)?;
    owner.sync(&document, opened.transcript.revision)?;
    let comparison = owner.snapshot(&document)?;
    assert!(
        comparison
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Declaration comparison"))
    );
    owner.update_live(None, SessionPhase::Idle, false)?;
    owner.sync(&document, comparison.revision)?;
    assert!(owner.snapshot(&document)?.block.is_empty());
    Ok(())
}

#[test]
fn submission_admission_rejects_stale_tokens_and_closed_lifetimes() -> Result<()> {
    let mut owner = SessionPresentation::new("session".into());
    let document = DocumentId("transcript:admission".into());
    owner.open(
        document.clone(),
        ViewId("view:admission".into()),
        WidthProfile::default(),
    )?;
    assert!(owner.begin_submission(&document, 0, "draft").is_err());
    assert!(owner.begin_submission(&document, 1, " ").is_err());
    owner.begin_submission(&document, 1, "complete λ\n\ndraft")?;
    assert!(
        owner
            .begin_submission(&document, 2, "duplicate pending")
            .is_err()
    );
    assert!(owner.complete_submission(&document, 2, true)?.is_none());
    assert!(owner.complete_submission(&document, 1, false)?.is_none());
    assert!(owner.begin_submission(&document, 1, "stale token").is_err());
    owner.begin_submission(&document, 2, "next draft")?;
    assert_eq!(
        owner.complete_submission(&document, 2, true)?,
        Some(
            forge_harness::session::state::publication::SubmissionUpdate {
                document: Some(document.0.clone()),
                token: 2,
                state: forge_harness::session::state::publication::SendAttemptState::Accepted
            }
        )
    );
    assert!(owner.complete_submission(&document, 2, true)?.is_none());
    assert_eq!(
        owner.retract_submission(&document, 2)?,
        Some(
            forge_harness::session::state::publication::SubmissionUpdate {
                document: Some(document.0.clone()),
                token: 2,
                state: forge_harness::session::state::publication::SendAttemptState::Retracted
            }
        )
    );
    assert!(owner.retract_submission(&document, 2)?.is_none());
    owner.begin_submission(&document, 3, "pending at close")?;
    owner.close(&document)?;
    assert!(owner.begin_submission(&document, 4, "late prompt").is_err());
    assert!(owner.complete_submission(&document, 3, true)?.is_none());
    let replacement = DocumentId("transcript:replacement".into());
    owner.open(
        replacement.clone(),
        ViewId("view:replacement".into()),
        WidthProfile::default(),
    )?;
    owner.begin_submission(&replacement, 1, "new lifetime")?;
    assert!(owner.complete_submission(&document, 3, true)?.is_none());
    assert!(owner.retract_submission(&document, 2)?.is_none());
    assert!(owner.complete_submission(&replacement, 1, true)?.is_some());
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
fn phase_status(status: SessionPhase) -> Result<forge_buffer::block::BufferBlock> {
    let mut owner = SessionPresentation::new("session".into());
    owner.initialize_with_status(
        Vec::new(),
        Some(forge_harness::session::updates::StatusState {
            id: "session:status".into(),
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
