use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::Result;
use forge_harness::session::timeline::SessionTimeline;
use forge_harness::session::timeline::TimelineEntry;

#[test]
fn submission_admission_rejects_stale_tokens_and_closed_lifetimes() -> Result<()> {
    let mut timeline = SessionTimeline::new("session".into());
    let document = DocumentId("transcript:admission".into());
    timeline.open(
        document.clone(),
        ViewId("view:admission".into()),
        WidthProfile::default(),
    )?;
    assert!(timeline.begin_submission(&document, 0, "draft").is_err());
    assert!(timeline.begin_submission(&document, 1, " ").is_err());
    timeline.begin_submission(&document, 1, "complete λ\n\ndraft")?;
    assert!(
        timeline
            .begin_submission(&document, 2, "duplicate pending")
            .is_err()
    );
    assert!(timeline.resolve_submission(&document, 2, true)?.is_none());
    assert!(timeline.resolve_submission(&document, 1, false)?.is_none());
    assert!(timeline.begin_submission(&document, 1, "stale token").is_err());
    timeline.begin_submission(&document, 2, "next draft")?;
    assert_eq!(
        timeline.resolve_submission(&document, 2, true)?,
        Some(
            forge_transcript::SubmissionUpdate {
                document: Some(document.0.clone()),
                token: 2,
                state: forge_transcript::SubmissionStatus::Accepted
            }
        )
    );
    assert!(timeline.resolve_submission(&document, 2, true)?.is_none());
    assert_eq!(
        timeline.withdraw_submission(&document, 2)?,
        Some(
            forge_transcript::SubmissionUpdate {
                document: Some(document.0.clone()),
                token: 2,
                state: forge_transcript::SubmissionStatus::Withdrawn
            }
        )
    );
    assert!(timeline.withdraw_submission(&document, 2)?.is_none());
    timeline.begin_submission(&document, 3, "pending at close")?;
    timeline.close(&document)?;
    assert!(timeline.begin_submission(&document, 4, "late prompt").is_err());
    assert!(timeline.resolve_submission(&document, 3, true)?.is_none());
    let replacement = DocumentId("transcript:replacement".into());
    timeline.open(
        replacement.clone(),
        ViewId("view:replacement".into()),
        WidthProfile::default(),
    )?;
    timeline.begin_submission(&replacement, 1, "new lifetime")?;
    assert!(timeline.resolve_submission(&document, 3, true)?.is_none());
    assert!(timeline.withdraw_submission(&document, 2)?.is_none());
    assert!(timeline.resolve_submission(&replacement, 1, true)?.is_some());
    Ok(())
}

#[test]
fn transcript_sync_replays_multiple_revisions_into_the_current_document() -> Result<()> {
    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize(vec![interaction_entry("first")])?;
    let document = DocumentId("retained-patches".into());
    let opened = timeline.open(
        document.clone(),
        ViewId("retained-patches".into()),
        WidthProfile::default(),
    )?;
    timeline.reconcile(vec![
        interaction_entry("first"),
        interaction_entry("second"),
    ], None)?;
    timeline.reconcile(vec![
        interaction_entry("first"),
        interaction_entry("second"),
        interaction_entry("third"),
    ], None)?;

    let earlier = opened.transcript.revision;
    let current = timeline.snapshot(&document)?;
    let response = timeline.sync(&document, earlier)?;
    assert!(response.snapshot.is_none());
    let snapshot = response
        .patch
        .into_iter()
        .try_fold(opened.transcript, |snapshot, patch| {
            forge_buffer::patch::apply_snapshot_reference(&snapshot, &patch)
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
