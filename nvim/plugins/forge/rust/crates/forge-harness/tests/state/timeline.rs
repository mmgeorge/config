use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::error::{Context, Result};
use forge_harness::session::phase::{SessionPhase, WorkflowActivity};
use forge_harness::session::timeline::{SessionTimeline, StatusState};

/// Keep same-run progress through handoff without lending it to another run.
#[test]
fn check_tree_survives_handoff_until_successor_starts() {
    use forge_harness::session::checks::{CheckActivity, CheckCommandActivity, CheckState};
    let status = |run: &str, first: CheckState, second: CheckState| {
        forge_harness::session::timeline::StatusState {
            id: "session:status".into(),
            status: forge_harness::session::phase::SessionPhase::Idle,
            status_thoughts: false,
            agents: Vec::new(),
            checks: Some(
                CheckActivity {
                    run_id: run.into(),
                    duration_ms: 0,
                    started_at_ms: Some(0),
                    completed_count: usize::from(first == CheckState::Passed),
                    total_count: 2,
                    command_list: [("first", first), ("second", second)]
                        .into_iter()
                        .map(|(title, state)| CheckCommandActivity {
                            file: None,
                            title: title.into(),
                            filter: None,
                            selection: None,
                            state,
                            started_at_ms: Some(0),
                            completed_at_ms: None,
                            output_line: Some("Retained output".into()),
                            progress: None,
                        })
                        .collect(),
                }
                .into(),
            ),
        }
    };
    let mut stream = SessionTimeline::new("session".into());
    stream
        .initialize_with_status(
            Vec::new(),
            Some(status(
                "first-run",
                CheckState::Running,
                CheckState::Pending,
            )),
        )
        .unwrap();
    assert!(
        stream
            .reconcile(
                Vec::new(),
                Some(status("first-run", CheckState::Passed, CheckState::Pending)),
            )
            .unwrap()
            .is_empty()
    );
    let patch = stream
        .reconcile(
            Vec::new(),
            Some(status("first-run", CheckState::Passed, CheckState::Running)),
        )
        .unwrap();
    assert!(!patch.is_empty());
    let second = status("second-run", CheckState::Pending, CheckState::Pending);
    let patch = stream
        .reconcile(Vec::new(), Some(second))
        .unwrap();
    assert!(!patch.is_empty());
    assert!(stream.entries().is_empty());
    assert!(stream.reconcile(Vec::new(), None).unwrap().is_empty());
}

#[test]
fn running_checks_publish_editor_clocks_without_scheduling_a_redraw() -> Result<()> {
    use forge_harness::session::checks::{CheckActivity, CheckCommandActivity, CheckState};

    let commands = [
        ("Type check", CheckState::Passed, 0, Some(400)),
        ("ESLint", CheckState::Running, 500, None),
    ];
    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize_with_status(
        Vec::new(),
        Some(StatusState {
            id: "session:status".into(),
            status: SessionPhase::Idle,
            status_thoughts: false,
            agents: Vec::new(),
            checks: Some(
                CheckActivity {
                    run_id: "run".into(),
                    duration_ms: 400,
                    started_at_ms: Some(500),
                    completed_count: 1,
                    total_count: 2,
                    command_list: commands
                        .into_iter()
                        .map(|(title, state, started_at_ms, completed_at_ms)| CheckCommandActivity {
                            file: None,
                            title: title.into(),
                            filter: None,
                            selection: None,
                            started_at_ms: Some(started_at_ms),
                            completed_at_ms,
                            state,
                            output_line: None,
                            progress: None,
                        })
                        .collect(),
                }
                .into(),
            ),
        }),
    )?;
    let document = DocumentId("check-labels".into());
    let opened = timeline.open(
        document.clone(),
        ViewId("check-view".into()),
        WidthProfile::default(),
    )?;
    let status = opened.status.block.first().context("missing check status")?;
    let rows = status.text.wire_rows();
    assert_eq!(rows[0], "Working · 1/2 checks finished");
    let command_row = rows
        .iter()
        .position(|row| row.trim() == "└ ⠋ ESLint")
        .context("missing running check")?;
    let [summary, command] = status.metadata.clocks.as_slice() else {
        panic!("expected clocks for the check summary and the running command");
    };
    assert_eq!(summary.row, 0);
    assert_eq!(summary.column, "Working".len());
    assert_eq!(summary.started_at_ms, Some(500));
    assert_eq!(summary.base_elapsed_ms, 400);
    assert_eq!(command.row, command_row);
    assert_eq!(command.started_at_ms, Some(500));
    assert_eq!(opened.activity_due_in_ms, None);

    let synced = timeline.sync(&document, opened.transcript.revision)?;
    assert!(synced.status.is_none());
    assert!(synced.patch.is_empty());
    assert_eq!(synced.activity_due_in_ms, None);
    Ok(())
}

#[test]
fn sync_sends_changed_status_once_after_rejecting_a_future_revision() -> Result<()> {
    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize_with_status(
        Vec::new(),
        Some(StatusState {
            id: "session:status".into(),
            status: SessionPhase::Working {
                started_at_ms: Some(1_000),
                duration_ms: 0,
                activity: WorkflowActivity::Working,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            },
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }),
    )?;
    let document = DocumentId("status-sync".into());
    let opened = timeline.open(
        document.clone(),
        ViewId("status-view".into()),
        WidthProfile::default(),
    )?;
    let revision = opened.transcript.revision;
    assert!(timeline.sync(&document, revision)?.status.is_none());

    timeline.update_live(None, SessionPhase::Idle, false)?;
    assert!(timeline.sync(&document, revision.next()?).is_err());
    let status = timeline
        .sync(&document, revision)?
        .status
        .context("invalid sync discarded the changed status")?;
    assert!(status.revision > opened.status.revision);
    assert!(timeline.sync(&document, revision)?.status.is_none());
    Ok(())
}
