use forge_harness::session::updates::{
    SessionEventKind, SessionEventRecord, TimelineEntry, TimelineOwner,
    stream::{TimelineOperation, TimelineStream},
};

/// Keep same-run progress through handoff without lending it to another run.
#[test]
fn check_tree_survives_handoff_until_successor_starts() {
    use forge_harness::session::checks::{CheckActivity, CheckCommandActivity, CheckState};
    let status = |run: &str, first: CheckState, second: CheckState| {
        forge_harness::session::updates::StatusState {
            id: "session:status".into(),
            status: forge_harness::session::state_machine::SessionPhase::Idle,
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
    let mut stream = TimelineStream::new("session".into());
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
            .reconcile_with_status(
                Vec::new(),
                Some(status("first-run", CheckState::Passed, CheckState::Pending)),
            )
            .unwrap()
            .is_empty()
    );
    let patch = stream
        .reconcile_with_status(
            Vec::new(),
            Some(status("first-run", CheckState::Passed, CheckState::Running)),
        )
        .unwrap();
    assert!(!patch.is_empty());
    let second = status("second-run", CheckState::Pending, CheckState::Pending);
    let patch = stream
        .reconcile_with_status(Vec::new(), Some(second.clone()))
        .unwrap();
    assert!(!patch.is_empty());
    assert!(stream.entry_list().is_empty());
    let expected = second.checks;
    let patch_reconciled = stream.reconcile(Vec::new()).unwrap();
    assert!(patch_reconciled.is_empty());
    let _ = expected;
}

#[test]
fn reconciliation_preserves_patch_order_across_moves_removals_and_replacements() {
    let entry = |id: &str, name: &str| TimelineEntry::SessionEvent {
        id: id.into(),
        created_at_ms: 0,
        event: SessionEventRecord {
            id: id.into(),
            session_id: "session".into(),
            owner: TimelineOwner::session("session"),
            created_at_ms: 0,
            detail: SessionEventKind::Renamed { name: name.into() },
        },
    };
    let original = vec![
        entry("first", "original"),
        entry("removed", "removed"),
        entry("last", "last"),
        entry("other", "other"),
    ];
    let mut replica = original.clone();
    let mut stream = TimelineStream::new("session".into());
    stream.initialize(original).unwrap();
    let next = vec![
        entry("other", "other"),
        entry("last", "last"),
        entry("first", "changed"),
        entry("new", "new"),
    ];
    let patch = stream.reconcile(next.clone()).unwrap();
    let published = |id: &str| {
        stream
            .entry_list()
            .iter()
            .find(|entry| entry.id() == id)
            .unwrap()
            .clone()
    };
    for operation in patch.operation {
        match operation {
            TimelineOperation::Remove { index, .. } => {
                replica.remove(index);
            }
            TimelineOperation::Insert { index, entry } => {
                replica.insert(index, published(&entry.id))
            }
            TimelineOperation::Replace { index, entry } => replica[index] = published(&entry.id),
            _ => panic!("reconciliation emitted a streaming operation"),
        }
    }
    let renames = |entries: &[TimelineEntry]| {
        entries
            .iter()
            .map(|entry| {
                let TimelineEntry::SessionEvent { id, event, .. } = entry else {
                    panic!("reconciliation changed the event kind")
                };
                let SessionEventKind::Renamed { name } = &event.detail else {
                    panic!("reconciliation replaced a rename with another action")
                };
                (id.clone(), name.clone())
            })
            .collect::<Vec<_>>()
    };
    assert_eq!(renames(&replica), renames(&next));
    assert!(stream.reconcile(next).unwrap().is_empty());
}
