use forge_harness::error::Result;
use forge_exchange::test_support::running_exchange;
use forge_harness::{
    agent::{Agent, Delegation},
    exchange::{Exchange, ExchangeNode},
    plan::PlanFileStore,
    timeline::{
        SessionEventKind, SessionEventRecord, TimelineEntry, TimelineOwner, TimelineProjection,
        TimelineProjector,
        stream::{TimelineOperation, TimelineStream},
    },
};

#[test]
fn reusable_child_exchanges_belong_to_their_delegating_parent() -> Result<()> {
    let run = Agent::pending("session", "explorer", "Inspect the parser", 1);
    let mut parents = Vec::new();
    let mut exchanges = Vec::new();
    for (ordinal, parent_id, child_id) in [(1, "parent-a", "child-a"), (2, "parent-b", "child-b")] {
        let mut parent = running_exchange(parent_id);
        parent.append_content_node(ExchangeNode::AgentReference {
            agent: Delegation {
                id: format!("{parent_id}:delegation"),
                parent_exchange_id: parent_id.into(),
                parent_turn_id: None,
                child_agent_id: run.id.clone(),
                child_exchange_id: child_id.into(),
                task: "Inspect the parser".into(),
                created_at_ms: 1,
            },
        });
        parents.push(parent);
        let mut child = running_exchange(child_id);
        child.agent_id = run.id.clone();
        child.ordinal = ordinal;
        exchanges.push(child);
    }
    let event = |exchange: &Exchange, id: &str, created_at_ms| SessionEventRecord {
        id: id.into(),
        session_id: "session".into(),
        owner: TimelineOwner::exchange(exchange),
        created_at_ms,
        detail: SessionEventKind::TaskAdvancement { message: id.into() },
    };
    let session_event_list = vec![
        event(&exchanges[0], "later", 20),
        event(&exchanges[1], "separate", 15),
        event(&exchanges[0], "earlier", 10),
    ];
    let root = tempfile::tempdir()?;
    let plan_file = PlanFileStore::new(root.path(), root.path())?;
    let parents = TimelineProjector::build(TimelineProjection {
        interaction_list: parents,
        plan_list: &[],
        lifecycle_list: Vec::new(),
        execution_list: Vec::new(),
        deviation_list: Vec::new(),
        audit_list: Vec::new(),
        resolution_list: Vec::new(),
        agent_run_list: vec![run],
        agent_exchange_list: exchanges,
        session_event_list,
        plan_file: &plan_file,
    })?;
    assert_eq!(parents.len(), 2);
    for (entry, (expected, expected_events)) in parents.iter().zip([
        ("child-a", &["earlier", "later"][..]),
        ("child-b", &["separate"][..]),
    ]) {
        let TimelineEntry::Exchange {
            exchange,
            agent_by_id,
            ..
        } = entry
        else {
            panic!("missing parent exchange")
        };
        assert!(
            !exchange
                .node_list
                .iter()
                .any(|node| matches!(node, ExchangeNode::TimelineEvent { .. }))
        );
        assert_eq!(agent_by_id.len(), 1);
        let Some(TimelineEntry::AgentLifecycle { exchange, .. }) = agent_by_id.values().next()
        else {
            panic!("missing delegated exchange")
        };
        assert_eq!(exchange.len(), 1);
        assert_eq!(exchange[0].id, expected);
        let events = exchange[0]
            .node_list
            .iter()
            .filter_map(|node| match node {
                ExchangeNode::TimelineEvent { event } => Some(event.id()),
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(events, expected_events);
    }
    Ok(())
}

/// Keep same-run progress through handoff without lending it to another run.
#[test]
fn check_tree_survives_handoff_until_successor_starts() {
    use forge_harness::checks::{CheckActivity, CheckCommandActivity, CheckState};
    let entry = |run: &str, first: CheckState, second: CheckState| TimelineEntry::Status {
        id: "status".into(),
        created_at_ms: 0,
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
    };
    let mut stream = TimelineStream::new("session".into());
    stream
        .initialize(vec![entry(
            "first-run",
            CheckState::Running,
            CheckState::Pending,
        )])
        .unwrap();
    assert!(
        stream
            .reconcile(vec![entry(
                "first-run",
                CheckState::Passed,
                CheckState::Pending
            )])
            .unwrap()
            .is_empty()
    );
    let patch = stream
        .reconcile(vec![entry(
            "first-run",
            CheckState::Passed,
            CheckState::Running,
        )])
        .unwrap();
    assert!(!patch.is_empty());
    let second = entry("second-run", CheckState::Pending, CheckState::Pending);
    let patch = stream.reconcile(vec![second.clone()]).unwrap();
    assert!(!patch.is_empty());
    let TimelineEntry::Status {
        checks: expected, ..
    } = second
    else {
        unreachable!()
    };
    let [TimelineEntry::Status { checks, .. }] = stream.entry_list() else {
        panic!("missing status")
    };
    assert_eq!(checks, &expected);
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
