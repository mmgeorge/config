use super::coordinator::*;
use super::{AgentSelection, AgentSource};
use crate::{
    provider::{ProviderId, ServiceTier},
    session::ApprovalMode,
};

fn selection(provider: ProviderId) -> AgentSelection {
    AgentSelection {
        builtin: None,
        forked: false,
        profile: "worker".into(),
        instructions: String::new(),
        provider,
        model: "model".into(),
        reasoning_effort: "low".into(),
        context_window: None,
        service_tier: ServiceTier::Standard,
        access: Default::default(),
        approval_mode: ApprovalMode::Ask,
    }
}

fn request(operation_id: &str, task_name: &str) -> (AgentRequest, SpawnAgentRequest) {
    let spawn = SpawnAgentRequest {
        profile: Some(task_name.into()),
        access: None,
        text: "bounded task".into(),
    };
    (
        AgentRequest {
            selection: None,
            operation_id: operation_id.into(),
            source: AgentSource::User,
            operation: AgentOperation::Spawn(spawn.clone()),
        },
        spawn,
    )
}

fn admit(coordinator: &AgentCoordinator, operation_id: &str, task_name: &str) -> AgentWork {
    match commit(reserve(coordinator, operation_id, task_name, "parent").unwrap()).unwrap() {
        AgentCommit::Admitted(work) => work,
        AgentCommit::Existing(_) => panic!("new request reused an admission"),
    }
}

fn reserve(
    coordinator: &AgentCoordinator,
    operation_id: &str,
    task_name: &str,
    parent_exchange_id: &str,
) -> crate::error::Result<AgentAdmission> {
    let (request, spawn) = request(operation_id, task_name);
    coordinator.reserve_spawn(
        &request,
        &spawn,
        super::PreparedAgentSpawn::fresh(selection(
            forge_test::provider::catalog()
                .nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
        )),
        parent_exchange_id,
        1,
    )
}

/// A check closes child admission without parking the root, including a reservation race.
#[test]
fn check_launch_hold_fences_reserved_children_until_collection() {
    let coordinator = AgentCoordinator::new("root".into());
    let (initial_request, spawn) = request("reserved", "worker");
    let reserved = coordinator
        .reserve_spawn(
            &initial_request,
            &spawn,
            super::PreparedAgentSpawn::fresh(selection(
                forge_test::provider::catalog().nonselectable_id().unwrap(),
            )),
            "parent",
            1,
        )
        .unwrap();
    let first = coordinator.hold_launches().unwrap();
    let second = coordinator.hold_launches().unwrap();
    assert!(!coordinator.is_quiescing());
    let AgentCommit::Admitted(work) = commit(reserved).unwrap() else {
        panic!("first commit cannot replay existing work");
    };
    assert!(!work.launch);
    assert_eq!(coordinator.active_count(), 0);
    assert!(coordinator.ready_launch().unwrap().is_none());
    let (next_request, next_spawn) = request("new", "worker");
    assert!(
        coordinator
            .reserve_spawn(
                &next_request,
                &next_spawn,
                super::PreparedAgentSpawn::fresh(selection(
                    forge_test::provider::catalog().nonselectable_id().unwrap()
                )),
                "parent",
                2,
            )
            .is_err()
    );
    drop(first);
    assert!(coordinator.ready_launch().unwrap().is_none());
    drop(second);
    assert_eq!(
        coordinator.ready_launch().unwrap().unwrap().task.id,
        work.task.id
    );
    assert!(coordinator.hold_launches().is_err());
}

/// Name retained child cleanup in the check admission error and release it after collection.
#[test]
fn check_launch_hold_reports_retained_child_name_and_state() {
    let coordinator = AgentCoordinator::new("root".into());
    let work = admit(&coordinator, "cleanup", "worker");
    coordinator
        .settled(
            &work.agent.id,
            &work.task.id,
            AgentSettlementDisposition::CleanupFailed,
        )
        .unwrap();
    let mut retained_agent = work.agent.clone();
    retained_agent.state = super::AgentState::Closing;
    coordinator
        .retain(retained_agent, work.task.clone())
        .unwrap();

    let Err(error) = coordinator.hold_launches() else {
        panic!("checks cannot start while child cleanup is retained");
    };
    let diagnostic = error.to_string();
    assert!(diagnostic.contains("worker"), "{diagnostic}");
    assert!(diagnostic.contains("Closing"), "{diagnostic}");

    coordinator
        .settled(
            &work.agent.id,
            &work.task.id,
            AgentSettlementDisposition::Ready,
        )
        .unwrap();
    assert!(coordinator.hold_launches().is_ok());
}

/// Send one interrupt request for `work` with the given source and captured target.
async fn send_interrupt(
    coordinator: &AgentCoordinator,
    work: &AgentWork,
    source: AgentSource,
    target: AgentTarget,
) -> tokio::sync::oneshot::Receiver<crate::error::Result<crate::agent::AgentReply>> {
    let (response, receiver) = tokio::sync::oneshot::channel();
    coordinator
        .sender()
        .send(AgentCommand::Request {
            request: Box::new(AgentRequest {
                selection: None,
                operation_id: format!("interrupt-{source:?}"),
                source,
                operation: AgentOperation::Interrupt {
                    target: work.agent.id.clone(),
                },
            }),
            authority: None,
            target: Some(target),
            response,
            task_admission: None,
        })
        .await
        .unwrap();
    receiver
}

/// A user's interrupt stops the child when the editor's request is captured.
///
/// The request then waits in the parent's command FIFO, behind any earlier child command, and
/// in the child command channel, behind every child observation. An informational message ahead
/// of it once held the FIFO for 33 seconds while the broker worked through a child backlog, so
/// the child ran on long after the user had interrupted it. Queued tasks stay for the broker,
/// which persists their cancellation when the request reaches it.
#[tokio::test]
async fn user_interrupt_signals_the_child_when_its_command_is_captured() {
    let coordinator = AgentCoordinator::new("root".into());
    let work = admit(&coordinator, "operation", "review");
    let cancellation = coordinator
        .cancellation(&work.agent.id, &work.task.id)
        .unwrap();
    let target = coordinator.capture_target(&work.agent.id).unwrap();
    let _model = send_interrupt(&coordinator, &work, AgentSource::Model, target).await;
    assert!(!*cancellation.borrow());
    let sibling = admit(&coordinator, "sibling", "review");
    let sibling_cancel = coordinator
        .cancellation(&sibling.agent.id, &sibling.task.id)
        .unwrap();
    let stale = coordinator.capture_target(&sibling.agent.id).unwrap();
    let followup = AgentRequest {
        selection: None,
        operation_id: "later".into(),
        source: AgentSource::User,
        operation: AgentOperation::Followup {
            target: sibling.agent.id.clone(),
            message: "Inspect more".into(),
        },
    };
    commit(
        coordinator
            .reserve_followup(&followup, &sibling.agent.id, "Inspect more", "parent", 2)
            .unwrap(),
    )
    .unwrap();
    assert!(!coordinator.signal_user_interrupt(&stale, None));
    crate::exchange::agent_command::AgentCommand::capture(
        AgentOperation::Interrupt {
            target: work.agent.id.clone(),
        },
        &coordinator,
        Some(&work.task.id),
    )
    .unwrap();
    assert!(*cancellation.borrow());
    assert_eq!(
        coordinator.interruption(&work.agent.id, &work.task.id),
        Some(AgentSource::User)
    );
    assert!(!*sibling_cancel.borrow());
    crate::exchange::agent_command::AgentCommand::capture(
        AgentOperation::InterruptAll,
        &coordinator,
        None,
    )
    .unwrap();
    assert!(*sibling_cancel.borrow());
}

fn commit(reservation: AgentAdmission) -> crate::error::Result<AgentCommit> {
    let task = reservation.task.clone();
    reservation.commit(task)
}
