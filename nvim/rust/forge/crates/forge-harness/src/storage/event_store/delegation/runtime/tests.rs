use std::sync::Arc;

use super::*;
use crate::{
    agent::{AgentSelection, AgentSource, MessageDelivery},
    exchange::{ExchangeOutcome, ExchangeState},
    session::SessionStore,
    storage::test::session,
};

#[test]
fn nested_assignment_restores_under_its_coordinating_fork() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("source", workspace))?;
    let root = store.event_session_fork(
        "source",
        &session("fork", workspace),
        crate::session::ForkCreation::Fork,
        None,
        || Ok(()),
        None,
    )?;
    let transaction = store.connection.transaction()?;
    for (id, parent) in [("first", root.id.as_str()), ("nested", "first")] {
        let mut child = session::SessionRow::from_session(&session(id, workspace), None);
        child.parent = session::SessionParent::Subagent(parent.into());
        session::create(&transaction, &child)?;
        session::record::create_subagent(
            &transaction,
            id,
            &session::record::SubagentSelection {
                profile: "worker".into(),
                model_id: "mock".into(),
                service_tier: crate::provider::ServiceTier::Standard,
            },
        )?;
    }
    let parent = ExchangeOwner {
        session_id: "first",
        exchange_id: "1",
    };
    parent.open(&transaction, 1, ExchangeState::Running)?;
    let Admission::Inserted { child_exchange_id } = (Assignment {
        parent,
        child_session_id: "nested",
        operation_id: "nested-work",
        source: AgentSource::Model,
        instruction: "Inspect the changes",
    })
    .admit(&transaction, 2, None)?
    else {
        anyhow::bail!("fresh nested assignment was replayed");
    };
    transaction.commit()?;

    let tasks = store.list_agent_task(&root.id)?;
    let [task] = tasks.as_slice() else {
        anyhow::bail!("expected one nested assignment");
    };
    assert_eq!(task.id, child_exchange_id);
    assert_eq!(task.agent_id, "nested");
    assert_eq!(task.session_id, root.id);
    assert_eq!(task.parent_exchange_id, "1");
    assert!(store.list_agent_task("source")?.is_empty());
    Ok(())
}

#[test]
fn managed_admission_replays_under_the_same_independent_session() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    let mut agent = managed_agent(&root, AgentSource::User)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    let task = assignment(&agent, &parent);
    let task = store.admit_agent_task(&agent, &task, &parent, None)?;
    parent.id.clone_from(&task.parent_exchange_id);
    let retry = store.admit_agent_task(&agent, &task, &parent, None)?;
    assert_eq!(retry.id, task.id);
    let mut conflict = task.clone();
    conflict.message.push('!');
    assert!(
        store
            .admit_agent_task(&agent, &conflict, &parent, None)
            .is_err()
    );
    let other = SqliteStore::open(directory.path())?;
    let agents = other.list_agent_run(&root.id)?;
    assert_eq!(agents.len(), 1);
    assert_eq!(agents[0].id, agent.id);
    let assignments = other.list_agent_task(&root.id)?;
    assert_eq!(assignments.len(), 1);
    assert_eq!(assignments[0].id, task.id);
    assert_eq!(assignments[0].message, task.message);
    let exchange = other
        .load_exchange(&task.id)?
        .context("child exchange was lost")?;
    assert_eq!(exchange.session_id, agent.id);
    assert_eq!(exchange.state(), ExchangeState::Queued);
    assert_eq!(exchange.prompt, task.message);

    let text = Arc::new("Additional context".to_owned());
    let (message, inserted) = store.append_agent_message(
        &root.id,
        &agent.id,
        "send".into(),
        text.clone(),
        MessageDelivery::Queued,
        2,
    )?;
    assert!(inserted);
    store.start_agent_inbox_task(&agent, &task.id, std::slice::from_ref(&message.id))?;
    let mut running = other
        .load_exchange(&task.id)?
        .context("started child exchange was lost")?;
    assert_eq!(running.state(), ExchangeState::Running);
    assert_eq!(
        running.agent_id,
        crate::session::HarnessSession::primary_agent_id(&agent.id)
    );
    assert_eq!(
        other.list_agent_task(&root.id)?[0].parent_exchange_id,
        parent.id
    );
    let (replay, inserted) = store.append_agent_message(
        &root.id,
        &agent.id,
        "send".into(),
        text,
        MessageDelivery::Queued,
        3,
    )?;
    assert!(!inserted);
    assert_eq!(replay.delivery, MessageDelivery::Attached);
    assert_eq!(replay.task_id.as_deref(), Some(task.id.as_str()));

    store.append_agent_message(
        &root.id,
        &agent.id,
        "next".into(),
        Arc::new("Next note".into()),
        MessageDelivery::Queued,
        3,
    )?;
    agent.updated_at_ms = 4;
    running.finish(ExchangeOutcome::Failed, 4)?;
    let task = AgentTask {
        state: ExchangeState::Failed,
        completed_at_ms: Some(4),
        ..task
    };
    store.complete_agent_task(&agent, &task, &running)?;
    store.complete_agent_task(&agent, &task, &running)?;
    drop(other);
    drop(store);

    let reopened = SqliteStore::open(directory.path())?;
    let agents = reopened.list_agent_run(&root.id)?;
    assert_eq!(agents[0].inbox.len(), 2);
    let first = &agents[0].inbox[0];
    assert_eq!(first.id, message.id);
    assert_eq!(first.ordinal, message.ordinal);
    assert_eq!(first.created_at_ms, message.created_at_ms);
    assert_eq!(first.message, message.message);
    assert_eq!(first.delivery, MessageDelivery::Queued);
    assert!(first.task_id.is_none());
    assert_eq!(agents[0].inbox[1].id, "next");
    Ok(())
}

#[test]
fn indexed_managed_assignment_restores_settled_agents_fold() -> Result<()> {
    use crate::buffer::projection::TranscriptAction;
    use forge_buffer::{
        identity::{FoldId, TargetId},
        width::WidthProfile,
    };
    use std::collections::HashSet;

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    let mut agent = managed_agent(&root, AgentSource::User)?;
    let parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    let task = assignment(&agent, &parent);
    let mut task = store.admit_manual_agent_task(&agent, &task, &parent, None)?;
    store.start_agent_inbox_task(&agent, &task.id, &[])?;

    let reopened = SqliteStore::open(directory.path())?;
    let parent_id = task.parent_exchange_id.clone();
    let width = WidthProfile::default();
    let summary = format!("{parent_id}:agents");
    let initial = reopened
        .indexed_transcript_summary(&root.id, &parent_id, &width)?
        .context("missing manual admission summary")?;
    assert!(
        initial
            .entry
            .block
            .iter()
            .all(|block| block.id.0 != summary)
    );

    let mut child = store
        .load_exchange(&task.id)?
        .context("child exchange was lost")?;
    record_display_file_paths(&mut store, &child)?;
    child.finish(ExchangeOutcome::Failed, 4_001)?;
    agent.updated_at_ms = 4_001;
    task.state = ExchangeState::Failed;
    task.completed_at_ms = Some(4_001);
    store.complete_agent_task(&agent, &task, &child)?;
    assert!(!reopened.has_exchange_summary(&root.id, &child.id)?);
    assert!(reopened.has_exchange_summary(&agent.id, &child.id)?);

    let collapsed = reopened
        .indexed_transcript_summary(&root.id, &parent_id, &width)?
        .context("missing settled manual admission summary")?;
    assert!(collapsed.entry.block.iter().any(|block| {
        block.id.0 == summary
            && block
                .text
                .row(0)
                .is_some_and(|heading| heading.contains("Agents · 0/1 completed"))
    }));
    let fold = HashSet::from([FoldId(summary.clone())]);
    let settled = reopened
        .indexed_transcript_expansion(&root.id, &parent_id, &width, &fold)?
        .context("missing expanded manual admission")?;
    let leaf = format!("{summary}:{}", child.id);
    let failure = settled
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == leaf)
        .context("indexed parent lost the failed child summary")?;
    let label = failure.text.wire_rows().join(" ");
    assert!(
        label.contains("Failed") && label.contains("4 files changed"),
        "{label}"
    );
    assert!(matches!(
        settled.action.get(&TargetId(leaf)),
        Some(TranscriptAction::AgentExchange { session_id, exchange_id })
            if session_id == &agent.id && exchange_id == &child.id
    ));
    Ok(())
}

fn record_display_file_paths(store: &mut SqliteStore, child: &Exchange) -> Result<()> {
    use super::super::super::{
        tool::{ToolFinish, ToolOpening, ToolOwner},
        turn::{TurnFinish, TurnOwner},
    };
    use forge_provider_api::{
        InspectableArguments, ItemId, ProviderChangeKind, ProviderChangeSet, ProviderFileChange,
        ToolDescriptor, ToolOutcome,
        control::ToolCallId,
        turn::{TurnCompletionReason, TurnOutcome},
    };

    let change = |path: &str, move_path: Option<&str>| ProviderFileChange {
        path: path.to_owned(),
        move_path: move_path.map(str::to_owned),
        kind: if move_path.is_some() {
            ProviderChangeKind::Move
        } else {
            ProviderChangeKind::Update
        },
        diff: "@@ -1 +1 @@\n-before\n+after".into(),
    };
    let authoring = format!(
        "fixture/state/v{}/plan-workspaces/root/draft.md",
        crate::storage::state::VERSION
    );
    let scope = admit_turn(store, &child.session_id, &child.id, 2)?;
    let transaction = store.connection.transaction()?;
    let turn = TurnOwner {
        session_id: &child.session_id,
        exchange_id: &child.id,
        turn_id: scope.turn_id.as_str(),
    };
    for (id, effect, outcome) in [
        (
            "first",
            vec![
                change("a/src/shared.rs", None),
                change("old.rs", Some("new.rs")),
                change(&authoring, None),
            ],
            ToolOutcome::Succeeded,
        ),
        (
            "repeat",
            vec![change("b/src/shared.rs", None)],
            ToolOutcome::Succeeded,
        ),
        (
            "cancelled",
            vec![change("discarded.rs", None)],
            ToolOutcome::Cancelled,
        ),
    ] {
        let tool = ToolOwner { turn, item_id: id };
        tool.open(
            &transaction,
            3,
            &ToolOpening {
                native_item_id: ItemId::new(id)?,
                kind: crate::turn::ToolKind::FileChange,
                descriptor: ToolDescriptor {
                    name: "patch".into(),
                    title: "Edit files".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::new(serde_json::Value::Null),
                },
                runtime: None,
            },
        )?;
        tool.changes(&transaction, 4, &ProviderChangeSet::from(effect))?;
        tool.finish(
            &transaction,
            5,
            &ToolFinish {
                outcome,
                observed_duration_ms: None,
                cause: None,
            },
        )?;
    }
    turn.finish(
        &transaction,
        5,
        &TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    transaction.commit()?;
    let host = HostFileChange {
        reservation: None,
        scope,
        call_id: ToolCallId::new("host-edit")?,
        native_item_id: None,
        changes: ProviderChangeSet::from(vec![
            change("src\\shared.rs", None),
            change("host.rs", None),
        ]),
    };
    store.save_managed_host_file_change(child, &host, 6)
}

#[test]
fn root_recovery_interrupts_managed_work_before_parent_finalization() -> Result<()> {
    use super::super::super::turn::TurnOwner;

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    store.acquire_session_lease(&root.id, "previous")?;
    let agent = managed_agent(&root, AgentSource::Model)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_allocated_exchange_opening(&mut parent, None, None)?;
    let task = assignment(&agent, &parent);
    let task = store.admit_agent_task(&agent, &task, &parent, None)?;
    store.acquire_session_lease(&agent.id, "previous")?;
    let (message, _) = store.append_agent_message(
        &root.id,
        &agent.id,
        "note".into(),
        Arc::new("Pending note".into()),
        MessageDelivery::Queued,
        2,
    )?;
    store.start_agent_inbox_task(&agent, &task.id, std::slice::from_ref(&message.id))?;
    let scope = admit_turn(&mut store, &agent.id, &task.id, 3)?;
    let turn = TurnOwner {
        session_id: &agent.id,
        exchange_id: &task.id,
        turn_id: scope.turn_id.as_str(),
    };
    drop(store);

    let mut reopened = SqliteStore::open(directory.path())?;
    reopened.acquire_session_lease(&root.id, "replacement")?;
    reopened.recover_event_work(&root.id, 4)?;
    reopened.recover_event_work(&root.id, 5)?;
    let recovered = reopened
        .find_agent_task_operation(&root.id, &task.operation_id)?
        .context("managed assignment was lost")?;
    assert_eq!(recovered.state, ExchangeState::Interrupted);
    assert_eq!(recovered.completed_at_ms, Some(4));
    assert!(!recovered.parent_reported);
    let child = reopened
        .load_exchange(&task.id)?
        .context("child exchange was lost")?;
    assert_eq!(child.state(), ExchangeState::Interrupted);
    assert!(child.checkpoint_after.is_none());
    assert_eq!(
        turn.retained_finish(&reopened.connection)?
            .context("unsettled managed turn")?
            .cause,
        Some(super::super::super::turn::InterruptionCause::OwnerLost),
    );
    let returned = reopened
        .agent_message(&agent.id, &message.id)?
        .context("attached note was lost")?;
    assert_eq!(returned.delivery, MessageDelivery::Queued);
    assert_eq!(returned.ordinal, message.ordinal);
    let parent = reopened
        .load_exchange(&parent.id)?
        .context("parent exchange was lost")?;
    assert_eq!(parent.state(), ExchangeState::Running);
    assert!(parent.checkpoint_after.is_none());
    Ok(())
}

#[test]
fn stopped_assignment_remains_reportable_once_after_owner_loss() -> Result<()> {
    use super::super::super::delivery::Source;

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    store.acquire_session_lease(&root.id, "previous")?;
    let agent = managed_agent(&root, AgentSource::Model)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_allocated_exchange_opening(&mut parent, None, None)?;
    let task = assignment(&agent, &parent);
    let task = store.admit_agent_task(&agent, &task, &parent, None)?;
    store.start_agent_inbox_task(&agent, &task.id, &[])?;
    parent.cancellation_requested = true;
    parent.finish(ExchangeOutcome::Cancelled, 2)?;
    store.save_event_stopped_exchange(&parent)?;
    assert_eq!(
        store
            .load_exchange(&parent.id)?
            .context("missing stopped parent")?
            .state(),
        ExchangeState::Cancelled
    );
    let close =
        exchange::latest_local_close(&store.connection, &root.id)?.context("missing Stop close")?;
    assert_eq!(close.details.pending_deliveries.len(), 1);

    let mut completing = Exchange::agent_admission(&root.id, 2, "Another assignment".into(), 3);
    store.save_allocated_exchange_opening(&mut completing, None, None)?;
    let mut other_agent = managed_agent(&root, AgentSource::Model)?;
    let mut failed = assignment(&other_agent, &completing);
    failed.id = "failed-child".into();
    failed.operation_id = "assign-failed-child".into();
    let mut failed = store.admit_agent_task(&other_agent, &failed, &completing, None)?;
    store.start_agent_inbox_task(&other_agent, &failed.id, &[])?;
    let mut child = store
        .load_exchange(&failed.id)?
        .context("missing second assignment")?;
    child.finish(ExchangeOutcome::Failed, 4)?;
    failed.state = ExchangeState::Failed;
    failed.completed_at_ms = Some(4);
    failed.error = Some("Child stopped before it could report".into());
    other_agent.continuation = AgentContinuationPolicy::RequiresAuthorization {
        task_id: failed.id.as_str().into(),
    };
    store.complete_agent_task(&other_agent, &failed, &child)?;
    completing.begin_finalization(ExchangeOutcome::Complete, 5)?;
    store.save_event_finalization(&completing, 5)?;
    drop(store);

    let mut reopened = SqliteStore::open(directory.path())?;
    reopened.acquire_session_lease(&root.id, "replacement")?;
    reopened.recover_event_work(&root.id, 6)?;
    let carried = reopened
        .find_agent_task_operation(&root.id, &failed.operation_id)?
        .context("missing failed assignment")?;
    assert!(!carried.parent_reported);
    let mut completing = reopened
        .load_exchange(&completing.id)?
        .context("missing finalizing parent")?;
    assert_eq!(
        completing.finalization_outcome(),
        Some(ExchangeOutcome::Complete)
    );
    completing.finish(ExchangeOutcome::Complete, 7)?;
    reopened.save_event_exchange_close(&completing)?;
    reopened.save_event_exchange_close(&completing)?;
    let close = exchange::latest_local_close(&reopened.connection, &root.id)?
        .context("missing Complete close")?;
    assert_eq!(close.exchange_id, completing.id);
    assert_eq!(close.details.pending_deliveries.len(), 2);
    let delivery = {
        let transaction = reopened.connection.transaction()?;
        recovery::outstanding(&transaction, &root.id)?.deliveries
    };
    assert_eq!(delivery[0].opening.operation_id, task.id);
    assert_eq!(delivery[0].opening.source, Source::ChildCancellation);
    assert_eq!(delivery[1].opening.operation_id, failed.id);
    assert_eq!(
        delivery[1].opening.source,
        Source::ChildReport {
            child_exchange_id: failed.id.as_str().into(),
        },
    );

    let mut recovered = reopened
        .find_agent_task_operation(&root.id, &task.operation_id)?
        .context("missing stopped assignment")?;
    assert_eq!(recovered.state, ExchangeState::Cancelled);
    assert_eq!(recovered.cancelled_by, Some(AgentSource::User));
    assert!(!recovered.parent_reported);
    recovered.parent_reported = true;
    reopened.save_agent_task(&recovered)?;
    reopened.save_agent_task(&recovered)?;
    assert!(
        reopened
            .find_agent_task_operation(&root.id, &task.operation_id)?
            .context("missing acknowledged assignment")?
            .parent_reported
    );
    let carried = reopened
        .find_agent_task_operation(&root.id, &failed.operation_id)?
        .context("missing preserved report")?;
    assert!(!carried.parent_reported);
    assert_eq!(carried.error, failed.error);
    let acknowledgements: i64 = reopened.connection.query_row(
        "SELECT count(*) FROM session_event WHERE session_id = ?1 AND kind = 'delivery_acknowledged'",
        [&root.id], |row| row.get(0),
    )?;
    assert_eq!(acknowledgements, 1);
    Ok(())
}

#[test]
fn accepted_report_authorizes_only_the_original_stopped_assignment() -> Result<()> {
    use forge_provider_api::{ExchangeId, InvocationScope, TurnId};

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    let mut agent = managed_agent(&root, AgentSource::Model)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_allocated_exchange_opening(&mut parent, None, None)?;
    let stop =
        |store: &mut SqliteStore, agent: &mut Agent, task: AgentTask, now| -> Result<AgentTask> {
            let mut task = store.admit_agent_task(agent, &task, &parent, None)?;
            store.start_agent_inbox_task(agent, &task.id, &[])?;
            let mut exchange = store
                .load_exchange(&task.id)?
                .context("child assignment missing")?;
            exchange.finish(ExchangeOutcome::Cancelled, now)?;
            task.state = ExchangeState::Cancelled;
            task.completed_at_ms = Some(now);
            task.cancelled_by = Some(AgentSource::User);
            agent.continuation = AgentContinuationPolicy::RequiresAuthorization {
                task_id: ExchangeId::from(task.id.as_str()),
            };
            store.complete_agent_task(agent, &task, &exchange)?;
            Ok(task)
        };
    let task = assignment(&agent, &parent);
    let stopped = stop(&mut store, &mut agent, task, 2)?;
    let missing = InvocationScope {
        thread_id: crate::provider::ThreadOwner::root(&root.id).thread_id(),
        exchange_id: parent.id.as_str().into(),
        turn_id: TurnId::new(i64::MAX.to_string())?,
    };
    let captured = std::slice::from_ref(&stopped);
    assert!(store.acknowledge_child_reports(&missing, captured).is_err());
    let scope = admit_turn(&mut store, &root.id, &parent.id, 3)?;

    let authorized = store.acknowledge_child_reports(&scope, captured)?;
    assert_eq!(authorized.len(), 1);
    assert!(authorized[0].1.parent_reported);
    assert_eq!(authorized[0].0.continuation, AgentContinuationPolicy::Ready);
    assert!(
        store
            .acknowledge_child_reports(&scope, captured)?
            .is_empty()
    );
    assert!(store.list_agent_task(&root.id)?[0].parent_reported);
    let mut agent = store.list_agent_run(&root.id)?.remove(0);
    assert_eq!(agent.continuation, AgentContinuationPolicy::Ready);

    let next = AgentTask {
        id: "next-child-exchange".into(),
        operation_id: "assign-next".into(),
        ordinal: 2,
        created_at_ms: 4,
        ..assignment(&agent, &parent)
    };
    let next = stop(&mut store, &mut agent, next, 5)?;
    assert!(store.acknowledge_child_reports(&scope, captured).is_err());
    assert_eq!(
        store.list_agent_run(&root.id)?[0].continuation,
        AgentContinuationPolicy::RequiresAuthorization {
            task_id: ExchangeId::from(next.id.as_str())
        },
    );
    Ok(())
}

fn admit_turn(
    store: &mut SqliteStore,
    session_id: &str,
    exchange_id: &str,
    timestamp: i64,
) -> Result<forge_provider_api::InvocationScope> {
    use super::super::super::{admission::allocate_turn, admitted_input::AdmittedTurnInput};
    let exchange_id = forge_provider_api::ExchangeId::from(exchange_id);
    let transaction = store.connection.transaction()?;
    let request = AdmittedTurnInput::new(
        crate::provider::ProviderInput::from_user_text("fixture"),
        Vec::new(),
        Vec::new(),
    );
    let turn_id = allocate_turn(
        &transaction,
        session_id,
        &exchange_id,
        "mock",
        None,
        timestamp,
        &request,
    )?;
    transaction.commit()?;
    Ok(forge_provider_api::InvocationScope {
        thread_id: crate::provider::ThreadOwner::root(session_id).thread_id(),
        exchange_id,
        turn_id,
    })
}

fn managed_agent(root: &crate::session::HarnessSession, source: AgentSource) -> Result<Agent> {
    let mut agent = Agent::pending(&root.id, "worker", "inspect", 1);
    agent.source = source;
    agent.selection = Some(AgentSelection {
        builtin: None,
        forked: false,
        profile: "worker".into(),
        instructions: "Inspect the workspace.".into(),
        provider: forge_providers::registry::nonselectable_id()
            .context("fixture provider is available")?,
        model: "mock".into(),
        reasoning_effort: "low".into(),
        context_window: None,
        service_tier: Default::default(),
        access: root.access.clone(),
        approval_mode: root.approval_mode,
    });
    Ok(agent)
}

fn assignment(agent: &Agent, parent: &Exchange) -> AgentTask {
    AgentTask {
        id: "child-exchange".into(),
        session_id: agent.session_id.clone(),
        agent_id: agent.id.clone(),
        operation_id: "assign".into(),
        ordinal: 1,
        source: agent.source,
        parent_exchange_id: parent.id.clone(),
        message: "Inspect this workspace.".into(),
        state: ExchangeState::Queued,
        final_response: None,
        error: None,
        parent_reported: false,
        cancelled_by: None,
        created_at_ms: 1,
        last_activity_at_ms: None,
        completed_at_ms: None,
    }
}
