use std::sync::Arc;

use super::*;
use crate::{
    agent::{AgentSelection, AgentSource, MessageDelivery},
    exchange::{ExchangeOutcome, ExchangeState},
    session::SessionStore,
    storage::test::session,
};

#[test]
fn managed_admission_replays_under_the_same_independent_session() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open_event_history(directory.path())?;
    store.save_session(&root)?;
    let mut agent = managed_agent(&root, AgentSource::User)?;
    let parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    let task = assignment(&agent, &parent);
    store.admit_agent_task(&agent, &task, &parent, None)?;
    store.admit_agent_task(&agent, &task, &parent, None)?;
    let mut conflict = task.clone();
    conflict.message.push('!');
    assert!(
        store
            .admit_agent_task(&agent, &conflict, &parent, None)
            .is_err()
    );
    let other = SqliteStore::open_event_history(directory.path())?;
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

    let reopened = SqliteStore::open_event_history(directory.path())?;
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
fn indexed_managed_assignment_restores_spawn_and_settled_agents_summary() -> Result<()> {
    use forge_buffer::{identity::TargetId, width::WidthProfile};

    use crate::{agent::Delegation, buffer::projection::TranscriptAction};

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open_event_history(directory.path())?;
    store.save_session(&root)?;
    let mut agent = managed_agent(&root, AgentSource::User)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    let task = assignment(&agent, &parent);
    parent.append_agent_task(&task)?;
    store.admit_manual_agent_task(&agent, &task, &parent, None)?;
    store.start_agent_inbox_task(&agent, &task.id, &[])?;

    let reopened = SqliteStore::open_event_history(directory.path())?;
    let read_parent = |session_id| -> Result<_> {
        let page = reopened
            .indexed_transcript_page(session_id, None, 10, &WidthProfile::default())?
            .context("indexed transcript is unavailable")?;
        assert_eq!(page.entries.len(), 1);
        page.entries
            .into_iter()
            .next()
            .context("parent transcript is unavailable")
    };
    let reference = Delegation::reference_id(&parent.id, &agent.id, &task.operation_id);
    let summary = format!("{}:agents", parent.id);
    let running = read_parent(&root.id)?;
    let spawn = running
        .entry
        .block
        .iter()
        .find(|block| block.id.0 == reference)
        .context("indexed parent lost the committed spawn row")?;
    assert!(
        spawn
            .text
            .row(0)
            .is_some_and(|row| row.starts_with("◇ Spawned worker"))
    );
    assert!(matches!(
        running.action.get(&TargetId(reference.clone())),
        Some(TranscriptAction::Agent { run_id }) if run_id == &agent.id
    ));
    assert!(
        running
            .entry
            .block
            .iter()
            .all(|block| block.id.0 != summary)
    );
    let initial = reopened
        .indexed_transcript_summary(&root.id, &parent.id, &WidthProfile::default())?
        .context("missing manual admission summary")?;
    assert!(
        initial
            .entry
            .block
            .iter()
            .all(|block| block.id.0 != summary)
    );
    let cutoff = |kind| -> Result<i64> {
        Ok(store.connection.query_row(
            "SELECT event_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2 AND kind = ?3",
            params![root.id, parent.id, kind],
            |row| row.get(0),
        )?)
    };
    let before_spawn = cutoff("exchange_opened")?;
    let after_spawn = cutoff("delegation")?;

    let mut child = store
        .load_exchange(&task.id)?
        .context("child exchange was lost")?;
    record_display_file_paths(&mut store, &child)?;
    child.finish(ExchangeOutcome::Failed, 4_001)?;
    agent.updated_at_ms = 4_001;
    let task = AgentTask {
        state: ExchangeState::Failed,
        completed_at_ms: Some(4_001),
        ..task
    };
    store.complete_agent_task(&agent, &task, &child)?;
    let removed = store.connection.execute(
        "DELETE FROM content_chunk WHERE stream_id IN (
             SELECT stream_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
               AND kind = 'tool_changes'
         )",
        params![agent.id, child.id],
    )?;
    assert!(removed >= 3);

    let settled = read_parent(&root.id)?;
    let blocks = &settled.entry.block;
    let spawn_index = blocks
        .iter()
        .position(|block| block.id.0 == reference)
        .context("settled transcript lost the spawn row")?;
    assert_eq!(blocks[spawn_index].text.row(0), spawn.text.row(0));
    let summary_index = blocks
        .iter()
        .position(|block| block.id.0 == summary)
        .context("indexed parent lost the settled Agents summary")?;
    assert!(spawn_index < summary_index);
    assert_eq!(
        blocks[summary_index].text.row(0),
        Some("Agents · 0/1 completed · 4s │ 2/3 tools · 0ms"),
    );
    let collapsed = reopened
        .indexed_transcript_summary(&root.id, &parent.id, &WidthProfile::default())?
        .context("missing settled manual admission summary")?;
    assert_eq!(
        collapsed
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == summary)
            .and_then(|block| block.text.row(0)),
        blocks[summary_index].text.row(0),
    );
    assert!(!reopened.has_exchange_summary(&root.id, &child.id)?);
    assert!(reopened.has_exchange_summary(&agent.id, &child.id)?);
    let root_transcript = reopened
        .indexed_transcript_summaries(&root.id, &WidthProfile::default())?
        .context("missing indexed root transcript")?;
    assert_eq!(
        root_transcript
            .entries
            .iter()
            .map(|entry| entry.entry.id.as_str())
            .collect::<Vec<_>>(),
        [parent.id.as_str()],
    );
    let leaf = format!("{summary}:{reference}");
    let failure = blocks
        .iter()
        .find(|block| block.id.0 == leaf)
        .context("indexed parent lost the failed child summary")?;
    assert!(
        failure
            .text
            .row(0)
            .is_some_and(|row| row.contains(" · Failed "))
    );
    assert!(
        failure
            .text
            .row(0)
            .is_some_and(|row| row.contains(" │ 4 files changed"))
    );
    assert!(matches!(
        settled.action.get(&TargetId(leaf)),
        Some(TranscriptAction::Agent { run_id }) if run_id == &agent.id
    ));
    let transaction = store.connection.transaction()?;
    for (id, boundary) in [("before-spawn", before_spawn), ("after-spawn", after_spawn)] {
        let fork = session::SessionRow::from_session(
            &session(id, workspace),
            Some(session::ForkLineage {
                parent_id: root.id.clone(),
                event_id: None,
                state: None,
            }),
        );
        session::create(&transaction, &fork)?;
        transaction.execute(
            "UPDATE session SET fork_event_id = ?2 WHERE id = ?1",
            params![id, boundary],
        )?;
    }
    transaction.commit()?;
    let before = read_parent("before-spawn")?;
    assert!(
        before
            .entry
            .block
            .iter()
            .all(|block| block.id.0 != reference)
    );
    let after = read_parent("after-spawn")?;
    assert!(
        after
            .entry
            .block
            .iter()
            .any(|block| block.id.0 == reference)
    );
    assert!(after.entry.block.iter().all(|block| block.id.0 != summary));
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
    let address = crate::turn::test_support::address(child, "file-path-turn");
    let transaction = store.connection.transaction()?;
    let turn = TurnOwner {
        session_id: &child.session_id,
        exchange_id: &child.id,
        turn_id: address.scope.turn_id.as_str(),
    };
    turn.request(&transaction, 2)?;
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
        scope: address.scope,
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
    let mut store = SqliteStore::open_event_history(directory.path())?;
    store.save_session(&root)?;
    store.acquire_session_lease(&root.id, "previous")?;
    let agent = managed_agent(&root, AgentSource::Model)?;
    let parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_event_exchange_opening(&parent)?;
    let task = assignment(&agent, &parent);
    store.admit_agent_task(&agent, &task, &parent, None)?;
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
    let turn = TurnOwner {
        session_id: &agent.id,
        exchange_id: &task.id,
        turn_id: "undispatched",
    };
    let transaction = store.connection.transaction()?;
    turn.request(&transaction, 3)?;
    transaction.commit()?;
    drop(store);

    let mut reopened = SqliteStore::open_event_history(directory.path())?;
    reopened.acquire_session_lease(&root.id, "replacement")?;
    reopened.recover_event_work(&root.id, 4)?;
    reopened.recover_event_work(&root.id, 5)?;
    let recovered = reopened
        .find_agent_task_operation(&root.id, &task.operation_id)?
        .context("managed assignment was lost")?;
    assert_eq!(recovered.state, ExchangeState::Interrupted);
    assert_eq!(recovered.completed_at_ms, Some(4));
    assert!(recovered.parent_reported);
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
    assert_eq!(parent.state(), ExchangeState::Finalizing);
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
    let mut store = SqliteStore::open_event_history(directory.path())?;
    store.save_session(&root)?;
    store.acquire_session_lease(&root.id, "previous")?;
    let agent = managed_agent(&root, AgentSource::Model)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_event_exchange_opening(&parent)?;
    let task = assignment(&agent, &parent);
    store.admit_agent_task(&agent, &task, &parent, None)?;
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
    store.save_event_exchange_opening(&completing)?;
    let mut other_agent = managed_agent(&root, AgentSource::Model)?;
    let mut failed = assignment(&other_agent, &completing);
    failed.id = "failed-child".into();
    failed.operation_id = "assign-failed-child".into();
    store.admit_agent_task(&other_agent, &failed, &completing, None)?;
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

    let mut reopened = SqliteStore::open_event_history(directory.path())?;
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
    assert_eq!(delivery[1].opening.source, Source::ChildReport);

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
    use crate::storage::test::seed_event_turn_request;
    use forge_provider_api::{ExchangeId, InvocationScope};

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open_event_history(directory.path())?;
    store.save_session(&root)?;
    let mut agent = managed_agent(&root, AgentSource::Model)?;
    let parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_event_exchange_opening(&parent)?;
    let stop = |store: &mut SqliteStore,
                agent: &mut Agent,
                mut task: AgentTask,
                now|
     -> Result<AgentTask> {
        store.admit_agent_task(agent, &task, &parent, None)?;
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
    let scope = InvocationScope::new(
        crate::provider::ThreadOwner::root(&root.id),
        parent.id.as_str(),
    );
    let captured = std::slice::from_ref(&stopped);
    assert!(store.acknowledge_child_reports(&scope, captured).is_err());
    seed_event_turn_request(&store, &scope, 3)?;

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
