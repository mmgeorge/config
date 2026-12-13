use crate::storage::event_store::exchange::ExchangeFixture as _;
use std::sync::Arc;

use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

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
        crate::session::ForkCreation::Fork {
            stops_at_compaction: false,
        },
        None,
        || Ok(()),
    )?;
    let transaction = store.connection.transaction()?;
    for (id, parent) in [("first", root.id.as_str()), ("nested", "first")] {
        let mut child = session::SessionRow::from_session(&session(id, workspace), None);
        child.parent = session::SessionParent::Subagent(parent.into());
        session::create(&transaction, &child)?;
        session::record::create_subagent(
            &transaction,
            &child,
            &session::record::tests::captured_profile(&child.provider)?,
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
    .admit::<crate::task::Task, crate::storage::event_store::session::SessionSettings>(
        &transaction,
        2,
        1,
        None,
        None,
    )?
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

/// Restore nested captured selections with the old ledger denied and keep follow-up controls local.
#[test]
fn captured_agent_headers_do_not_read_session_events() -> Result<()> {
    use crate::{
        agent::BuiltinAgentId,
        provider::{ProviderId, ServiceTier},
        session::{ApprovalMode, WriteScope},
    };

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let root = session("root", workspace);
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;

    // Capture distinct defaults for the nested child and its follow-up assignment.
    let mut first = managed_agent(&root, AgentSource::Model)?;
    first.task_name = "first".into();
    let mut nested = managed_agent(&root, AgentSource::User)?;
    nested.task_name = "nested".into();
    nested.nickname = Some("Inspect changes".into());
    nested.provider_thread_id = Some("nested-thread".into());
    let captured = nested
        .selection
        .as_mut()
        .context("missing nested selection")?;
    captured.profile = "captured-worker".into();
    captured.instructions = "Check the closing checkpoint.".into();
    captured.provider = ProviderId::new("fixture-child")?;
    captured.model = "captured-model".into();
    captured.builtin = Some(BuiltinAgentId::PlanImplementor);
    captured.forked = true;
    captured.reasoning_effort = "high".into();
    captured.context_window = Some("extended".into());
    captured.service_tier = ServiceTier::Fast;
    captured.approval_mode = ApprovalMode::Deny;
    captured.access.write_access = WriteScope::Workspace;
    let mut followup = captured.clone();
    followup.model = "follow-up-model".into();
    followup.reasoning_effort = "low".into();

    let transaction = store.connection.transaction()?;
    let root_row = session::get(&transaction, &root.id)?.context("missing root row")?;
    for (agent, parent) in [(&first, &root.id), (&nested, &first.id)] {
        let child = session::SessionRow::managed_child(&root_row, parent, agent)?;
        session::create(&transaction, &child)?;
        session::record::create_subagent(
            &transaction,
            &child,
            &session::record::SubagentSelection {
                nickname: agent.nickname.clone(),
                source: agent.source,
                selection: agent
                    .selection
                    .clone()
                    .context("missing captured profile")?,
            },
        )?;
    }
    let parent = ExchangeOwner {
        session_id: &first.id,
        exchange_id: "1",
    };
    parent.open(&transaction, 1, ExchangeState::Running)?;
    let Admission::Inserted { child_exchange_id } = (Assignment {
        parent,
        child_session_id: &nested.id,
        operation_id: "follow-up",
        source: AgentSource::User,
        instruction: "Review the previous result.",
    })
    .admit::<crate::task::Task, crate::storage::event_store::session::SessionSettings>(
        &transaction,
        2,
        2,
        None,
        Some(&serde_json::to_string(&followup)?),
    )?
    else {
        anyhow::bail!("new follow-up replayed an existing assignment");
    };
    transaction.commit()?;
    drop(store);

    // Reopen and check the captured profile independently from the assignment and inbox.
    let reopened = SqliteStore::open(directory.path())?;
    let assigned = reopened
        .managed_assignment_selection(&nested.id, &child_exchange_id)?
        .context("follow-up lost its controls")?;
    assert_eq!(assigned.model, followup.model);
    assert_eq!(assigned.reasoning_effort, followup.reasoning_effort);
    reopened
        .connection
        .authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Read {
                table_name: "session_event",
                ..
            } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    let headers =
        runtime::managed_agent_headers(&reopened.connection, &root.id, read_managed_agent_header)?;
    assert_eq!(headers.len(), 2);
    let restored = headers
        .iter()
        .find(|entry| entry.id == nested.id)
        .context("restored header omitted the nested child")?;
    assert_eq!(restored.nickname, nested.nickname);
    assert_eq!(restored.source, AgentSource::User);
    assert_eq!(restored.provider_thread_id, nested.provider_thread_id);
    assert!(restored.inbox.is_empty());
    let selection = restored
        .selection
        .as_ref()
        .context("missing captured selection")?;
    assert_eq!(selection.profile, "captured-worker");
    assert_eq!(selection.instructions, "Check the closing checkpoint.");
    assert_eq!(selection.provider.as_str(), "fixture-child");
    assert_eq!(selection.model, "captured-model");
    assert_eq!(selection.builtin, Some(BuiltinAgentId::PlanImplementor));
    assert!(selection.forked);
    assert_eq!(selection.reasoning_effort, "high");
    assert_eq!(selection.context_window.as_deref(), Some("extended"));
    assert_eq!(selection.service_tier, ServiceTier::Fast);
    assert_eq!(selection.approval_mode, ApprovalMode::Deny);
    assert_eq!(selection.access.write_access, WriteScope::Workspace);
    reopened
        .connection
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    let with_inbox = reopened.list_agent_run(&root.id)?;
    assert!(
        with_inbox
            .iter()
            .any(|entry| entry.id == nested.id && entry.inbox.is_empty())
    );
    Ok(())
}

#[test]
fn managed_history_survives_rejection_until_start_or_completion() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = session("root", directory.path().to_str().unwrap());
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    let agent = managed_agent(&root, AgentSource::User)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Assign".into(), 1);
    let task = assignment(&agent, &parent);
    let record = ManagedSpawnHistory {
        through_session_id: root.id.clone(),
        through_exchange_id: 1,
        handoff: forge_provider_api::forge::Handoff {
            source_session_id: root.id.clone(),
            source_name: "frozen".into(),
            from_provider: "codex".into(),
            from_model: "source-model".into(),
            exchanges: vec![],
            omitted: vec![],
            checks: vec![],
        },
    };
    let task = store.admit_manual_agent_task(&agent, &task, &parent, Some(&record))?;
    parent.id.clone_from(&task.parent_exchange_id);
    assert!(
        store
            .managed_assignment_selection(&agent.id, &task.id)?
            .is_none()
    );
    store.admit_agent_task(&agent, &task, &parent)?;
    store.connection.execute(
        "INSERT INTO turn (exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (?1, 'mock', 3, 2, 3)",
        [&task.id],
    )?;
    drop(store);
    let store = SqliteStore::open(directory.path())?;
    assert_eq!(
        store.pending_managed_handoff(&agent.id)?,
        Some(record.handoff)
    );
    store.connection.execute(
        "UPDATE turn SET started_at_ms = 2 WHERE exchange_id = ?1",
        [&task.id],
    )?;
    assert!(store.pending_managed_handoff(&agent.id)?.is_none());
    store.connection.execute(
        "UPDATE turn SET started_at_ms = NULL, native_completed_at_ms = 3,
             native_completion_digest = zeroblob(32), state = 2 WHERE exchange_id = ?1",
        [&task.id],
    )?;
    assert!(store.pending_managed_handoff(&agent.id)?.is_none());
    store
        .connection
        .execute("DELETE FROM turn WHERE exchange_id = ?1", [&task.id])?;
    store.connection.execute(
        "UPDATE exchange SET assignment_selection_json = 'invalid' WHERE id = ?1",
        [&task.id],
    )?;
    assert!(store.pending_managed_handoff(&agent.id).is_err());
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
    let task = store.admit_agent_task(&agent, &task, &parent)?;
    parent.id.clone_from(&task.parent_exchange_id);
    let retry = store.admit_agent_task(&agent, &task, &parent)?;
    assert_eq!(retry.id, task.id);
    let mut conflict = task.clone();
    conflict.message.push('!');
    assert!(store.admit_agent_task(&agent, &conflict, &parent).is_err());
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
    let (message, inserted) =
        store.append_agent_message(&root.id, &agent.id, "send".into(), text.clone(), None, 2)?;
    assert!(inserted);
    store.start_managed_task(&agent, &task.id)?;
    let mut running = other
        .load_exchange(&task.id)?
        .context("started child exchange was lost")?;
    assert_eq!(running.state(), ExchangeState::Running);
    assert_eq!(
        running.agent_id,
        forge_thread_identity::primary_agent_id(&agent.id)
    );
    assert_eq!(
        other.list_agent_task(&root.id)?[0].parent_exchange_id,
        parent.id
    );
    let (replay, inserted) =
        store.append_agent_message(&root.id, &agent.id, "send".into(), text, None, 3)?;
    assert!(!inserted);
    assert_eq!(replay.delivery, MessageDelivery::Queued);
    assert!(replay.task_id.is_none());

    store.append_agent_message(
        &root.id,
        &agent.id,
        "next".into(),
        Arc::new("Next note".into()),
        Some(task.id.clone()),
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
    assert_eq!(
        agents[0].inbox[1].task_id.as_deref(),
        Some(task.id.as_str())
    );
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
    store.start_managed_task(&agent, &task.id)?;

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

    let child = store
        .load_exchange(&task.id)?
        .context("child exchange was lost")?;
    record_display_file_paths(&mut store, &child)?;
    let mut child = store
        .load_exchange(&task.id)?
        .context("child exchange was lost after the recorded effects")?;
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
                .is_some_and(|heading| heading.trim().ends_with("Agents"))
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
    use crate::tools::lsp::HostFileChange;
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderChangeKind,
        ProviderChangeSet, ProviderEvent, ProviderFileChange, ToolCompletion, ToolDescriptor,
        ToolOutcome, TurnEvent, TurnResult,
        control::ToolCallId,
        turn::{TurnCompletionReason, TurnOutcome, TurnStarted},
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
    let mut child = child.clone();
    let address = crate::provider::test_support::address(&scope);
    let observation_scope = scope.clone().into();
    let started = crate::exchange::fixture::start(
        &mut child,
        &observation_scope,
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(2)),
        },
    )?
    .context("expected accepted child turn start")?;
    assert!(store.save_native_turn_start(&child, &started, &[])?);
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
        let item_id = ItemId::new(id)?;
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        };
        let opened = child.observe_provider_evidence(
            &observation_scope,
            &event(ItemEvent::Started(ItemStart::FileChange(ToolDescriptor {
                name: "patch".into(),
                title: "Edit files".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::Value::Null),
            }))),
            3,
            Vec::new(),
        )?;
        assert!(store.save_addressed_item_admission(
            &child,
            None,
            crate::exchange::fixture::lifecycle(opened).as_ref()
        )?);
        let settled = crate::exchange::fixture::lifecycle(child.observe_provider_evidence(
            &observation_scope,
            &event(ItemEvent::Completed(ItemCompletion::FileChange(
                ToolCompletion {
                    outcome,
                    descriptor: None,
                    output: None,
                    changes: ProviderChangeSet::from(effect),
                },
            ))),
            4,
            Vec::new(),
        )?)
        .context("expected accepted file-change result")?;
        store.save_tool_lifecycle(&child, &settled)?;
    }
    let completed = crate::provider::test_support::completed_turn(
        scope.clone(),
        TurnResult::new(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            5,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?,
    )?;
    let terminal = child
        .prepare_terminal_turn(&address, &completed, 5)?
        .context("expected accepted child terminal")?;
    store.save_terminal_turn(&child, &terminal, &[])?;
    child.apply_terminal_turn(&terminal);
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
    child.commit_host_file_change(&host, |staged, edit| {
        store.save_managed_host_file_change(staged, edit, 6)
    })?;
    Ok(())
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
    let task = store.admit_agent_task(&agent, &task, &parent)?;
    store.acquire_session_lease(&agent.id, "previous")?;
    let (message, _) = store.append_agent_message(
        &root.id,
        &agent.id,
        "note".into(),
        Arc::new("Pending note".into()),
        None,
        2,
    )?;
    store.start_managed_task(&agent, &task.id)?;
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
        super::super::super::turn::record::retained_finish(&reopened.connection, turn)?
            .context("unsettled managed turn")?
            .1
            .cause,
        Some(super::super::super::turn::InterruptionCause::OwnerLost),
    );
    let inbox =
        crate::storage::pending_messages::load_for_recipient(&reopened.connection, &agent.id)?;
    assert_eq!(inbox.len(), 1);
    assert_eq!(
        inbox[0].id,
        crate::agent::AgentMessage::pending_id(&agent.id, &message.id)
    );
    let parent = reopened
        .load_exchange(&parent.id)?
        .context("parent exchange was lost")?;
    assert_eq!(parent.state(), ExchangeState::Interrupted);
    assert!(parent.checkpoint_after.is_none());
    Ok(())
}

#[test]
fn managed_result_and_pending_report_commit_together_and_replay_once() -> Result<()> {
    use crate::storage::pending_messages::{load_for_recipient, remove};

    let directory = tempfile::tempdir()?;
    let root = session(
        "root",
        directory
            .path()
            .to_str()
            .context("fixture workspace is UTF-8")?,
    );
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&root)?;
    let agent = managed_agent(&root, AgentSource::Model)?;
    let mut parent = Exchange::agent_admission(&root.id, 1, "Start worker".into(), 1);
    store.save_allocated_exchange_opening(&mut parent, None, None)?;
    let mut task = store.admit_agent_task(&agent, &assignment(&agent, &parent), &parent)?;
    store.start_managed_task(&agent, &task.id)?;
    let mut child = Exchange::agent_admission(
        &agent.id,
        task.ordinal,
        task.message.clone(),
        task.created_at_ms,
    );
    child.id.clone_from(&task.id);
    child.finish(ExchangeOutcome::Failed, 4)?;
    task.state = ExchangeState::Failed;
    task.completed_at_ms = Some(4);
    task.error = Some("Child stopped before reporting".into());

    store.connection.execute_batch(
        "CREATE TEMP TRIGGER reject_child_close BEFORE UPDATE OF closed_at_ms ON exchange
         WHEN NEW.closed_at_ms IS NOT NULL BEGIN SELECT RAISE(ABORT, 'reject close'); END;",
    )?;
    assert!(store.complete_agent_task(&agent, &task, &child).is_err());
    let restored = store
        .find_agent_task_operation(&root.id, &task.operation_id)?
        .context("assignment missing")?;
    assert_eq!(restored.state, ExchangeState::Running);
    assert!(restored.error.is_none());
    assert!(load_for_recipient(&store.connection, &root.id)?.is_empty());
    store
        .connection
        .execute_batch("DROP TRIGGER reject_child_close")?;

    store.complete_agent_task(&agent, &task, &child)?;
    let mut pending = load_for_recipient(&store.connection, &root.id)?;
    assert_eq!(pending.len(), 1);
    let report = pending.pop().context("child report missing")?;
    let (input, source) = report.decode()?.into_input_and_source()?;
    assert!(
        matches!(source, crate::storage::pending_messages::PendingSource::ChildReport { assigning_exchange_id } if assigning_exchange_id == parent.id)
    );
    assert_eq!(input.turn().child_results()[0].error, task.error);
    remove(&store.connection, &root.id, &report.id)?;

    store.complete_agent_task(&agent, &task, &child)?;
    assert!(load_for_recipient(&store.connection, &root.id)?.is_empty());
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
    let request = AdmittedTurnInput::default();
    let turn_id = allocate_turn(
        &transaction,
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
        provider: forge_provider_fixtures::catalog()
            .nonselectable_id()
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
