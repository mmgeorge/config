use super::*;
use crate::provider::ScopeOwner;

use crate::session::state_machine::SessionPhase;

mod admission;
mod agent;
mod input;
mod test_support;

use test_support::{
    PreparationProbe, checkpoint_fixture, completed_message, settle_managed_children,
};
pub(crate) use test_support::{git_repository, save_host_interrupted_exchange};
pub(super) use test_support::{planning_question_broker, repository};

pub(crate) fn execute_owner_fixture_sql(broker: &HarnessBroker, sql: &str) -> rusqlite::Result<()> {
    crate::storage::test::execute_fixture_sql(&broker.store, sql)
}

#[test]
fn indexed_owner_refreshes_loaded_task_notices_without_replaying_old_rows() -> Result<()> {
    use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut original = planning_question_broker(workspace.path(), data.path(), false);
    if !original.store.uses_event_history() {
        return Ok(());
    }
    let session = original.session.id.clone();
    let notice = |id: String, message: &str, created_at_ms| SessionEventRecord {
        id,
        session_id: session.clone(),
        owner: TimelineOwner::session(&session),
        created_at_ms,
        detail: SessionEventKind::TaskFinished {
            outcome: crate::task::TaskOutcome {
                id: crate::task::TaskId::fresh(),
                kind: crate::task::TaskKind::Goal,
                title: message.into(),
                state: crate::task::TaskOutcomeState::Cancelled,
                summary: "Task cleared".into(),
            },
        },
    };
    let ordinary = notice(
        format!("{session}:old-progress"),
        "Old progress remains visible",
        10,
    );
    let retired = notice(
        format!("{session}:retired-progress"),
        "Old progress retires",
        11,
    );
    original.store.save_session_event(&ordinary)?;
    original.store.save_session_event(&retired)?;
    let request = "plan_acceptance:pending";
    let pending = SessionEventRecord {
        detail: SessionEventKind::TaskAdvancement {
            message: "Approval is pending".into(),
        },
        ..notice(format!("{session}:terminal:{request}"), "", 12)
    };
    original.store.record_task_terminal_request(
        &session,
        request,
        None,
        &"intent",
        Some(pending.clone()),
    )?;
    let launch = original.provider_launch.clone();
    drop(original);

    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: workspace.path().to_string_lossy().into_owned(),
            client_id: "notice-reopen".into(),
            provider: launch,
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: Some(session.clone()),
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(100)),
    )?;
    let is_notice = |entry: &TimelineEntry| matches!(entry, TimelineEntry::SessionEvent { .. });
    assert!(broker.snapshot()?.timeline.iter().any(is_notice));
    assert!(
        !broker
            .observer
            .reconcile(&broker, &[])?
            .timeline
            .iter()
            .any(is_notice)
    );

    let presentation = broker.presentation();
    let document = DocumentId("notice-reopen".into());
    let opened = presentation
        .lock()
        .expect("presentation lock")
        .open_with_history(
            &broker.store,
            document.clone(),
            ViewId("notice-view".into()),
            WidthProfile::default(),
        )?;
    let begins = |block: &forge_buffer::block::BufferBlock, text: &str| {
        block.text.rows().any(|row| row.contains(text))
    };
    assert!(
        opened
            .transcript
            .block
            .iter()
            .any(|block| begins(block, "Old progress retires"))
    );
    assert!(
        !opened
            .transcript
            .block
            .iter()
            .any(|block| begins(block, "Approval is pending"))
    );
    assert!(
        broker.reconcile_timeline()?.is_empty(),
        "reopen already built the bounded owner timeline"
    );

    crate::storage::test::raw_connection(data.path())?.execute(
        "INSERT INTO session_event (session_id,item_id,kind,occurred_at_ms,details)
         SELECT session_id,item_id,'task_timeline_retired',13,json_object('source_event_id',event_id)
         FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = 'task_timeline'",
        rusqlite::params![session, retired.id],
    )?;
    let removed = broker.reconcile_timeline()?;
    assert!(removed.operation.is_empty());
    assert!(!removed.is_empty());
    assert_eq!(removed.revision, removed.base_revision + 1);
    assert!(
        broker.reconcile_timeline()?.is_empty(),
        "replaying removal creates no second revision"
    );

    broker
        .store
        .reject_terminal_request(&session, request, "provider declined")?;
    assert!(
        broker.reconcile_timeline()?.is_empty(),
        "a notice without an exchange stays hidden"
    );
    let mut presentation = presentation.lock().expect("presentation lock");
    assert!(
        !presentation
            .sync(&document, opened.transcript.revision)?
            .patch
            .is_empty()
    );
    let snapshot = presentation.snapshot(&document)?;
    assert!(
        snapshot
            .block
            .iter()
            .any(|block| begins(block, "Old progress remains visible"))
    );
    assert!(
        snapshot
            .block
            .iter()
            .all(|block| !begins(block, "Old progress retires"))
    );
    assert!(snapshot.block.iter().all(|block| block.id.0 != pending.id));
    Ok(())
}

#[test]
fn a_rejected_clock_stop_preserves_the_live_clock_and_resume_intent() -> Result<()> {
    let root = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(root.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(80));
    let (mut exchange, _, _, _) =
        broker.stage_interaction_for_turn("working", "working", true, 30, None)?;
    exchange.resume(30)?;
    exchange.metrics.user_wait_resume = true;
    let indexed = broker.store.uses_event_history();
    if indexed {
        broker.store.save_event_exchange_opening(&exchange)?;
    } else {
        broker.store.save_exchange(&exchange)?;
    }
    broker.reconcile_timeline()?;
    let trigger = if indexed {
        "CREATE TEMP TRIGGER reject_paused_clock BEFORE INSERT ON main.session_event
         WHEN NEW.kind = 'exchange_clock_changed'
         BEGIN SELECT RAISE(ABORT,'clock stop rejected'); END;"
    } else {
        "CREATE TEMP TRIGGER reject_paused_clock BEFORE UPDATE ON main.exchange_tool_timing
         BEGIN SELECT RAISE(ABORT,'clock stop rejected'); END;"
    };
    execute_owner_fixture_sql(&broker, trigger)?;
    let previous = exchange.clock;
    let error = broker
        .present_clock_stop(&mut exchange)
        .err()
        .context("the rejected pause should fail")?;
    assert!(format!("{error:#}").contains("clock stop rejected"));
    assert_eq!(exchange.clock, previous);
    assert!(exchange.metrics.user_wait_resume);
    assert_eq!(
        broker.store.load_exchange(&exchange.id)?.unwrap().clock,
        previous
    );

    execute_owner_fixture_sql(&broker, "DROP TRIGGER reject_paused_clock")?;
    assert!(!broker.present_clock_stop(&mut exchange)?.is_empty());
    assert_eq!(exchange.execution_started_at_ms(), None);
    assert!(!exchange.metrics.user_wait_resume);
    assert_eq!(
        broker.store.load_exchange(&exchange.id)?.unwrap().clock,
        exchange.clock
    );
    Ok(())
}

#[test]
fn provider_retry_commits_only_its_original_schedule_and_status() -> Result<()> {
    use crate::provider::RetryEvent;
    use crate::provider::retry::ProviderRetry;
    use crate::timeline::stream::TimelineOperation;

    let root = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(root.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(80));
    let mut exchange = crate::storage::test::running_exchange("retry");
    exchange.session_id.clone_from(&broker.session.id);
    exchange
        .agent_id
        .clone_from(&broker.session.primary_agent_id);
    let address = crate::turn::test_support::address(&exchange, "attempt");
    let indexed = broker.store.uses_event_history();
    if indexed {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        broker.store.save_event_exchange_opening(&exchange)?;
        crate::storage::test::seed_event_turn_request(&broker.store, &address.scope, 29)?;
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(30)),
                },
                30,
                Vec::new(),
            )?
            .turn_start
            .context("missing retry fixture turn start")?;
        assert!(broker.store.save_native_turn_start(&exchange, &start)?);
    } else {
        exchange.start_turn(address.clone(), 30)?;
        broker.store.save_exchange(&exchange)?;
    }
    broker.reconcile_timeline()?;
    let database = crate::storage::test::raw_connection(data.path())?;
    let trigger = if indexed {
        "CREATE TRIGGER reject_retry_timing BEFORE INSERT ON session_event
         WHEN NEW.kind = 'exchange_clock_changed'
         BEGIN SELECT RAISE(ABORT,'retry clock rejected'); END;
         CREATE TRIGGER forbid_retry_event_rewrite BEFORE UPDATE ON session_event
         BEGIN SELECT RAISE(ABORT,'retry rewrote a retained event'); END;"
    } else {
        "CREATE TRIGGER reject_retry_timing BEFORE UPDATE ON exchange_tool_timing
         BEGIN SELECT RAISE(ABORT,'retry clock rejected'); END;
         CREATE TRIGGER forbid_retry_turn_rewrite BEFORE UPDATE ON exchange_turn_header
         BEGIN SELECT RAISE(ABORT,'retry rewrote a turn'); END;"
    };
    database.execute_batch(trigger)?;
    let observation = |event| HarnessEvent::Host {
        scope: address.scope.clone().into(),
        event: HostEvent::RetryUpdated {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        },
    };
    let schedule = ProviderRetry {
        attempt: 1,
        max_attempts: 5,
        retry_at_ms: Some(1_080),
    };
    let scheduled = observation(RetryEvent::Scheduled(schedule.clone()));
    let elapsed = exchange.metrics.observed_elapsed_ms;
    let error = broker
        .apply_provider_retry(&mut exchange, &scheduled)
        .err()
        .context("timing failure should reject retry")?;
    assert!(
        format!("{error:#}").contains("retry clock rejected"),
        "{error:#}"
    );
    assert!(exchange.provider_retry.is_none());
    assert_eq!(exchange.metrics.observed_elapsed_ms, elapsed);
    assert!(
        broker
            .store
            .load_exchange(&exchange.id)?
            .unwrap()
            .provider_retry
            .is_none()
    );

    database.execute_batch("DROP TRIGGER reject_retry_timing")?;
    let AppliedProviderEvent::Timeline(patch) =
        broker.apply_provider_retry(&mut exchange, &scheduled)?
    else {
        anyhow::bail!("expected retry status");
    };
    assert!(matches!(
        patch.operation.as_slice(),
        [TimelineOperation::Replace { entry, .. }] if entry.id == format!("{}:status", broker.session.id)
    ));
    assert_eq!(
        broker
            .store
            .load_exchange(&exchange.id)?
            .unwrap()
            .provider_retry,
        Some(schedule)
    );
    assert!(matches!(
        broker.apply_provider_retry(&mut exchange, &scheduled)?,
        AppliedProviderEvent::None
    ));
    if indexed {
        let (attempt, changes): (String, i64) = database.query_row(
            "SELECT turn_id, count(*) FROM session_event
             WHERE exchange_id = ?1 AND kind = 'provider_retry_changed'",
            [&exchange.id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(attempt, address.scope.turn_id.as_str());
        assert_eq!(changes, 1);
    }
    let AppliedProviderEvent::Timeline(patch) =
        broker.apply_provider_retry(&mut exchange, &observation(RetryEvent::Cleared))?
    else {
        anyhow::bail!("expected cleared retry status");
    };
    assert_eq!(patch.operation.len(), 1);
    assert!(
        broker
            .store
            .load_exchange(&exchange.id)?
            .unwrap()
            .provider_retry
            .is_none()
    );
    Ok(())
}

/// Keep full refreshes on the active exchange when a newer exchange is queued.
#[test]
fn queued_exchange_does_not_hide_active_status() -> Result<()> {
    let root = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(root.path(), data.path(), false);
    let (mut active, _, _, _) =
        broker.stage_interaction_for_turn("active", "active", true, 100, None)?;
    let indexed = broker.store.uses_event_history();
    if indexed {
        broker.store.save_event_exchange_opening(&active)?;
    } else {
        broker.store.save_exchange(&active)?;
    }
    let mut queued = crate::storage::test::running_exchange("newer-queued");
    queued.session_id.clone_from(&active.session_id);
    queued.agent_id.clone_from(&active.agent_id);
    queued.ordinal = active.ordinal + 1;
    queued.created_at_ms = active.created_at_ms;
    queued.clock = active.clock;
    queued.phase = crate::exchange::ExchangePhase::Queued;
    if indexed {
        broker.store.save_event_exchange_opening(&queued)?;
    } else {
        broker.store.save_exchange(&queued)?;
    }
    assert!(matches!(
        broker.observer.snapshot()?.status,
        SessionPhase::Working { .. }
    ));

    let previous_clock = active.clock;
    active.observe_blocker("question:pending".into(), true, 100);
    if indexed {
        broker
            .store
            .save_question_waits(&active, previous_clock, &[], 0)?;
    } else {
        broker.store.save_exchange(&active)?;
    }
    assert!(matches!(
        broker.observer.snapshot()?.status,
        SessionPhase::AwaitingInput { .. }
    ));
    Ok(())
}

/// Keep rejected command diagnostics on their tools without publishing error notifications.
#[tokio::test]
async fn command_rejections_retain_tool_reasons_without_notifications() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let mut broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root.path(),"data_root":root.path().join("data"),
        "client_id":"command-rejections","provider":{"kind":"mock","command":[]},
    }))?)?;
    broker.session.approval_mode = ApprovalMode::Deny;
    let descriptor = forge_providers::registry::descriptor(
        &forge_providers::registry::nonselectable_id().unwrap(),
    )
    .unwrap();
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        |request, sink, start, _cancelled| async move {
            use forge_provider_api::permissions::{
                PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
            };
            start.observed(1).await?;
            for (index, command) in ["[int]1", "probe 'unfinished", "probe"].iter().enumerate() {
                let item_id = forge_provider_api::ItemId::new(format!("command-{index}")).unwrap();
                let event = |event| forge_provider_api::AdapterActivity::Item {
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                    item_id: item_id.clone(),
                    event,
                };
                sink.send_wait(event(forge_provider_api::ItemEvent::Started(
                    forge_provider_api::ItemStart::CommandExecution(
                        forge_provider_api::ToolDescriptor {
                            semantics: Default::default(),
                            name: "shell".into(),
                            title: command.to_string(),
                            arguments: forge_provider_api::InspectableArguments::new(
                                json!({"command":command}),
                            ),
                        },
                    ),
                )))
                .await?;
                let response = request
                    .permissions
                    .authorize(
                        &request.scope,
                        PermissionRequest {
                            id: format!("permission-{index}"),
                            provider: forge_providers::registry::nonselectable_id().unwrap(),
                            subject: PermissionSubject::Tool(item_id.clone()),
                            reason: None,
                            target_list: vec![PermissionTarget::Command {
                                command: command.to_string(),
                                shell: Some(crate::permissions::shell::CommandShell::PowerShell),
                            }],
                        },
                    )
                    .await;
                let PermissionResponse::Deny {
                    reason: Some(reason),
                } = response
                else {
                    panic!("fixture command was not rejected: {response:?}");
                };
                sink.send_wait(event(forge_provider_api::ItemEvent::Completed(
                    forge_provider_api::ItemCompletion::CommandExecution(
                        forge_provider_api::ToolCompletion {
                            outcome: forge_provider_api::ToolOutcome::Denied {
                                reason: forge_provider_api::SanitizedMessage::new(reason).unwrap(),
                            },
                            descriptor: None,
                            output: None,
                            changes: Default::default(),
                        },
                    ),
                )))
                .await?;
            }
            Ok(crate::provider::test_support::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
            ))
        },
    );
    broker.provider = Arc::new(crate::provider::Provider::new(
        native.registration(),
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        broker.data_root.clone(),
    ));
    let prompt = "Reject unsupported and disallowed commands";
    let (_, events) = broker
        .run_interaction(
            prompt.into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat(prompt.into())),
        )
        .await?;
    let exchange = broker
        .store
        .latest_exchange(&broker.session.id)?
        .context("missing exchange")?;
    assert_eq!(exchange.tools().count(), 3);
    assert!(
        exchange
            .tools()
            .all(|(_, tool)| tool.state() == crate::turn::ToolState::Denied)
    );
    let projected = crate::buffer::projection::project(
        crate::buffer::projection::ProjectionSource::Exchange(&exchange),
        &forge_buffer::width::WidthProfile::default(),
        2,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut crate::buffer::identity::DisplayRegistry::default(),
    )?;
    let mut retained = String::new();
    for output in projected.tool.values() {
        retained.push_str(&output.preview(true)?.row.join("\n"));
    }
    for reason in [
        "shell_command_unsupported",
        "shell_command_parse_error",
        "Denied by approval mode",
    ] {
        assert!(
            retained.contains(reason),
            "missing tool rejection: {reason}"
        );
    }
    assert!(
        !events
            .iter()
            .any(|event| event.event == "provider_event" && event.payload["kind"] == "error"),
        "command rejections emitted error notifications: {events:?}"
    );
    Ok(())
}

/// A failed pre-baseline owner releases its own capture while an unrelated Git editor stays admitted.
#[tokio::test]
async fn prebaseline_failure_settles_while_shared_git_admission_remains_held() -> Result<()> {
    for native_rejection in [false, true] {
        let repository = git_repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        let rejection = Arc::new(PreparationProbe {
            started: Notify::new(),
            release: Notify::new(),
            fail: true,
        });
        let tool_ran = Arc::new(AtomicBool::new(false));
        let active = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let provider = checkpoint_fixture(
            &broker,
            repository.path().to_owned(),
            (!native_rejection).then(|| rejection.clone()),
            Arc::new(Notify::new()),
            tool_ran.clone(),
            active.clone(),
            native_rejection.then(|| rejection.clone()),
            false,
        );
        broker.provider = provider;
        let repositories = broker.repositories.clone();
        let handle = repositories
            .open(repository.path().to_owned())
            .await?
            .context("fixture repository missing")?;
        let operation = repositories.writes.admit(
            vec![forge_git::mutation::MutationScope::WorktreeFiles(
                handle
                    .identity
                    .worktree
                    .clone()
                    .context("fixture worktree missing")?,
            )],
            0,
        )?;
        let held = repositories
            .writes
            .start(operation)?
            .context("external Git mutation was not admitted")?;
        let reject = async {
            rejection.started.notified().await;
            while repositories.writes.usage().operations < 2 {
                tokio::task::yield_now().await;
            }
            rejection.release.notify_one();
        };
        let prompt = "Fail before the baseline while Git commit owns the workspace";
        let result = {
            let run = broker.run_interaction(
                prompt.into(),
                PromptMode::Chat,
                Some(ExchangeAdmission::chat(prompt.into())),
            );
            tokio::pin!(run);
            tokio::select! {
                biased;
                () = reject => run.await,
                premature = &mut run => anyhow::bail!("provider did not reach the failure barrier: {premature:?}"),
            }
        };
        let error = result.expect_err("pre-baseline failure became successful execution");
        let expected = if native_rejection {
            "Rejected"
        } else {
            "Runtime"
        };
        assert!(format!("{error:#}").contains(expected), "{error:#}");
        assert!(!error.is::<TurnCancelled>() && !error.is::<TurnRetracted>());
        assert!(!tool_ran.load(Ordering::Acquire) && active.load(Ordering::Acquire) == 0);
        assert!(broker.host_settlement().is_none() && broker.exchange_runtime.is_none());
        assert_eq!(
            repositories.writes.state(operation),
            Some(forge_git::coordinator::OperationState::Running {
                cancellation_requested: false
            })
        );
        assert_eq!(
            repositories.writes.usage().operations,
            1,
            "aborted baseline retained mutation admission"
        );
        let exchanges = broker.store.list_exchange(&broker.session.id)?;
        assert_eq!(exchanges.len(), 1);
        assert_eq!(exchanges[0].state(), ExchangeState::Failed);
        assert!(
            exchanges[0].checkpoint_before.is_none() && exchanges[0].checkpoint_after.is_none()
        );
        assert!(
            exchanges[0]
                .finalization_error
                .as_deref()
                .is_some_and(|error| error.contains(expected))
        );
        let query =
            broker.provider_request(ProviderInput::from_user_text(prompt), PromptMode::Chat)?;
        let pending = broker.submission_store.pending(
            &query,
            forge_providers::registry::nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
            None,
        )?;
        assert_eq!(pending.len(), 1);
        assert!(matches!(
            pending[0].delivery,
            crate::provider::submission::SubmissionState::Prepared
        ));
        assert_eq!(
            std::fs::read_to_string(repository.path().join("seed.txt"))?,
            "seed\n"
        );
        held.finish(forge_git::mutation::OperationCompletion::Completed)?;
        repositories.writes.take_receipt(operation);
    }
    Ok(())
}

#[tokio::test]
async fn native_abort_completion_rewinds_before_pending_checkpoint_finalization() -> Result<()> {
    // Direct cancellation through `run_interaction` always asks to restore an unconsumed prompt;
    // the retaining policy comes from an owner command, so it is not reachable here.
    for (cleanup_before_completion, visible_output) in
        [(true, false), (false, false), (true, true), (false, true)]
    {
        let repository = git_repository();
        let data = tempfile::tempdir()?;
        let mut broker = planning_question_broker(repository.path(), data.path(), false);
        let (provider, signals) = cleanup_retry_provider(&broker, visible_output, false);
        broker.provider = provider.clone();
        broker.capability.native_turn_rollback = true;
        broker.trace.configure(crate::trace::LogLevel::Trace)?;
        let execution_registry = broker.execution_registry();
        let repositories = Arc::clone(&broker.repositories);
        let handle = repositories
            .open(repository.path().to_owned())
            .await?
            .context("fixture repository")?;
        let operation = repositories.writes.admit(
            vec![forge_git::mutation::MutationScope::WorktreeFiles(
                handle
                    .identity
                    .worktree
                    .clone()
                    .context("fixture worktree")?,
            )],
            0,
        )?;
        let held = repositories
            .writes
            .start(operation)?
            .context("fixture mutation admission")?;
        let cancellation = broker.turn_cancellation();
        cancellation.arm();
        let session_id = broker.session.id.clone();
        let cancel = async {
            signals.started.notified().await;
            if cleanup_before_completion {
                cancellation.block_submissions();
                let scope = signals
                    .scope
                    .lock()
                    .unwrap()
                    .clone()
                    .context("fixture invocation scope missing")?;
                provider.cancel_invocation(scope).await?;
            } else {
                signals.complete.notify_one();
                signals.settled.notified().await;
                tokio::task::yield_now().await;
                cancellation.block_submissions();
            }
            cancellation.request();
            Ok::<_, anyhow::Error>(())
        };
        let execution = broker.run_interaction(
            "Cancel after native dispatch".into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat(
                "Cancel after native dispatch".into(),
            )),
        );
        let result = tokio::join!(execution, cancel);
        held.finish(forge_git::mutation::OperationCompletion::Completed)?;
        repositories.writes.take_receipt(operation);
        let (result, cancelled) = result;
        cancelled?;
        let error = result.unwrap_err();
        let exchange = broker.store.list_exchange(&broker.session.id)?;
        if !visible_output {
            assert!(
                error.is::<TurnRetracted>(),
                "cleanup_before_completion={cleanup_before_completion}, visible_output={visible_output}; {error:#}; trace={}",
                std::fs::read_to_string(broker.trace.session_status(&broker.session.id).path)
                    .unwrap_or_else(|error| format!("read failed: {error}"))
            );
            assert!(exchange.is_empty());
        } else {
            assert!(error.is::<TurnCancelled>(), "{error:#}");
            assert_eq!(exchange.len(), 1);
            assert_eq!(exchange[0].state(), ExchangeState::Cancelled);
            assert!(exchange[0].checkpoint_before.is_none());
            assert!(exchange[0].checkpoint_after.is_none());
            assert!(exchange[0].finalization_error.is_none());
            if visible_output {
                assert!(exchange[0].turn.iter().any(|turn| {
                    turn.messages()
                        .iter()
                        .any(|message| message.text() == "Partial response")
                }));
            }
        }
        assert!(broker.exchange_runtime.is_none());
        // Cancellation collects only the exchange's native turn through its scope, so the
        // session owner stays available for the next prompt.
        assert!(
            execution_registry
                .owner(crate::provider::ThreadOwner::root(&session_id))
                .await?
                .is_healthy()
                .await,
            "scoped cancellation closed the session owner; cleanup_before_completion={cleanup_before_completion}, visible_output={visible_output}"
        );
    }
    Ok(())
}

#[tokio::test]
async fn checkpoint_does_not_delay_prompt_admission_but_blocks_first_tool() -> Result<()> {
    let repository = git_repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let started = Arc::new(tokio::sync::Notify::new());
    let tool_ran = Arc::new(std::sync::atomic::AtomicBool::new(false));
    let document = forge_buffer::identity::DocumentId("checkpoint-transcript".into());
    {
        let mut presentation = broker.presentation.lock().unwrap();
        presentation.open(
            document.clone(),
            forge_buffer::identity::ViewId("checkpoint-view".into()),
            forge_buffer::width::WidthProfile::default(),
        )?;
        presentation.begin_submission(&document, 1, "Capture before my first tool")?;
    }
    broker.prompt_admission = Some((Some(document), 1));
    let (sink, mut stream) = publication::channel();
    broker.event_sink = Some(sink);
    let provider = checkpoint_fixture(
        &broker,
        repository.path().to_owned(),
        None,
        started.clone(),
        tool_ran.clone(),
        Default::default(),
        None,
        false,
    );
    broker.provider = provider;
    let repositories = broker.repositories.clone();
    let handle = repositories
        .open(repository.path().to_owned())
        .await?
        .context("fixture repository")?;
    let operation = repositories.writes.admit(
        vec![forge_git::mutation::MutationScope::WorktreeFiles(
            handle
                .identity
                .worktree
                .clone()
                .context("fixture worktree")?,
        )],
        0,
    )?;
    let held = repositories
        .writes
        .start(operation)?
        .context("fixture mutation admission")?;
    let session_id = broker.session.id.clone();
    let observe = async {
        started.notified().await;
        let mut accepted = false;
        let mut projected = false;
        async {
            while !accepted || !projected {
                let event = stream
                    .recv()
                    .await?
                    .context("admission publication closed")?;
                accepted |= matches!(
                    &event,
                    SessionUpdate::Submission {
                        transition: publication::SubmissionUpdate {
                            state: publication::SubmissionState::Accepted,
                            ..
                        }
                    }
                );
                projected |= matches!(&event, SessionUpdate::DocumentChanged { .. });
            }
            Ok::<(), anyhow::Error>(())
        }
        .await?;
        assert!(
            accepted,
            "composer acceptance waited for checkpoint capture"
        );
        assert!(
            projected,
            "timeline did not project before checkpoint capture"
        );
        let store = SqliteStore::open(data.path())?;
        let exchange = store.list_exchange(&session_id)?;
        assert_eq!(exchange.len(), 1);
        assert_eq!(exchange[0].prompt, "Capture before my first tool");
        assert!(exchange[0].checkpoint_before.is_none());
        assert!(!tool_ran.load(Ordering::SeqCst));
        assert_eq!(
            std::fs::read_to_string(repository.path().join("seed.txt"))?,
            "seed\n"
        );
        held.finish(forge_git::mutation::OperationCompletion::Completed)?;
        repositories.writes.take_receipt(operation);
        Ok::<_, anyhow::Error>(())
    };
    {
        let run = broker.run_interaction(
            "Capture before my first tool".into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat(
                "Capture before my first tool".into(),
            )),
        );
        tokio::pin!(run);
        tokio::select! {
            biased;
            observed = observe => observed?,
            premature = &mut run => anyhow::bail!("provider finished before observing blocked admission: {premature:?}"),
        }
        run.await?;
    }
    assert!(tool_ran.load(Ordering::SeqCst));
    let exchange = broker
        .store
        .list_exchange(&session_id)?
        .pop()
        .context("completed fixture exchange")?;
    let before = broker
        .store
        .load_checkpoint(exchange.checkpoint_before.as_deref().context("before id")?)?
        .context("before checkpoint")?;
    assert!(!before.file.iter().any(|file| file.path == "seed.txt"));
    let after = broker
        .store
        .load_checkpoint(exchange.checkpoint_after.as_deref().context("after id")?)?
        .context("after checkpoint")?;
    assert!(after.file.iter().any(|file| file.path == "seed.txt"));
    Ok(())
}

/// Hold repository admission past the pre-send deadline and verify the saved failure.
#[tokio::test]
async fn checkpoint_timeout_reports_prompt_not_sent() -> Result<()> {
    let repository = git_repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let repositories = broker.repositories.clone();
    let handle = repositories
        .open(repository.path().to_owned())
        .await?
        .context("fixture repository")?;
    let operation = repositories.writes.admit(
        vec![forge_git::mutation::MutationScope::WorktreeFiles(
            handle
                .identity
                .worktree
                .clone()
                .context("fixture worktree")?,
        )],
        0,
    )?;
    let held = repositories
        .writes
        .start(operation)?
        .context("fixture mutation admission")?;

    let waiting = Arc::new(tokio::sync::Notify::new());
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        crate::provider::ProviderDescriptor {
            kind: forge_providers::registry::nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
            label: "Checkpoint timeout fixture".into(),
            capability: crate::provider::test_support::fixture_capability(),
        },
        |_, _, _, _| async { panic!("prompt reached native execution without a checkpoint") },
    )
    .with_pre_dispatch({
        let waiting = waiting.clone();
        move |request| {
            let waiting = waiting.clone();
            async move {
                let mut gate = std::pin::pin!(request.turn_control.before_send(&request.scope));
                assert!(futures_util::poll!(&mut gate).is_pending());
                waiting.notify_one();
                gate.await
            }
        }
    });
    broker.provider = workflow_fixture_bridge(&broker, fixture);

    let prompt = "Wait for the workspace checkpoint";
    let result = {
        let run = broker.run_interaction(
            prompt.into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat(prompt.into())),
        );
        let advance = async {
            waiting.notified().await;
            tokio::time::pause();
            tokio::time::advance(std::time::Duration::from_secs(26)).await;
            tokio::time::resume();
        };
        tokio::pin!(run);
        tokio::select! {
            biased;
            () = advance => run.await,
            premature = &mut run => anyhow::bail!("provider did not reach the timeout barrier: {premature:?}"),
        }
    };
    held.finish(forge_git::mutation::OperationCompletion::Completed)?;
    repositories.writes.take_receipt(operation);
    let error = result.expect_err("checkpoint timeout should fail the turn");
    let diagnostic = format!("{error:#}");
    let expected = "Workspace checkpoint timed out after 25 seconds. Your prompt was not sent, and Forge made no edits.";
    assert!(diagnostic.contains(expected), "{diagnostic}");
    assert!(
        !diagnostic.contains("delivery is uncertain"),
        "{diagnostic}"
    );
    let exchange = broker
        .store
        .list_exchange(&broker.session.id)?
        .pop()
        .context("failed fixture exchange")?;
    assert_eq!(exchange.state(), ExchangeState::Failed);
    assert!(
        exchange
            .finalization_error
            .as_deref()
            .is_some_and(|error| error.contains(expected))
    );
    let query = broker.provider_request(ProviderInput::from_user_text(prompt), PromptMode::Chat)?;
    let pending = broker.submission_store.pending(
        &query,
        forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        None,
    )?;
    assert_eq!(pending.len(), 1);
    assert!(matches!(
        pending[0].delivery,
        crate::provider::submission::SubmissionState::Prepared
    ));
    assert_eq!(
        std::fs::read_to_string(repository.path().join("seed.txt"))?,
        "seed\n"
    );
    Ok(())
}

#[tokio::test]
async fn manual_child_admission_streams_and_followup_reuses_only_child_history() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.session.provider_session_id = Some("root-history".into());
    assert!(!broker.agent_coordinator.enabled());
    let (admitted, _) = broker
        .start_agent(json!({"profile":"worker","text":"CHILD_FIRST"}))
        .await?;
    let agent_id = admitted["agent"]["id"]
        .as_str()
        .context("admission has no child identity")?
        .to_owned();
    assert_eq!(admitted["status"], "admitted");
    let event = settle_managed_children(&mut broker).await?;
    assert!(
        event.iter().any(|event| event.event == "document_changed"
            || event.payload["kind"] == "document_changed"),
        "child events did not update the shared document: {:?}",
        event
            .iter()
            .map(|event| (&event.event, &event.payload["kind"]))
            .collect::<Vec<_>>()
    );
    let child = broker.agent_coordinator.resolve(&agent_id)?;
    assert!(child.provider_thread_id.is_some());
    assert_ne!(child.provider_thread_id.as_deref(), Some("root-history"));
    assert_eq!(
        broker.session.provider_session_id.as_deref(),
        Some("root-history")
    );
    let exchange = broker.store.list_agent_exchange(&agent_id)?;
    assert_eq!(exchange.len(), 1);
    assert_eq!(exchange[0].state(), ExchangeState::Complete);
    assert!(
        exchange[0]
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .any(|message| message.text().contains("CHILD_FIRST"))
    );
    let sender = broker.agent_coordinator.sender();
    let request = crate::agent::AgentRequest {
        operation_id: "followup".into(),
        source: crate::agent::AgentSource::User,
        operation: crate::agent::AgentOperation::Followup {
            target: agent_id.clone(),
            message: "CHILD_SECOND".into(),
        },
    };
    let response = tokio::spawn(async move { sender.request(request).await });
    tokio::task::yield_now().await;
    let mut drained = Vec::new();
    while broker.drain_next_agent_command(None, &mut drained).await {}
    assert_eq!(response.await??["agent"]["id"], agent_id);
    settle_managed_children(&mut broker).await?;
    let exchange = broker.store.list_agent_exchange(&agent_id)?;
    assert_eq!(exchange.len(), 2);
    assert!(
        exchange
            .iter()
            .all(|exchange| exchange.state() == ExchangeState::Complete)
    );
    assert_eq!(broker.agent_coordinator.snapshot(None).len(), 1);
    assert_eq!(broker.store.list_agent_task(&broker.session.id)?.len(), 2);
    Ok(())
}

fn delegating_root_fixture() -> (
    Arc<AtomicU64>,
    Arc<crate::provider::test_support::EventFixtureProvider>,
) {
    let descriptor = crate::provider::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        label: "Normalized mock".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    let turn = Arc::new(AtomicU64::new(0));
    let provider = crate::provider::test_support::EventFixtureProvider::new(descriptor.clone(), {
        let turn = turn.clone();
        move |request, sink, start, _cancelled| {
            let turn = turn.clone();

            async move {
                start.observed(0).await?;

                let ordinal = turn.fetch_add(1, Ordering::AcqRel);
                let text = crate::provider::test_support::input_text(&request.input);
                if ordinal == 0 {
                    let result = crate::provider::test_support::call_tool(
                        &request,
                        "agent_spawn",
                        json!({"profile":"worker","text":"CHILD_RESULT"}),
                    )
                    .await?;
                    assert!(result.to_string().contains("admitted"));
                } else {
                    assert!(ordinal == 1, "parent continuation duplicated");
                    assert!(
                        text.contains("CHILD_RESULT")
                            && text.contains("<agent_message type=\"final_answer\" "),
                        "parent continuation omitted child result: {text}"
                    );
                }
                let scope = request.scope.clone();
                let address = crate::provider::TurnAddress {
                    thread_id: (scope.clone()).owner().thread_id(),
                    turn_id: (scope.clone()).turn_id().unwrap(),
                    scope: scope.clone(),
                };

                let response = if ordinal == 0 {
                    "Waiting for child"
                } else {
                    "SYNTHESIZED_RESULT"
                };
                for event in completed_message(
                    &address,
                    "root-response",
                    crate::provider::TestMessageContent::Response,
                    response,
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }
                let native_outcome = forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                };
                let native_completed_at_ms = 2;

                Ok(forge_provider_api::TurnResult::new(
                    native_outcome,
                    native_completed_at_ms,
                    None,
                    request.input_coverage(),
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        }
    });
    let provider = provider.with_session_identity(|_| async {
        Ok(Some(
            "parent-history"
                .to_owned()
                .try_into()
                .expect("fixture ID is valid"),
        ))
    });
    (turn, provider)
}

#[tokio::test]
async fn model_child_completes_through_the_active_root_lane_and_continues_the_same_exchange()
-> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let (turn, provider) = delegating_root_fixture();
    broker.provider = workflow_fixture_bridge(&broker, provider);
    broker.agent_coordinator.set_enabled(true);
    broker
        .run_interaction(
            "Root request".into(),
            PromptMode::Chat,
            Some(ExchangeAdmission::chat("Root request".into())),
        )
        .await?;
    assert_eq!(turn.load(Ordering::Acquire), 2);
    let exchange = broker.store.list_exchange(&broker.session.id)?;
    assert_eq!(exchange.len(), 1);
    assert_eq!(exchange[0].state(), ExchangeState::Complete);
    assert!(
        exchange[0]
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .any(|message| message.text().contains("SYNTHESIZED_RESULT"))
    );
    let task = broker.store.list_agent_task(&broker.session.id)?;
    assert_eq!(task.len(), 1);
    assert!(task[0].parent_reported);
    assert_eq!(task[0].parent_exchange_id, exchange[0].id);
    Ok(())
}

#[tokio::test]
async fn yolo_toggles_sandbox_in_direct_and_admitted_transitions_codex() -> Result<()> {
    assert_yolo_transitions("codex").await
}

#[tokio::test]
async fn yolo_toggles_sandbox_in_direct_and_admitted_transitions_copilot() -> Result<()> {
    assert_yolo_transitions("copilot").await
}

#[tokio::test]
async fn yolo_toggles_sandbox_in_direct_and_admitted_transitions_claude() -> Result<()> {
    assert_yolo_transitions("claude").await
}

#[tokio::test]
async fn yolo_toggles_sandbox_in_direct_and_admitted_transitions_antigravity() -> Result<()> {
    assert_yolo_transitions("antigravity").await
}

#[tokio::test]
async fn yolo_toggles_sandbox_in_direct_and_admitted_transitions_mock() -> Result<()> {
    assert_yolo_transitions("mock").await
}

async fn assert_yolo_transitions(provider: &str) -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let registration =
        forge_providers::registry::resolve(&forge_providers::registry::select(provider)?)?;
    let sandbox_supported = registration.capability.supports_sandbox();
    let request = serde_json::from_value(json!({
        "data_root": data.path(), "workspace": repository.path(), "client_id": "yolo-fixture",
        "provider": {"kind": registration.id, "command": registration.command},
        "model": "mock-model", "effort": "low",
    }))?;
    let mut broker = HarnessBroker::initialize_with_clock(request, Box::new(FixedClock(100)))?;
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        crate::provider::ProviderDescriptor {
            kind: registration.id,
            label: registration.label.into(),
            capability: registration.capability,
        },
        |_, _, _, _| async { panic!("permission configuration started a turn") },
    );
    broker.set_provider_for_test(crate::provider::test_support::host_fixture_provider(
        data.path(),
        broker.permission_coordinator(),
        broker.trace.clone(),
        fixture,
    ));
    for admitted in [false, true] {
        broker
            .configure_session(json!({"access":crate::session::AccessPolicy {
            sandbox: sandbox_supported, ..Default::default()
        }, "approval_mode":"ask"}))
            .await?;
        for (sandbox, approval) in [
            (false, "allow"),
            (sandbox_supported, "ask"),
            (false, "allow"),
        ] {
            let mut action = json!({"change":{"kind":"enable_yolo"}});
            if admitted {
                action["permission_selection"] = json!({
                    "sandbox":sandbox,"read_access":"full","write_access":"full","approval_mode":approval
                });
            }
            let captured = broker.prepare_permission_configuration(&action)?;
            broker.commit_permission_configuration(captured)?;
            let stored = broker
                .store
                .load_session(&broker.session.id)?
                .context("missing Yolo session")?;
            assert_eq!(stored.access.sandbox, sandbox);
            assert_eq!(stored.access.abbreviation(), "rxwx");
            assert_eq!(stored.approval_mode.label().to_lowercase(), approval);
            assert!(stored.active_task.is_none());
        }
    }
    Ok(())
}

#[tokio::test]
async fn access_configuration_is_atomic_persistent_and_independent_of_approvals() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let writable = tempfile::tempdir().unwrap();
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let policy = crate::session::AccessPolicy {
        sandbox: false,
        writable_directory: vec![writable.path().to_string_lossy().into_owned()],
        ..Default::default()
    };
    broker
        .configure_session(json!({"access":policy}))
        .await
        .unwrap();
    let stored = broker
        .store
        .load_session(&broker.session.id)
        .unwrap()
        .unwrap();
    assert!(!stored.access.sandbox);
    assert_eq!(stored.access.writable_directory.len(), 1);
    assert_eq!(stored.approval_mode, ApprovalMode::Ask);
    let preference = broker
        .store
        .load_preference(&stored.workspace, &stored.provider)
        .unwrap()
        .unwrap();
    assert_eq!(preference.access, stored.access);
    broker
        .configure_session(json!({"approval_mode":"allow"}))
        .await
        .unwrap();
    assert_eq!(broker.session.access, stored.access);
    assert!(
        broker
            .configure_session(json!({"approval_mode":"allow","effort":""}))
            .await
            .is_err()
    );
    assert_eq!(broker.session.approval_mode, ApprovalMode::Allow);
    assert!(broker.configure_session(json!({"access":{"sandbox":true,"write_access":"workspace","writable_directory":["relative"],"isolation_mode":"elevated"}})).await.is_err());
    assert_eq!(broker.session.access, stored.access);
}

fn workflow_fixture_bridge(
    broker: &HarnessBroker,
    native: std::sync::Arc<crate::provider::test_support::EventFixtureProvider>,
) -> Arc<Provider> {
    Arc::new(Provider::new(
        native.registration(),
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        broker.data_root.clone(),
    ))
}

pub(super) fn completed_interaction(
    id: &str,
    session_id: &str,
    node_list: Vec<ExchangeNode>,
) -> Exchange {
    let mut exchange = Exchange {
        opening_access_label: None,
        approval_mode: None,
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_owner: None,
        output_store: None,
        archived_output: Default::default(),
        input_message_id: None,
        provider_retry: None,
        agent_id: HarnessSession::primary_agent_id(session_id),
        id: id.into(),
        session_id: session_id.into(),
        ordinal: 1,
        prompt: "test interaction".into(),
        opening: crate::exchange::ExchangeOpening::user_text("test interaction".into()),

        phase: crate::exchange::ExchangePhase::fixture(ExchangeState::Complete, Some(2), None),
        checkpoint_before: None,
        checkpoint_after: None,
        attributed_diff_text: None,
        checkpoint_diff_text: None,
        attributed_matches_checkpoint: false,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        tool_timeout: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: None,
        turn: Vec::new(),
        turn_by_invocation: Default::default(),
        created_at_ms: 1,
        entry: Default::default(),
        tool_counter: Default::default(),
        content_index: Default::default(),
        node_list: node_list.into(),
        metrics: crate::exchange::ExchangeMetrics::default(),
        comment: Vec::new(),
        checklist: None,
        closed_input_consumption: Vec::new(),
        follow_up_anchors: Default::default(),

        question: crate::exchange::ExchangeQuestion::None,
        clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 1 },
    };
    exchange.index_content();
    exchange
}

fn saturating_provider(
    broker: &HarnessBroker,
    completed: bool,
    wait_for_capacity: bool,
    cancelled: Arc<AtomicBool>,
    // When set, each delta is one Markdown paragraph and the provider sends the next only after
    // the reader signals that it has seen the previous one, as a model streams to an editor.
    paragraph_pace: Option<Arc<Notify>>,
) -> Arc<Provider> {
    let descriptor = forge_provider_api::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id().expect("fixture identity is available"),
        label: "Event delivery fixture".into(),
        capability: Default::default(),
    };
    let cleanup_cancelled = cancelled.clone();
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        move |request, sink, start, mut cancellation| {
            let cancelled = cancelled.clone();
            let paragraph_pace = paragraph_pace.clone();
            async move {
                let native_outcome = forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                };
                let native_completed_at_ms = 0;
                start.observed(0).await?;

                let turn = crate::provider::TurnAddress {
                    thread_id: (request.scope.clone()).owner().thread_id(),
                    turn_id: (request.scope.clone()).turn_id().unwrap(),
                    scope: request.scope.clone(),
                };

                let address = (
                    turn.clone(),
                    forge_provider_api::ItemId::new(format!(
                        "{}:saturated-message",
                        turn.turn_id.as_str()
                    ))
                    .unwrap(),
                );
                let mut text = String::new();
                // A waiting burst proves bounded delivery drains. The non-waiting variant
                // sends one event and then injects the overflow a full outbound queue
                // reports, instead of filling that queue by volume.
                let event_count = match (&paragraph_pace, wait_for_capacity) {
                    (Some(_), _) => 12,
                    (None, true) => 384,
                    (None, false) => 1,
                };
                for sequence in 0..event_count {
                    let delta = match &paragraph_pace {
                        Some(_) => format!("paragraph {sequence}\n\n"),
                        None => sequence.to_string(),
                    };
                    text.push_str(&delta);
                    let update = if sequence == 0 {
                        forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::AgentMessage(
                                forge_provider_api::AgentMessageStart {
                                    // A provider that streams prose before it knows whether
                                    // a tool call follows leaves the message unclassified.
                                    classification: if paragraph_pace.is_some() {
                                        forge_provider_api::MessageClassification::Unclassified
                                    } else {
                                        forge_provider_api::MessageClassification::Known(
                                            forge_provider_api::AgentMessageRole::Response,
                                        )
                                    },
                                    text: delta.into(),
                                },
                            ),
                        )
                    } else {
                        forge_provider_api::ItemEvent::Message {
                            event: forge_provider_api::MessageItemEvent::Delta(delta),
                        }
                    };
                    let event = ProviderEvent::Item {
                        thread_id: turn.thread_id.clone(),
                        turn_id: turn.turn_id.clone(),
                        item_id: address.1.clone(),
                        event: update,
                    };
                    if wait_for_capacity {
                        sink.send_wait(crate::provider::test_support::activity(event)?)
                            .await?;
                        if let Some(pace) = &paragraph_pace {
                            pace.notified().await;
                        }
                    } else {
                        sink.send(crate::provider::test_support::activity(event)?)?;
                    }
                }
                if !wait_for_capacity {
                    // The sink retains the overflow as its terminal failure while the
                    // native turn keeps running, so the host must cancel or collect it.
                    sink.fail(crate::provider::events::EventDeliveryError::Observation(
                        forge_provider_api::lifecycle::ObservationFailure::Overflow,
                    ));
                }
                if wait_for_capacity {
                    sink.send_wait(crate::provider::test_support::activity(
                        ProviderEvent::Item {
                            thread_id: (address.clone()).0.thread_id.clone(),
                            turn_id: (address.clone()).0.turn_id.clone(),
                            item_id: (address.clone()).1.clone(),
                            event: forge_provider_api::ItemEvent::Completed(
                                forge_provider_api::ItemCompletion::AgentMessage(
                                    forge_provider_api::MessageCompletion {
                                        text: text.into(),
                                        outcome: forge_provider_api::MessageOutcome::Completed,
                                    },
                                ),
                            ),
                        },
                    )?)
                    .await?;
                }
                if completed {
                    return Ok::<_, forge_provider_api::ProviderError>(
                        forge_provider_api::TurnResult::new(
                            native_outcome,
                            native_completed_at_ms,
                            None,
                            request.input_coverage(),
                            Vec::new(),
                            None,
                        )
                        .expect("fixture coverage is valid"),
                    );
                }
                if cancellation.changed().await.is_ok() {
                    cancelled.store(true, Ordering::Release);
                }
                Ok(forge_provider_api::TurnResult::new(
                    native_outcome,
                    native_completed_at_ms,
                    None,
                    request.input_coverage(),
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        },
    )
    .with_cleanup_request(move |_binding| {
        let cancelled = cleanup_cancelled.clone();
        async move {
            cancelled.store(true, Ordering::Release);
            Ok(())
        }
    });
    workflow_fixture_bridge(broker, native)
}
#[tokio::test]
async fn event_saturation_cancels_pending_and_completed_provider_turns() {
    for completed in [false, true] {
        let repository = repository();
        let data = tempfile::tempdir().unwrap();
        let mut broker = HarnessBroker::initialize_with_clock(
            InitializeRequest {
                background: None,
                provider_launch_by_provider: Default::default(),
                config_dir: None,
                data_root: data.path().to_string_lossy().into_owned(),
                permission_file: None,
                workspace: repository.path().to_string_lossy().into_owned(),
                client_id: "saturation-test".into(),
                provider: ProviderLaunch {
                    kind: forge_providers::registry::nonselectable_id()
                        .expect("registry supplies a nonselectable fixture identity"),
                    command: vec!["mock".into()],
                },
                model: "mock-model".into(),
                effort: "low".into(),
                session_id: None,
                new_session_name: None,
                goal_max_turns: 20,
                lease_conflict_action: None,
            },
            Box::new(FixedClock(200)),
        )
        .unwrap();
        let cancelled = Arc::new(AtomicBool::new(false));
        let fixture_provider =
            saturating_provider(&broker, completed, false, cancelled.clone(), None);
        broker.provider = fixture_provider;
        let admitted = broker
            .dispatch(Request {
                id: 1,
                method: "session.goal.set".into(),
                params: json!({ "objective": "test bounded provider delivery" }),
            })
            .await;
        assert!(admitted.response.error().is_none());
        let error = dispatch_pending_task_input(&mut broker)
            .await
            .expect_err("saturation must not report success");
        // Dispatch reports the failure as a response, so only its rendered
        // classification crosses the boundary.
        let overflow = forge_provider_api::lifecycle::ObservationFailure::Overflow.to_string();
        assert!(format!("{error:#}").contains(&overflow), "{error:?}");
        // Only a still-running native turn needs interruption; a completed turn has
        // nothing left to cancel, yet its exchange still fails with the lost events.
        if !completed {
            assert!(cancelled.load(Ordering::Acquire));
        }
        assert_eq!(broker.active_goal().unwrap().state, GoalState::Paused);
        let interaction = broker.store.list_exchange(&broker.session.id).unwrap();
        assert_eq!(interaction.len(), 1);
        assert_eq!(interaction[0].state(), ExchangeState::Failed);
    }
}

/// Create a broker whose fixture provider streams a burst of 384 text deltas per prompt.
fn burst_broker(
    repository: &tempfile::TempDir,
    data: &tempfile::TempDir,
    cancelled: Arc<AtomicBool>,
) -> HarnessBroker {
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "burst-test".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(200)),
    )
    .unwrap();
    broker.provider = saturating_provider(&broker, true, true, cancelled, None);
    broker
}

/// A streamed save that fails after its text was shown fences the session at the next save.
#[tokio::test]
async fn failed_write_behind_save_fails_the_turn_instead_of_healing() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = burst_broker(&repository, &data, Arc::new(AtomicBool::new(false)));
    // Refuse a streamed append while leaving the message's initial record valid.
    let trigger = if broker.store.uses_event_history() {
        "CREATE TEMP TRIGGER refuse_streamed_text BEFORE INSERT ON main.content_chunk
         WHEN NEW.byte_offset > 0
         BEGIN SELECT RAISE(ABORT,'streamed text refused'); END;"
    } else {
        "CREATE TEMP TRIGGER refuse_streamed_text BEFORE INSERT ON main.exchange_message_chunk
         WHEN NEW.sequence > 0
         BEGIN SELECT RAISE(ABORT,'streamed text refused'); END;"
    };
    let writer = crate::storage::writer::HistoryWriter::for_root(data.path()).unwrap();
    writer
        .exclusive(|store| crate::storage::test::execute_fixture_sql(store, trigger))
        .unwrap()
        .unwrap();
    let (sink, mut stream) = publication::channel();
    let dispatch = broker.dispatch_stream(
        Request {
            id: 1,
            method: "session.prompt.submit".into(),
            params: json!({ "text": "burst then final answer" }),
        },
        sink,
    );
    let consume = async move { while stream.recv().await.unwrap().is_some() {} };
    let (result, ()) = tokio::join!(dispatch, consume);
    assert!(
        result.response.error().is_some(),
        "the turn completed although its shown text was never saved"
    );
    let failure = broker
        .store
        .write_behind_failure(&broker.session.id)
        .expect("the failed save fences the session");
    assert!(failure.to_string().contains("streamed text refused"));
}

/// Each streamed paragraph of a response reaches the open transcript while the turn is still
/// running. A transcript that shows the first delta and then nothing until completion fails.
#[tokio::test]
async fn streamed_response_paragraphs_reach_the_open_transcript_while_the_turn_runs() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = burst_broker(&repository, &data, Arc::new(AtomicBool::new(false)));
    let pace = Arc::new(Notify::new());
    broker.provider = saturating_provider(
        &broker,
        true,
        true,
        Arc::new(AtomicBool::new(false)),
        Some(pace.clone()),
    );
    let document = forge_buffer::identity::DocumentId("streaming-transcript".into());
    let presentation = broker.presentation();
    let opened = presentation
        .lock()
        .unwrap()
        .open(
            document.clone(),
            forge_buffer::identity::ViewId("streaming-view".into()),
            forge_buffer::width::WidthProfile::default(),
        )
        .unwrap();
    let (sink, mut stream) = publication::channel();
    let dispatch = broker.dispatch_stream(
        Request {
            id: 1,
            method: "session.prompt.submit".into(),
            params: json!({ "text": "stream twelve paragraphs" }),
        },
        sink,
    );
    let consume = async move {
        let mut revision = opened.transcript.revision;
        // The newest paragraph the transcript had shown at each synchronization.
        let mut newest_shown = std::collections::BTreeSet::new();
        let mut newest = None;
        while let Some(event) = stream.recv().await.unwrap() {
            if !matches!(event, SessionUpdate::DocumentChanged { .. }) {
                continue;
            }
            let mut owner = presentation.lock().unwrap();
            let sync = owner.sync(&document, revision).unwrap();
            let mut rows = Vec::new();
            if let Some(snapshot) = &sync.snapshot {
                revision = snapshot.revision;
                for block in &snapshot.block {
                    rows.extend(block.text.wire_rows().into_iter().map(str::to_owned));
                }
            }
            for patch in &sync.patch {
                revision = patch.next;
                for edit in &patch.text_edit {
                    rows.extend(edit.text.wire_rows().into_iter().map(str::to_owned));
                }
            }
            drop(owner);
            newest = rows
                .iter()
                .filter_map(|row| row.trim().strip_prefix("paragraph ")?.parse::<usize>().ok())
                .max()
                .max(newest);
            newest_shown.extend(newest);
            pace.notify_one();
        }
        newest_shown
    };
    let (result, newest_shown) = tokio::join!(dispatch, consume);
    assert!(
        result.response.error().is_none(),
        "{:?}",
        result.response.error()
    );
    assert!(
        newest_shown.len() >= 6,
        "the transcript advanced only at these paragraphs of 12: {newest_shown:?}"
    );
}

#[tokio::test]
async fn burst_delivery_drains_both_queues_and_keeps_the_next_prompt_usable() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let cancelled = Arc::new(AtomicBool::new(false));
    let mut broker = burst_broker(&repository, &data, cancelled.clone());
    for request_id in 1..=2 {
        let session_id = broker.session.id.clone();
        let (sink, mut stream) = publication::channel();
        let dispatch = broker.dispatch_stream(
            Request {
                id: request_id,
                method: "session.prompt.submit".into(),
                params: json!({ "text": "burst then final answer" }),
            },
            sink,
        );
        tokio::pin!(dispatch);
        // Hold the consumer until the producer reaches bounded backpressure.
        assert!(
            std::future::poll_fn(|context| {
                std::task::Poll::Ready(std::future::Future::poll(dispatch.as_mut(), context))
            })
            .await
            .is_pending()
        );
        let consume = async move {
            let mut notifications = 0;
            while let Some(event) = stream.recv().await.unwrap() {
                if matches!(event, SessionUpdate::DocumentChanged { .. }) {
                    notifications += 1;
                }
                let wire = forge_protocol::message::Message::Event(
                    publication::encode_session_event(&session_id, &event).unwrap(),
                );
                serde_json::to_value(wire)
                    .expect("broker notifications must satisfy the editor wire contract");
            }
            assert!(notifications > 0);
            // The consumer was held while the burst queued, so adjacent deltas merged.
            assert!(
                notifications < 384,
                "{notifications} publications for 384 deltas"
            );
        };
        let (result, ()) = async { tokio::join!(dispatch, consume) }.await;
        assert!(
            result.response.error().is_none(),
            "{:?}",
            result.response.error()
        );
    }
    assert!(!cancelled.load(Ordering::Acquire));
    let exchange = broker.store.list_exchange(&broker.session.id).unwrap();
    assert_eq!(exchange.len(), 2);
    assert!(
        exchange
            .iter()
            .all(|exchange| exchange.state() == ExchangeState::Complete)
    );
    assert!(exchange.iter().all(|exchange| {
        exchange
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .any(|message| {
                message.text == (0..384).map(|delta| delta.to_string()).collect::<String>()
            })
    }));
}

/// Coordinate the fixture's native completion and retryable cleanup barriers.
struct CleanupSignals {
    scope: std::sync::Mutex<Option<crate::provider::InvocationScope>>,
    started: Notify,
    complete: Notify,
    settled: Notify,
    native_settled: AtomicBool,
    attempt: std::sync::atomic::AtomicUsize,
}

fn cleanup_retry_provider(
    broker: &HarnessBroker,
    visible_output: bool,
    fail_first_cleanup: bool,
) -> (Arc<Provider>, Arc<CleanupSignals>) {
    let descriptor = forge_provider_api::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id().expect("fixture identity is available"),
        label: "Cleanup lifecycle fixture".into(),
        capability: crate::provider::ProviderCapability {
            native_turn_rollback: true,
            ..Default::default()
        },
    };
    let signals = Arc::new(CleanupSignals {
        scope: std::sync::Mutex::new(None),
        started: Notify::new(),
        complete: Notify::new(),
        settled: Notify::new(),
        native_settled: AtomicBool::new(false),
        attempt: std::sync::atomic::AtomicUsize::new(usize::from(!fail_first_cleanup)),
    });
    let handler_signals = signals.clone();
    let cleanup_signals = signals.clone();
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        move |request, sink, start, _cancelled| {
            let signals = handler_signals.clone();
            async move {
                // The test cancels the turn, so the native turn ends interrupted at its checkpoint.
                // Native rollback only accepts an interrupted turn.
                let native_outcome = forge_provider_api::turn::TurnOutcome::Interrupted;
                let native_completed_at_ms = 0;
                start.observed(0).await?;

                use forge_provider_api::MessageClassification;

                let address = crate::provider::TurnAddress {
                    thread_id: (request.scope.clone()).owner().thread_id(),
                    turn_id: (request.scope.clone()).turn_id().unwrap(),
                    scope: request.scope.clone(),
                };
                let checkpoint = format!(
                    "cleanup-fixture:{}:{}",
                    request.submission_id.as_str(),
                    request.attempt_id.as_str()
                );

                if visible_output {
                    sink.send_wait(crate::provider::test_support::activity(
                        ProviderEvent::Item {
                            thread_id: (
                                address.clone(),
                                forge_provider_api::ItemId::new("partial-response").unwrap(),
                            )
                                .0
                                .thread_id
                                .clone(),
                            turn_id: (
                                address.clone(),
                                forge_provider_api::ItemId::new("partial-response").unwrap(),
                            )
                                .0
                                .turn_id
                                .clone(),
                            item_id: (
                                address.clone(),
                                forge_provider_api::ItemId::new("partial-response").unwrap(),
                            )
                                .1
                                .clone(),
                            event: forge_provider_api::ItemEvent::Started(
                                forge_provider_api::ItemStart::AgentMessage(
                                    forge_provider_api::AgentMessageStart {
                                        text: "Partial response".to_owned().into(),
                                        classification: MessageClassification::Known(
                                            forge_provider_api::AgentMessageRole::Response,
                                        ),
                                    },
                                ),
                            ),
                        },
                    )?)
                    .await?;
                }
                *signals.scope.lock().unwrap() = Some(request.scope.clone());
                signals.started.notify_one();
                signals.complete.notified().await;

                signals.native_settled.store(true, Ordering::Release);
                signals.settled.notify_waiters();
                Ok::<_, forge_provider_api::ProviderError>(
                    forge_provider_api::TurnResult::new(
                        native_outcome,
                        native_completed_at_ms,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        Some(forge_provider_api::CheckpointId::new(checkpoint).unwrap()),
                    )
                    .expect("fixture coverage is valid"),
                )
            }
        },
    )
    .with_cleanup_request(move |_binding| {
        let signals = cleanup_signals.clone();
        async move {
            if signals.attempt.fetch_add(1, Ordering::SeqCst) == 0 {
                return Err(forge_provider_api::ProviderError::Failure(
                    forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderFailureKind::Timeout,
                    ),
                ));
            }
            signals.complete.notify_one();
            loop {
                let settled = signals.settled.notified();
                tokio::pin!(settled);
                settled.as_mut().enable();
                if signals.native_settled.load(Ordering::Acquire) {
                    break;
                }
                settled.await;
            }
            Ok(())
        }
    });
    (workflow_fixture_bridge(broker, native), signals)
}

/// Without native rewind, conversation rollback reports unsupported and changes nothing.
#[tokio::test]
async fn conversation_rollback_is_unsupported_without_native_rewind() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.capability.native_conversation_rewind = false;
    let mut first = completed_interaction("retained", &broker.session.id, Vec::new());
    let mut second = completed_interaction("removed", &broker.session.id, Vec::new());
    second.ordinal = 2;
    if broker.store.uses_event_history() {
        for exchange in [&mut first, &mut second] {
            open_indexed_historical_fixture(&mut broker.store, exchange, None)?;
            close_indexed_historical_fixture(&mut broker.store, exchange, None)?;
        }
    } else {
        broker.store.save_exchange(&first)?;
        broker.store.save_exchange(&second)?;
    }
    broker.session.provider_session_id = Some("retained-provider-history".into());
    broker.save_session()?;
    std::fs::write(
        repository.path().join("seed.txt"),
        "Keep these file changes\n",
    )?;
    let params =
        json!({"scope":"conversation","exchange_id":"removed","latest_exchange_id":"removed"});
    let error = broker
        .apply_rollback(params)
        .await
        .expect_err("rollback without native rewind must be rejected");
    assert!(format!("{error:#}").contains("unsupported"), "{error:#}");
    assert_eq!(
        broker.store.list_exchange(&broker.session.id)?[1].disposition(),
        crate::exchange::HistoryDisposition::Current
    );
    let session = broker.store.load_session(&broker.session.id)?.unwrap();
    assert_eq!(
        session.provider_session_id,
        Some("retained-provider-history".into())
    );
    assert_eq!(
        std::fs::read_to_string(repository.path().join("seed.txt"))?,
        "Keep these file changes\n"
    );
    Ok(())
}

fn failing_provider_fixture(broker: &HarnessBroker, workspace: PathBuf) -> Arc<Provider> {
    let descriptor = crate::provider::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        label: "Normalized failure fixture".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        descriptor.clone(),
        move |request, _sink, start, _cancelled| {
            let workspace = workspace.clone();

            async move {
                start.observed(0).await?;

                let nested = workspace.join("failed/deep/write.txt");
                std::fs::create_dir_all(nested.parent().expect("nested path has parent")).map_err(
                    |_| {
                        crate::provider::ProviderError::Failure(
                            forge_provider_api::ProviderFailure::new(
                                forge_provider_api::ProviderOperation::TurnStart,
                                forge_provider_api::ProviderFailureKind::Unknown,
                            ),
                        )
                    },
                )?;
                std::fs::write(&nested, "written before provider failure\n").map_err(|_| {
                    crate::provider::ProviderError::Failure(
                        forge_provider_api::ProviderFailure::new(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::Unknown,
                        ),
                    )
                })?;
                let native_outcome = forge_provider_api::turn::TurnOutcome::Failed {
                    error: forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::Unknown,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                    retry: forge_provider_api::turn::RetryDecision::NotAllowed,
                };
                let native_completed_at_ms = 2;

                Ok(forge_provider_api::TurnResult::new(
                    native_outcome,
                    native_completed_at_ms,
                    None,
                    request.input_coverage(),
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        },
    );
    workflow_fixture_bridge(broker, fixture)
}

#[derive(Clone, Copy)]
enum PlanFixtureBehavior {
    Questions { structured: bool },
}

/// Read the active plan's ID and version from the identity line Harness prepends to planning
/// prompts.
fn plan_document_in_request(request: &forge_provider_api::PromptRequest) -> Option<Value> {
    let mut text = request.user_message_block();
    if let Some(forge_provider_api::input::PromptInput::Text(input)) = request.input.user_input() {
        text.push('\n');
        text.push_str(input);
    }
    for recovered in &request.recovered_inputs {
        if let Some(forge_provider_api::input::PromptInput::Text(input)) =
            recovered.input.user_input()
        {
            text.push('\n');
            text.push_str(input);
        }
    }
    let marker = "Active plan `";
    let start = text.find(marker)? + marker.len();
    let (plan_id, rest) = text[start..].split_once("` is at version ")?;
    let version = rest
        .split(|character: char| !character.is_ascii_digit())
        .next()?
        .parse::<u64>()
        .ok()?;
    Some(json!({"plan_id": plan_id, "version": version}))
}

async fn plan_fixture_tool(
    request: &forge_provider_api::PromptRequest,
    submit: bool,
) -> Result<(), forge_provider_api::ProviderError> {
    let Some(document) = plan_document_in_request(request) else {
        return Ok(());
    };
    let Some(plan_id) = document.get("plan_id").and_then(Value::as_str) else {
        return Ok(());
    };
    let read = crate::provider::test_support::call_tool(
        request,
        "plan_read",
        json!({"plan_id":plan_id,"path":"plan:overview.md"}),
    )
    .await?;
    let read = read.as_str().unwrap_or_default();
    let version = shared_version(read)
        .or_else(|| document.get("version").and_then(Value::as_u64))
        .unwrap_or(1);
    // Fill only the sections submission requires, so overview text a revision already reviewed
    // keeps its exact content.
    let current = read
        .lines()
        .skip(2)
        .map(|line| line.split_once(": ").map_or("", |(_, text)| text))
        .collect::<Vec<_>>();
    let mut filled = Vec::new();
    for (index, line) in current.iter().enumerate() {
        filled.push((*line).to_owned());
        let fallback = match *line {
            "## Objective" => "Implement the requested migration.",
            "## Background" => "Preserve the existing caller contract.",
            "## Design" => "Keep ownership explicit and preserve compatibility.",
            _ => continue,
        };
        if current
            .get(index + 1)
            .is_none_or(|next| next.trim().is_empty() || next.starts_with("## "))
        {
            filled.push(fallback.to_owned());
        }
    }
    if !request.tools.iter().any(|tool| tool.name == "plan_edit") {
        return Err(forge_provider_api::ProviderError::Failure(
            forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Authorization,
            ),
        ));
    }
    let patch = format!(
        "*** Begin Patch\n*** Add File: plan:overview.md\n{}\n*** End Patch",
        filled
            .iter()
            .map(|line| format!("+{line}"))
            .collect::<Vec<_>>()
            .join("\n")
    );
    let edited = request
        .provider_tools
        .call(
            &request.scope,
            forge_provider_api::control::ToolCall {
                item_id: None,
                id: forge_provider_api::control::ToolCallId::new("fixture-call-1")
                    .expect("fixture call identity is nonempty"),
                name: "plan_edit".into(),
                arguments: json!({
                    "plan_id":plan_id,
                    "expected_version":version,
                    "patch":patch
                })
                .into(),
            },
        )
        .await?;
    if submit {
        let version = shared_version(&edited).unwrap_or(version);
        if !request.tools.iter().any(|tool| tool.name == "plan_submit") {
            return Err(forge_provider_api::ProviderError::Failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Authorization,
                ),
            ));
        }
        request
            .provider_tools
            .call(
                &request.scope,
                forge_provider_api::control::ToolCall {
                    item_id: None,
                    id: forge_provider_api::control::ToolCallId::new("fixture-call-2")
                        .expect("fixture call identity is nonempty"),
                    name: "plan_submit".into(),
                    arguments: json!({"plan_id":plan_id,"expected_version":version}).into(),
                },
            )
            .await?;
    }
    Ok(())
}

/// Read the shared plan version from a plan_read header or a plan_edit confirmation.
fn shared_version(text: &str) -> Option<u64> {
    let (_, rest) = text
        .split_once("· version ")
        .or_else(|| text.split_once("version is "))?;
    rest.chars()
        .take_while(char::is_ascii_digit)
        .collect::<String>()
        .parse()
        .ok()
}

fn plan_fixture_provider(broker: &HarnessBroker, behavior: PlanFixtureBehavior) -> Arc<Provider> {
    let descriptor = forge_provider_api::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id().expect("fixture identity is available"),
        label: "Plan workflow fixture".into(),
        capability: Default::default(),
    };
    let turn = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        descriptor.clone(),
        move |request, sink, start, _cancelled| {
            let turn = turn.clone();
            async move {
                start.observed(0).await?;

                let index = turn.fetch_add(1, Ordering::SeqCst);
                match behavior {
                    PlanFixtureBehavior::Questions { structured: true } if index == 0 => {
                        let _question = crate::provider::test_support::call_tool(&request, "question_ask", json!({
                            "questions":[{"header":"Migration","question":"Which migration strategy should the plan use?","options":[
                                {"label":"Staged","description":"Support both formats temporarily.","recommended":false},
                                {"label":"Immediate","description":"Remove the old format now.","recommended":false}
                            ],"allow_freeform":true}]
                        })).await?;
                    }
                    PlanFixtureBehavior::Questions { .. }
                        if index > 0
                            && request.execution == forge_provider_api::ExecutionMode::Planning =>
                    {
                        plan_fixture_tool(&request, true).await?;
                    }
                    _ => {}
                }
                let scope = request.scope.clone();
                let address = crate::provider::TurnAddress {
                    thread_id: (scope.clone()).owner().thread_id(),
                    turn_id: (scope.clone()).turn_id().unwrap(),
                    scope: scope.clone(),
                };

                for event in completed_message(
                    &address,
                    format!("plan-response-{index}"),
                    crate::provider::TestMessageContent::Response,
                    if index == 0 {
                        "Which migration strategy should the plan use?"
                    } else {
                        "The plan is ready for review."
                    },
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }
                let native_outcome = forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                };
                let native_completed_at_ms = index as i64 + 1;

                Ok::<_, forge_provider_api::ProviderError>(
                    forge_provider_api::TurnResult::new(
                        native_outcome,
                        native_completed_at_ms,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture coverage is valid"),
                )
            }
        },
    );
    workflow_fixture_bridge(broker, fixture)
}
fn nested_write_provider(broker: &HarnessBroker, workspace: &Path) -> Arc<Provider> {
    let workspace = workspace.to_owned();
    let descriptor = forge_provider_api::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id().expect("fixture identity is available"),
        label: "Nested write fixture".into(),
        capability: Default::default(),
    };
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        descriptor.clone(),
        move |request, sink, start, _cancelled| {
            let workspace = workspace.clone();
            async move {
                start.observed(0).await?;

                use forge_provider_api::ProviderEvent;
                use forge_provider_api::tool::ToolOutcome;

                let scope = request.scope.clone();
                let turn = crate::provider::TurnAddress {
                    thread_id: (scope.clone()).owner().thread_id(),
                    turn_id: (scope.clone()).turn_id().unwrap(),
                    scope: scope.clone(),
                };

                for event in completed_message(
                    &turn,
                    "nested-commentary",
                    crate::provider::TestMessageContent::Commentary,
                    "Creating the nested module.",
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }

                let file_changes = forge_provider_api::ProviderChangeSet::from(vec![
                    forge_provider_api::ProviderFileChange {
                        path: "seed.txt".into(),
                        move_path: None,
                        kind: forge_provider_api::ProviderChangeKind::Update,
                        diff: "@@ -1 +1 @@\n-seed\n+provider edit".into(),
                    },
                ]);
                let file_call = (
                    turn.clone(),
                    forge_provider_api::ItemId::new("provider-file-change").unwrap(),
                );
                let file_invocation = forge_provider_api::ToolDescriptor {
                    semantics: Default::default(),
                    name: "fixture".into(),
                    title: "file changes".into(),
                    arguments: forge_provider_api::InspectableArguments::new(Value::Null),
                };
                sink.send_wait(crate::provider::test_support::activity({
                    let invocation = file_invocation;
                    let descriptor = invocation;
                    ProviderEvent::Item {
                        thread_id: (file_call.clone()).0.thread_id.clone(),
                        turn_id: (file_call.clone()).0.turn_id.clone(),
                        item_id: (file_call.clone()).1.clone(),
                        event: forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::FileChange(descriptor),
                        ),
                    }
                })?)
                .await?;
                sink.send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: (file_call.clone()).0.thread_id.clone(),
                        turn_id: (file_call.clone()).0.turn_id.clone(),
                        item_id: (file_call.clone()).1.clone(),
                        event: forge_provider_api::ItemEvent::Tool {
                            event: forge_provider_api::ToolItemEvent::ExecutionStarted,
                        },
                    },
                )?)
                .await?;
                sink.send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: (file_call.clone()).0.thread_id.clone(),
                        turn_id: (file_call.clone()).0.turn_id.clone(),
                        item_id: (file_call.clone()).1.clone(),
                        event: forge_provider_api::ItemEvent::Tool {
                            event: forge_provider_api::ToolItemEvent::Changes(file_changes.clone()),
                        },
                    },
                )?)
                .await?;
                // Native edits wait on the host barrier, which opens once the baseline
                // checkpoint is durable, as a provider's pre-tool hook does.
                request.permissions.before_tool(&request.scope).await?;
                std::fs::write(workspace.join("seed.txt"), "provider edit\n")
                    .map_err(crate::provider::test_support::io_failure)?;
                sink.send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: (file_call).0.thread_id.clone(),
                        turn_id: (file_call).0.turn_id.clone(),
                        item_id: (file_call).1.clone(),
                        event: {
                            let completion = forge_provider_api::ToolCompletion {
                                outcome: ToolOutcome::Succeeded,
                                descriptor: None,
                                output: None,
                                changes: Default::default(),
                            };
                            forge_provider_api::ItemEvent::Completed(
                                forge_provider_api::ItemCompletion::FileChange(completion),
                            )
                        },
                    },
                )?)
                .await?;

                let command_call = (
                    turn.clone(),
                    forge_provider_api::ItemId::new("nested-command").unwrap(),
                );
                sink.send_wait(crate::provider::test_support::activity({
                    let invocation = forge_provider_api::ToolDescriptor {
                        semantics: Default::default(),
                        name: "fixture".into(),
                        title: "create nested module".into(),
                        arguments: forge_provider_api::InspectableArguments::new(Value::Null),
                    };
                    let descriptor = invocation;
                    ProviderEvent::Item {
                        thread_id: (command_call.clone()).0.thread_id.clone(),
                        turn_id: (command_call.clone()).0.turn_id.clone(),
                        item_id: (command_call.clone()).1.clone(),
                        event: forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::CommandExecution(descriptor),
                        ),
                    }
                })?)
                .await?;
                sink.send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: (command_call.clone()).0.thread_id.clone(),
                        turn_id: (command_call.clone()).0.turn_id.clone(),
                        item_id: (command_call.clone()).1.clone(),
                        event: forge_provider_api::ItemEvent::Tool {
                            event: forge_provider_api::ToolItemEvent::ExecutionStarted,
                        },
                    },
                )?)
                .await?;
                let nested = workspace.join("apps/new/deep/module");
                std::fs::create_dir_all(&nested)
                    .map_err(crate::provider::test_support::io_failure)?;
                std::fs::write(nested.join("lib.rs"), "pub fn nested() {}\n")
                    .map_err(crate::provider::test_support::io_failure)?;
                let ignored = workspace.join("target/generated/deep");
                std::fs::create_dir_all(&ignored)
                    .map_err(crate::provider::test_support::io_failure)?;
                std::fs::write(ignored.join("artifact.txt"), "ignored\n")
                    .map_err(crate::provider::test_support::io_failure)?;
                sink.send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: (command_call.clone()).0.thread_id.clone(),
                        turn_id: (command_call.clone()).0.turn_id.clone(),
                        item_id: (command_call.clone()).1.clone(),
                        event: forge_provider_api::ItemEvent::Tool {
                            event: forge_provider_api::ToolItemEvent::Output(
                                forge_provider_api::tool::TextUpdate::Append(
                                    "created nested module".into(),
                                ),
                            ),
                        },
                    },
                )?)
                .await?;
                sink.send_wait(crate::provider::test_support::activity(
                    ProviderEvent::Item {
                        thread_id: (command_call).0.thread_id.clone(),
                        turn_id: (command_call).0.turn_id.clone(),
                        item_id: (command_call).1.clone(),
                        event: {
                            let completion = forge_provider_api::ToolCompletion {
                                outcome: ToolOutcome::Succeeded,
                                descriptor: None,
                                output: None,
                                changes: Default::default(),
                            };
                            forge_provider_api::ItemEvent::Completed(
                                forge_provider_api::ItemCompletion::CommandExecution(completion),
                            )
                        },
                    },
                )?)
                .await?;
                for event in completed_message(
                    &turn,
                    "nested-response",
                    crate::provider::TestMessageContent::Response,
                    "The nested module is ready.",
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }
                let native_outcome = forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                };
                let native_completed_at_ms = 1;

                Ok::<_, forge_provider_api::ProviderError>(
                    forge_provider_api::TurnResult::new(
                        native_outcome,
                        native_completed_at_ms,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture coverage is valid"),
                )
            }
        },
    );
    workflow_fixture_bridge(broker, fixture)
}

struct FixedClock(i64);
impl Clock for FixedClock {
    fn now_ms(&self) -> i64 {
        self.0
    }
}

fn git(workspace: &Path, args: &[&str]) {
    let status = std::process::Command::new("git")
        .args(args)
        .current_dir(workspace)
        .status()
        .unwrap();
    assert!(status.success());
}

async fn dispatch_pending_task_input(
    broker: &mut HarnessBroker,
) -> Result<(Value, Vec<SessionEvent>)> {
    let task = broker
        .task_controller
        .current()?
        .context("task is missing")?;
    let (instruction, purpose) = if let Some(entry) = task.entry.as_ref()
        && entry.delivery == crate::task::TaskInputDelivery::Pending
    {
        anyhow::ensure!(
            broker.task_controller.acknowledge_entry(
                &mut broker.store,
                &task.revision,
                &entry.id,
                broker.clock.now_ms()
            )?,
            "task entry was replaced"
        );
        (
            entry.instruction.clone(),
            crate::input::InputPurpose::TaskEntry {
                revision: task.revision.clone(),
                id: entry.id.clone(),
                start: (!entry.resumed).then(|| crate::exchange::TaskStart {
                    kind: task.kind(),
                    title: task.title().to_owned(),
                }),
            },
        )
    } else {
        let turn = task.turn.as_ref().context("task turn is missing")?;
        let continuation = turn
            .continuation
            .as_ref()
            .context("task continuation is missing")?;
        anyhow::ensure!(
            continuation.delivery == crate::task::TaskInputDelivery::Pending,
            "task continuation was already delivered"
        );
        anyhow::ensure!(
            broker.task_controller.acknowledge_continuation(
                &mut broker.store,
                &task.revision,
                &continuation.id,
                broker.clock.now_ms()
            )?,
            "task continuation was replaced"
        );
        (
            continuation.work.instruction().unwrap().clone(),
            crate::input::InputPurpose::TaskContinuation {
                revision: task.revision.clone(),
                id: continuation.id.clone(),
                completed_turn_id: turn.id.clone(),
                reason: continuation.reason.clone(),
            },
        )
    };
    broker.task_controller.admit(task.kind())?;
    broker.input_purpose = purpose;
    // The submitted text is the entry's label; dispatch reads the typed input from the task.
    let result = broker
        .submit_prompt(json!({"text": instruction.label()}))
        .await;
    broker.input_purpose = crate::input::InputPurpose::User;
    result
}

fn mutable_question_fixture() -> Arc<crate::provider::test_support::EventFixtureProvider> {
    let descriptor = crate::provider::ProviderDescriptor {
        kind: forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        label: "Normalized question fixture".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    let turns = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    crate::provider::test_support::EventFixtureProvider::new(
        descriptor.clone(),
        move |request, sink, start, _cancelled| {
            let turns = turns.clone();

            async move {
                start.observed(0).await?;

                let turn = turns.fetch_add(1, Ordering::SeqCst);
                let scope = request.scope.clone();
                if turn == 0 {
                    crate::provider::test_support::call_tool(&request, "question_ask", json!({
                    "questions":[{"header":"Migration","question":"Which migration should the implementation use?","options":[
                        {"label":"Staged","description":"Preserve compatibility temporarily.","recommended":false},
                        {"label":"Immediate","description":"Replace the old format now.","recommended":false}
                    ],"allow_freeform":true}]
                })).await?;
                }
                let address = crate::provider::TurnAddress {
                    thread_id: (scope.clone()).owner().thread_id(),
                    turn_id: (scope.clone()).turn_id().unwrap(),
                    scope: scope.clone(),
                };

                for event in completed_message(
                    &address,
                    "question-response",
                    crate::provider::TestMessageContent::Response,
                    if turn == 0 {
                        "Which migration strategy should the plan use?"
                    } else {
                        "The migration strategy is recorded."
                    },
                ) {
                    sink.send_wait(crate::provider::test_support::activity(event)?)
                        .await?;
                }
                let native_outcome = forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                };
                let native_completed_at_ms = turn as i64 + 1;

                Ok(forge_provider_api::TurnResult::new(
                    native_outcome,
                    native_completed_at_ms,
                    None,
                    request.input_coverage(),
                    Vec::new(),
                    None,
                )
                .expect("fixture native coverage is valid"))
            }
        },
    )
}

fn mutable_question_broker(repository: &Path, data_root: &Path) -> HarnessBroker {
    let mut broker = planning_question_broker(repository, data_root, false);
    let native = mutable_question_fixture();
    broker.provider = Arc::new(crate::provider::Provider::new(
        native.registration(),
        broker.permission_coordinator.clone(),
        broker.trace.clone(),
        broker.data_root.clone(),
    ));
    broker
}

#[test]
fn question_discussion_is_read_only_without_changing_session_access() {
    let repository = tempfile::tempdir().unwrap();
    let data = tempfile::tempdir().unwrap();
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.session.access.sandbox = false;
    broker.session.access.write_access = crate::session::WriteScope::Full;
    broker.question_discussion = true;
    let request = broker
        .provider_request(
            ProviderInput::from_user_text("Explain this choice"),
            PromptMode::Chat,
        )
        .unwrap();
    assert!(!request.access.sandbox);
    assert_eq!(request.access.write_access, crate::session::WriteScope::Off);
    assert!(request.access.writable_directory.is_empty());
    assert!(!broker.session.access.sandbox);
    assert_eq!(
        broker.session.access.write_access,
        crate::session::WriteScope::Full
    );
}

#[tokio::test]
async fn session_mutations_enforce_target_ownership() -> Result<()> {
    use std::fs;

    let source_workspace = tempfile::tempdir()?;
    let target_workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut source = mutable_question_broker(source_workspace.path(), data.path());
    let target = mutable_question_broker(target_workspace.path(), data.path());
    let target_id = target.session.id.clone();
    let target_name = target.session.name.clone();
    let plan_directory = crate::storage::state::directory(data.path())
        .join("plans")
        .join(&target_id);
    fs::create_dir_all(&plan_directory)?;
    let plan = plan_directory.join("preserved.md");
    fs::write(&plan, "preserve active plan")?;
    for (id, method, params) in [
        (
            1,
            "session.rename",
            json!({"session_id":target_id,"name":"invalid"}),
        ),
        (2, "session.delete", json!({"session_id":target_id})),
    ] {
        let response = source
            .dispatch(Request {
                id,
                method: method.into(),
                params,
            })
            .await;
        assert!(
            response.response.error().is_some(),
            "{method} accepted a foreign owner"
        );
        assert_eq!(
            source.store.load_session(&target_id)?.unwrap().name,
            target_name
        );
        assert_eq!(fs::read_to_string(&plan)?, "preserve active plan");
    }
    let source_id = source.session.id.clone();
    let rename = source
        .dispatch(Request {
            id: 3,
            method: "session.rename".into(),
            params: json!({"session_id":source_id,"name":"owned rename"}),
        })
        .await;
    assert!(rename.response.error().is_none());
    assert_eq!(source.session.name, "owned rename");
    drop(target);
    let deletion = source
        .dispatch(Request {
            id: 4,
            method: "session.delete".into(),
            params: json!({"session_id":target_id}),
        })
        .await;
    assert!(deletion.response.error().is_none());
    assert!(source.store.load_session(&target_id)?.is_none());
    assert!(!plan_directory.exists());
    Ok(())
}

fn open_indexed_historical_fixture(
    store: &mut SqliteStore,
    exchange: &mut Exchange,
    turn: Option<(&crate::provider::TurnAddress, &str)>,
) -> Result<()> {
    use forge_provider_api::{
        AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification, TurnEvent,
        turn::TurnStarted,
    };

    exchange.phase = crate::exchange::ExchangePhase::Running;
    exchange.clock = crate::exchange::ExchangeClock::Running {
        elapsed_ms: 0,
        started_at_ms: 1,
    };
    store.save_event_exchange_opening(exchange)?;
    if let Some((address, message_id)) = turn {
        crate::storage::test::seed_event_turn_request(store, &address.scope, 1)?;
        let scope = address.scope.clone().into();
        let start = exchange
            .observe_provider_evidence(
                &scope,
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(1)),
                },
                1,
                Vec::new(),
            )?
            .turn_start
            .context("fixture native turn start")?;
        assert!(store.save_native_turn_start(exchange, &start)?);
        let admitted = exchange
            .observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: ItemId::new(message_id)?,
                    event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: "Retained transcript text".to_owned().into(),
                        classification: MessageClassification::Unclassified,
                    })),
                },
                1,
                Vec::new(),
            )?
            .message
            .context("fixture native message admission")?;
        assert!(store.save_addressed_item_admission(exchange, Some(&admitted), None)?);
    }
    Ok(())
}

fn close_indexed_historical_fixture(
    store: &mut SqliteStore,
    exchange: &mut Exchange,
    native: Option<&crate::provider::TurnAddress>,
) -> Result<()> {
    if let Some(address) = native {
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(address, &receipt, 3)?
            .context("fixture provider completion")?;
        store.save_terminal_turn(exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
    }
    exchange.finish(crate::exchange::ExchangeOutcome::Complete, 4)?;
    store.save_event_exchange_close(exchange)
}

fn corrupt_indexed_fixture_message(
    database: &rusqlite::Connection,
    exchange_id: &str,
) -> Result<(String, Vec<u8>)> {
    let body: (String, Vec<u8>) = database.query_row(
        "SELECT chunk.stream_id, chunk.bytes FROM session_event AS opening
         JOIN content_chunk AS chunk ON chunk.stream_id = opening.stream_id
         WHERE opening.exchange_id = ?1 AND opening.kind = 'message_opened' AND chunk.byte_offset = 0",
        [exchange_id], |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert!(body.1.len() > 1);
    let changed = database.execute(
        "UPDATE content_chunk SET bytes = x'78' WHERE stream_id = ?1 AND byte_offset = 0",
        [&body.0],
    )?;
    assert_eq!(changed, 1);
    Ok(body)
}

fn restore_indexed_fixture_message(
    database: &rusqlite::Connection,
    body: (String, Vec<u8>),
) -> Result<()> {
    let changed = database.execute(
        "UPDATE content_chunk SET bytes = ?2 WHERE stream_id = ?1 AND byte_offset = 0 AND bytes = x'78'",
        rusqlite::params![body.0, body.1],
    )?;
    assert_eq!(
        changed, 1,
        "historical callback must leave the independent damaged text untouched"
    );
    Ok(())
}

#[tokio::test]
async fn historical_read_rows_patch_only_the_original_turn_without_hydration() -> Result<()> {
    use crate::provider::HostEvent;
    use forge_provider_api::{InstructionRead, ItemId, TurnEvent};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(10));
    let indexed = broker.store.uses_event_history();
    let mut prior = completed_interaction("late-reads", &broker.session.id, Vec::new());
    let address = crate::turn::test_support::address(&prior, "original");
    if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut prior,
            Some((&address, "prior-prose")),
        )?;
        let clock = prior.clock;
        prior.pause_for_restart(3)?;
        broker.store.save_event_restart_pause(&prior, clock, 3)?;
        close_indexed_historical_fixture(&mut broker.store, &mut prior, None)?;
    } else {
        let mut turn =
            crate::turn::test_support::TestTurn::new("read-turn".into(), address.clone(), 1);
        turn.finish(crate::turn::TurnOutcome::Interrupted, 3)?;
        prior.turn = turn.into_exchange().turn;
        prior.index_turns();
        broker.store.save_exchange(&prior)?;
    }
    let turn_id = prior.turn[0].id().to_owned();
    let original_nodes = prior.source_node_count();
    let mut current = completed_interaction("newer-exchange", &broker.session.id, Vec::new());
    current.ordinal = 2;
    if indexed {
        open_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
    } else {
        broker.store.save_exchange(&current)?;
    }
    broker.reconcile_timeline()?;
    if indexed {
        let retained = broker
            .store
            .load_exchange(&prior.id)?
            .context("retained read projection")?;
        assert_eq!(retained.source_node_count(), original_nodes);
        broker.present_admitted_interaction(retained)?;
    }

    let database = crate::storage::test::raw_connection(data.path())?;
    let (body, saved_header) = if indexed {
        (
            Some(corrupt_indexed_fixture_message(&database, &prior.id)?),
            None,
        )
    } else {
        let saved: String = database.query_row(
            "SELECT payload FROM exchange_record WHERE id=?1",
            [&prior.id],
            |row| row.get(0),
        )?;
        database.execute(
            "UPDATE exchange_record SET payload='{}' WHERE id=?1",
            [&prior.id],
        )?;
        (None, Some(saved))
    };
    assert!(broker.store.load_exchange(&prior.id).is_err());

    let instruction = |turn_id| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id,
                event: TurnEvent::InstructionRead(InstructionRead {
                    path: "/workspace/team/AGENTS.md".into(),
                    file_name: "AGENTS.md".into(),
                }),
            },
        )
    };
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(instruction(
                forge_provider_api::TurnId::new("foreign-native-turn")?
            ),))?
            .is_empty()
    );
    let event = instruction(address.turn_id.clone());
    let mut updates = Vec::new();
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &event, &mut updates)
            .await?
    );
    assert_eq!(updates.len(), 1);
    assert_eq!(updates[0].event, "document_changed");
    assert!(updates[0].payload.get("status").is_none());
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(event))?
            .is_empty()
    );

    let skill = crate::provider::HarnessEvent::Host {
        scope: address.scope.clone().into(),
        event: HostEvent::SkillRead {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new("read-skill")?,
            read: vec![crate::skill::SkillRead {
                resource_id: "recipe".into(),
                name: "Recipe".into(),
                path: "/workspace/recipe/SKILL.md".into(),
                tool_id: "read-skill".into(),
            }],
        },
    };
    let updates = broker.observe_session_event(super::OwnerObservation::Event(skill.clone()))?;
    assert_eq!(updates.len(), 1);
    assert_eq!(updates[0].event, "document_changed");
    assert!(updates[0].payload.get("status").is_none());
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(skill))?
            .is_empty()
    );
    if let Some(body) = body {
        restore_indexed_fixture_message(&database, body)?;
    } else {
        assert_eq!(
            database.query_row(
                "SELECT payload FROM exchange_record WHERE id=?1",
                [&prior.id],
                |row| row.get::<_, String>(0),
            )?,
            "{}"
        );
        database.execute(
            "UPDATE exchange_record SET payload=?2 WHERE id=?1",
            rusqlite::params![
                prior.id,
                saved_header.context("retained original exchange header")?
            ],
        )?;
    }
    let loaded = broker
        .store
        .load_exchange(&prior.id)?
        .context("original read owner")?;
    assert_eq!(loaded.source_node_count(), original_nodes + 2);
    assert!(
        matches!(loaded.source_node(original_nodes), Some(crate::exchange::ExchangeNode::InstructionRead { id, turn_id: read_turn, read })
        if *id == format!("{turn_id}:instruction:/workspace/team/AGENTS.md") && read_turn == &turn_id
            && read.file_name == "AGENTS.md")
    );
    assert!(
        matches!(loaded.source_node(original_nodes + 1), Some(crate::exchange::ExchangeNode::SkillRead { id, turn_id: read_turn, read })
        if *id == format!("{turn_id}:skill:recipe") && read_turn == &turn_id
            && read.name == "Recipe" && read.tool_id == "read-skill")
    );
    assert_eq!(
        broker
            .store
            .load_exchange(&current.id)?
            .context("newer exchange")?
            .source_node_count(),
        0
    );
    Ok(())
}

#[test]
fn failed_checklist_tool_mutations_preserve_the_live_exchange() -> Result<()> {
    use forge_provider_api::{
        ChecklistStatus, InspectableArguments, ItemEvent, ItemId, ItemStart,
        ProviderChecklistEntry, ProviderChecklistUpdate, TextUpdate, ToolDescriptor, ToolItemEvent,
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(80));
    let mut exchange = crate::storage::test::running_exchange("checklist-tool-rejection");
    exchange.session_id.clone_from(&broker.session.id);
    exchange
        .agent_id
        .clone_from(&broker.session.primary_agent_id);
    exchange.resume(30)?;
    let address = crate::turn::test_support::address(&exchange, "tool-turn");
    let indexed = broker.store.uses_event_history();
    if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut exchange,
            Some((&address, "checklist-prose")),
        )?;
    } else {
        exchange.start_turn(address.clone(), 30)?;
    }
    let mut checklist = ChecklistTracker::default();
    checklist.replace(&ProviderChecklistUpdate {
        scope_id: "work".into(),
        name: None,
        complete: false,
        replace_entries: true,
        entry_list: vec![ProviderChecklistEntry {
            provider_id: Some("work".into()),
            content: "Run the tool".into(),
            priority: None,
            status: ChecklistStatus::InProgress,
            provider_ordinal: 0,
        }],
    });
    if indexed {
        broker
            .store
            .save_checklist_update(&exchange, &address, checklist.snapshot())?;
    }
    exchange.checklist = Some(checklist.snapshot().clone());
    let mut runtime = ExchangeRuntime {
        access_label: None,
        task_permit: None,
        checkpoint: None,
        tool_gate: None,
        exchange_id: exchange.id.clone(),
        checklist,
        retraction_eligibility: RetractionEligibility::output_free(),
        active_wait: None,
    };
    let item = ItemId::new("checklist-tool")?;
    let call = crate::turn::ToolAddress {
        turn: address.clone(),
        item_id: item.clone(),
    };
    let provider = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item.clone(),
        event,
    };
    let native =
        |event| crate::provider::test_support::native_event(address.scope.clone(), provider(event));
    let start = || {
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "question_ask".into(),
            title: "question_ask".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(serde_json::Value::Null),
        }))
    };
    let append = |text: &str| ItemEvent::Tool {
        event: ToolItemEvent::Output(TextUpdate::Append(text.into())),
    };
    let reject = if indexed {
        "CREATE TEMP TRIGGER reject_tool_checklist BEFORE INSERT ON session_event
         WHEN NEW.kind = 'tool_checklist_attributed'
         BEGIN SELECT RAISE(ABORT,'tool checklist rejected'); END;"
    } else {
        "CREATE TEMP TRIGGER reject_tool_checklist BEFORE UPDATE ON exchange_record
         BEGIN SELECT RAISE(ABORT,'tool checklist rejected'); END;"
    };
    let assert_rejected = |broker: &mut HarnessBroker,
                           runtime: &mut ExchangeRuntime,
                           exchange: &mut Exchange,
                           event|
     -> Result<()> {
        let prior = crate::codec::to_value(&*exchange)?;
        let retained = crate::codec::to_value(broker.store.load_exchange(&exchange.id)?.unwrap())?;
        let tool_count = exchange.tool_counter.total;
        let source_count = exchange.source_node_count();
        let question_anchors: Vec<_> = exchange.question_call_boundaries().collect();
        let visible_revision = broker.presentation.lock().unwrap().revision();
        let error = broker
            .apply_exchange_content(runtime, exchange, native(event), None)
            .err()
            .context("checklist rejection did not reach the live reducer")?;
        assert!(format!("{error:#}").contains("tool checklist rejected"));
        assert_eq!(crate::codec::to_value(&*exchange)?, prior);
        assert_eq!(exchange.tool_counter.total, tool_count);
        assert_eq!(exchange.source_node_count(), source_count);
        assert_eq!(
            exchange.question_call_boundaries().collect::<Vec<_>>(),
            question_anchors
        );
        assert_eq!(
            exchange.checklist.as_ref(),
            Some(runtime.checklist.snapshot())
        );
        assert!(runtime.retraction_eligibility.is_output_free());
        assert_eq!(
            broker.presentation.lock().unwrap().revision(),
            visible_revision
        );
        assert_eq!(
            crate::codec::to_value(broker.store.load_exchange(&exchange.id)?.unwrap())?,
            retained
        );
        Ok(())
    };

    if !indexed {
        broker.store.save_exchange(&exchange)?;
    }
    broker.reconcile_timeline()?;
    if indexed {
        let projected = broker
            .store
            .load_exchange(&exchange.id)?
            .context("checklist fixture exchange")?;
        broker.present_admitted_interaction(projected)?;
    }
    execute_owner_fixture_sql(&broker, reject)?;
    assert_rejected(&mut broker, &mut runtime, &mut exchange, start())?;
    assert!(exchange.tool_history_record(&call).is_none());
    execute_owner_fixture_sql(&broker, "DROP TRIGGER reject_tool_checklist")?;

    // Seed a tool admitted before the provider identified its checklist step.
    let scope = address.scope.clone().into();
    let admitted = exchange
        .observe_provider_evidence(&scope, &provider(start()), 40, Vec::new())?
        .tool_lifecycle
        .context("tool fixture has no admission")?;
    exchange.observe_provider_event(&scope, &provider(append("prefix λ")), 41)?;
    if indexed {
        assert!(
            broker
                .store
                .save_addressed_item_admission(&exchange, None, Some(&admitted))?
        );
        let projected = broker
            .store
            .load_exchange(&exchange.id)?
            .context("checklist fixture tool exchange")?;
        broker.present_admitted_interaction(projected)?;
    } else {
        broker.store.save_exchange(&exchange)?;
    }
    broker.reconcile_timeline()?;
    execute_owner_fixture_sql(&broker, reject)?;
    for event in [
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        append(" rejected suffix"),
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Replace("replacement".into())),
        },
    ] {
        assert_rejected(&mut broker, &mut runtime, &mut exchange, event)?;
    }
    execute_owner_fixture_sql(&broker, "DROP TRIGGER reject_tool_checklist")?;
    broker.apply_exchange_content(
        &mut runtime,
        &mut exchange,
        native(append(" committed")),
        None,
    )?;
    let (_, tool, _) = exchange
        .tool_history_record(&call)
        .context("retained attributed tool")?;
    assert_eq!(tool.output, "prefix λ committed");
    assert!(tool.checklist_item_id.is_some());
    assert!(!runtime.retraction_eligibility.is_output_free());
    let reopened = broker
        .store
        .load_exchange(&exchange.id)?
        .context("committed checklist owner")?;
    let (_, retained_tool, _) = reopened
        .tool_history_record(&call)
        .context("committed checklist tool")?;
    assert_eq!(retained_tool.output, tool.output);
    assert_eq!(retained_tool.checklist_item_id, tool.checklist_item_id);
    assert_eq!(reopened.checklist, exchange.checklist);
    Ok(())
}

#[test]
fn historical_checklist_keeps_the_original_running_turn_without_hydration() -> Result<()> {
    use crate::timeline::stream::TimelineOperation;
    use forge_provider_api::{
        ChecklistStatus, ProviderChecklistEntry, ProviderChecklistUpdate, TurnEvent,
    };

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(10));
    let indexed = broker.store.uses_event_history();
    let mut prior = completed_interaction("original-checklist", &broker.session.id, Vec::new());
    prior.phase = crate::exchange::ExchangePhase::Running;
    prior.resume(1)?;
    let address = crate::turn::test_support::address(&prior, "original");
    if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut prior,
            Some((&address, "checklist-prose")),
        )?;
    } else {
        prior.start_turn(address.clone(), 1)?;
        broker.store.save_exchange(&prior)?;
    }
    let mut current = completed_interaction("newer-checklist", &broker.session.id, Vec::new());
    current.ordinal = 2;
    current.phase = crate::exchange::ExchangePhase::Running;
    current.resume(2)?;
    if indexed {
        open_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
    } else {
        broker.store.save_exchange(&current)?;
    }
    broker.reconcile_timeline()?;
    if indexed {
        let projected = broker
            .store
            .load_exchange(&prior.id)?
            .context("historical checklist projection")?;
        broker.present_admitted_interaction(projected)?;
    }

    let database = crate::storage::test::raw_connection(data.path())?;
    let damaged = if indexed {
        Some(corrupt_indexed_fixture_message(&database, &prior.id)?)
    } else {
        database.execute(
            "DELETE FROM exchange_source_order WHERE exchange_id=?1",
            [&prior.id],
        )?;
        None
    };
    assert!(broker.store.load_exchange(&prior.id).is_err());
    let update = |content: &str, turn_id| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id,
                event: TurnEvent::ChecklistUpdated(ProviderChecklistUpdate {
                    scope_id: "work".into(),
                    name: None,
                    complete: false,
                    replace_entries: true,
                    entry_list: vec![ProviderChecklistEntry {
                        provider_id: Some("first".into()),
                        content: content.into(),
                        priority: None,
                        status: ChecklistStatus::InProgress,
                        provider_ordinal: 0,
                    }],
                }),
            },
        )
    };
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(update(
                "foreign",
                forge_provider_api::TurnId::new("foreign-turn")?
            ),))?
            .is_empty()
    );
    let Some(AppliedProviderEvent::Timeline(patch)) = broker
        .apply_settled_parent_event(&current, &update("original", address.turn_id.clone()))?
    else {
        anyhow::bail!("checklist did not publish its historical exchange");
    };
    let [TimelineOperation::Replace { entry, .. }] = patch.operation.as_slice() else {
        anyhow::bail!("historical checklist changed unrelated presentation");
    };
    assert_eq!(entry.changed_exchange.as_deref(), Some(prior.id.as_str()));
    assert!(entry.checklist_only);
    let events = broker.observe_session_event(super::OwnerObservation::Event(update(
        "revised",
        address.turn_id.clone(),
    )))?;
    assert_eq!(events.len(), 1);
    assert_eq!(events[0].event, "document_changed");
    assert!(
        broker
            .store
            .load_exchange(&current.id)?
            .context("current exchange")?
            .checklist
            .is_none()
    );

    if let Some(damaged) = damaged {
        restore_indexed_fixture_message(&database, damaged)?;
    } else {
        database.execute(
            "INSERT INTO exchange_source_order(exchange_id,first_node,last_node,revision) VALUES(?1,NULL,NULL,0)",
            [&prior.id],
        )?;
    }
    let mut retained = broker
        .store
        .load_exchange(&prior.id)?
        .context("original running exchange")?;
    let checklist = retained.checklist.as_ref().context("retained checklist")?;
    assert_eq!(checklist.revision, 2);
    assert_eq!(checklist.current[0].title, "revised");
    assert_eq!(retained.metrics.observed_elapsed_ms, prior.elapsed(10));
    let outcome = crate::turn::TurnOutcome::Completed {
        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
    };
    if indexed {
        let result =
            forge_provider_api::TurnResult::new(outcome, 11, None, Vec::new(), Vec::new(), None)?;
        let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = retained
            .prepare_terminal_turn(&address, &receipt, 11)?
            .context("fixture provider completion")?;
        broker.store.save_terminal_turn(&retained, &terminal)?;
        retained.apply_terminal_turn(&terminal);
    } else {
        let completed = crate::turn::test_support::completed_event(&address, outcome, 11);
        assert!(retained.observe_event(&completed, 11)?);
        broker.store.save_exchange(&retained)?;
    }
    let rejection = broker
        .observe_session_event(super::OwnerObservation::Event(update(
            "rejected",
            address.turn_id.clone(),
        )))
        .err()
        .context("completed native turn accepted a checklist update")?;
    assert!(format!("{rejection:#}").contains("completed turn rejects checklist updates"));
    let saved = broker
        .store
        .load_exchange(&prior.id)?
        .context("completed checklist owner")?;
    assert_eq!(saved.checklist, retained.checklist);
    if indexed {
        let page = broker
            .store
            .indexed_transcript_page(
                &broker.session.id,
                None,
                16,
                &forge_buffer::width::WidthProfile::default(),
            )?
            .context("missing indexed transcript")?;
        let checklist = page
            .entries
            .iter()
            .flat_map(|entry| &entry.entry.block)
            .find(|block| block.id.0 == format!("{}:provider-checklist", prior.id))
            .context("original exchange lost its retained checklist fold")?;
        assert!(
            checklist
                .text
                .rows()
                .any(|row| row.contains("Provider-reported checklist"))
        );
        assert!(
            page.entries
                .iter()
                .flat_map(|entry| &entry.entry.block)
                .any(|block| block.text.rows().any(|row| row.contains("[>] revised")))
        );
    }
    Ok(())
}

#[test]
fn historical_native_start_replay_checks_the_original_header_without_hydration() -> Result<()> {
    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let indexed = broker.store.uses_event_history();
    let mut prior = completed_interaction("original-start", &broker.session.id, Vec::new());
    let address = crate::turn::test_support::address(&prior, "original-turn");
    if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut prior,
            Some((&address, "unrelated-prose")),
        )?;
        close_indexed_historical_fixture(&mut broker.store, &mut prior, Some(&address))?;
    } else {
        let mut turn =
            crate::turn::test_support::TestTurn::new("original-turn".into(), address.clone(), 1);
        turn.finish(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
        )?;
        prior.turn = turn.into_exchange().turn;
        prior.index_turns();
        broker.store.save_exchange(&prior)?;
    }
    let mut current = completed_interaction("newer-start", &broker.session.id, Vec::new());
    current.ordinal = 2;
    if indexed {
        open_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
    } else {
        broker.store.save_exchange(&current)?;
    }

    let database = crate::storage::test::raw_connection(data.path())?;
    let damaged = if indexed {
        Some(corrupt_indexed_fixture_message(&database, &prior.id)?)
    } else {
        database.execute(
            "DELETE FROM exchange_source_order WHERE exchange_id=?1",
            [&prior.id],
        )?;
        None
    };
    assert!(broker.store.load_exchange(&prior.id).is_err());
    let started = |started_at_ms| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: forge_provider_api::TurnEvent::Started(
                    forge_provider_api::turn::TurnStarted::new(started_at_ms),
                ),
            },
        )
    };
    assert!(matches!(
        broker.apply_settled_parent_event(&current, &started(1))?,
        Some(AppliedProviderEvent::None)
    ));
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(started(1)))?
            .is_empty()
    );

    let conflict = broker
        .apply_settled_parent_event(&current, &started(2))
        .err()
        .context("historical start accepted a changed timestamp")?;
    assert_eq!(conflict.to_string(), "native start timestamp cannot change");
    let conflict = broker
        .observe_session_event(super::OwnerObservation::Event(started(2)))
        .err()
        .context("idle historical start accepted a changed timestamp")?;
    assert_eq!(conflict.to_string(), "native start timestamp cannot change");
    if let Some(body) = damaged {
        restore_indexed_fixture_message(&database, body)?;
        let restored = broker
            .store
            .load_exchange(&prior.id)?
            .context("historical start owner")?;
        assert_eq!(
            restored
                .turn_by_address(&address)
                .context("original native turn")?
                .started_at_ms(),
            1
        );
    }
    Ok(())
}

/// Publish idle provider diagnostics without reading the invocation's exchange.
#[test]
fn idle_provider_warning_does_not_hydrate_its_invocation() -> Result<()> {
    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(workspace.path(), data.path(), false);
    let indexed = broker.store.uses_event_history();
    let mut prior = completed_interaction("warning-owner", &broker.session.id, Vec::new());
    let address = crate::turn::test_support::address(&prior, "warning-turn");
    if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut prior,
            Some((&address, "warning-prose")),
        )?;
        close_indexed_historical_fixture(&mut broker.store, &mut prior, Some(&address))?;
    } else {
        broker.store.save_exchange(&prior)?;
    }
    let database = crate::storage::test::raw_connection(data.path())?;
    let damaged = if indexed {
        Some(corrupt_indexed_fixture_message(&database, &prior.id)?)
    } else {
        database.execute(
            "DELETE FROM exchange_source_order WHERE exchange_id=?1",
            [&prior.id],
        )?;
        None
    };
    assert!(broker.store.load_exchange(&prior.id).is_err());

    let warning = crate::provider::test_support::native_event(
        address.scope,
        ProviderEvent::Provider {
            event: forge_provider_api::ProviderConnectionEvent::Warning(
                forge_provider_api::ProviderWarning {
                    scope: forge_provider_api::WarningScope::Provider,
                    kind: forge_provider_api::ProviderWarningKind::UnsupportedNativeEvent,
                    message: forge_provider_api::SanitizedMessage::new("Native notice")?,
                },
            ),
        },
    );
    let events = broker.observe_session_event(super::OwnerObservation::Event(warning))?;
    assert_eq!(events.len(), 1);
    assert_eq!(events[0].event, "provider_event");
    assert_eq!(events[0].payload["kind"], "error");
    assert_eq!(events[0].payload["text"], "Native notice");
    if let Some(body) = damaged {
        restore_indexed_fixture_message(&database, body)?;
    }
    Ok(())
}

/// Persist late background output and completion only on the admitted historical owner.
#[tokio::test]
async fn late_usage_diagnostics_and_completion_update_the_original_exchange() -> Result<()> {
    use forge_provider_api::{TurnEvent, TurnUsageReport, UsageReportId, usage::TokenUsage};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(10));
    let indexed = broker.store.uses_event_history();
    let mut settled = completed_interaction("usage-owner", &broker.session.id, Vec::new());
    let address = crate::turn::test_support::address(&settled, "usage-turn");
    let outcome = if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut settled,
            Some((&address, "usage-prose")),
        )?;
        let clock = settled.clock;
        settled.pause_for_restart(3)?;
        broker.store.save_event_restart_pause(&settled, clock, 3)?;
        close_indexed_historical_fixture(&mut broker.store, &mut settled, None)?;
        crate::turn::TurnOutcome::Interrupted
    } else {
        let outcome = crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        };
        let mut turn =
            crate::turn::test_support::TestTurn::new("usage-turn".into(), address.clone(), 1);
        turn.finish(outcome.clone(), 3)?;
        settled.turn = turn.into_exchange().turn;
        settled.index_turns();
        broker.store.save_exchange(&settled)?;
        outcome
    };

    let mut current = completed_interaction("current-usage", &broker.session.id, Vec::new());
    current.ordinal = 2;
    if indexed {
        open_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
    } else {
        broker.store.save_exchange(&current)?;
    }
    broker.reconcile_timeline()?;
    let database = crate::storage::test::raw_connection(data.path())?;
    let damaged = if indexed {
        let retained = broker
            .store
            .load_exchange(&settled.id)?
            .context("retained usage projection")?;
        broker.present_admitted_interaction(retained)?;
        Some(corrupt_indexed_fixture_message(&database, &settled.id)?)
    } else {
        database.execute(
            "DELETE FROM exchange_source_order WHERE exchange_id=?1",
            [&settled.id],
        )?;
        None
    };
    assert!(broker.store.load_exchange(&settled.id).is_err());

    let observation = crate::provider::test_support::native_event(
        address.scope.clone(),
        ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Usage(TurnUsageReport::tokens(
                UsageReportId::new("late")?,
                None,
                5,
                Some(TokenUsage {
                    output: Some(37),
                    ..Default::default()
                }),
                None,
                None,
            )?),
        },
    );
    let mut events = Vec::new();
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &observation, &mut events)
            .await?
    );
    assert_eq!(events.len(), 1);
    let usage_count = if indexed {
        "SELECT count(*) FROM session_event WHERE exchange_id = ?1 AND kind = 'turn_usage'"
    } else {
        "SELECT count(*) FROM exchange_usage_report WHERE exchange_id = ?1"
    };
    let count: i64 = database.query_row(usage_count, [&settled.id], |row| row.get(0))?;
    assert_eq!(count, 1);
    assert_eq!(
        broker
            .store
            .load_exchange(&current.id)?
            .context("foreground exchange")?
            .usage(),
        current.usage(),
    );
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(observation))?
            .is_empty()
    );

    let diagnostic = crate::provider::test_support::native_event(
        address.scope.clone(),
        ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Error {
                error: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Rejected,
                ),
            },
        },
    );
    events.clear();
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &diagnostic, &mut events)
            .await?
    );
    assert_eq!(events.len(), 2);
    events.clear();
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &diagnostic, &mut events)
            .await?
    );
    assert!(events.is_empty());
    let terminal = crate::turn::test_support::completed_event(&address, outcome, 8);
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &terminal, &mut events)
            .await?
    );
    let completed_at_ms = if indexed {
        let (finished_at, receipt): (i64, String) = database.query_row(
            "SELECT finished.occurred_at_ms, collected.details FROM session_event AS finished
             JOIN session_event AS collected USING (session_id, exchange_id, turn_id)
             WHERE finished.exchange_id = ?1 AND finished.kind = 'turn_finished'
               AND collected.kind = 'turn_collected'",
            [&settled.id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(
            finished_at, 3,
            "late collection must preserve the original turn boundary"
        );
        crate::codec::from_str::<forge_provider_api::CompletedTurn>(&receipt)?
            .result()
            .completed_at_ms()
    } else {
        database.query_row(
            "SELECT json_extract(payload,'$.completed_at_ms') FROM exchange_turn_header
             WHERE exchange_id=?1",
            [&settled.id],
            |row| row.get(0),
        )?
    };
    assert_eq!(completed_at_ms, 8);
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(terminal))?
            .is_empty()
    );
    assert!(broker.store.load_exchange(&settled.id).is_err());
    if let Some(body) = damaged {
        restore_indexed_fixture_message(&database, body)?;
    }
    Ok(())
}

#[test]
fn committed_question_wait_recovers_from_normalized_owner() -> Result<()> {
    use crate::question::{QuestionDraft, QuestionOrigin, QuestionRequirement};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let mut source = completed_interaction("question-owner", &broker.session.id, Vec::new());
    let indexed = broker.store.uses_event_history();
    if indexed {
        broker.reconcile_timeline()?;
        let stale = completed_interaction(&source.id, &source.session_id, Vec::new());
        broker.present_admitted_interaction(stale)?;
    } else {
        broker.store.save_exchange(&source)?;
        broker.reconcile_timeline()?;
    }

    // The projected owner is still terminal, so the update must recover the committed owner.
    source.phase = crate::exchange::ExchangePhase::fixture(ExchangeState::Running, None, None);
    source.resume(10)?;
    let question_id = if indexed {
        broker.store.save_event_exchange_opening(&source)?;
        broker
            .questions
            .ask(
                "fixture-question",
                &source.id,
                QuestionOrigin::Tool(None),
                vec![QuestionDraft {
                    header: "Scope".into(),
                    question: "Which scope?".into(),
                    requirement: QuestionRequirement::Required,
                    options: Vec::new(),
                }],
            )?
            .pop()
            .context("fixture question")?
            .as_str()
            .to_owned()
    } else {
        broker.store.save_exchange(&source)?;
        "question".into()
    };
    assert!(source.commit_question_waits(
        &std::collections::BTreeSet::from([question_id.clone()]),
        20,
        |exchange, clock, questions, blockers| {
            broker
                .store
                .save_question_waits(exchange, clock, questions, blockers)
        },
    )?);
    let durable_prompt = std::mem::replace(&mut source.prompt, "uncommitted prompt".into());

    broker.prepare_live_interaction(publication::LiveUpdate::QuestionWaitChanged(None), &source)?;
    let presentation = broker.presentation.lock().unwrap();
    let projected = presentation
        .unfinished_exchange()
        .context("recovered question owner")?;
    assert_eq!(projected.prompt, durable_prompt);
    assert_eq!(projected.clock, source.clock);
    assert!(projected.metrics.user_wait_resume);
    assert!(
        projected
            .metrics
            .awaited_questions()
            .eq([question_id.as_str()])
    );
    assert_eq!(projected.output_store.as_ref(), Some(&broker.data_root));
    Ok(())
}

#[tokio::test]
async fn background_tool_completes_on_settled_owner_without_touching_current_turn() -> Result<()> {
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        node::{NodeDisplay, NodeKind},
        width::WidthProfile,
    };
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, ItemStart, TextUpdate, ToolCompletion,
        ToolDescriptor, ToolInputUpdate, ToolItemEvent, ToolOutcome,
        change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange},
    };
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    broker.clock = Arc::new(FixedClock(10));
    let indexed = broker.store.uses_event_history();
    let mut settled = completed_interaction("background-owner", &broker.session.id, Vec::new());
    let provider = crate::turn::test_support::address(&settled, "background-provider-turn");
    let tool_events = [
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "exec".into(),
            title: "Background command".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::new(Value::Null),
        })),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("START\n".into())),
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded,
        },
    ];
    let item_id = forge_provider_api::ItemId::new("background")?;
    if indexed {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut settled,
            Some((&provider, "settled-prose")),
        )?;
        let scope = provider.scope.clone().into();
        for event in tool_events {
            let observed = settled.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: provider.thread_id.clone(),
                    turn_id: provider.turn_id.clone(),
                    item_id: item_id.clone(),
                    event,
                },
                2,
                Vec::new(),
            )?;
            if let Some(output) = observed.tool_output {
                broker
                    .store
                    .save_tool_output_delta_behind(&settled, &output)?;
            } else {
                let lifecycle = observed
                    .tool_lifecycle
                    .context("background tool lifecycle")?;
                if lifecycle.updates_existing_tool() {
                    broker.store.save_tool_lifecycle(&settled, &lifecycle)?;
                } else {
                    assert!(broker.store.save_addressed_item_admission(
                        &settled,
                        None,
                        Some(&lifecycle)
                    )?);
                }
            }
        }
        close_indexed_historical_fixture(&mut broker.store, &mut settled, Some(&provider))?;
    } else {
        let mut turn =
            crate::turn::test_support::TestTurn::new("background-turn".into(), provider.clone(), 1);
        for event in tool_events {
            turn.record_tool("background", &event, 2)?;
        }
        turn.finish(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
        )?;
        let recorded = turn.into_exchange();
        settled.turn = recorded.turn;
        settled.index_turns();
        settled.node_list = recorded.node_list;
        settled.entry = recorded.entry;
        settled.index_content();
        settled.rebuild_tool_counter();
        settled.metrics.block("approval:pending".into(), true, 0);
        settled.metrics.block(
            crate::exchange::ExchangeMetrics::tool_blocker_id("background-turn", "background"),
            true,
            0,
        );
        broker.store.save_exchange(&settled)?;
    }
    let turn_id = settled.turn[0].id().to_owned();

    let mut current = completed_interaction("foreground-owner", &broker.session.id, Vec::new());
    current.ordinal = 2;
    if indexed {
        let foreground = crate::turn::test_support::address(&current, "foreground-provider-turn");
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut current,
            Some((&foreground, "foreground-prose")),
        )?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, Some(&foreground))?;
    } else {
        broker.store.save_exchange(&current)?;
    }
    broker.reconcile_timeline()?;
    let current_before = serde_json::to_value(&current)?;
    let document = DocumentId("background-tool-history".into());
    let mut sequence = 0;
    if indexed {
        let mut presentation = broker.presentation.lock().unwrap();
        assert!(presentation.live_root_exchange_ids().is_empty());
        let view = ViewId("background-tool-history-view".into());
        let width = WidthProfile::default();
        let mut snapshot = presentation
            .open_with_history(&broker.store, document.clone(), view.clone(), width.clone())?
            .transcript;
        let mut expanded = std::collections::HashSet::new();
        while let Some(node) = snapshot
            .block
            .iter()
            .filter_map(|block| {
                let node = block.metadata.node.as_ref()?;
                if node.kind == NodeKind::Exchange
                    && block.metadata.transcript_exchange.as_deref() != Some(settled.id.as_str())
                {
                    return None;
                }
                Some(node)
            })
            .find(|node| {
                matches!(
                    node.kind,
                    NodeKind::Exchange | NodeKind::Thought | NodeKind::ToolGroup | NodeKind::Tool
                ) && node.display != NodeDisplay::Full
                    && expanded.insert(node.id.clone())
            })
        {
            sequence += 1;
            presentation.dispatch(serde_json::from_value(json!({
                "operation":"node", "document":document, "view":view, "sequence":sequence,
                "node":node.id, "generation":node.generation, "action":"set_expansion",
                "expanded":true, "rows":64, "width":width,
            }))?)?;
            snapshot = presentation.snapshot(&document)?;
        }
        assert!(
            snapshot
                .block
                .iter()
                .any(|block| block.text.rows().any(|row| row.contains("START"))),
            "stored background tool output is initially expanded"
        );
    } else {
        let stale_projection = completed_interaction(&settled.id, &broker.session.id, Vec::new());
        assert!(
            broker
                .presentation
                .lock()
                .unwrap()
                .replace_owned_exchange(
                    stale_projection,
                    crate::session::state_machine::SessionPhase::Idle,
                    false,
                    None,
                )?
                .is_some()
        );
    }
    let completion = |outcome| {
        ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
            outcome,
            descriptor: None,
            output: None,
            changes: Default::default(),
        }))
    };
    let append = |text: &str| {
        crate::turn::test_support::item_event(
            &provider,
            item_id.as_str(),
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append(text.into())),
            },
        )
    };
    let replace = |text: &str| {
        crate::turn::test_support::item_event(
            &provider,
            item_id.as_str(),
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Replace(text.into())),
            },
        )
    };
    let mut event = Vec::new();
    let database = crate::storage::test::raw_connection(data.path())?;
    let current_body = if indexed {
        Some(corrupt_indexed_fixture_message(&database, &current.id)?)
    } else {
        let missing_order = database.execute(
            "DELETE FROM exchange_source_order WHERE exchange_id=?1 AND first_node IS NULL AND last_node IS NULL",
            [&current.id],
        )?;
        assert_eq!(
            missing_order, 1,
            "fixture's unrelated source chain must be empty"
        );
        None
    };
    assert!(broker.store.load_exchange(&current.id).is_err());
    let idle = broker.observe_session_event(super::OwnerObservation::Event(append("λ ")))?;
    assert!(
        !idle.is_empty(),
        "committed output reached its original projection"
    );
    if indexed {
        let mut presentation = broker.presentation.lock().unwrap();
        let snapshot = presentation.snapshot(&document)?;
        assert!(
            snapshot
                .block
                .iter()
                .any(|block| block.text.rows().any(|row| row.contains('λ'))),
            "the original expanded tool shows its committed late output"
        );
        let tools = snapshot
            .block
            .iter()
            .find_map(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .filter(|node| node.kind == NodeKind::ToolGroup)
            })
            .context("expanded background tool group")?;
        sequence += 1;
        presentation.dispatch(serde_json::from_value(json!({
            "operation":"node", "document":document, "view":"background-tool-history-view",
            "sequence":sequence, "node":tools.id, "generation":tools.generation,
            "action":"set_expansion", "expanded":false, "rows":64, "width":WidthProfile::default(),
        }))?)?;
        let collapsed = presentation.snapshot(&document)?;
        assert!(
            collapsed.block.iter().all(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_none_or(|node| node.kind != NodeKind::Tool)
                    && block
                        .text
                        .rows()
                        .all(|row| !row.contains("START") && !row.contains('λ'))
            }),
            "collapsing Tools removes both the materialized call and its output"
        );
        presentation.close(&document)?;
    }
    if let Some(body) = current_body {
        restore_indexed_fixture_message(&database, body)?;
    } else {
        database.execute(
            "INSERT INTO exchange_source_order(exchange_id,first_node,last_node,revision) VALUES(?1,NULL,NULL,0)",
            [&current.id],
        )?;
    }
    // Late evidence uses the original tool even when its transcript cannot be hydrated.
    let (settled_body, saved_header) = if indexed {
        (
            Some(corrupt_indexed_fixture_message(&database, &settled.id)?),
            None,
        )
    } else {
        let saved: String = database.query_row(
            "SELECT payload FROM exchange_record WHERE id=?1",
            [&settled.id],
            |row| row.get(0),
        )?;
        database.execute(
            "UPDATE exchange_record SET payload='{}' WHERE id=?1",
            [&settled.id],
        )?;
        (None, Some(saved))
    };
    assert!(broker.store.load_exchange(&settled.id).is_err());
    let stale_message = crate::turn::test_support::item_event(
        &provider,
        "settled-prose",
        ItemEvent::Message {
            event: forge_provider_api::MessageItemEvent::Delta("late".into()),
        },
    );
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &stale_message, &mut event)
            .await?
    );
    assert!(event.is_empty());
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(stale_message))?
            .is_empty()
    );
    let appended = broker.observe_session_event(super::OwnerObservation::Event(append("END\n")))?;
    assert_eq!(appended.is_empty(), indexed);
    let stored = broker
        .store
        .tool_output_page(&settled.id, &turn_id, "background", 0, 64)?;
    assert_eq!(stored.output, "START\nλ END\n");
    broker
        .test_apply_settled_parent_event(&current, &append("queued"), &mut event)
        .await?;
    let update = |event| {
        crate::turn::test_support::item_event(
            &provider,
            item_id.as_str(),
            ItemEvent::Tool { event },
        )
    };
    let changes = ProviderChangeSet::from(vec![ProviderFileChange {
        path: "out.txt".into(),
        move_path: None,
        kind: ProviderChangeKind::Update,
        diff: "recorded native patch".into(),
    }]);
    let arguments = InspectableArguments::new(serde_json::json!({ "command": "record" }));
    let mut descriptor = ToolDescriptor {
        name: "refined".into(),
        title: "Intermediate title".into(),
        semantics: Default::default(),
        arguments: InspectableArguments::new(Value::Null),
    };
    let latest = event.len();
    assert!(
        broker
            .test_apply_settled_parent_event(
                &current,
                &update(ToolItemEvent::DescriptorUpdated(descriptor.clone())),
                &mut event,
            )
            .await?
    );
    assert_eq!(event.len() == latest, indexed);
    for metadata in [
        ToolItemEvent::TitleChanged("Final command title".into()),
        ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Replace(
            "existing".into(),
        ))),
        ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(" input".into()))),
        ToolItemEvent::Input(ToolInputUpdate::Arguments(arguments.clone())),
        ToolItemEvent::Changes(changes.clone()),
    ] {
        assert_eq!(
            broker
                .observe_session_event(super::OwnerObservation::Event(update(metadata)))?
                .is_empty(),
            indexed
        );
    }
    descriptor.title = "Final command title".into();
    descriptor.arguments = arguments;
    for replay in [ToolItemEvent::ExecutionStarted, ToolItemEvent::Backgrounded] {
        assert!(
            broker
                .observe_session_event(super::OwnerObservation::Event(update(replay)))?
                .is_empty()
        );
    }
    let queued = broker
        .store
        .tool_output_page(&settled.id, &turn_id, "background", 0, 64)?;
    assert_eq!(queued.output, "START\nλ END\nqueued");
    let previous = event.len();
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &replace(""), &mut event)
            .await?
    );
    assert_eq!(event.len() == previous, indexed);
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(replace("")))?
            .is_empty()
    );
    assert_eq!(
        broker
            .observe_session_event(super::OwnerObservation::Event(append("ν\n")))?
            .is_empty(),
        indexed
    );
    let reset = broker
        .store
        .tool_output_page(&settled.id, &turn_id, "background", 0, 64)?;
    assert_eq!(reset.output, "ν\n");
    assert_eq!(reset.total_chars, 2);
    let finish = crate::turn::test_support::item_event(
        &provider,
        item_id.as_str(),
        completion(ToolOutcome::Succeeded),
    );
    let before_completion = event.len();
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &finish, &mut event)
            .await?
    );
    assert_eq!(event.len() == before_completion, indexed);
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(finish))?
            .is_empty(),
        "an identical idle-session replay must not revise the timeline"
    );
    let contradictory = crate::turn::test_support::item_event(
        &provider,
        item_id.as_str(),
        completion(ToolOutcome::Interrupted),
    );
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &contradictory, &mut event)
            .await
            .is_err()
    );
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(update(
                ToolItemEvent::TitleChanged("After completion".into())
            ),))
            .is_err()
    );
    if let Some(body) = settled_body {
        restore_indexed_fixture_message(&database, body)?;
    } else {
        let header_after_completion: String = database.query_row(
            "SELECT payload FROM exchange_record WHERE id=?1",
            [&settled.id],
            |row| row.get(0),
        )?;
        assert_eq!(header_after_completion, "{}");
        database.execute(
            "UPDATE exchange_record SET payload=?2 WHERE id=?1",
            rusqlite::params![
                settled.id,
                saved_header.context("retained background exchange header")?
            ],
        )?;
    }
    let saved = broker.store.load_exchange(&settled.id)?.unwrap();
    let call = crate::turn::ToolAddress {
        turn: provider.clone(),
        item_id: item_id.clone(),
    };
    let (_, tool, execution) = saved
        .tool_history_record(&call)
        .expect("original background tool");
    assert_eq!(tool.state(), crate::turn::ToolState::Completed);
    assert_eq!(tool.title, "Final command title");
    assert_eq!(tool.change, changes);
    assert_eq!(execution.descriptor.as_ref(), &descriptor);
    assert_eq!(execution.input, "existing input");
    assert_eq!(tool.output, "ν\n");
    assert_eq!(tool.completed_active_ms, Some(9));
    assert_eq!(saved.metrics.tool_duration_ms, 1);
    assert_eq!(saved.metrics.tool_started_ms, None);
    assert_eq!(saved.metrics.blocked_started_ms, (!indexed).then_some(0));
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &append("late"), &mut event)
            .await
            .is_err()
    );
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &replace("late"), &mut event)
            .await
            .is_err()
    );
    assert_eq!(saved.state(), ExchangeState::Complete);
    assert_eq!(
        serde_json::to_value(broker.store.load_exchange(&current.id)?.unwrap())?,
        current_before
    );
    assert_eq!(event.is_empty(), indexed);
    let unknown = forge_provider_api::ItemId::new("unknown")?;
    assert!(!saved.accepts_settled_tool_update(
        &provider,
        &unknown,
        &completion(ToolOutcome::Succeeded)
    ));
    assert!(!saved.accepts_settled_tool_update(
        &provider,
        &item_id,
        &completion(ToolOutcome::Failed {
            diagnostic: crate::provider::ToolDiagnostic {
                kind: forge_provider_api::ProviderFailureKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new("late contradiction")?
            },
        })
    ));
    Ok(())
}

#[tokio::test]
async fn auto_compaction_requires_fresh_usage_and_runs_once_per_turn() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "data_root":data.path(),"workspace":repository.path(),"client_id":"automatic-compaction",
        "provider":{"kind":"mock","command":[]},"model":"mock-model","effort":"low"
    }))?)?;
    let records = |broker: &HarnessBroker| -> Result<Vec<crate::provider::Compaction>> {
        if !broker.store.uses_event_history() {
            return Ok(broker
                .store
                .list_session_event(&broker.session.id)?
                .into_iter()
                .filter_map(|event| match event.detail {
                    SessionEventKind::Compaction { compaction } => Some(*compaction),
                    _ => None,
                })
                .collect());
        }
        let connection = crate::storage::test::raw_connection(data.path())?;
        let mut statement = connection.prepare(
            "SELECT details FROM session_event AS observed WHERE session_id = ?1 AND exchange_id IS NULL
             AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated')
             AND NOT EXISTS (SELECT 1 FROM session_event AS later WHERE later.session_id = ?1
                AND later.item_id = observed.item_id AND later.event_id > observed.event_id
                AND later.kind IN ('compaction_started', 'compaction_finished', 'compaction_updated'))",
        )?;
        statement
            .query_map([&broker.session.id], |row| row.get::<_, String>(0))?
            .map(|row| Ok(serde_json::from_str(&row?)?))
            .collect()
    };
    let result = broker
        .dispatch(Request {
            id: 1,
            method: "session.prompt.submit".into(),
            params: json!({"text":"First turn"}),
        })
        .await;
    assert!(result.response.error().is_none());
    broker.session.auto_compaction = crate::session::AutoCompaction {
        enabled: true,
        threshold_tokens: 40_000,
    };
    broker.session.context_usage = ContextUsage::reported(50_000, 100_000);
    broker.context_usage_fresh = false;
    broker.auto_compact().await?;
    assert!(records(&broker)?.is_empty());
    broker.context_usage_fresh = true;
    broker.auto_compact().await?;
    let first = records(&broker)?;
    assert_eq!(first.len(), 1);
    assert!(!first[0].manual);
    assert_eq!(first[0].state, crate::provider::CompactionState::Completed);
    broker.session.context_usage = ContextUsage::reported(50_000, 100_000);
    broker.auto_compact().await?;
    assert_eq!(records(&broker)?.len(), 1);
    let result = broker
        .dispatch(Request {
            id: 2,
            method: "session.prompt.submit".into(),
            params: json!({"text":"Second turn"}),
        })
        .await;
    assert!(result.response.error().is_none());
    assert!(
        !broker.context_usage_fresh,
        "new input reused prior-turn context usage"
    );
    assert_eq!(
        records(&broker)?.len(),
        1,
        "a turn without fresh usage triggered compaction"
    );
    broker.session.context_usage = ContextUsage::reported(50_000, 100_000);
    broker.context_usage_fresh = true;
    broker.auto_compact().await?;
    assert_eq!(records(&broker)?.len(), 2);
    let result = broker
        .dispatch(Request {
            id: 3,
            method: "session.prompt.submit".into(),
            params: json!({"text":"Third turn"}),
        })
        .await;
    assert!(result.response.error().is_none());
    assert!(!broker.context_usage_fresh);
    assert_eq!(records(&broker)?.len(), 2);
    broker.store.save_session_event(&SessionEventRecord {
        id: "native-running".into(),
        session_id: broker.session.id.clone(),
        owner: crate::timeline::TimelineOwner::session(&broker.session.id),
        created_at_ms: 1,
        detail: SessionEventKind::Compaction {
            compaction: (crate::provider::Compaction {
                id: "native-running".into(),
                thread_id: crate::provider::ThreadOwner::root(&broker.session.id)
                    .thread_id()
                    .as_str()
                    .to_owned(),
                state: crate::provider::CompactionState::Running,
                manual: false,
                started_at_ms: Some(1),
                completed_at_ms: None,
                result: Default::default(),
            })
            .into(),
        },
    })?;
    broker.session.context_usage = ContextUsage::reported(50_000, 100_000);
    broker.context_usage_fresh = true;
    broker.auto_compact().await?;
    assert_eq!(
        records(&broker)?.len(),
        3,
        "native compaction must exclude another request"
    );
    Ok(())
}

#[test]
fn explicit_session_initialization_validates_before_leasing_and_resumes_exact_id() {
    let workspace = repository();
    let other_workspace = repository();
    let data = tempfile::tempdir().unwrap();
    let mut request = InitializeRequest {
        background: None,
        provider_launch_by_provider: Default::default(),
        config_dir: None,
        data_root: data.path().to_string_lossy().into_owned(),
        permission_file: None,
        workspace: workspace.path().to_string_lossy().into_owned(),
        client_id: "source-client".into(),
        provider: ProviderLaunch {
            kind: forge_providers::registry::nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
            command: vec!["mock".into()],
        },
        model: "mock-model".into(),
        effort: "low".into(),
        session_id: None,
        new_session_name: Some("source".into()),
        goal_max_turns: 20,
        lease_conflict_action: None,
    };
    let mut source =
        HarnessBroker::initialize_with_clock(request.clone(), Box::new(FixedClock(100))).unwrap();
    source.release_lease().unwrap();
    request.client_id = "destination-client".into();
    request.new_session_name = Some(String::new());
    let newest =
        HarnessBroker::initialize_with_clock(request.clone(), Box::new(FixedClock(110))).unwrap();
    assert_ne!(source.session.id, newest.session.id);
    request.new_session_name = None;
    request.session_id = Some(source.session.id.clone());

    let mut incompatible = request.clone();
    incompatible.workspace = other_workspace.path().to_string_lossy().into_owned();
    let failure = HarnessBroker::initialize_with_clock(incompatible, Box::new(FixedClock(120)))
        .err()
        .unwrap();
    assert!(failure.to_string().contains("different workspace"));
    assert!(
        source
            .store
            .load_session(&source.session.id)
            .unwrap()
            .unwrap()
            .lease_owner
            .is_none()
    );

    let mut incompatible = request.clone();
    let alternative = forge_providers::registry::alternate_id(&request.provider.kind)
        .expect("alternate registered provider");
    let registration = forge_providers::registry::resolve(&alternative).unwrap();
    incompatible.provider = ProviderLaunch {
        kind: alternative,
        command: registration
            .command
            .iter()
            .map(|part| (*part).to_owned())
            .collect(),
    };
    let failure = HarnessBroker::initialize_with_clock(incompatible, Box::new(FixedClock(130)))
        .err()
        .unwrap();
    assert!(
        failure
            .to_string()
            .contains("different configured provider")
    );
    assert!(
        source
            .store
            .load_session(&source.session.id)
            .unwrap()
            .unwrap()
            .lease_owner
            .is_none()
    );
    request.workspace = format!("{}//./", request.workspace);
    let resumed = HarnessBroker::initialize_with_clock(request, Box::new(FixedClock(140))).unwrap();
    assert_eq!(resumed.session.id, source.session.id);
    assert_eq!(resumed.session.name, "source");
    assert_eq!(resumed.session.approval_mode, ApprovalMode::Ask);
    assert_eq!(resumed.store.list_session(None).unwrap().len(), 2);
}

#[tokio::test]
async fn forks_a_live_session_without_taking_its_lease() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let initialize = |client_id: &str, lease_conflict_action: Option<String>| InitializeRequest {
        background: None,
        provider_launch_by_provider: Default::default(),
        config_dir: None,
        data_root: data.path().to_string_lossy().into_owned(),
        permission_file: None,
        workspace: repository.path().to_string_lossy().into_owned(),
        client_id: client_id.into(),
        provider: ProviderLaunch {
            kind: forge_providers::registry::nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
            command: vec!["mock".into()],
        },
        model: "mock-model".into(),
        effort: "low".into(),
        session_id: None,
        new_session_name: None,
        goal_max_turns: 20,
        lease_conflict_action,
    };

    let source_request = initialize("source-client", None);
    let runtime = BrokerRuntime::initialize(
        &source_request,
        crate::workspace::resolve(repository.path()).unwrap(),
        Arc::new(forge_git::store::RepositoryStore::default()),
        forge_diff::engine::DiffEngine::new(forge_diff::cache::CacheLimits::default(), 4),
    )
    .unwrap();
    let mut source = HarnessBroker::initialize_with_runtime_and_clock(
        source_request,
        runtime.clone(),
        Box::new(FixedClock(100)),
    )
    .unwrap();
    let source_session_id = source.session.id.clone();
    source
        .dispatch(Request {
            id: 0,
            method: "session.permission.set".into(),
            params: json!({ "change":{"kind":"set_approval","mode":"ask"} }),
        })
        .await;
    let prompt = source
        .dispatch(Request {
            id: 1,
            method: "session.prompt.submit".into(),
            params: json!({ "text": "preserve this interaction" }),
        })
        .await;
    assert!(prompt.response.error().is_none());
    assert!(source.session.native_fork);
    source.session.context_usage = ContextUsage::reported(50, 200);
    source.save_session().unwrap();

    let conflict = match HarnessBroker::initialize_with_clock(
        initialize("fork-client", None),
        Box::new(FixedClock(110)),
    ) {
        Ok(_) => panic!("second controller should encounter the live lease"),
        Err(error) => error,
    };
    let conflict = conflict
        .downcast_ref::<crate::session::SessionLeaseConflict>()
        .expect("structured lease conflict");
    assert_eq!(conflict.session_id, source_session_id);
    assert!(conflict.native_fork);

    let fork_controller = HarnessBroker::initialize_with_clock(
        initialize("fork-client", Some("new".into())),
        Box::new(FixedClock(110)),
    )
    .unwrap();
    if source.uses_event_forks() {
        assert_indexed_live_session_fork(
            &mut source,
            &fork_controller,
            runtime,
            initialize("fork-client", None),
        )
        .await
        .unwrap();
        return;
    }
    let preparation = prepare_provider_fork(
        data.path(),
        "fork-client",
        "mock",
        &fork_controller.capability,
        &fork_controller.session.id,
        &json!({ "session_id": source_session_id, "name": "fork investigation" }),
        crate::broker::ForkOptions {
            target: crate::broker::ForkTarget::Conversation,
            source_is_executing: &|| false,
        },
    )
    .unwrap();
    assert!(matches!(
        preparation.child.provider_fork_state,
        ProviderForkState::Preparing { .. }
    ));
    let provider_request = preparation
        .provider_request
        .expect("an idle source forks its native conversation");
    assert_eq!(provider_request.checkpoint_id.as_deref(), None);
    let child_session_id = preparation.child.id.clone();
    let inherited_source = source
        .snapshot()
        .unwrap()
        .timeline
        .into_iter()
        .filter(|entry| !matches!(entry, TimelineEntry::Status { .. }))
        .map(|entry| serde_json::to_value(entry).unwrap())
        .collect::<Vec<_>>();
    let provider_fork = fork_controller
        .provider
        .thread_fork(provider_request)
        .await
        .unwrap();
    let mut child_initialize = initialize("fork-client", None);
    child_initialize.session_id = Some(child_session_id.clone());
    let mut child_controller = HarnessBroker::initialize_with_clock(
        child_initialize,
        Box::new(FixedClock(preparation.child.created_at_ms + 1)),
    )
    .unwrap();
    let ready_event = child_controller
        .complete_provider_fork(Ok(provider_fork))
        .unwrap();
    assert_eq!(ready_event.event, "session_fork_ready");
    let snapshot = serde_json::to_value(child_controller.snapshot().unwrap()).unwrap();
    assert_ne!(snapshot["session"]["id"], source_session_id);
    assert_eq!(snapshot["session"]["name"], "fork investigation");
    assert_eq!(snapshot["session"]["approval_mode"], "ask");
    assert_eq!(snapshot["session"]["provider_fork_state"]["state"], "ready");
    assert_eq!(snapshot["session"]["context_usage"]["used"], 50);
    assert_eq!(snapshot["session"]["context_usage"]["size"], 200);
    assert_eq!(
        snapshot["session"]["context_usage"]["remaining_percent"],
        75
    );
    assert!(snapshot.get("exchange").is_none() && snapshot.get("timeline").is_none());
    let timeline = child_controller.snapshot().unwrap().timeline;
    assert_eq!(timeline.len(), inherited_source.len() + 2);
    let inherited = timeline
        .iter()
        .filter_map(|entry| match entry {
            TimelineEntry::Inherited { entry, .. } => Some(serde_json::to_value(entry).unwrap()),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(inherited, inherited_source);
    assert!(
        inherited
            .iter()
            .any(|entry| entry["exchange"]["prompt"] == "preserve this interaction")
    );
    assert!(
        child_controller
            .store
            .list_exchange(&child_session_id)
            .unwrap()
            .is_empty()
    );
    assert!(
        child_controller
            .task_controller
            .current()
            .unwrap()
            .is_none()
    );
    assert!(matches!(
        &timeline[inherited.len()],
        TimelineEntry::SessionEvent { .. }
    ));
    assert!(matches!(
        timeline.last().unwrap(),
        TimelineEntry::Status {
            status: SessionPhase::Idle,
            ..
        }
    ));
    let failed_preparation = prepare_provider_fork(
        data.path(),
        "fork-client",
        "mock",
        &fork_controller.capability,
        &fork_controller.session.id,
        &json!({ "session_id": source_session_id }),
        crate::broker::ForkOptions {
            target: crate::broker::ForkTarget::Conversation,
            source_is_executing: &|| false,
        },
    )
    .unwrap();
    let mut failed_initialize = initialize("fork-client", None);
    failed_initialize.session_id = Some(failed_preparation.child.id);
    let mut failed_controller =
        HarnessBroker::initialize_with_clock(failed_initialize, Box::new(FixedClock(130))).unwrap();
    let failed_event = failed_controller
        .complete_provider_fork(Err("native fork failed".into()))
        .unwrap();
    assert_eq!(failed_event.event, "session_fork_failed");
    assert!(matches!(
        failed_controller.provider_fork_state(),
        ProviderForkState::Failed { message, .. } if message == "native fork failed"
    ));
    assert!(
        failed_controller
            .snapshot()
            .unwrap()
            .timeline
            .iter()
            .any(|entry| matches!(entry, TimelineEntry::Inherited { .. }))
    );

    let later_source = source
        .dispatch(Request {
            id: 2,
            method: "session.prompt.submit".into(),
            params: json!({ "text": "source-only later message" }),
        })
        .await;
    assert!(later_source.response.error().is_none());
    let child_prompt = child_controller
        .dispatch(Request {
            id: 3,
            method: "session.prompt.submit".into(),
            params: json!({ "text": "child-only new message" }),
        })
        .await;
    assert!(child_prompt.response.error().is_none());
    let child_timeline = child_controller.snapshot().unwrap().timeline;
    let child_inherited = child_timeline
        .iter()
        .filter_map(|entry| match entry {
            TimelineEntry::Inherited { entry, .. } => Some(serde_json::to_value(entry).unwrap()),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(child_inherited, inherited_source);
    assert!(child_timeline.iter().skip(inherited_source.len() + 1).any(
        |entry| matches!(entry, TimelineEntry::Exchange { exchange, .. }
            if exchange.prompt == "child-only new message")
    ));
    let preview = source
        .dispatch(Request {
            id: 4,
            method: "session.preview".into(),
            params: json!({ "session_id": child_session_id }),
        })
        .await;
    assert!(preview.response.error().is_none());
    assert!(
        serde_json::to_string(preview.response.result().unwrap())
            .unwrap()
            .contains("preserve this interaction")
    );

    let grandchild = prepare_provider_fork(
        data.path(),
        "fork-client",
        "mock",
        &child_controller.capability,
        &child_session_id,
        &json!({ "session_id": child_session_id }),
        crate::broker::ForkOptions {
            target: crate::broker::ForkTarget::Conversation,
            source_is_executing: &|| false,
        },
    )
    .unwrap();
    let grandchild_history = child_controller
        .store
        .with_fork_history(
            &grandchild.child.id,
            Vec::new(),
            &child_controller.plan_file,
        )
        .unwrap();
    assert_eq!(grandchild_history.len(), child_timeline.len() - 1);
    for (inherited, source) in grandchild_history.iter().zip(&child_timeline) {
        let TimelineEntry::Inherited { entry, .. } = inherited else {
            panic!("grandchild history must be presentation-only");
        };
        assert!(!matches!(entry.as_ref(), TimelineEntry::Inherited { .. }));
        let source = match source {
            TimelineEntry::Inherited { entry, .. } => entry.as_ref(),
            source => source,
        };
        assert_eq!(
            serde_json::to_value(entry).unwrap(),
            serde_json::to_value(source).unwrap()
        );
    }
    let persisted_source = child_controller
        .store
        .load_session(&source_session_id)
        .unwrap()
        .expect("source session");
    assert_eq!(
        persisted_source.lease_owner.as_deref(),
        Some("source-client")
    );
}

async fn assert_indexed_live_session_fork(
    source: &mut HarnessBroker,
    fork_controller: &HarnessBroker,
    runtime: Arc<BrokerRuntime>,
    child_request: InitializeRequest,
) -> Result<()> {
    use forge_buffer::{block::BufferBlock, width::WidthProfile};

    let source_id = source.session.id.clone();
    let root = source.data_root.clone();
    let blocks = |store: &SqliteStore, session: &str| -> Result<Vec<BufferBlock>> {
        Ok(store
            .indexed_transcript_summaries(session, &WidthProfile::default())?
            .context("missing indexed transcript")?
            .entries
            .into_iter()
            .flat_map(|entry| entry.entry.block)
            .collect())
    };
    let origin = |store: &SqliteStore, session: &str, parent: &str| -> Result<()> {
        let page = store
            .indexed_transcript_summaries(session, &WidthProfile::default())?
            .context("missing indexed transcript")?;
        let [marker] = page.entries.as_slice() else {
            anyhow::bail!("the child transcript should only contain its origin");
        };
        assert!(
            marker
                .entry
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .any(|row| row.contains("Forked from"))
        );
        assert!(marker.action.values().any(|action| matches!(
            action, crate::buffer::projection::TranscriptAction::Session { session_id }
                if session_id == parent
        )));
        Ok(())
    };
    let prepare = |from: &str, name: Option<&str>| -> Result<_> {
        let mut store = crate::storage::writer::HistoryWriter::lease_for(&root)?;
        let params = json!({"session_id": from, "name": name});
        let (preparation, reservation) = HarnessBroker::prepare_event_fork(
            &mut store,
            "mock",
            &fork_controller.capability,
            &fork_controller.session.id,
            &params,
            (ForkTarget::Conversation, None, None),
        )?;
        assert!(
            reservation.is_none(),
            "settled turn has an exact native checkpoint"
        );
        Ok(preparation)
    };
    let initialize_child = |id: &str, at: i64| {
        let mut request = child_request.clone();
        request.session_id = Some(id.into());
        HarnessBroker::initialize_with_runtime_and_clock(
            request,
            runtime.clone(),
            Box::new(FixedClock(at)),
        )
    };
    let source_blocks = blocks(&source.store, &source_id)?;
    let opening = source_blocks
        .iter()
        .find(|block| {
            block.metadata.transcript_exchange.is_some()
                && block
                    .text
                    .rows()
                    .any(|row| row.contains("preserve this interaction"))
        })
        .context("missing source exchange opening")?
        .id
        .clone();
    let preparation = prepare(&source_id, Some("fork investigation"))?;
    let ProviderForkState::Preparing { point, .. } = &preparation.child.provider_fork_state else {
        anyhow::bail!("indexed fork must prepare from the source finish");
    };
    let expected_checkpoint = source
        .store
        .load_session(&source_id)?
        .context("missing source")?
        .provider_checkpoint_id
        .context("missing source checkpoint")?;
    assert_eq!(
        point.checkpoint_id.as_deref(),
        Some(expected_checkpoint.as_str())
    );
    let request = preparation
        .provider_request
        .context("missing indexed provider fork request")?;
    assert_eq!(
        request.checkpoint_id.as_deref(),
        Some(expected_checkpoint.as_str())
    );
    let provider_fork = source.provider.thread_fork(request).await?;
    let child_id = preparation.child.id;
    let mut child = initialize_child(&child_id, preparation.child.created_at_ms + 1)?;
    assert_eq!(
        child.complete_provider_fork(Ok(provider_fork))?.event,
        "session_fork_ready"
    );
    let snapshot = child.snapshot()?;
    assert_ne!(snapshot.session.id, source_id);
    assert_eq!(snapshot.session.name, "fork investigation");
    assert_eq!(snapshot.session.approval_mode, ApprovalMode::Ask);
    assert_eq!(
        snapshot.session.provider_fork_state,
        ProviderForkState::Ready
    );
    assert_eq!(snapshot.status, SessionPhase::Idle);
    assert!(snapshot.session.context_usage.is_none());
    assert!(snapshot.session.active_task.is_none());
    let payload = serde_json::to_value(snapshot)?;
    assert!(payload.get("exchange").is_none() && payload.get("timeline").is_none());
    assert!(child.store.list_exchange(&child_id)?.is_empty());
    assert!(child.task_controller.current()?.is_none());

    origin(&child.store, &child_id, &source_id)?;

    let failed_preparation = prepare(&source_id, None)?;
    let failed_id = failed_preparation.child.id;
    let mut failed = initialize_child(&failed_id, failed_preparation.child.created_at_ms + 1)?;
    assert_eq!(
        failed
            .complete_provider_fork(Err("native fork failed".into()))?
            .event,
        "session_fork_failed"
    );
    assert!(
        matches!(failed.provider_fork_state(), ProviderForkState::Failed { message, .. } if message == "native fork failed")
    );
    origin(&failed.store, &failed_id, &source_id)?;

    for (broker, text) in [
        (&mut *source, "source-only later message"),
        (&mut child, "child-only new message"),
    ] {
        let reply = broker
            .dispatch(Request {
                id: 2,
                method: "session.prompt.submit".into(),
                params: json!({"text": text}),
            })
            .await;
        assert!(
            reply.response.error().is_none(),
            "{:?}",
            reply.response.error()
        );
    }
    let after_child = blocks(&child.store, &child_id)?;
    assert!(after_child.iter().all(|block| block.id != opening));
    assert!(after_child.iter().any(|block| {
        block.metadata.transcript_exchange.is_some()
            && block
                .text
                .rows()
                .any(|row| row.contains("child-only new message"))
    }));
    assert!(after_child.iter().all(|block| {
        block
            .text
            .rows()
            .all(|row| !row.contains("source-only later message"))
    }));
    let preview = source
        .dispatch(Request {
            id: 4,
            method: "session.preview".into(),
            params: json!({"session_id": child_id}),
        })
        .await;
    assert!(preview.response.error().is_none());
    let preview = serde_json::to_string(
        preview
            .response
            .result()
            .context("missing indexed preview")?,
    )?;
    assert!(preview.contains("child-only new message"), "{preview}");
    assert!(!preview.contains("source-only later message"), "{preview}");

    let grandchild = prepare(&child_id, None)?;
    origin(&child.store, &grandchild.child.id, &child_id)?;
    let stored_source = source
        .store
        .load_session(&source_id)?
        .context("missing live source")?;
    assert_eq!(stored_source.lease_owner.as_deref(), Some("source-client"));
    let conflict = child
        .store
        .acquire_session_lease(&source_id, &child.client_id)
        .err()
        .context("the child unexpectedly acquired its source's live lease")?;
    let conflict = conflict
        .downcast_ref::<crate::session::SessionLeaseConflict>()
        .context("expected a structured conflict for the live source")?;
    assert_eq!(conflict.session_id, source_id);
    assert!(conflict.native_fork);
    Ok(())
}

/// Advance one millisecond per reading. The timeline orders entries by creation time and then
/// by random identity, so exchanges created at one fixed instant have no stable order.
struct AdvancingClock(std::sync::atomic::AtomicI64);
impl Clock for AdvancingClock {
    fn now_ms(&self) -> i64 {
        self.0.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }
}

/// A preview is read to see where a session stopped, so a long session keeps its final rows.
#[tokio::test]
async fn session_preview_keeps_the_final_rows_of_a_long_session() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "preview-client".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(AdvancingClock(std::sync::atomic::AtomicI64::new(100))),
    )
    .unwrap();
    for (id, label) in [(1, "earlier"), (2, "latest")] {
        let text = (1..=150)
            .map(|row| {
                if label == "latest" && row == 149 {
                    "latest row 149 **highlighted reply**".to_owned()
                } else {
                    format!("{label} row {row}")
                }
            })
            .collect::<Vec<_>>()
            .join("\n");
        let prompt = broker
            .dispatch(Request {
                id,
                method: "session.prompt.submit".into(),
                params: json!({ "text": text }),
            })
            .await;
        assert!(prompt.response.error().is_none());
    }
    // The preview reads through its own connection. A direct statement on the broker's handle
    // waits for that handle's write-behind saves, so both exchanges are committed before it.
    assert_eq!(
        broker
            .store
            .list_exchange(&broker.session.id)
            .unwrap()
            .len(),
        2
    );
    let preview = broker
        .dispatch(Request {
            id: 3,
            method: "session.preview".into(),
            params: json!({ "session_id": broker.session.id }),
        })
        .await;
    assert!(preview.response.error().is_none());
    let lines = preview.response.result().unwrap()["lines"]
        .as_array()
        .unwrap()
        .iter()
        .map(|line| line.as_str().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(lines.len(), 200);
    let decoration: Vec<forge_buffer::block::Decoration> =
        serde_json::from_value(preview.response.result().unwrap()["decoration"].clone()).unwrap();
    assert!(decoration.iter().any(|span| {
        let start = span.range.start;
        let end = span.range.end;
        span.capture == "@markup.strong"
            && start.row == end.row
            && lines[start.row].get(start.column..end.column) == Some("highlighted reply")
    }));
    // The mock reply repeats its prompt, so the reply's first row places the final row in it.
    assert!(
        lines
            .iter()
            .any(|line| line.contains("Mock response: latest row 1")),
        "the preview omits the final reply: {:?}",
        &lines[lines.len() - 3..]
    );
    assert_eq!(lines.last(), Some(&"latest row 150"));
    assert!(
        !lines.iter().any(|line| line.ends_with("earlier row 1")),
        "the preview spent its rows on the start of the session"
    );
}

#[test]
fn session_preview_clips_highlight_ranges_at_utf8_boundaries() -> Result<()> {
    use forge_buffer::{
        block::{BlockMetadata, BufferBlock, Decoration, TextPosition, TextRange},
        identity::BlockId,
        text::BufferText,
    };

    let line = "λ".repeat(1001);
    let mut lines = vec!["retained"; 201];
    lines[0] = "discarded";
    lines[200] = &line;
    let entry = crate::buffer::document::TranscriptEntry {
        id: "entry".into(),
        block: vec![BufferBlock {
            id: BlockId("preview".into()),
            text: BufferText::from_rows(&lines)?,
            metadata: BlockMetadata {
                decoration: vec![Decoration {
                    range: TextRange {
                        start: TextPosition { row: 0, column: 2 },
                        end: TextPosition {
                            row: 200,
                            column: line.len(),
                        },
                    },
                    capture: "ForgeHarnessPrompt".into(),
                    priority: 100,
                }],
                ..Default::default()
            },
        }],
    };
    let preview = preview_projected_rows([Ok(entry)])?;
    assert_eq!(preview.lines.len(), 200);
    assert_eq!(preview.lines[0], "retained");
    assert_eq!(preview.lines[199], "λ".repeat(1000));
    assert_eq!(
        preview.decoration[0].range,
        TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: 199,
                column: preview.lines[199].len(),
            },
        }
    );
    Ok(())
}

/// Preview a running exchange as recovery will settle it once nobody owns its session.
///
/// A killed editor and host leave the exchange `Running` in storage, and only the next owner's
/// recovery records it as interrupted at its last observed time. The preview reads storage
/// without an owner, so it showed `Thinking` with a figure measured to the preview instant. A
/// session that a live owner still holds shows its stored state.
#[tokio::test]
async fn session_preview_shows_an_unowned_running_exchange_as_interrupted() {
    use forge_provider_api::{TurnEvent, turn::TurnStarted};

    let repository = git_repository();
    let data = tempfile::tempdir().unwrap();
    let initialize = |client: &str| InitializeRequest {
        background: None,
        provider_launch_by_provider: Default::default(),
        config_dir: None,
        data_root: data.path().to_string_lossy().into_owned(),
        permission_file: None,
        workspace: repository.path().to_string_lossy().into_owned(),
        client_id: client.into(),
        provider: ProviderLaunch {
            kind: forge_providers::registry::nonselectable_id()
                .expect("registry supplies a nonselectable fixture identity"),
            command: vec!["mock".into()],
        },
        model: "mock-model".into(),
        effort: "low".into(),
        session_id: None,
        new_session_name: Some(client.into()),
        goal_max_turns: 20,
        lease_conflict_action: None,
    };
    let mut killed = HarnessBroker::initialize_with_clock(
        initialize("killed-client"),
        Box::new(AdvancingClock(std::sync::atomic::AtomicI64::new(100))),
    )
    .unwrap();
    let mut exchange = completed_interaction("killed", &killed.session.id, Vec::new());
    exchange.phase = crate::exchange::ExchangePhase::Running;
    exchange.resume(50).unwrap();
    let address = crate::turn::test_support::address(&exchange, "turn");
    // The killed owner captured a baseline; only the next owner captures the closing checkpoint.
    if killed.store.uses_event_history() {
        let baseline = killed
            .checkpoint
            .as_ref()
            .expect("Git preview workspace")
            .capture(
                &killed.store.objects,
                &killed.repositories,
                &killed.session.id,
                50,
            )
            .await
            .unwrap();
        killed.store.save_event_exchange_opening(&exchange).unwrap();
        let check_owner = "preview:check";
        exchange.checkpoint_before = Some(
            killed
                .store
                .save_initial_checkpoint(&baseline, &exchange, check_owner)
                .unwrap(),
        );
        exchange.check_owner = Some(check_owner.into());
        crate::storage::test::seed_event_turn_request(&killed.store, &address.scope, 50).unwrap();
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id,
                    turn_id: address.turn_id,
                    event: TurnEvent::Started(TurnStarted::new(60)),
                },
                60,
                Vec::new(),
            )
            .unwrap()
            .turn_start
            .unwrap();
        exchange.metrics.observed_elapsed_ms = 4_000;
        assert!(
            killed
                .store
                .save_native_turn_start(&exchange, &start)
                .unwrap()
        );
    } else {
        exchange.start_turn(address, 60).unwrap();
        exchange.metrics.observed_elapsed_ms = 4_000;
        exchange.checkpoint_before = Some("baseline".into());
        killed.store.save_exchange(&exchange).unwrap();
    }
    let killed_session = killed.session.id.clone();
    let mut reader = HarnessBroker::initialize_with_clock(
        initialize("reader-client"),
        Box::new(AdvancingClock(std::sync::atomic::AtomicI64::new(200))),
    )
    .unwrap();
    async fn preview(reader: &mut HarnessBroker, session_id: &str, id: u64) -> String {
        let preview = reader
            .dispatch(Request {
                id,
                method: "session.preview".into(),
                params: json!({ "session_id": session_id }),
            })
            .await;
        assert!(preview.response.error().is_none());
        preview.response.result().unwrap()["lines"]
            .as_array()
            .unwrap()
            .iter()
            .map(|line| line.as_str().unwrap().to_owned())
            .collect::<Vec<_>>()
            .join("\n")
    }
    let owned = preview(&mut reader, &killed_session, 1).await;
    assert!(owned.contains("Thinking"), "{owned}");
    assert!(!owned.contains("Interrupted"), "{owned}");
    // Dropping the owner without shutdown releases its process lock and leaves storage as a
    // killed host leaves it.
    drop(killed);
    let unowned = preview(&mut reader, &killed_session, 2).await;
    assert!(unowned.contains("Interrupted 4s"), "{unowned}");
    assert!(!unowned.contains("Thinking"), "{unowned}");
    // Resuming captures the closing checkpoint, so the preview reports no lost edits.
    assert!(!unowned.contains("Edits unavailable"), "{unowned}");
    assert_eq!(
        reader
            .store
            .load_exchange(&exchange.id)
            .unwrap()
            .unwrap()
            .state(),
        ExchangeState::Running,
        "preview settled durable work before an owner reopened it",
    );
}

fn preference_provider() -> anyhow::Result<crate::provider::test_support::ProviderTestSession> {
    use forge_provider_api::{ProviderFailure, ProviderFailureKind, ProviderOperation};
    let descriptor = forge_provider_api::ProviderDescriptor {
        kind: forge_providers::registry::default_id(),
        label: "Preference fixture".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    let fixture = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        |_request, _sink, _start, _cancelled| async {
            Err(crate::provider::ProviderError::Failure(
                ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Rejected),
            ))
        },
    )
    .with_models(vec![
        forge_provider_api::ProviderModel {
            id: "gpt-5.6".into(),
            label: None,
            service_tiers: vec![
                forge_provider_api::ServiceTier::Standard,
                forge_provider_api::ServiceTier::Fast,
                forge_provider_api::ServiceTier::Ultrafast,
            ],
            reasoning: vec!["low".into(), "medium".into(), "high".into()],
            default_reasoning: Some("medium".into()),
            selected_reasoning: None,
            context_window: vec![
                forge_provider_api::ProviderContextWindow {
                    id: "default".into(),
                    token_limit: None,
                },
                forge_provider_api::ProviderContextWindow {
                    id: "long_context".into(),
                    token_limit: None,
                },
            ],
            default_context_window: Some("default".into()),
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        },
        forge_provider_api::ProviderModel {
            id: "gpt-5.4".into(),
            label: None,
            service_tiers: vec![
                forge_provider_api::ServiceTier::Standard,
                forge_provider_api::ServiceTier::Fast,
                forge_provider_api::ServiceTier::Ultrafast,
            ],
            reasoning: vec!["low".into(), "medium".into(), "high".into()],
            default_reasoning: Some("medium".into()),
            selected_reasoning: None,
            context_window: vec![
                forge_provider_api::ProviderContextWindow {
                    id: "default".into(),
                    token_limit: None,
                },
                forge_provider_api::ProviderContextWindow {
                    id: "long_context".into(),
                    token_limit: None,
                },
            ],
            default_context_window: Some("default".into()),
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: false,
        },
    ]);
    crate::provider::test_support::ProviderTestSession::from_native(fixture)
}

#[tokio::test]
async fn carries_preferences_into_a_new_session_and_mode_into_a_resume() {
    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "settings-client".into(),
            provider: crate::provider::test_support::default_launch(),
            model: "default".into(),
            effort: "medium".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(100)),
    )
    .unwrap();
    let preference_provider = self::preference_provider().unwrap();
    broker.provider = preference_provider.provider_handle();
    let selected = broker
        .dispatch(Request {
            id: 0,
            method: "session.permission.set".into(),
            params: json!({ "change":{"kind":"enable_yolo"} }),
        })
        .await;
    assert!(selected.response.error().is_none());
    let configured = broker
        .dispatch(Request {
            id: 1,
            method: "session.configure".into(),
            params: json!({
                "model": "gpt-5.6",
                "effort": "low",
                "context_window": "default",
                "service_tier": "ultrafast"
            }),
        })
        .await;
    assert!(
        configured.response.error().is_none(),
        "{:?}",
        configured.response.error()
    );
    for invalid in [json!("warp"), json!(true), json!(null)] {
        assert!(
            broker
                .configure_session(json!({"service_tier":invalid}))
                .await
                .is_err()
        );
        assert_eq!(
            broker.session.service_tier,
            crate::provider::ServiceTier::Ultrafast
        );
    }
    broker.capability.ultrafast_mode = false;
    assert!(
        broker
            .configure_session(json!({"service_tier":"ultrafast"}))
            .await
            .is_err()
    );
    assert_eq!(
        broker.session.service_tier,
        crate::provider::ServiceTier::Ultrafast
    );
    broker.capability.ultrafast_mode = true;

    broker
        .dispatch(Request {
            id: 11,
            method: "session.configure".into(),
            params: json!({
                "model": "gpt-5.4",
                "effort": "high",
                "context_window": "long_context"
            }),
        })
        .await;
    broker
        .dispatch(Request {
            id: 12,
            method: "session.configure".into(),
            params: json!({
                "model": "gpt-5.6",
                "effort": "low",
                "context_window": "default"
            }),
        })
        .await;
    let preference = broker
        .store
        .load_preference(&broker.session.workspace, &broker.session.provider)
        .unwrap()
        .unwrap();
    assert_eq!(
        preference.model_setting["gpt-5.4"]
            .context_window
            .as_deref(),
        Some("long_context")
    );
    assert_eq!(
        preference.model_setting["gpt-5.6"].reasoning.as_deref(),
        Some("low")
    );
    let created = broker
        .dispatch(Request {
            id: 2,
            method: "session.new".into(),
            params: json!({}),
        })
        .await;
    let session = created.response.result().unwrap()["session"].clone();
    assert_eq!(session["name"], "");
    assert_eq!(session["model"], "gpt-5.6");
    assert_eq!(session["effort"], "low");
    assert_eq!(session["context_window"], "default");
    assert_eq!(session["service_tier"], "ultrafast");
    assert_eq!(session["approval_mode"], "ask");
    drop(broker);
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "settings-client".into(),
            provider: crate::provider::test_support::default_launch(),
            model: "default".into(),
            effort: "medium".into(),
            session_id: Some(session["id"].as_str().expect("child session id").to_owned()),
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(100)),
    )
    .unwrap();
    let preference_provider = self::preference_provider().unwrap();
    broker.provider = preference_provider.provider_handle();
    let selected = broker
        .dispatch(Request {
            id: 21,
            method: "session.permission.set".into(),
            params: json!({ "change":{"kind":"set_approval","mode":"ask"} }),
        })
        .await;
    assert!(selected.response.error().is_none());
    let renamed = broker
        .dispatch(Request {
            id: 3,
            method: "session.rename".into(),
            params: json!({ "session_id": session["id"], "name": "  Architecture review  " }),
        })
        .await;
    assert_eq!(
        renamed.response.result().unwrap()["name"],
        "Architecture review"
    );
    assert!(!renamed.event.iter().any(|event| {
        event.event == "provider_event"
            && event.payload["kind"] == "timeline_session_event"
            && event.payload["data"]["event"]["name"] == "Architecture review"
    }));
    let stale = broker
        .observer
        .rename_session(json!({ "session_id": session["id"],
        "name": "Generated name", "expected_name": "Previous name" }));
    assert!(
        stale
            .unwrap_err()
            .to_string()
            .contains("changed during generation")
    );
    assert_eq!(
        broker
            .store
            .load_session(session["id"].as_str().unwrap())
            .unwrap()
            .unwrap()
            .name,
        "Architecture review"
    );
    drop(broker);

    let resumed_session_id = session["id"].as_str().expect("new session id").to_owned();
    let restarted = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "restarted-settings-client".into(),
            provider: crate::provider::test_support::default_launch(),
            model: "default".into(),
            effort: "medium".into(),
            session_id: Some(resumed_session_id),
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(200)),
    )
    .unwrap();
    assert_eq!(restarted.session.model, "gpt-5.6");
    assert_eq!(restarted.session.effort, "low");
    assert_eq!(
        restarted.session.service_tier,
        crate::provider::ServiceTier::Ultrafast
    );
    assert_eq!(restarted.session.approval_mode, ApprovalMode::Ask);
    if restarted.store.uses_event_history() {
        let transcript = restarted
            .store
            .indexed_transcript_summaries(
                &restarted.session.id,
                &forge_buffer::width::WidthProfile::default(),
            )
            .unwrap()
            .expect("indexed transcript");
        assert!(
            transcript.entries.is_empty(),
            "settings or rename created transcript rows"
        );
    }
    assert!(
        !restarted
            .snapshot()
            .unwrap()
            .timeline
            .iter()
            .any(|entry| matches!(
                entry,
                TimelineEntry::SessionEvent { event, .. }
                    if matches!(
                        &event.detail,
                        SessionEventKind::Renamed { .. }
                    )
            ))
    );
}

#[tokio::test]
async fn resumes_latest_repository_session_after_broker_restart() {
    use forge_provider_api::{TurnEvent, turn::TurnStarted};

    let repository = repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "first-client".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(100)),
    )
    .unwrap();
    let session_id = broker.session.id.clone();
    broker.session = broker
        .store
        .rename_owned_session(
            &broker.session.id,
            &broker.client_id,
            "Persistent analysis",
            None,
            100,
        )
        .unwrap();
    let (mut exchange, _, _) = broker
        .test_stage_interaction_for_turn("interrupted request", true, 100)
        .await
        .unwrap();
    exchange.resume(100).unwrap();
    let indexed = broker.store.uses_event_history();
    let address = crate::turn::test_support::address(&exchange, "unfinished-turn");
    let child_assignment = if indexed {
        broker.store.save_event_exchange_opening(&exchange).unwrap();
        crate::storage::test::seed_event_turn_request(&broker.store, &address.scope, 100).unwrap();
        let start = exchange
            .observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id,
                    turn_id: address.turn_id,
                    event: TurnEvent::Started(TurnStarted::new(100)),
                },
                100,
                Vec::new(),
            )
            .unwrap()
            .turn_start
            .unwrap();
        assert!(
            broker
                .store
                .save_native_turn_start(&exchange, &start)
                .unwrap()
        );
        broker.agent_coordinator.set_enabled(true);
        let work = agent::admit_model_task(
            &mut broker,
            &mut exchange,
            crate::agent::AgentOperation::Spawn(crate::agent::SpawnAgentRequest {
                profile: Some("reviewer".into()),
                access: None,
                text: "Inspect the workspace".into(),
            }),
        )
        .unwrap();
        let mut child = work.agent;
        child.updated_at_ms = broker.session.updated_at_ms + 1;
        broker.store.save_agent_run(&child).unwrap();
        let retained_child = broker.store.load_session(&child.id).unwrap().unwrap();
        assert!(retained_child.updated_at_ms > broker.session.updated_at_ms);
        Some(work.task.id)
    } else {
        exchange.start_turn(address, 100).unwrap();
        broker.store.save_exchange(&exchange).unwrap();
        let child = crate::agent::Agent::pending(&session_id, "reviewer", "review", 100);
        broker.store.save_agent_run(&child).unwrap();
        None
    };
    drop(broker);

    let mut restarted = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "second-client".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "different-model".into(),
            effort: "high".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(200)),
    )
    .unwrap();

    assert_eq!(restarted.session.id, session_id);
    assert_eq!(restarted.session.name, "Persistent analysis");
    assert_eq!(restarted.session.model, "mock-model");
    assert_eq!(restarted.session.effort, "low");
    let retained_exchange;
    let snapshot;
    let recovered = if indexed {
        restarted.settle_recovered_finalization().await;
        let mut exchanges = restarted.store.list_exchange(&session_id).unwrap();
        assert_eq!(exchanges.len(), 1);
        retained_exchange = exchanges.pop().unwrap();
        &retained_exchange
    } else {
        snapshot = restarted.snapshot().unwrap();
        let mut exchanges = snapshot.root_exchanges();
        let recovered = exchanges.next().expect("recovered exchange");
        assert!(exchanges.next().is_none());
        recovered
    };
    assert_eq!(recovered.id, exchange.id);
    assert_eq!(recovered.state(), ExchangeState::Interrupted);
    assert_eq!(recovered.elapsed(90_000), 0);
    assert_eq!(
        recovered.turn[0].state(),
        crate::turn::TurnState::Finished {
            outcome: crate::turn::TurnOutcome::Interrupted,
        }
    );
    if let Some(child_assignment) = child_assignment {
        let tasks = restarted.store.list_agent_task(&session_id).unwrap();
        let [task] = tasks.as_slice() else {
            panic!("expected the original child assignment");
        };
        assert_eq!(task.id, child_assignment);
        assert_eq!(task.parent_exchange_id, recovered.id);
        assert_eq!(task.state, ExchangeState::Interrupted);
        assert!(
            task.parent_reported,
            "the lost parent must not receive a late child report"
        );
    } else {
        let child = restarted
            .store
            .list_agent_run(&session_id)
            .unwrap()
            .pop()
            .unwrap();
        assert_eq!(child.state, crate::agent::AgentState::Closed);
    }
    assert_eq!(
        restarted
            .store
            .list_session(Some(&restarted.session.workspace))
            .unwrap()
            .len(),
        1
    );
}

#[tokio::test]
async fn pauses_an_active_goal_after_a_provider_failure() {
    let repository = git_repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "failure-test".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(200)),
    )
    .unwrap();
    broker.provider = failing_provider_fixture(&broker, repository.path().to_owned());
    let result = broker
        .dispatch(Request {
            id: 1,
            method: "session.goal.set".into(),
            params: json!({ "objective": "finish the work" }),
        })
        .await;
    assert!(result.response.error().is_none());
    assert!(dispatch_pending_task_input(&mut broker).await.is_err());
    assert!(repository.path().join("failed/deep/write.txt").is_file());
    assert_eq!(broker.active_goal().unwrap().state, GoalState::Paused);
    let interaction = broker.store.list_exchange(&broker.session.id).unwrap();
    assert_eq!(interaction.len(), 1);
    assert_eq!(interaction[0].state(), ExchangeState::Failed);
    assert!(interaction[0].checkpoint_after.is_some());
    let diff = if broker.store.uses_event_history() {
        super::change_results_test::retained_checkpoint_diff(
            &broker,
            &broker.store,
            &interaction[0],
        )
        .await
    } else {
        interaction[0]
            .checkpoint_diff_text
            .clone()
            .expect("failed goal checkpoint diff")
    };
    assert!(diff.contains("failed/deep/write.txt"));
}

#[tokio::test]
async fn non_git_exchanges_save_reported_changes_without_initializing_repository() {
    let workspace = tempfile::tempdir().unwrap();
    let data = tempfile::tempdir().unwrap();
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: workspace.path().to_string_lossy().into_owned(),
            client_id: "reported-edits-test".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(300)),
    )
    .unwrap();
    broker.provider = nested_write_provider(&broker, Path::new(&broker.session.workspace));
    let result = broker
        .dispatch(Request {
            id: 1,
            method: "session.prompt.submit".into(),
            params: json!({"text":"create a module"}),
        })
        .await;
    assert!(
        result.response.error().is_none(),
        "{:?}",
        result.response.error()
    );
    let exchanges = broker.store.list_exchange(&broker.session.id).unwrap();
    let exchange = &exchanges[0];
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert!(exchange.checkpoint_before.is_none() && exchange.checkpoint_after.is_none());
    let diff = if broker.store.uses_event_history() {
        reopened_file_change_diff(&broker).await
    } else {
        assert!(exchange.checkpoint_diff_text.is_none());
        assert!(!exchange.attributed_matches_checkpoint);
        exchange
            .attributed_diff_text
            .clone()
            .expect("persisted reported edits")
    };
    assert!(
        diff.contains("seed.txt") && diff.contains("provider edit"),
        "{diff}"
    );
    assert!(
        !diff.contains("apps/new/deep/module/lib.rs"),
        "command edits have no provider provenance"
    );
    assert!(!workspace.path().join(".git").exists());
}

#[tokio::test]
async fn provider_and_command_changes_use_separate_diff_sources() {
    let repository = git_repository();
    std::fs::create_dir_all(repository.path().join(".git/info")).unwrap();
    std::fs::write(repository.path().join(".git/info/exclude"), "target/\n").unwrap();
    let data = tempfile::tempdir().unwrap();
    let mut broker = HarnessBroker::initialize_with_clock(
        InitializeRequest {
            background: None,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data.path().to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.path().to_string_lossy().into_owned(),
            client_id: "interaction-diff-test".into(),
            provider: ProviderLaunch {
                kind: forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
            lease_conflict_action: None,
        },
        Box::new(FixedClock(300)),
    )
    .unwrap();
    broker.provider = nested_write_provider(&broker, Path::new(&broker.session.workspace));
    let result = broker
        .dispatch(Request {
            id: 1,
            method: "session.prompt.submit".into(),
            params: json!({ "text": "create a nested module" }),
        })
        .await;
    assert!(
        result.response.error().is_none(),
        "{:?}",
        result.response.error()
    );
    let interaction = broker.store.list_exchange(&broker.session.id).unwrap();
    assert_eq!(interaction.len(), 1);
    assert_eq!(interaction[0].turn.len(), 1);
    assert_eq!(
        interaction[0].turn[0].messages()[0].text(),
        "Creating the nested module."
    );
    assert_eq!(
        interaction[0]
            .tools_for_turn(interaction[0].turn[0].id())
            .count(),
        2
    );
    let (interaction_diff, attributed_diff) = if broker.store.uses_event_history() {
        (
            super::change_results_test::retained_checkpoint_diff(
                &broker,
                &broker.store,
                &interaction[0],
            )
            .await,
            reopened_file_change_diff(&broker).await,
        )
    } else {
        assert!(!interaction[0].attributed_matches_checkpoint);
        (
            interaction[0]
                .checkpoint_diff_text
                .clone()
                .expect("captured workspace compare"),
            interaction[0]
                .attributed_diff_text
                .clone()
                .expect("attributed interaction diff"),
        )
    };
    assert!(interaction_diff.contains("apps/new/deep/module/lib.rs"));
    assert!(attributed_diff.contains("seed.txt"));
    assert!(!attributed_diff.contains("apps/new/deep/module/lib.rs"));
    assert!(interaction_diff.contains("seed.txt"));
    assert!(!interaction_diff.contains("target/generated/deep/artifact.txt"));
    assert!(
        interaction[0].turn[0]
            .messages()
            .iter()
            .any(|message| message.text() == "The nested module is ready.")
    );
}

async fn reopened_file_change_diff(broker: &HarnessBroker) -> String {
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        node::{NodeDisplay, NodeKind},
        width::WidthProfile,
    };

    let store = SqliteStore::read_only(&broker.data_root).unwrap();
    let document = DocumentId("reopened-file-change".into());
    let view = ViewId("reopened-file-change-view".into());
    let width = WidthProfile::default();
    let mut presentation =
        crate::buffer::session::SessionPresentation::new(broker.session.id.clone());
    let opened = presentation
        .open_with_history(&store, document.clone(), view.clone(), width.clone())
        .unwrap();
    let mut snapshot = opened.transcript;
    let mut sequence = 0;
    let mut expanded = std::collections::HashSet::new();
    let mut expanded_edits = false;
    while let Some(node) = snapshot.block.iter().find_map(|block| {
        let node = block.metadata.node.as_ref()?;
        let activity = matches!(
            node.kind,
            NodeKind::Exchange | NodeKind::Thought | NodeKind::ToolGroup
        );
        let provider_edits = node.kind == NodeKind::Changes
            && block
                .text
                .rows()
                .any(|row| row.starts_with("▸ Edits · ") && row.contains(" operation"));
        ((activity || provider_edits)
            && node.display != NodeDisplay::Full
            && expanded.insert(node.id.0.clone()))
        .then_some(node)
    }) {
        sequence += 1;
        presentation
            .dispatch(
                serde_json::from_value(json!({
                    "operation": "node", "document": document, "view": view, "sequence": sequence,
                    "node": node.id, "generation": node.generation,
                    "action": "set_expansion", "expanded": true, "rows": 64, "width": width,
                }))
                .unwrap(),
            )
            .unwrap();
        expanded_edits |= node.kind == NodeKind::Changes;
        snapshot = presentation.snapshot(&document).unwrap();
    }
    assert!(
        expanded_edits,
        "reopened activity has no provider Edits group"
    );
    assert!(
        !snapshot
            .block
            .iter()
            .any(|block| block.text.rows().any(|row| row.contains("provider edit")))
    );
    let presentation = Arc::new(std::sync::Mutex::new(presentation));
    for (kind, label, missing) in [
        (
            NodeKind::Changes,
            "Changed 1 file",
            "reopened transcript has no provider FileChange patch action",
        ),
        (
            NodeKind::File,
            "seed.txt",
            "provider patch omitted its saved file",
        ),
    ] {
        sequence += 1;
        let snapshot = presentation.lock().unwrap().snapshot(&document).unwrap();
        let node = snapshot
            .block
            .iter()
            .find_map(|block| {
                block.metadata.node.as_ref().filter(|node| {
                    node.kind == kind && block.text.rows().any(|row| row.contains(label))
                })
            })
            .expect(missing);
        let request = serde_json::from_value(json!({
            "operation": "node", "document": document, "view": view, "sequence": sequence,
            "node": node.id, "generation": node.generation,
            "action": "set_expansion", "expanded": true, "rows": 64, "width": width,
        }))
        .unwrap();
        crate::buffer::session::diff_view::update(
            presentation.clone(),
            &request,
            broker.data_root.clone(),
            broker.diff.clone(),
            forge_diff::syntax::SyntaxEngine::new(broker.diff.analysis_pool()),
            broker.repositories.clone(),
        )
        .await
        .unwrap()
        .expect("saved provider FileChange patch is expandable");
    }
    let expanded = presentation.lock().unwrap().snapshot(&document).unwrap();
    expanded
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n")
}

/// Review edits have one recorder, the task command owner, so the delivery record and the
/// retirement at the next model revision see every edit. The broker refuses the edit methods
/// instead of recording edits on its own.
#[tokio::test]
async fn broker_refuses_review_edits_outside_the_task_command_owner() -> Result<()> {
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "data_root":data.path(),"workspace":repository.path(),"client_id":"review-edit-owner",
        "provider":{"kind":"mock","command":[]},"model":"mock-model","effort":"low"
    }))?)?;
    for (id, method) in [
        (1, "session.plan.entity.rename"),
        (2, "session.plan.test.delete"),
        (3, "session.plan.check.update"),
    ] {
        let result = broker
            .dispatch(Request {
                id,
                method: method.into(),
                params: json!({"plan_id":"plan","digest":"digest","expected_version":1,
                    "entity_name":"Old","name":"New","tests":[],"enabled":{}}),
            })
            .await;
        let error = result
            .response
            .error()
            .expect("the broker accepted a review edit");
        assert!(
            error.message.contains("task command owner"),
            "{method}: {}",
            error.message
        );
    }
    Ok(())
}
