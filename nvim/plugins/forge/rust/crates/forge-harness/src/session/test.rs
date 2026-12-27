use super::*;
use crate::session::initialize_request::{default_goal_max_turns, default_selection};
use crate::session::provider::ProviderLaunch;
use crate::session::timeline::ViewRequest;
use forge_buffer::identity::{DocumentId, ViewId};
use forge_buffer::node::NodeKind;
use forge_buffer::width::WidthProfile;
use forge_transcript::nodes::{NodeAction, NodeRequest};

mod input;
mod opening;
mod test_support;
mod turn_start;

pub(super) use test_support::{fixture_state, repository};
pub(crate) use test_support::{git_repository, initialize};

pub(super) struct FixedClock(pub(super) i64);

impl Clock for FixedClock {
    fn now_ms(&self) -> i64 {
        self.0
    }
}

pub(crate) fn wait_for_input(live: &mut Session, exchange: &Exchange) -> Result<()> {
    let mut active = super::exchange::open_exchange::new_active_exchange(live, exchange)?;
    active.attach(Arc::new(exchange.clone()));
    super::exchange::timeline_updates::update_shared_exchange(live, active.shared_mut())?;
    super::exchange::open_exchange::wait_for_next_turn(live, &mut active)?;
    live.exchange = Some(active);
    Ok(())
}

/// Borrow the session's connection for connection-local SQL instrumentation.
pub(crate) fn fixture_connection(live: &Session) -> &rusqlite::Connection {
    crate::history::test::fixture_connection(&live.store)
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
        check_scope_id: None,
        input_message_id: None,
        provider_retry: None,
        agent_id: forge_thread_identity::primary_agent_id(session_id),
        id: id.into(),
        session_id: session_id.into(),
        ordinal: 1,
        prompt: "test interaction".into(),
        opening: crate::session::ExchangeOpening::user_text("test interaction".into()),

        phase: crate::session::ExchangePhase::fixture(ExchangeState::Complete, Some(2), None),
        checkpoint_before: None,
        checkpoint_after: None,
        checkpoint_diff_text: None,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: false,
        turn: Vec::new(),
        turn_by_invocation: Default::default(),
        created_at_ms: 1,
        entry: Default::default(),
        tool_counter: Default::default(),
        content_index: Default::default(),
        node_list: node_list.into(),
        metrics: crate::session::ExchangeMetrics::default(),
        comment: Vec::new(),
        closed_input_consumption: Vec::new(),

        awaiting_input: false,
        clock: crate::session::ExchangeClock::Paused { elapsed_ms: 1 },
    };
    exchange.index_content();
    exchange
}

fn deny_all_sqlite(context: rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization {
    use rusqlite::hooks::{AuthAction, Authorization};

    match context.action {
        AuthAction::Select
        | AuthAction::Insert { .. }
        | AuthAction::Update { .. }
        | AuthAction::Delete { .. } => Authorization::Deny,
        _ => Authorization::Allow,
    }
}

fn expand_live_tool(
    timeline: &std::sync::Mutex<SessionTimeline>,
    document: &DocumentId,
    view: &ViewId,
    width: &WidthProfile,
) -> Result<()> {
    for (sequence, kind) in [
        (1, NodeKind::Exchange),
        (2, NodeKind::Thought),
        (3, NodeKind::ToolGroup),
        (4, NodeKind::Tool),
    ] {
        let snapshot = {
            let mut timeline = timeline.lock().unwrap();
            timeline.flush_document()?;
            timeline.snapshot(document)?
        };
        let node = snapshot
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == kind);
        if let Some(node) = node {
            SessionTimeline::apply_request(
                timeline,
                ViewRequest::Node {
                    request: NodeRequest {
                        document: document.clone(),
                        view: view.clone(),
                        sequence,
                        node: node.id.0.clone(),
                        generation: node.generation,
                        action: NodeAction::SetExpansion { expanded: true },
                        rows: 20,
                        width: width.clone(),
                    },
                },
            )?;
        } else if kind == NodeKind::Tool {
            crate::error::bail!("missing live tool heading");
        }
    }
    Ok(())
}

fn live_transcript_text(timeline: &mut SessionTimeline, document: &DocumentId) -> Result<String> {
    let snapshot = timeline.snapshot(document)?;
    timeline.sync(document, snapshot.revision)?;
    Ok(timeline
        .snapshot(document)?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n"))
}

#[test]
fn native_notice_preserves_category_and_severity() {
    use forge_provider_api::{
        AdapterActivity, ProviderErrorKind, ProviderNoticeSeverity, ProviderWarning,
        ProviderWarningKind, SanitizedMessage, WarningScope,
    };
    for severity in [
        ProviderNoticeSeverity::Info,
        ProviderNoticeSeverity::Warning,
        ProviderNoticeSeverity::Error,
    ] {
        let warning = AdapterActivity::Warning(ProviderWarning {
            severity,
            scope: WarningScope::Provider,
            kind: ProviderWarningKind::NativeNotice {
                category: ProviderErrorKind::Policy,
            },
            message: SanitizedMessage::new("Access policy updated").unwrap(),
        });
        let event = crate::session::provider::test_support::native_event(
            forge_provider_api::EventScope::Binding {
                thread_id: forge_provider_api::testing::root_thread("catalog"),
            },
            warning.into(),
        );
        let update = SessionUpdate::from_provider_event(&event).expect("diagnostic");
        let EditorUpdate::Event(event) = update.editor_update("catalog").unwrap() else {
            panic!("a diagnostic is an ordered event");
        };
        let payload: serde_json::Value = event.decode_payload().unwrap();
        assert_eq!(payload["data"]["kind"], "policy");
        assert_eq!(
            payload["data"]["severity"],
            serde_json::to_value(severity).unwrap()
        );
    }
}

#[test]
fn live_exchange_performs_zero_mid_exchange_sqlite_commits_and_flushes_at_settlement() -> Result<()>
{
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, FinishedItem, InspectableArguments, ItemEvent, ItemId,
        ItemStart, MessageClassification, MessageItemEvent, MessageOutcome, MessageSnapshot,
        TextUpdate, ToolDescriptor, ToolItemEvent, ToolOutcome, ToolSnapshot, TurnEvent,
        TurnResult, UserMessageStart,
        turn::{TurnEndReason, TurnStarted},
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut live = fixture_state(workspace.path(), data.path());
    live.clock = Arc::new(FixedClock(80));
    let mut exchange = crate::history::test::running_exchange("view-live");
    exchange.session_id.clone_from(&live.info.id);
    exchange.agent_id.clone_from(&live.info.primary_agent_id);
    exchange.resume(30)?;
    live.store
        .save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = crate::history::test::allocate_fixture_turn(&live.store, &exchange, 30)?;
    super::exchange::timeline_updates::reconcile_timeline(&live)?;
    super::exchange::timeline_updates::update_live_exchange(&live, exchange.clone())?;

    let mut active = super::exchange::open_exchange::new_active_exchange(&live, &exchange)?;
    active.can_restore_prompt = true;
    active.attach(Arc::new(exchange));
    // Deny ALL SQLite reads and writes across the entire live turn lifecycle.
    let writer = crate::history::writer::HistoryWriter::for_root(data.path())?;
    let changes_before = writer.connection()?.total_changes();
    {
        let connection = writer.connection()?;
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(deny_all_sqlite))?;
    }
    fixture_connection(&live).flush_prepared_statement_cache();
    fixture_connection(&live).authorizer(Some(deny_all_sqlite))?;

    let document = DocumentId("trail-log".into());
    let view = ViewId("trail-map".into());
    let mut width = WidthProfile::default();
    live.view
        .timeline
        .lock()
        .unwrap()
        .open(document.clone(), view.clone(), width.clone())?;

    let native =
        |event| crate::session::provider::test_support::native_event(address.scope.clone(), event);
    let item = |item_id: &ItemId, event| {
        native(ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        })
    };

    let pause = || {
        native(ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Status(Some(
                forge_provider_api::SanitizedMessage::new("Waiting for capacity").unwrap(),
            )),
        })
    };
    assert!(matches!(
        super::provider_events::apply_exchange_content(&mut live, &mut active, pause(), None, &[])?
            .as_slice(),
        [SessionUpdate::TurnStatus { message: Some(_) }]
    ));
    assert!(!active.record().has_turn(&address));

    // 1. Root turn start
    super::provider_events::apply_exchange_content(&mut live,
        &mut active,
        native(ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(35)),
        }),
        None,
        &[],
    )?;

    let mut statuses = super::provider_events::apply_exchange_content(&mut live, &mut active, pause(), None, &[])?;
    assert!(matches!(
        statuses.as_slice(),
        [SessionUpdate::TurnStatus { .. }]
    ));

    // 2. Tool start, execution, output, completion
    let tool_id = ItemId::new("trail-check")?;
    let call = forge_exchange::turn::ToolAddress {
        turn: address.clone(),
        item_id: tool_id.clone(),
    };
    let exchange_ptr = std::ptr::from_ref(active.record());
    for event in [
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "exec".into(),
            title: "Run check".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        })),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
    ] {
        let updates = super::provider_events::apply_exchange_content(&mut live, &mut active, item(&tool_id, event), None, &[])?;
        statuses.extend(
            updates
                .into_iter()
                .filter(|update| matches!(update, SessionUpdate::TurnStatus { .. })),
        );
    }
    expand_live_tool(&live.view.timeline, &document, &view, &width)?;
    let tool_output = |update| {
        item(
            &tool_id,
            ItemEvent::Tool {
                event: ToolItemEvent::Output(update),
            },
        )
    };
    super::provider_events::apply_exchange_content(&mut live,
        &mut active,
        tool_output(TextUpdate::Append("prefix λ".into())),
        None,
        &[],
    )?;
    {
        let mut timeline = live.view.timeline.lock().unwrap();
        let text = live_transcript_text(&mut timeline, &document)?;
        assert_eq!(text.matches("prefix λ").count(), 1, "{text}");

        width.columns += 10;
        drop(timeline);
        SessionTimeline::apply_request(
            &live.view.timeline,
            ViewRequest::Resize {
                document: document.clone(),
                view: view.clone(),
                width: width.clone(),
            },
        )?;
        let mut timeline = live.view.timeline.lock().unwrap();
        let text = live_transcript_text(&mut timeline, &document)?;
        assert_eq!(text.matches("prefix λ").count(), 1, "{text}");
        assert!(std::ptr::eq(
            timeline
                .exchange(&active.record().id)
                .context("live exchange")?,
            exchange_ptr,
        ));
        assert!(std::ptr::eq(active.record(), exchange_ptr));
    }
    super::provider_events::apply_exchange_content(&mut live,
        &mut active,
        tool_output(TextUpdate::Replace("replacement".into())),
        None,
        &[],
    )?;
    {
        let mut timeline = live.view.timeline.lock().unwrap();
        let text = live_transcript_text(&mut timeline, &document)?;
        assert_eq!(text.matches("replacement").count(), 1, "{text}");
        assert!(!text.contains("prefix λ"), "{text}");

        timeline.close(&document)?;
        timeline.open(document.clone(), view.clone(), width.clone())?;
    }
    expand_live_tool(&live.view.timeline, &document, &view, &width)?;

    // A waiting exchange still receives output from its original tool without copying the body.
    super::exchange::open_exchange::wait_for_next_turn(&live, &mut active)?;
    live.exchange = Some(active);
    super::provider_events::apply_session_event(&mut live, QueueItem::Event(tool_output(TextUpdate::Append(
        " suffix".into(),
    ))))?;
    let text = live_transcript_text(&mut live.view.timeline.lock().unwrap(), &document)?;
    assert_eq!(text.matches("replacement suffix").count(), 1, "{text}");
    assert_eq!(text.matches("suffix").count(), 1, "{text}");
    assert!(!text.contains("prefix λ"), "{text}");
    let record = super::exchange::open_exchange::waiting_exchange(&live)?
        .context("waiting exchange record")?;
    let mut active = live.exchange.take().context("waiting exchange")?;
    active.attach(record);
    assert!(std::ptr::eq(active.record(), exchange_ptr));
    let finished = ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
        outcome: ToolOutcome::Succeeded,
        descriptor: None,
        output: None,
        changes: Default::default(),
    }));
    let updates = super::provider_events::apply_exchange_content(&mut live, &mut active, item(&tool_id, finished), None, &[])?;
    statuses.extend(
        updates
            .into_iter()
            .filter(|update| matches!(update, SessionUpdate::TurnStatus { .. })),
    );

    let statuses = statuses
        .iter()
        .map(|update| match update.editor_update("status")? {
            EditorUpdate::Refresh { event, .. } => event.decode_payload(),
            update => panic!("status must replace its unsent predecessor: {update:?}"),
        })
        .collect::<serde_json::Result<Vec<serde_json::Value>>>()?;
    forge_test_support::protocol::assert_matches_recording("turn-status.json", &statuses);
    let (_, tool, _) = active
        .record()
        .tool_history_record(&call)
        .context("tool record")?;
    assert_eq!(tool.output, "replacement suffix");

    let interaction = forge_provider_api::AgentInteraction {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        summary: forge_provider_api::SanitizedMessage::new("Interacted with Scout").unwrap(),
        detail: Some("Survey the trail".into()),
    };
    super::provider_events::apply_provider_event(&mut live,
        &mut active,
        native(ProviderEvent::Agent {
            agent_id: forge_provider_api::AgentId::new("scout").unwrap(),
            event: forge_provider_api::AgentEvent::Interaction(interaction),
        }),
        None,
        &[],
    )?;

    // Input from another native client has no Forge receipt, but still creates a visible row.
    let native_input = "Check the alder grove";
    let input_id = ItemId::new("trail-input")?;
    super::provider_events::apply_exchange_content(&mut live,
        &mut active,
        item(
            &input_id,
            ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: native_input.into(),
                submission_id: None,
            })),
        ),
        None,
        &[],
    )?;
    let text = live_transcript_text(&mut live.view.timeline.lock().unwrap(), &document)?;
    assert_eq!(text.matches(native_input).count(), 1, "{text}");
    super::provider_events::apply_exchange_content(&mut live,
        &mut active,
        item(
            &input_id,
            ItemEvent::Completed(FinishedItem::UserMessage(MessageSnapshot {
                text: Arc::new(native_input.into()),
                outcome: MessageOutcome::Completed,
            })),
        ),
        None,
        &[],
    )?;

    // 3. Message start, delta, completion
    let msg_id = ItemId::new("reply")?;
    let mut message_exchange_ptr = None;
    for event in [
        ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
            text: Arc::new("Final ".into()),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        })),
        ItemEvent::Message {
            event: MessageItemEvent::Delta("answer.".into()),
        },
        ItemEvent::Completed(FinishedItem::AgentMessage(MessageSnapshot {
            text: Arc::new("Final answer.".into()),
            outcome: MessageOutcome::Completed,
        })),
    ] {
        super::provider_events::apply_exchange_content(&mut live, &mut active, item(&msg_id, event), None, &[])?;
        let ptr = *message_exchange_ptr.get_or_insert_with(|| std::ptr::from_ref(active.record()));
        let view = live.view.timeline.lock().unwrap();
        assert!(std::ptr::eq(
            view.exchange(&active.record().id)
                .context("live exchange")?,
            ptr,
        ));
        assert!(std::ptr::eq(active.record(), ptr));
    }

    // 4. Turn completion
    super::provider_events::apply_exchange_content(&mut live, &mut active, pause(), None, &[])?;
    let completed = crate::session::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            forge_exchange::turn::TurnOutcome::Completed {
                stop_reason: TurnEndReason::Normal,
            },
            81,
            Some(46),
            vec![],
            vec![],
            None,
        )?,
    )?;
    let settlement = super::provider_events::apply_exchange_content(&mut live,
        &mut active,
        native(ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Completed(completed),
        }),
        None,
        &[],
    )?;
    assert!(
        settlement
            .iter()
            .any(|update| matches!(update, SessionUpdate::TurnStatus { message: None }))
    );
    assert_eq!(writer.connection()?.total_changes(), changes_before);

    // Re-enable SQLite for the single batched settlement commit.
    writer.connection()?.authorizer(
        None::<fn(rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization>,
    )?;
    fixture_connection(&live).authorizer(
        None::<fn(rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization>,
    )?;

    let exchange = active.record_mut();
    exchange.finish(crate::session::ExchangeOutcome::Complete, 82)?;
    let close_commits = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let counted = Arc::clone(&close_commits);
    fixture_connection(&live).commit_hook(Some(move || {
        counted.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        false
    }))?;
    crate::history::test::close_exchange(&mut live.store, exchange)?;
    assert_eq!(close_commits.load(std::sync::atomic::Ordering::Relaxed), 1);
    assert_eq!(writer.connection()?.total_changes(), changes_before);
    let notices = forge_history::notice::current_for_exchanges(
        fixture_connection(&live),
        &[exchange.id.parse().unwrap()],
    )?;
    let notice = notices
        .iter()
        .find(|notice| notice.heading == "Interacted with Scout")
        .context("missing settled interaction")?;
    assert_eq!(
        notice.turn_id,
        Some(address.scope.turn_id.as_str().parse().unwrap())
    );
    assert!(notice.body.is_some());

    let reopened = live
        .store
        .load_exchange(&exchange.id)?
        .context("settled exchange")?;
    assert_eq!(reopened.state(), ExchangeState::Complete);
    let (_, retained_tool, _) = reopened
        .tool_history_record(&call)
        .context("settled tool")?;
    assert_eq!(retained_tool.title, "Run check");
    assert_eq!(
        retained_tool.state(),
        forge_exchange::turn::ToolState::Completed
    );
    assert!(retained_tool.output.is_empty());
    let (_, response) = reopened.response().context("settled response")?;
    assert_eq!(response.text(), "Final answer.");
    Ok(())
}

// A successor may reuse an item ID before a Stop policy is selected. Public Stop results
// also require native send and checkpoint proof, so they cannot isolate this restoration gate.
#[tokio::test]
async fn prior_turn_user_echo_does_not_exempt_reused_reasoning_item() -> Result<()> {
    use crate::session::provider::test_support::{completed_turn, native_event};
    use forge_provider_api::{
        FinishedItem, ItemEvent, ItemId, ItemStart, MessageOutcome, MessageSnapshot, ReasoningKind,
        ReasoningStart, TurnEvent, TurnResult, UserMessageStart,
        turn::{TurnEndReason, TurnStarted},
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut state = fixture_state(workspace.path(), data.path());
    let record = super::exchange::open_exchange::test_open_exchange(&mut state, "Count the apple trees", 10)
        .await?;
    super::exchange::timeline_updates::update_live_exchange(&state, record.clone())?;
    super::exchange::open_exchange::start_exchange(&mut state, &record, 10)?;
    let mut active = state.exchange.take().context("open exchange")?;
    active.attach(Arc::new(record));

    let echoed = "Count the apple trees";
    for (started_at_ms, start, restores) in [
        (
            11,
            ItemStart::UserMessage(UserMessageStart {
                text: echoed.into(),
                submission_id: None,
            }),
            true,
        ),
        (
            21,
            ItemStart::Reasoning(ReasoningStart {
                text: String::new(),
                kind: ReasoningKind::Summary,
            }),
            false,
        ),
    ] {
        let address = crate::history::test::allocate_fixture_turn(
            &state.store,
            active.record(),
            started_at_ms,
        )?;
        let turn = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        let item_id = ItemId::new("orchard-item")?;
        let item = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        };
        let mut apply = |event| {
            super::provider_events::apply_exchange_content(&mut state,
                &mut active,
                native_event(address.scope.clone(), event),
                None,
                &[],
            )
        };
        apply(turn(TurnEvent::Started(TurnStarted::new(started_at_ms))))?;
        apply(item(ItemEvent::Started(start)))?;
        if restores {
            apply(item(ItemEvent::Completed(FinishedItem::UserMessage(
                MessageSnapshot {
                    text: Arc::new(echoed.into()),
                    outcome: MessageOutcome::Completed,
                },
            ))))?;
            let completed = completed_turn(
                address.scope.clone(),
                TurnResult::new(
                    forge_exchange::turn::TurnOutcome::Completed {
                        stop_reason: TurnEndReason::Normal,
                    },
                    20,
                    None,
                    vec![],
                    vec![],
                    None,
                )?,
            )?;
            apply(turn(TurnEvent::Completed(completed)))?;
        }
        assert_eq!(active.can_restore_prompt, restores);
    }
    Ok(())
}

#[tokio::test]
async fn an_echo_of_input_forge_did_not_send_leaves_the_exchange_unchanged() -> Result<()> {
    use crate::session::provider::test_support::native_event;
    use forge_provider_api::{
        ItemEvent, ItemId, ItemStart, TurnEvent, UserMessageStart, turn::TurnStarted,
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut state = fixture_state(workspace.path(), data.path());
    let record = super::exchange::open_exchange::test_open_exchange(&mut state, "Count the pear trees", 10).await?;
    super::exchange::timeline_updates::update_live_exchange(&state, record.clone())?;
    super::exchange::open_exchange::start_exchange(&mut state, &record, 10)?;
    let mut active = state.exchange.take().context("open exchange")?;
    active.attach(Arc::new(record));
    let address = crate::history::test::allocate_fixture_turn(&state.store, active.record(), 11)?;
    let started = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(11)),
    };
    let started = native_event(address.scope.clone(), started);
    super::provider_events::apply_exchange_content(&mut state, &mut active, started, None, &[])?;
    let before = active.record().clone();

    let text = "Count the plum trees";
    let input = provider::ProviderInput::from_user_text(text);
    let own_thread = super::provider_request::input_submission_request(&state, input, provider::PromptMode::Chat)?;
    let mut other_thread = own_thread.clone();
    other_thread.harness_session_id = "plum-session".into();
    let other_thread = state.submission_store.prepare(&other_thread)?;
    let other_turn = state.submission_store.prepare(&own_thread)?;
    other_turn.bind_steering_scope(
        other_turn.record()?.attempt_id.clone(),
        forge_provider_api::InvocationScope::new(address.scope.thread(), "plum-turn"),
    )?;
    let wrong_owner = "native input echo belongs to another invocation owner";
    for (submission, expected) in [
        ("plum-note", "send attempt is no longer live"),
        (other_thread.id(), wrong_owner),
        (other_turn.id(), wrong_owner),
    ] {
        let echo = ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new("pear-note")?,
            event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: text.into(),
                submission_id: Some(submission.to_owned().try_into()?),
            })),
        };
        let echo = native_event(address.scope.clone(), echo);
        let refused = super::provider_events::apply_exchange_content(&mut state, &mut active, echo, None, &[])
            .expect_err(submission);
        assert_eq!(refused.to_string(), expected);
        assert_eq!(active.record(), &before);
    }
    Ok(())
}

#[test]
fn post_settlement_native_events_are_dropped_cleanly_without_patching_sqlite() -> Result<()> {
    use forge_provider_api::{
        FinishedItem, InspectableArguments, ItemEvent, ItemId, ItemStart, TextUpdate,
        ToolDescriptor, ToolItemEvent, ToolOutcome, ToolSnapshot, TurnEvent, TurnResult,
        turn::{TurnEndReason, TurnStarted},
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut live = fixture_state(workspace.path(), data.path());
    live.clock = Arc::new(FixedClock(10));

    let mut settled = crate::history::test::running_exchange("settled");
    settled.session_id.clone_from(&live.info.id);
    settled.agent_id.clone_from(&live.info.primary_agent_id);
    live.store
        .save_allocated_exchange_opening(&mut settled, None, None)?;
    let address = crate::history::test::allocate_fixture_turn(&live.store, &settled, 1)?;
    let scope = address.scope.clone().into();
    crate::session::fixture::start(
        &mut live.store,
        &mut settled,
        &scope,
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(1)),
        },
    )?;
    let receipt = crate::session::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            forge_exchange::turn::TurnOutcome::Completed {
                stop_reason: TurnEndReason::Normal,
            },
            5,
            None,
            vec![],
            vec![],
            None,
        )?,
    )?;
    let terminal = settled
        .prepare_terminal_turn(&address, &receipt, 5)?
        .context("terminal")?;
    settled.apply_terminal_turn(&terminal);
    settled.finish(crate::session::ExchangeOutcome::Complete, 6)?;
    crate::history::test::close_exchange(&mut live.store, &settled)?;
    super::exchange::timeline_updates::reconcile_timeline(&live)?;

    let writer = crate::history::writer::HistoryWriter::for_root(data.path())?;
    let changes_before = writer.connection()?.total_changes();

    // Late tool/item/turn events for the settled exchange must not fail or commit to SQLite.
    let late_item = ItemId::new("late-tool")?;
    for event in [
        ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: late_item.clone(),
            event: ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "Late tool".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            })),
        },
        ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: late_item.clone(),
            event: ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("late".into())),
            },
        },
        ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: late_item,
            event: ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        },
        ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(999)),
        },
    ] {
        let native =
            crate::session::provider::test_support::native_event(address.scope.clone(), event);
        assert!(
            super::provider_events::apply_session_event(&mut live, QueueItem::Event(native))?
                .is_empty()
        );
    }

    assert_eq!(writer.connection()?.total_changes(), changes_before);
    let reopened = live
        .store
        .load_exchange(&settled.id)?
        .context("settled exchange")?;
    assert_eq!(reopened.tools().count(), 0);
    Ok(())
}

/// Prepare a local mock initialization request for Harness unit tests.
pub(crate) fn initialize_request(
    workspace: &std::path::Path,
    data_root: &std::path::Path,
    client: &str,
) -> InitializeRequest {
    InitializeRequest {
        provider_launch_by_provider: Default::default(),
        config_dir: None,
        source_locations: Default::default(),
        data_root: data_root.to_string_lossy().into_owned(),
        permission_file: None,
        workspace: workspace.to_string_lossy().into_owned(),
        client_id: client.into(),
        provider: ProviderLaunch {
            kind: forge_provider_fixtures::catalog()
                .nonselectable_id()
                .expect("mock provider"),
            command: Vec::new(),
        },
        model: default_selection(),
        effort: default_selection(),
        session_id: None,
        new_session_name: None,
        goal_max_turns: default_goal_max_turns(),
    }
}
