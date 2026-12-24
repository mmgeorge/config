use super::*;
use forge_harness::protocol::configuration::{ConfigureSession, PermissionChange, SetPermission};
use forge_harness::protocol::session::{
    ArchiveSession, DeleteSession, ForkSession, ForkTurn, ListForkTurns, NewSessionRequest,
    ResumeSession,
};
use forge_harness::protocol::thread::{
    ArchiveThread, GetThreadStatus, ListStatusChanges, ListThreadExchanges, ListThreads,
    OpenThread, Reservation, SourceAnchor, SourceScope,
};
use forge_harness::session::{ApprovalMode, DirectoryScope, SessionPurpose, WriteScope};
use forge_harness::{
    attachment::PromptDraft,
    protocol::input::{ApplyInput, InputIntent, InputSubmissionTarget},
};
use forge_provider_api::forge::{
    StatusDiffAction, StatusDiffContext, StatusDiffExchange, StatusDiffSide, StatusDiffSnapshot,
    StatusDiffSource,
};
use forge_test::provider::step;

#[derive(serde::Serialize)]
struct AttachedFork {
    #[serde(flatten)]
    fork: ForkSession,
    attachment: ForkAttachment,
}

#[derive(serde::Serialize)]
struct ForkAttachment {
    editor_instance_id: &'static str,
    request_id: &'static str,
    document_id: forge_buffer::identity::DocumentId,
    view_id: forge_buffer::identity::ViewId,
    width: forge_buffer::width::WidthProfile,
    viewport_rows: Option<usize>,
}

#[derive(serde::Deserialize)]
struct AttachedForkResult {
    #[serde(flatten)]
    fork: forge_harness::protocol::session::ForkSnapshot,
    attachment: AttachedForkView,
}

#[derive(serde::Deserialize)]
struct AttachedForkView {
    document: ForkDocument,
}

#[derive(serde::Deserialize)]
struct ForkDocument {
    transcript: forge_buffer::patch::BufferSnapshot,
    #[serde(default)]
    history_pending: bool,
}

impl forge_protocol::RpcRequest for AttachedFork {
    const METHOD: &'static str = <ForkSession as forge_protocol::RpcRequest>::METHOD;
    type Response = AttachedForkResult;
}

async fn history(client: &mut Client, session: &str) -> Result<Vec<String>> {
    client.provider(session).history().await
}

async fn fork_choices(client: &mut Client, session: &str) -> Result<Vec<ForkTurn>> {
    client.rpc(Some(session), ListForkTurns {}).await
}

fn at_turn(turn: &ForkTurn) -> ForkSession {
    ForkSession {
        exchange_id: Some(turn.id.clone()),
        turn_id: Some(turn.turn_id.clone()),
        ..ForkSession::default()
    }
}

async fn fork(
    client: &mut Client,
    store: &HistoryStore,
    source: &str,
    mut params: ForkSession,
) -> Result<String> {
    params.session_id = Some(source.into());
    let child = client.rpc(Some(source), params).await?.snapshot.session.id;
    assert!(store.load_session(&child)?.is_some());
    Ok(child)
}

#[tokio::test]
async fn nested_fork_uses_inherited_checkpoint_until_its_own_turn_finishes() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Remember the word harbor").await?;
    let completed = history(&mut test.client, &test.session).await?;
    assert_eq!(completed.len(), 1);
    let hold = test.client.hold_turn(&test.session).await?;
    let branch = fork(
        &mut test.client,
        &test.store,
        &test.session,
        ForkSession::default(),
    )
    .await?;
    test.client.release(&test.session, &hold).await?;
    settled(&test.store, &test.session, 2).await?;
    assert_eq!(history(&mut test.client, &branch).await?, completed);
    let held = test.client.hold_turn(&branch).await?;
    let nested = fork(
        &mut test.client,
        &test.store,
        &branch,
        ForkSession::default(),
    )
    .await?;
    assert_eq!(history(&mut test.client, &nested).await?, completed);
    test.client.release(&branch, &held).await?;
    settled(&test.store, &branch, 1).await?;
    let latest = fork(
        &mut test.client,
        &test.store,
        &branch,
        ForkSession::default(),
    )
    .await?;
    let options = fork_choices(&mut test.client, &latest).await?;
    assert_eq!(options.len(), 2);
    assert_eq!(options[0].prompt, "Remember the word harbor");
    assert_eq!(options[1].prompt, "Hold the turn");
    assert_eq!(
        history(&mut test.client, &latest).await?,
        history(&mut test.client, &branch).await?
    );
    test.client
        .rpc(
            Some(&latest),
            DeleteSession {
                session_id: test.session.clone(),
            },
        )
        .await?;
    let retained = fork(&mut test.client, &test.store, &latest, at_turn(&options[0])).await?;
    assert_eq!(history(&mut test.client, &retained).await?, completed);
    test.shutdown().await
}

#[tokio::test]
async fn live_fork_adopts_its_binding_and_stops_without_interrupting_the_source() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Inspect the orchid").await?;
    let parent_hold = test.client.hold_turn(&test.session).await?;
    let fork = test
        .client
        .rpc(Some(&test.session), ForkSession::default())
        .await?;
    assert!(
        fork.fork_performance
            .timing
            .iter()
            .any(|record| record.phase == "provider.adopt_live_binding")
    );
    let child = fork.snapshot.session.id;
    test.client.hold_turn(&child).await?;
    test.client
        .rpc(
            Some(&child),
            forge_harness::protocol::session::StopSession {},
        )
        .await?;
    assert_eq!(
        test.store.list_exchange(&child)?[0].state(),
        ExchangeState::Cancelled
    );
    test.client.release(&test.session, &parent_hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 2).await?[1].state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn failed_fork_commit_leaves_the_working_source_as_the_only_saved_session() -> Result<()> {
    use forge_provider_api::{
        TurnResult,
        turn::{TurnEndReason, TurnOutcome},
    };
    use forge_test::{TestState, provider::EventFixtureProvider, storage::WriteFailure};
    let state = TestState::new()?;
    let native =
        EventFixtureProvider::new(crate::descriptor(), |request, _, start, _| async move {
            start.publish_started(1).await?;
            let now = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_millis() as i64;
            Ok(TurnResult::new(
                TurnOutcome::Completed {
                    stop_reason: TurnEndReason::Normal,
                },
                now,
                None,
                request.input_coverage(),
                Vec::new(),
                Some(format!("cut-{}", request.turn_id).try_into().unwrap()),
            )
            .unwrap())
        });
    let data = state.path().join("data");
    let (reject, mut rejected) = tokio::sync::mpsc::unbounded_channel();
    native.with_fork(|_| async {
        Ok(forge_provider_api::ProviderForkResult::unprofiled(
            "orchard-copy".try_into().unwrap(),
        ))
    });
    native.with_session_open(move |request| {
        if request
            .history
            .resume_id()
            .is_some_and(|id| id.as_str() == "orchard-copy")
        {
            let rejection = WriteFailure::ForkSession
                .install(&data)
                .expect("install fork insertion fault");
            assert!(
                reject.send(rejection).is_ok(),
                "fixture owns write rejection"
            );
        }
        async { Ok(()) }
    });
    let providers = crate::MockProvider::default();
    providers.session(crate::with_models(native.clone()));
    let mut test = SessionFixture::builder()
        .state(state)
        .provider(providers)
        .open()
        .await?;
    test.chat("Inspect the orchard").await?;
    let failure = test
        .client
        .rpc(Some(&test.session), ForkSession::default())
        .await
        .unwrap_err();
    let rejected = rejected
        .try_recv()
        .context("copied conversation did not reach binding open")?;
    rejected.restore()?;
    assert!(
        format!("{failure:#}").contains("test refused fork session"),
        "{failure:#}"
    );
    assert_eq!(native.take_forks().len(), 1);
    assert_eq!(test.store.list_session(None)?.len(), 1);
    test.chat("Check the apples").await?;
    test.shutdown().await
}

#[tokio::test]
async fn attached_provider_switch_starts_with_fresh_access() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut turns = providers.record_turns("claude", "alternate-model")?;
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.client
        .rpc(
            Some(&test.session),
            SetPermission::new("source-access", PermissionChange::ToggleYolo),
        )
        .await?;
    let source = test
        .store
        .load_session(&test.session)?
        .context("missing source")?;
    let opened = crate::startup::open_attached(
        &mut test.client,
        NewSessionRequest {
            source_session_id: Some(test.session.clone()),
            provider: Some("claude".into()),
            ..Default::default()
        },
    )
    .await?;
    let destination = opened.id;
    assert_ne!(destination, source.id);
    assert_eq!(source.access.write_access, WriteScope::Full);
    assert_eq!(opened.access.write_access, WriteScope::Workspace);
    assert_eq!(opened.access.read_access, DirectoryScope::Workspace);
    assert_eq!(opened.approval_mode, ApprovalMode::Ask);
    test.client
        .submit(&destination, "catalog", "Sort the index")
        .await?;
    settled(&test.store, &destination, 1).await?;
    let saved = test
        .store
        .load_session(&destination)?
        .context("missing destination")?;
    assert_eq!(saved.access.write_access, WriteScope::Workspace);
    assert_eq!(saved.approval_mode, ApprovalMode::Ask);
    assert_eq!(saved.provider, "claude");
    let first_turn = turns.try_recv()?;
    assert_eq!(first_turn.input.label(), "Sort the index");
    assert_eq!(
        first_turn.configuration.access.write_access,
        WriteScope::Workspace
    );
    assert_eq!(first_turn.configuration.approval, ApprovalMode::Ask);
    test.shutdown().await
}

#[tokio::test]
async fn fork_starts_with_workspace_access_after_source_elevation() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Index the orchard varieties").await?;
    test.client
        .rpc(
            Some(&test.session),
            SetPermission::new("source-access", PermissionChange::ToggleYolo),
        )
        .await?;
    let child = fork(
        &mut test.client,
        &test.store,
        &test.session,
        ForkSession::default(),
    )
    .await?;
    let child = test.store.load_session(&child)?.context("missing child")?;
    assert_eq!(child.access.read_access, DirectoryScope::Workspace);
    assert_eq!(child.access.write_access, WriteScope::Workspace);
    assert_eq!(child.approval_mode, ApprovalMode::Ask);
    let source = test.client.state(&test.session).await?;
    assert_eq!(source.session.access.write_access, WriteScope::Full);
    test.shutdown().await
}

#[tokio::test]
async fn warm_attached_fork_queues_input_until_the_copy_is_committed() -> Result<()> {
    attached_fork_while_copy_pending(true).await
}

#[tokio::test]
async fn cold_attached_fork_pages_the_pinned_parent_while_the_copy_is_pending() -> Result<()> {
    attached_fork_while_copy_pending(false).await
}

async fn attached_fork_while_copy_pending(warm: bool) -> Result<()> {
    use forge_provider_api::{
        TurnResult,
        turn::{TurnEndReason, TurnOutcome},
    };
    use forge_test::provider::EventFixtureProvider;
    use std::sync::Arc;
    let native =
        EventFixtureProvider::new(crate::descriptor(), |request, _, start, _| async move {
            start.publish_started(1).await?;
            let now = std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_millis() as i64;
            Ok(TurnResult::new(
                TurnOutcome::Completed {
                    stop_reason: TurnEndReason::Normal,
                },
                now,
                None,
                request.input_coverage(),
                Vec::new(),
                Some(format!("cut-{}", request.turn_id).try_into().unwrap()),
            )
            .unwrap())
        });
    let release = Arc::new(tokio::sync::Notify::new());
    native.with_fork({
        let release = release.clone();
        move |_| {
            let release = release.clone();
            async move {
                release.notified().await;
                Ok(forge_provider_api::ProviderForkResult::unprofiled(
                    "orchard-copy".try_into().unwrap(),
                ))
            }
        }
    });
    let providers = crate::MockProvider::default();
    providers.session(crate::with_models(native.clone()));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.chat("Inspect the orchard").await?;
    if !warm {
        for prompt in [
            "Check the cherries",
            "Check the pears",
            "Check the plums",
            "Excluded apples",
        ] {
            test.chat(prompt).await?;
        }
    }
    test.wait_idle().await?;
    let fork_request = if warm {
        super::open_transcript(&test).await?;
        ForkSession::default()
    } else {
        let turns = fork_choices(&mut test.client, &test.session).await?;
        at_turn(&turns[3])
    };
    let fork = test
        .client
        .rpc(
            Some(&test.session),
            AttachedFork {
                fork: fork_request,
                attachment: ForkAttachment {
                    editor_instance_id: "orchard-editor",
                    request_id: "orchard-fork",
                    document_id: forge_buffer::identity::DocumentId("orchard-doc".into()),
                    view_id: forge_buffer::identity::ViewId("orchard-view".into()),
                    width: Default::default(),
                    viewport_rows: (!warm).then_some(3),
                },
            },
        )
        .await?;
    assert!(fork.fork.fork_performance.provider_pending);
    let child = fork.fork.snapshot.session.id;
    assert!(test.store.load_session(&child)?.is_none());
    let marker = format!("fork-notice:{child}");
    assert!(
        fork.attachment
            .document
            .transcript
            .block
            .iter()
            .any(|block| block.id.0 == marker)
    );
    if !warm {
        use forge_harness::session::timeline::ViewRequest;
        let document = fork.attachment.document;
        assert!(document.history_pending);
        let rows = |snapshot: &forge_buffer::patch::BufferSnapshot, content: &str| {
            snapshot
                .block
                .iter()
                .any(|block| block.text.rows().any(|row| row.contains(content)))
        };
        assert!(!rows(&document.transcript, "Inspect the orchard"));
        assert!(!rows(&document.transcript, "Excluded apples"));
        let id = document.transcript.document;
        test.client
            .service
            .document(
                Some(child.clone()),
                ViewRequest::HistoryBefore {
                    document: id.clone(),
                    revision: document.transcript.revision,
                },
            )
            .await?;
        let snapshot = test
            .client
            .service
            .document(
                Some(child.clone()),
                ViewRequest::Snapshot { document: id },
            )
            .await?
            .into_snapshot()?;
        assert!(rows(&snapshot, "Inspect the orchard"));
        assert!(!rows(&snapshot, "Excluded apples"));
    }
    test.client
        .submit(&child, "child-prompt", "Check the apples")
        .await?;
    assert!(test.store.list_exchange(&child)?.is_empty());
    release.notify_one();
    let saved = settled(&test.store, &child, 1).await?;
    assert_eq!(saved[0].prompt, "Check the apples");
    assert_eq!(native.take_forks().len(), 1);
    test.shutdown().await
}

#[tokio::test]
async fn selected_fork_prefix_survives_undo_and_limits_future_choices() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    for prompt in ["First", "Second", "Excluded"] {
        test.chat(prompt).await?;
    }
    let expected = history(&mut test.client, &test.session).await?;
    let branch = fork(
        &mut test.client,
        &test.store,
        &test.session,
        ForkSession::default(),
    )
    .await?;
    let options = fork_choices(&mut test.client, &branch).await?;
    assert_eq!(options.len(), 3);
    let request =
        forge_harness::protocol::rollback::Undo::new("undo-source", &options[1].id, &options[2].id);
    test.client.rpc(Some(&test.session), request).await?;
    assert_eq!(
        history(&mut test.client, &test.session).await?,
        expected[..1]
    );
    let nested = fork(&mut test.client, &test.store, &branch, at_turn(&options[1])).await?;
    assert_eq!(history(&mut test.client, &nested).await?, expected[..2]);
    let listed = fork_choices(&mut test.client, &nested).await?;
    assert_eq!(listed, &options[..2]);
    for (exchange, turn, error) in [(2, 2, "outside session"), (0, 1, "visible history")] {
        let request = ForkSession {
            session_id: Some(nested.clone()),
            exchange_id: Some(options[exchange].id.clone()),
            turn_id: Some(options[turn].turn_id.clone()),
            ..ForkSession::default()
        };
        let refusal = test.client.rpc(Some(&nested), request).await.unwrap_err();
        assert!(format!("{refusal:#}").contains(error), "{refusal:#}");
    }
    test.shutdown().await
}

fn discussion(root: &tempfile::TempDir) -> OpenThread {
    OpenThread {
        provider: None,
        fork_session_id: "ad47f254-77da-4fce-b629-c9f89ad8b859".parse().unwrap(),
        source_label: "Standalone discussion".into(),
        reservation: Reservation {
            scope: SourceScope::Status {
                checkout: None,
                workspace: root.path().to_string_lossy().into_owned(),
                base: "base".into(),
            },
            anchor: SourceAnchor::Status {
                path: "source.txt".into(),
                fingerprint: "raw:new:0".into(),
                line_range: Some([12, 14]),
                snapshot: None,
            },
            opening_input_id: "standalone-opening".into(),
        },
    }
}

#[tokio::test]
async fn standalone_provider_matches_new_chat_and_cannot_change_on_retry() -> Result<()> {
    let providers = crate::MockProvider::default();
    providers.record_turns("claude", "alternate-model")?;
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let mut opening = discussion(&test.state);
    opening.provider = Some("claude".into());
    let id = test
        .client
        .rpc(None, opening.clone())
        .await?
        .fork_session_id;
    let new = test
        .client
        .rpc(
            None,
            NewSessionRequest {
                provider: opening.provider.clone(),
                ..NewSessionRequest::default()
            },
        )
        .await?
        .session;
    // Both opens can return before discovery. Compare their committed selections.
    for (session, input) in [(&id, "standalone-opening"), (&new.id, "chat-opening")] {
        test.client
            .submit(session, input, "Explain the line")
            .await?;
        settled(&test.store, session, 1).await?;
    }
    let saved = test
        .store
        .load_session(&id)?
        .context("missing discussion")?;
    let new = test.store.load_session(&new.id)?.context("missing chat")?;
    assert_eq!(saved.provider, "claude");
    assert_eq!(saved.model, "alternate-model");
    assert_eq!(saved.provider, new.provider);
    assert_eq!(saved.model, new.model);
    assert_eq!(saved.effort, new.effort);
    assert_eq!(saved.service_tier, new.service_tier);
    assert_eq!(saved.context_window, new.context_window);
    opening.provider = Some("copilot".into());
    let error = test.client.rpc(None, opening).await.unwrap_err();
    assert!(format!("{error:#}").contains("conflicts with the existing"));
    test.shutdown().await
}

#[tokio::test]
async fn standalone_discussion_reuses_the_read_only_reservation() -> Result<()> {
    let root = tempfile::tempdir()?;
    forge_test::checks::empty_config(&root)?;
    let host = service();
    host.initialize_services(1, initialize(&root)?).await?;
    let mut client = Client::new(&host);
    let opening = discussion(&root);
    let fork_id = opening.fork_session_id.to_string();
    let id = fork_id.as_str();
    for _ in 0..2 {
        let response = client.rpc(None, opening.clone()).await?;
        assert_eq!(response.fork_session_id, id);
    }
    #[expect(
        clippy::disallowed_methods,
        reason = "inspect the saved access policy before resuming"
    )]
    let store = HistoryStore::read_only(&root.path().join("data"))?;
    let saved = store.load_session(id)?.context("discussion not saved")?;
    assert_eq!(saved.access.write_access, WriteScope::Off);
    assert_eq!(saved.purpose, SessionPurpose::InlineDiscussion);
    let mut conflicting = opening.clone();
    conflicting.reservation.opening_input_id = "different-opening".into();
    let refusal = client.rpc(None, conflicting).await.unwrap_err();
    assert!(
        format!("{refusal:#}").contains("conflicts with the existing"),
        "{refusal:#}"
    );
    client
        .submit(id, "standalone-opening", "Explain the changed line.")
        .await?;
    settled(&store, id, 1).await?;
    let listed = client
        .rpc(None, ListThreads(opening.reservation.scope))
        .await?;
    assert_eq!(listed[0].fork_session_id, id);
    forge_test_support::protocol::assert_matches_recording("standalone-thread-link.json", &listed);
    client
        .rpc(
            Some(id),
            SetPermission::new(
                "enable-discussion-writes",
                PermissionChange::EnableWorkspaceWrites,
            ),
        )
        .await?;
    let writable = store
        .load_session(id)?
        .context("discussion missing after permission change")?;
    assert_eq!(writable.access.write_access, WriteScope::Workspace);
    assert_eq!(writable.approval_mode, saved.approval_mode);
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    let reopened = service();
    reopened.initialize_services(1, initialize(&root)?).await?;
    let resumed = Client::new(&reopened)
        .rpc(
            Some(id),
            ResumeSession {
                session_id: id.into(),
            },
        )
        .await?;
    assert_eq!(resumed.session.access.write_access, WriteScope::Workspace);
    reopened.sessions.shutdown(Duration::from_secs(5)).await
}

struct InlineDiscussion {
    test: SessionFixture,
    hold: String,
    id: String,
    scope: SourceScope,
}

fn status_snapshot() -> StatusDiffSnapshot {
    StatusDiffSnapshot {
        blob: "b".repeat(40),
        side: StatusDiffSide::New,
        line_range: Some([12, 14]),
    }
}

async fn inline_discussion() -> Result<InlineDiscussion> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Remember the word harbor").await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let mut opening = discussion(&test.state);
    if let SourceAnchor::Status { snapshot, .. } = &mut opening.reservation.anchor {
        *snapshot = Some(status_snapshot());
    }
    let fork_id = opening.fork_session_id.to_string();
    let id = fork_id.as_str();
    for _ in 0..2 {
        let response = test
            .client
            .rpc(Some(&test.session), opening.clone())
            .await?;
        assert_eq!(response.fork_session_id, id);
    }
    assert_eq!(
        history(&mut test.client, id).await?,
        history(&mut test.client, &test.session).await?
    );
    let original = PromptDraft {
        text: "Explain this change.".into(),
        attachments: Vec::new(),
    };
    let expanded = PromptDraft {
        text: "Explain this change.\n\nSource context\n+example".into(),
        attachments: Vec::new(),
    };
    let request = ApplyInput::submit_draft(
        "discussion-submit",
        "standalone-opening",
        InputIntent::Auto,
        expanded,
        Some(original),
    )?;
    test.client.rpc(Some(id), request).await?;
    settled(&test.store, id, 1).await?;
    Ok(InlineDiscussion {
        test,
        hold,
        id: fork_id,
        scope: opening.reservation.scope,
    })
}

#[tokio::test]
async fn discussion_status_tracks_the_live_followup_and_hides_context_by_default() -> Result<()> {
    let InlineDiscussion {
        mut test, hold, id, ..
    } = inline_discussion().await?;
    let id = id.as_str();
    let followup = test.client.hold_turn(id).await?;
    let rows = test
        .client
        .rpc(Some(id), ListThreadExchanges::default())
        .await?;
    assert_eq!(rows[0].prompt.as_deref(), Some("Explain this change."));
    assert!(rows[0].opening_context.is_none());
    assert_eq!(rows[1].active_state, Some(ExchangeState::Running));
    let status = test
        .client
        .rpc(Some(id), GetThreadStatus::default())
        .await?
        .context("missing live discussion status")?;
    assert_eq!(status.exchange_id, rows[1].exchange_id);
    let context = test
        .client
        .rpc(
            Some(id),
            ListThreadExchanges {
                include_handoff: true,
                ..Default::default()
            },
        )
        .await?;
    assert_eq!(context[0].opening_context.as_deref(), Some("+example"));
    test.client.release(id, &followup).await?;
    settled(&test.store, id, 2).await?;
    test.client.release(&test.session, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn session_picker_can_restore_an_archived_discussion() -> Result<()> {
    let InlineDiscussion {
        mut test,
        hold,
        id,
        scope,
    } = inline_discussion().await?;
    test.client.release(&test.session, &hold).await?;
    test.client
        .rpc(Some(&id), ArchiveThread::Discussion {})
        .await?;
    for archived in [false, true] {
        let saved = test
            .client
            .rpc(
                None,
                ArchiveSession {
                    session_id: id.clone(),
                    archived,
                },
            )
            .await?;
        assert_eq!(saved.archived, archived);
        let links = test.client.rpc(None, ListThreads(scope.clone())).await?;
        assert_eq!(links.is_empty(), archived);
    }
    test.shutdown().await
}

#[tokio::test]
async fn thread_archive_stops_the_discussion_and_leaves_its_origin_running() -> Result<()> {
    let InlineDiscussion {
        mut test,
        hold,
        id,
        scope,
    } = inline_discussion().await?;
    test.client.hold_turn(&id).await?;
    let archived = test
        .client
        .rpc(Some(&id), ArchiveThread::Discussion {})
        .await?;
    assert!(archived.archived);
    assert!(test.client.rpc(None, ListThreads(scope)).await?.is_empty());
    assert_eq!(
        test.store.list_exchange(&id)?[1].state(),
        ExchangeState::Cancelled
    );
    test.client.release(&test.session, &hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 2).await?[1].state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

fn status_change(
    test: &SessionFixture,
    discussion_session_id: Option<String>,
) -> Result<ApplyInput> {
    let draft = PromptDraft {
        text: "Make the change.".into(),
        attachments: Vec::new(),
    };
    let mut request = ApplyInput::submit_draft(
        "change-submit",
        "status-change",
        InputIntent::Queue,
        draft.clone(),
        Some(draft),
    )?;
    request.target = Some(InputSubmissionTarget::StatusDiff {
        action: StatusDiffAction::RequestChanges,
        context: Box::new(StatusDiffContext {
            location: "source.txt".into(),
            excerpt: vec![
                "+example".into(),
                String::new(),
                "Selected source:".into(),
                "```text source.txt#L1-L1".into(),
                "example".into(),
                "```".into(),
            ],
            quote: None,
            thread: discussion_session_id
                .iter()
                .map(|_| StatusDiffExchange {
                    request: "Explain this change.".into(),
                    replies: vec!["Explanation".into()],
                })
                .collect(),
            source: Some(StatusDiffSource {
                checkout: None,
                workspace: test.state.path().to_string_lossy().into_owned(),
                base: "base".into(),
                path: "source.txt".into(),
                fingerprint: "raw:new:0".into(),
                discussion_session_id,
                snapshot: Some(status_snapshot()),
            }),
        }),
    });
    Ok(request)
}

#[tokio::test]
async fn status_request_follows_only_its_exchange_in_the_active_session() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Earlier unrelated question").await?;
    let hold = "active-change";
    test.provider()
        .turn([step::response("Updated the file."), step::barrier(hold)])
        .await?;
    let request = status_change(&test, None)?;
    test.client.rpc(Some(&test.session), request).await?;
    test.client.wait(&test.session, hold).await?;
    let requested = || ListThreadExchanges {
        change_input_id: Some("status-change".into()),
        ..Default::default()
    };
    let rows = test.client.rpc(Some(&test.session), requested()).await?;
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].prompt.as_deref(), Some("Make the change."));
    assert_eq!(rows[0].active_state, Some(ExchangeState::Running));
    // The provider reaches its barrier before the owner consumes its observations.
    let mut response = loop {
        let status = test
            .client
            .rpc(Some(&test.session), GetThreadStatus::default())
            .await?
            .context("missing live request status")?;
        assert_eq!(status.exchange_id, rows[0].exchange_id);
        if let Some(response) = status.response {
            break response;
        }
        tokio::task::yield_now().await;
    };
    let stream = std::mem::replace(&mut response.stream_id, "message:reply".into());
    forge_test_support::protocol::assert_matches_recording("discussion-response.json", &response);
    test.client.release(&test.session, hold).await?;
    settled(&test.store, &test.session, 2).await?;
    test.chat("Later unrelated question").await?;
    let saved = test.client.rpc(Some(&test.session), requested()).await?;
    assert_eq!(saved.len(), 1);
    assert_eq!(saved[0].exchange_id, rows[0].exchange_id);
    assert!(saved[0].active_state.is_none());
    let exchange = serde_json::to_value(&saved[0])?;
    assert_eq!(exchange["response"], response.text);
    assert_eq!(exchange["response_stream_id"], stream);
    assert!(saved[0].opening_context.is_none());
    let context = test
        .client
        .rpc(
            Some(&test.session),
            ListThreadExchanges {
                include_handoff: true,
                ..requested()
            },
        )
        .await?;
    assert_eq!(
        context[0].opening_context.as_deref(),
        Some("+example\n\nSelected source:\n```text source.txt#L1-L1\nexample\n```")
    );
    test.shutdown().await
}

#[tokio::test]
async fn thread_archive_stops_only_the_validated_status_input() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold(&test.session).await?;
    let request = status_change(&test, None)?;
    test.client.rpc(Some(&test.session), request).await?;
    test.client.wait(&test.session, &hold).await?;
    let archive = |id: &str| ArchiveThread::ChangeRequest {
        input_id: id.into(),
    };
    assert!(
        test.client
            .rpc(Some(&test.session), archive("other"))
            .await
            .is_err()
    );
    assert_eq!(
        test.store.list_exchange(&test.session)?[0].state(),
        ExchangeState::Running
    );
    let result = test
        .client
        .rpc(Some(&test.session), archive("status-change"))
        .await
        .context("archive the active Status change")?;
    assert!(result.archived);
    assert_eq!(
        test.store.list_exchange(&test.session)?[0].state(),
        ExchangeState::Cancelled
    );
    // Stop acknowledges before native collection. Configuration waits for that boundary.
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().effort("high")?,
        )
        .await
        .context("collect the archived Status exchange before shutdown")?;
    test.shutdown().await.context("shutdown after archiving")
}

#[tokio::test]
async fn review_thread_archive_leaves_other_requests_in_a_closed_session_visible() -> Result<()> {
    use forge_harness::protocol::review_thread::{
        ListReviewThreads, ReviewThreadAction, ReviewThreadEntry, ReviewThreadScope,
        UpdateReviewThread,
    };
    use forge_harness::protocol::session::{ListSessions, StopSession};

    let mut test = SessionFixture::builder().open().await?;
    let workspace = test.state.path().to_string_lossy().into_owned();
    let scope = ReviewThreadScope::Worktree {
        workspace: workspace.clone(),
        head: "base".into(),
        checkout: None,
    };
    for (index, id, prompt) in [
        (0, "orchard", "Check the apple yield"),
        (1, "garden", "Check the soil"),
    ] {
        test.provider().respond("Reviewed").await?;
        let input = ApplyInput::submit(id, prompt, InputIntent::Queue)?;
        test.client.rpc(Some(&test.session), input).await?;
        let exchanges = settled(&test.store, &test.session, index + 1).await?;
        let update = UpdateReviewThread {
            scope: scope.clone(),
            thread_id: id.into(),
            action: ReviewThreadAction::Append {
                source_scope: SourceScope::Status {
                    workspace: workspace.clone(),
                    base: "base".into(),
                    checkout: None,
                },
                anchor: Box::new(SourceAnchor::Status {
                    path: format!("{id}.txt"),
                    fingerprint: "raw:new:0".into(),
                    line_range: None,
                    snapshot: None,
                }),
                entry: ReviewThreadEntry {
                    session_id: test.session.clone(),
                    input_id: id.into(),
                    prompt: prompt.into(),
                    exchange_id: None,
                },
            },
        };
        test.client.rpc(None, update).await?;
        let link = UpdateReviewThread {
            scope: scope.clone(),
            thread_id: id.into(),
            action: ReviewThreadAction::LinkExchange {
                session_id: test.session.clone(),
                input_id: id.into(),
                exchange_id: exchanges[index].id.clone(),
            },
        };
        let linked = test.client.rpc(None, link).await?;
        assert_eq!(
            linked.entries[0].exchange_id.as_deref(),
            Some(exchanges[index].id.as_str())
        );
    }
    test.client.rpc(Some(&test.session), StopSession {}).await?;
    test.client
        .rpc(
            None,
            UpdateReviewThread {
                scope: scope.clone(),
                thread_id: "orchard".into(),
                action: ReviewThreadAction::Archive {},
            },
        )
        .await?;
    let sessions = test.client.rpc(None, ListSessions::all()).await?;
    let entry = sessions
        .iter()
        .find(|entry| entry.listed.session.id == test.session)
        .context("missing conversation")?;
    assert!(!entry.listed.archived && !entry.active);
    let remaining = test.client.rpc(None, ListReviewThreads { scope }).await?;
    assert_eq!(remaining.len(), 1);
    assert_eq!(remaining[0].thread_id, "garden");
    let reference = &remaining[0].entries[0];
    let displayed = test
        .client
        .rpc(
            Some(&reference.session_id),
            ListThreadExchanges {
                input_id: Some(reference.input_id.clone()),
                exchange_id: reference.exchange_id.clone(),
                ..Default::default()
            },
        )
        .await?;
    assert_eq!(displayed.len(), 1);
    assert_eq!(displayed[0].prompt.as_deref(), Some("Check the soil"));
    test.shutdown().await
}

#[tokio::test]
async fn thread_archive_leaves_a_later_unrelated_turn_running() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let request = status_change(&test, None)?;
    test.client.rpc(Some(&test.session), request).await?;
    settled(&test.store, &test.session, 1).await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let archive = ArchiveThread::ChangeRequest {
        input_id: "status-change".into(),
    };
    let result = test.client.rpc(Some(&test.session), archive).await?;
    assert!(result.archived);
    test.client.release(&test.session, &hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 2).await?[1].state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn queued_changes_link_the_discussion_to_the_resulting_exchange() -> Result<()> {
    let InlineDiscussion {
        mut test,
        hold,
        id,
        scope,
    } = inline_discussion().await?;
    let request = status_change(&test, Some(id.clone()))?;
    test.client.rpc(Some(&test.session), request).await?;
    let queued = test
        .client
        .rpc(None, ListStatusChanges(scope.clone()))
        .await?;
    assert_eq!(queued[0].input_id, "status-change");
    assert!(queued[0].exchange_id.is_none());
    assert_eq!(queued[0].source.snapshot, Some(status_snapshot()));
    test.client.release(&test.session, &hold).await?;
    settled(&test.store, &test.session, 3).await?;
    let link = test.client.rpc(None, ListStatusChanges(scope)).await?;
    assert_eq!(link.len(), 1);
    assert_eq!(link[0].source, queued[0].source);
    assert_eq!(
        link[0].source.discussion_session_id.as_deref(),
        Some(id.as_str())
    );
    use forge_harness::protocol::history::{TranscriptFocus, TranscriptRequest};
    let focus = TranscriptFocus {
        exchange_id: link[0].exchange_id.clone().context("missing exchange")?,
        stream_id: link[0].stream_id.clone().context("missing stream")?,
    };
    let timeline = test
        .client
        .rpc(
            Some(&test.session),
            TranscriptRequest {
                width: Default::default(),
                focus: Some(focus),
            },
        )
        .await?;
    assert!(timeline.focus_block.is_some());
    test.shutdown().await
}

#[tokio::test]
async fn failed_discussion_fork_reports_an_unavailable_native_checkpoint() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Remember this").await?;
    let hold = test.client.hold_turn(&test.session).await?;
    test.seed_missing_native_checkpoint()?;
    let open = discussion(&test.state);
    let fork_id = open.fork_session_id.to_string();
    let id = fork_id.as_str();
    let failure = test
        .client
        .rpc(Some(&test.session), open.clone())
        .await
        .unwrap_err();
    assert!(
        format!("{failure:#}").to_lowercase().contains("checkpoint"),
        "{failure:#}"
    );
    assert!(test.store.load_session(id)?.is_none());
    test.client.release(&test.session, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn nested_aside_keeps_its_original_session() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Remember this").await?;
    let aside = fork(
        &mut test.client,
        &test.store,
        &test.session,
        ForkSession {
            aside: true,
            ..ForkSession::default()
        },
    )
    .await?;
    let nested = fork(
        &mut test.client,
        &test.store,
        &aside,
        ForkSession::default(),
    )
    .await?;
    let saved = test
        .store
        .load_session(&nested)?
        .context("missing nested aside")?;
    assert_eq!(saved.aside.context("lost origin")?.session_id, test.session);
    test.shutdown().await
}

#[tokio::test]
async fn aside_can_steer_and_queue_messages_for_its_active_origin() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Remember this").await?;
    let aside = fork(
        &mut test.client,
        &test.store,
        &test.session,
        ForkSession {
            aside: true,
            ..ForkSession::default()
        },
    )
    .await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let running = test.store.list_exchange(&test.session)?[1].id.clone();
    test.client
        .provider(&aside)
        .turn([
            step::inspect_exchange(&test.session, &running),
            step::origin_message("Check the cache.", step::OriginMessageMode::Steer),
            step::origin_message("Use the settled cache key.", step::OriginMessageMode::Queue),
        ])
        .await?;
    test.client
        .submit(&aside, "report-back", "Tell the origin what you found")
        .await?;
    let exchanges = settled(&test.store, &aside, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let queue = test
        .client
        .rpc(
            Some(&test.session),
            forge_harness::protocol::input::GetInput {},
        )
        .await?;
    assert!(
        queue
            .messages
            .iter()
            .any(|message| message.text.ends_with("Use the settled cache key.")),
        "{queue:?}"
    );
    test.submit("Check the index.").await?;
    loop {
        let exchange = test
            .store
            .load_exchange(&running)?
            .context("missing held exchange")?;
        let accepted = exchange
            .input_nodes()
            .filter(|input| input.saved_steer_id.is_some())
            .count();
        forge_harness::ensure!(accepted <= 2, "duplicate steering receipt");
        if accepted == 2 {
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.release(&test.session, &hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 3).await?[1].turn.len(),
        1
    );
    test.shutdown().await
}

#[tokio::test]
async fn queued_aside_messages_wait_for_their_turn_and_stop_discards_them() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.chat("Catalog the seed packets.").await?;
    let aside = fork(
        &mut test.client,
        &test.store,
        &test.session,
        ForkSession {
            aside: true,
            ..ForkSession::default()
        },
    )
    .await?;

    let held = test.client.hold_turn(&test.session).await?;
    let first = "Sort the basil packets.";
    let second = "Count the thyme packets.";
    test.client
        .provider(&aside)
        .turn([
            step::origin_message(first, step::OriginMessageMode::Queue),
            step::origin_message(second, step::OriginMessageMode::Queue),
        ])
        .await?;
    test.client
        .submit(&aside, "seed-notes", "Send the sorting notes.")
        .await?;
    settled(&test.store, &aside, 1).await?;

    test.client
        .provider(&test.session)
        .turn([step::barrier("sort-basil")])
        .await?;
    test.client.release(&test.session, &held).await?;
    let prompt = test.client.wait(&test.session, "sort-basil").await?;
    assert_eq!(prompt.matches(first).count(), 1, "{prompt}");
    assert!(!prompt.contains(second), "{prompt}");

    let stopped = test.client.stop(&test.session, "stop-sorting").await?;
    assert!(stopped.input.messages.is_empty(), "{stopped:?}");
    test.client
        .provider(&test.session)
        .turn([step::barrier("pack-tools")])
        .await?;
    test.client
        .submit(&test.session, "pack-tools", "Put away the trowels.")
        .await?;
    let prompt = test.client.wait(&test.session, "pack-tools").await?;
    assert_eq!(prompt, "Put away the trowels.");
    test.client.release(&test.session, "pack-tools").await?;
    settled(&test.store, &test.session, 4).await?;
    test.shutdown().await
}
