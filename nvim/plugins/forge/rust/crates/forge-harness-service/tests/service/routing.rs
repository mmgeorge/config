use super::{Client, initialize, service};
use forge_harness::error::{Context, Result};
use forge_harness::protocol::configuration::ConfigureSession;
use forge_harness::protocol::history::{
    ListExchanges, ListPlans, SessionPerformance, TranscriptRequest, UsageBreakdown, UsageView,
};
use forge_harness::{
    attachment::PromptDraft,
    protocol::session::{
        DeleteSession, ListSessions, NewSessionRequest, RecallPrompt, RecordPrompt,
        SessionPreviewRequest,
    },
};
use forge_harness::{
    protocol::{
        session::SessionSnapshot,
        settings::{GetTask, OpenPermissions},
    },
    session::receipts::CommandIdentity,
};
use forge_protocol::RpcRequest;
use serde::{Deserialize, Serialize};
use std::time::Duration;

/// Read saved projections and reports after reopening only workspace services.
#[tokio::test]
async fn saved_history_does_not_require_an_open_conversation() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let opened = host.open_session(1, initialize(&fixture)?).await?;
    let snapshot: SessionSnapshot = opened.decode_result()?.context("session did not open")?;
    let id = snapshot.session.id;
    Client::new(&host)
        .rpc(
            Some(id.as_str()),
            ConfigureSession::default().show_sticky_prompt(false),
        )
        .await?;
    host.sessions.shutdown(Duration::from_secs(2)).await?;
    let reader = service();
    let initialized = reader.initialize_services(2, initialize(&fixture)?).await?;
    assert!(initialized.error().is_none(), "{:?}", initialized.error());
    let mut client = Client::new(&reader);
    client
        .rpc(None, SessionPreviewRequest::new(&id, 24))
        .await?;
    let session = Some(id.as_str());
    let transcript = client.rpc(session, TranscriptRequest::default()).await?;
    assert_eq!(transcript.session.id, id);
    assert!(!transcript.show_sticky_prompt);
    let usage = client
        .rpc(
            session,
            UsageBreakdown {
                view: UsageView::Overview,
            },
        )
        .await?;
    assert_eq!(usage.total.name, "Total");
    assert!(usage.notices.is_empty());
    client.rpc(session, SessionPerformance {}).await?;
    reader.sessions.shutdown(Duration::from_secs(2)).await?;
    Ok(())
}

/// Selecting a provider must leave session initialization to the caller.
#[tokio::test]
async fn provider_selection_survives_initialization_and_a_rejected_update() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let provider = host.sessions.providers.default_id();
    assert!(!host.sessions.initialized().await);
    use forge_harness::protocol::settings::SetProvider;
    let selected = client
        .rpc(
            None,
            SetProvider {
                data_root: Some(fixture.path().join("data")),
                provider: provider.as_str().into(),
            },
        )
        .await?;
    assert_eq!(selected.provider.as_deref(), Some(provider.as_str()));
    assert!(!host.sessions.initialized().await);
    let initialized = host.initialize_services(2, initialize(&fixture)?).await?;
    assert!(initialized.error().is_none(), "{:?}", initialized.error());
    assert!(
        client
            .rpc_response(
                None,
                SetProvider {
                    data_root: None,
                    provider: "missing-provider".into()
                }
            )
            .await
            .is_err()
    );
    assert_eq!(
        host.sessions
            .provider_preference(&fixture.path().join("data"), None)?,
        selected.provider,
    );
    host.sessions.shutdown(Duration::from_secs(2)).await
}

/// Replaying a task alias after clearing its task preserves the original receipt.
#[tokio::test]
async fn task_alias_reuses_the_command_identity() -> Result<()> {
    use forge_harness::protocol::{CommandCompletionState, SessionCommand, TaskReceipt};

    #[derive(Serialize)]
    struct PauseGoal {
        #[serde(rename = "_command")]
        command: CommandIdentity,
    }
    impl RpcRequest for PauseGoal {
        const METHOD: &'static str = "session.active.goal.pause";
        type Response = TaskReceipt;
    }

    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = Some(test.session.as_str());
    let hold = test.client.hold(&test.session).await?;
    test.client
        .rpc(
            session,
            SessionCommand::goal("start", "Review an inventory"),
        )
        .await?;
    test.client.wait(&test.session, &hold).await?;
    let pause = || PauseGoal {
        command: CommandIdentity {
            id: "pause-task".into(),
            runtime_epoch: None,
        },
    };
    let receipt = test.client.rpc(session, pause()).await?;
    assert_eq!(receipt.id, "pause-task");
    assert!(matches!(receipt.state, CommandCompletionState::Completed));

    test.client
        .rpc(session, SessionCommand::clear("clear"))
        .await?;
    let replay = test.client.rpc(session, pause()).await?;
    assert_eq!(replay.id, receipt.id);
    assert!(matches!(replay.state, CommandCompletionState::Completed));
    assert!(
        test.client
            .state(&test.session)
            .await?
            .session
            .active_task
            .is_none()
    );
    test.shutdown().await
}

/// Queries and edits to other sessions must still complete while the provider holds a turn.
#[tokio::test]
async fn prompt_recall_and_renaming_stay_available_during_execution() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let client = &mut test.client;
    let id = &test.session;
    let hold = client.hold_turn(id).await?;
    let session = Some(id.as_str());
    let draft = PromptDraft {
        text: "recorded during execution".into(),
        attachments: Vec::new(),
    };
    client.rpc(session, RecordPrompt(draft.clone())).await?;
    let recall = client.rpc(session, RecallPrompt::default()).await?;
    assert_eq!(
        recall.entry.context("missing recorded prompt")?.draft,
        draft
    );
    client
        .rpc(
            session,
            forge_harness::protocol::session::RenameSession::new(id, "active rename"),
        )
        .await?;
    let state = client.state(id).await?;
    assert_eq!(state.session.name, "active rename");
    assert!(state.prompt_recall);
    assert!(state.prompt_history.is_none());
    client.release(id, &hold).await?;
    test.shutdown().await
}

#[tokio::test]
async fn session_queries_complete_during_a_running_turn() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let client = &mut test.client;
    let id = &test.session;
    let inactive = crate::startup::saved_session(client, id).await?;
    let hold = client.hold_turn(id).await?;
    let session = Some(id.as_str());
    client
        .rpc(
            session,
            DeleteSession {
                session_id: inactive.id,
            },
        )
        .await?;
    client.rpc(session, ListPlans {}).await?;
    client.rpc(session, ListExchanges {}).await?;
    client.rpc(session, GetTask {}).await?;
    client.rpc(session, OpenPermissions {}).await?;
    client.rpc(session, ListSessions::all()).await?;
    client
        .rpc(session, SessionPreviewRequest::new(id, 24))
        .await?;
    let other = client.rpc(session, NewSessionRequest::default()).await?;
    assert_ne!(&other.session.id, id);
    client.release(id, &hold).await?;
    test.shutdown().await
}

#[derive(Serialize)]
struct SourcePosition {
    path: &'static str,
    line: u32,
    column: u32,
}

#[derive(Deserialize)]
struct EditorCallback {
    id: String,
}

/// Authorize and answer the real provider callback only for its owning session and request.
#[tokio::test]
async fn lsp_callbacks_enforce_session_and_request_ownership() -> Result<()> {
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    use forge_test::provider::{MockProvider, call_tool, held_provider};

    let providers = MockProvider::default();
    let (native, mut turns) = held_provider(super::descriptor());
    providers.session(super::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let source = "pub fn callback_source() {}\n";
    let path = test.state.path().join("source.rs");
    std::fs::write(&path, source)?;
    let prompt = test.submit("Inspect source.rs").await?;
    let turn = turns.recv().await.context("missing LSP turn")?;
    use forge_harness::protocol::lsp::{Analysis, Analyze, Authorize, Reply, Respond};
    let query = call_tool(
        &turn.request,
        "lsp_context",
        SourcePosition {
            path: "source.rs",
            line: 1,
            column: 1,
        },
    );
    let callback = async {
        let EditorCallback { id } = test
            .client
            .wait_for_event::<EditorCallback>(|event, _| event == "lsp.request")
            .await?;
        let session = Some(test.session.as_str());
        let path = path.to_string_lossy().into_owned();
        let paths = Authorize {
            id: id.clone(),
            paths: vec![path.clone()],
        };
        assert!(
            test.client
                .rpc(Some("unrelated-session"), paths.clone())
                .await
                .is_err()
        );
        let authorized = test.client.rpc(session, paths).await?;
        assert!(authorized[&path]);
        let analyzed = test
            .client
            .rpc(
                session,
                Analyze {
                    id: id.clone(),
                    path: path.clone(),
                    source: source.into(),
                    source_offset: None,
                    source_total: None,
                },
            )
            .await?;
        let Analysis::Complete { declarations, .. } = analyzed else {
            forge_harness::bail!("complete buffer did not produce declarations");
        };
        assert!(
            declarations
                .iter()
                .any(|declaration| declaration.name == "callback_source")
        );
        let reply = Respond {
            id,
            result: Reply::buffer_line(path, 1, 8, "pub fn callback_source()"),
            failure: None,
        };
        assert!(test.client.rpc(session, reply.clone()).await?.accepted);
        assert!(test.client.rpc(session, reply).await.is_err());
        Ok::<_, forge_harness::HarnessError>(())
    };
    let (result, ()) = tokio::try_join!(
        async { Ok::<_, forge_harness::HarnessError>(query.await?) },
        callback
    )?;
    assert!(
        !result.is_failure() && result.text.contains("callback_source"),
        "{}",
        result.text
    );
    turn.finish(TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    })?;
    test.settled(&prompt).await?;
    test.shutdown().await
}

#[tokio::test]
async fn stopping_a_pending_lsp_tool_returns_a_failed_reply() -> Result<()> {
    let (native, mut turns) = forge_test::provider::held_provider(super::descriptor());
    let mut test = ledger_lsp_session(native).await?;
    test.submit("Inspect the ledger definition").await?;
    let turn = turns.recv().await.context("missing ledger turn")?;
    let stop = async {
        test.client
            .wait_for_event::<EditorCallback>(|event, _| event == "lsp.request")
            .await?;
        test.client.cancel_turn(&test.session).await?;
        Ok::<_, forge_harness::HarnessError>(())
    };
    let (reply, ()) = tokio::try_join!(query_ledger_definition(&turn.request), stop)?;
    assert!(reply.is_failure());
    test.shutdown().await
}

#[tokio::test]
async fn retrying_an_abandoned_lsp_read_returns_a_failed_reply() -> Result<()> {
    use forge_provider_api::control::{ToolCall, ToolCallId};

    let (native, mut turns) = forge_test::provider::held_provider(super::descriptor());
    let mut test = ledger_lsp_session(native).await?;
    let prompt = test.submit("Inspect the ledger definition").await?;
    let turn = turns.recv().await.context("missing ledger turn")?;
    let call = ToolCall::new(
        ToolCallId::new("ledger-definition")?,
        "lsp_context",
        SourcePosition {
            path: "ledger.rs",
            line: 1,
            column: 1,
        },
    )?;
    let invoke = || {
        turn.request
            .provider_tools
            .call_reply(&turn.request.scope, call.clone())
    };
    {
        let call = invoke();
        tokio::pin!(call);
        tokio::select! {
            result = &mut call => panic!("read finished before the editor reply: {result:?}"),
            callback = test.client.wait_for_event::<EditorCallback>(|event, _| event == "lsp.request") => { callback?; }
        }
    }
    assert!(invoke().await?.is_failure());
    turn.finish(forge_provider_api::turn::TurnOutcome::Completed {
        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
    })?;
    test.settled(&prompt).await?;
    test.shutdown().await
}

#[tokio::test]
async fn interrupting_a_pending_lsp_tool_returns_a_failed_reply() -> Result<()> {
    use forge_harness::protocol::input::InterruptTurn;
    use forge_provider_api::{
        ProviderError,
        turn::{TurnCompletionReason, TurnOutcome},
    };

    let (native, mut turns) = forge_test::provider::held_provider(super::descriptor());
    let (offered, mut offers) = tokio::sync::mpsc::unbounded_channel();
    let interrupted = std::sync::Arc::new(tokio::sync::Notify::new());
    let release = interrupted.clone();
    native.with_steering(move |request| {
        let _ = offered.send(request.scope.turn_id);
        let interrupted = interrupted.clone();
        async move {
            interrupted.notified().await;
            Err(ProviderError::InputNotConsumed(None))
        }
    });
    native.with_interrupt_settlement(move |_| {
        release.notify_one();
        async { Ok(()) }
    });

    let mut test = ledger_lsp_session(native).await?;
    let opening = test.submit("Inspect the ledger definition").await?;
    let turn = turns.recv().await.context("missing ledger turn")?;
    let interrupt = async {
        test.client
            .wait_for_event::<EditorCallback>(|event, _| event == "lsp.request")
            .await?;
        test.client
            .submit(&test.session, "audit-tax", "Inspect the tax calculation")
            .await?;
        assert_eq!(
            offers.recv().await,
            Some(turn.request.scope.turn_id.clone())
        );
        test.client.rpc(Some(&test.session), InterruptTurn {}).await
    };
    let (reply, receipt) = tokio::try_join!(query_ledger_definition(&turn.request), interrupt)?;
    assert!(!receipt.no_work());
    assert!(reply.is_failure());
    let successor = turns.recv().await.context("missing successor turn")?;
    // A late callback remains attached to the interrupted turn.
    assert!(query_ledger_definition(&turn.request).await?.is_failure());
    assert_eq!(
        successor.request.scope.exchange_id,
        turn.request.scope.exchange_id
    );
    assert_eq!(
        successor
            .request
            .input
            .restarted_steering_ids()
            .collect::<Vec<_>>(),
        ["audit-tax"]
    );
    successor.finish(TurnOutcome::Completed {
        stop_reason: TurnCompletionReason::Normal,
    })?;
    test.settled(&opening).await?;
    test.shutdown().await
}

async fn ledger_lsp_session(
    native: std::sync::Arc<forge_test::provider::EventFixtureProvider>,
) -> Result<forge_test::SessionFixture> {
    let providers = forge_test::provider::MockProvider::default();
    providers.session(super::with_models(native));
    let test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    std::fs::write(test.state.path().join("ledger.rs"), "fn subtotal() {}\n")?;
    Ok(test)
}

async fn query_ledger_definition(
    request: &forge_provider_api::PromptRequest,
) -> Result<forge_provider_api::control::ToolReply> {
    Ok(forge_test::provider::call_tool(
        request,
        "lsp_context",
        SourcePosition {
            path: "ledger.rs",
            line: 1,
            column: 1,
        },
    )
    .await?)
}
