//! Session opens preserve running roots, and lifecycle failures leave sessions reachable.

use super::super::{prepare_new_session, start_session_fork};
use super::bootstrap::{initialize, service};
use super::fork::fork_transcript;
use super::owner_transition::{finish_first_exchange, settle_exchanges, submit_input};
use super::response_for;
use crate::provider::mock_response::MockResponseCommand;
use crate::session::{ProviderForkState, SessionStore};
use crate::storage::{HistoryReader, SqliteStore};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::time::Duration;
use tokio::sync::Semaphore;

/// Create and resume another provider's roots while the first provider owns a live turn.
#[test]
fn cross_provider_root_open_preserves_running_turn() -> Result<()> {
    run_on_host_worker(verify_cross_provider_root_open())
}

async fn verify_cross_provider_root_open() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&source).await?;
    let execution = controller.broker.lock().await.execution_registry();
    let owner = execution
        .owner(crate::provider::ThreadOwner::root(&source))
        .await?;
    let mock = controller.provider_handle();
    let script = mock
        .mock_response_control()
        .context("mock controls missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();

    let alternate = forge_providers::registry::select("claude")?;
    let descriptor = forge_providers::registry::descriptor(&alternate)?;
    let opening = Arc::new(Semaphore::new(0));
    let allow_open = Arc::new(Semaphore::new(0));
    let alternate_prompt = Arc::new(Semaphore::new(0));
    let native = crate::provider::test_support::EventFixtureProvider::new(descriptor.clone(), {
        let alternate_prompt = alternate_prompt.clone();
        move |request, _, start, _| {
            let alternate_prompt = alternate_prompt.clone();
            async move {
                assert_eq!(
                    request.configuration.model.model.as_deref(),
                    Some("alternate-model")
                );
                assert_eq!(
                    request.configuration.model.reasoning,
                    forge_provider_api::ReasoningSelection::Level("high".into())
                );
                start.observed(1).await?;
                alternate_prompt.add_permits(1);
                Ok(crate::provider::test_support::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        }
    })
    .with_session_open({
        let opening = opening.clone();
        let allow_open = allow_open.clone();
        move |_| {
            let opening = opening.clone();
            let allow_open = allow_open.clone();
            async move {
                opening.add_permits(1);
                allow_open.acquire().await.unwrap().forget();
                Ok(())
            }
        }
    });
    native.with_models(vec![serde_json::from_value(json!({
        "id":"alternate-model", "reasoning":["high"], "context_window":[],
        "vision":false, "is_default":true,
    }))?]);
    crate::broker::test::install_root_provider_fixture(&registry.runtime, native.registration());

    let data_root = std::path::Path::new(&registry.initialize.data_root);
    let mut saved =
        crate::storage::test::session("saved-alternate", &registry.initialize.workspace);
    saved.name = "saved alternate provider".into();
    saved.provider = alternate.to_string();
    saved.provider_label = descriptor.label;
    SqliteStore::open(data_root)?.save_session(&saved)?;

    let hold = script
        .dispatch(
            &source,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    Box::pin(submit_input(
        &host,
        &controller,
        &source,
        2,
        "held-input",
        "Keep running",
        &sink,
    ))
    .await?;
    script
        .dispatch(
            &source,
            MockResponseCommand::Wait {
                id: hold_id.clone(),
            },
        )
        .await?;

    for (id, method, params) in [
        (
            3,
            "session.new",
            json!({"source_session_id": source, "provider": alternate, "wait_for_provider": true,
                "model": "alternate-model", "reasoning_effort": "high"}),
        ),
        (
            4,
            "session.resume",
            json!({"session_id": saved.id, "wait_for_provider": true}),
        ),
    ] {
        let mut dispatch = Box::pin(host.dispatch(
            Some(source.clone()),
            Request {
                id,
                method: method.into(),
                params,
            },
            &sink,
        ));
        if method == "session.resume" {
            dispatch.await?;
            let response = response_for(&mut output, id).await?;
            assert_eq!(response["result"]["session"]["id"], saved.id, "{response}");
            assert_eq!(
                response["result"]["session"]["provider"],
                alternate.as_str()
            );
            assert!(
                opening.try_acquire().is_err(),
                "reopen started the provider"
            );
            assert!(owner.active_invocation_snapshot()?.is_some());
            continue;
        }
        tokio::select! {
            started = opening.acquire() => started?.forget(),
            completed = &mut dispatch => {
                completed?;
                let response = response_for(&mut output, id).await?;
                anyhow::bail!("{method} answered before opening the alternate provider: {response}");
            }
        }
        let mut response = std::pin::pin!(response_for(&mut output, id));
        assert!(futures_util::poll!(response.as_mut()).is_pending());
        allow_open.add_permits(1);
        dispatch.await?;
        let response = response.await?;
        let session = &response["result"]["session"];
        assert_eq!(session["provider"], alternate.as_str(), "{response}");
        assert_eq!(session["model"], "alternate-model", "{response}");
        assert_eq!(session["effort"], "high", "{response}");
        assert!(
            HistoryReader::current(data_root)?
                .load_preference(&registry.initialize.workspace, alternate.as_str())?
                .is_none()
        );
        let alternate_session = session["id"].as_str().context("alternate ID missing")?;
        let alternate_controller = registry.resolve(alternate_session).await?;
        let catalog = alternate_controller.catalog_request.read().await.clone();
        assert!(matches!(
            alternate_controller
                .provider_handle()
                .query_context(&catalog)
                .await?,
            forge_provider_api::QueryContext::Binding(_)
        ));
        {
            alternate_controller.attach_input(&sink).await?;
            Box::pin(submit_input(
                &host,
                &alternate_controller,
                alternate_session,
                5,
                "alternate-input",
                "Use the alternate provider",
                &sink,
            ))
            .await?;
            alternate_prompt.acquire().await?.forget();
            settle_exchanges(&alternate_controller, alternate_session, 1).await?;
        }
        assert!(Arc::ptr_eq(&mock, &controller.provider_handle()));
        assert!(owner.active_invocation_snapshot()?.is_some());
    }

    script
        .dispatch(&source, MockResponseCommand::Release { id: hold_id })
        .await?;
    settle_exchanges(&controller, &source, 1).await?;
    host.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Validate exact creation settings without changing the source or workspace defaults.
#[tokio::test]
async fn session_new_validates_session_local_model() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let store = HistoryReader::current(std::path::Path::new(&registry.initialize.data_root))?;
    let before = store.load_session(&source)?.context("source missing")?;
    let preferences = serde_json::to_value(store.load_preference(&before.workspace, "mock")?)?;
    let count = store.list_session(None)?.len();
    let (sink, mut output) = forge_protocol::outbound::channel();

    for (id, params, message) in [
        (2, json!({"model": "missing"}), "does not offer model"),
        (
            3,
            json!({"model": "mock-alternate", "reasoning_effort": "HIGH"}),
            "does not offer reasoning effort",
        ),
        (
            4,
            json!({"reasoning_effort": "high"}),
            "reasoning_effort requires a model",
        ),
    ] {
        let error = host
            .dispatch(
                Some(source.clone()),
                Request {
                    id,
                    method: "session.new".into(),
                    params,
                },
                &sink,
            )
            .await
            .expect_err("invalid selection should reject creation");
        assert!(error.to_string().contains(message), "{error:#}");
    }
    assert_eq!(store.list_session(None)?.len(), count);

    for (id, params, model, effort) in [
        (
            5,
            json!({"model": "mock-alternate", "reasoning_effort": "high", "wait_for_provider": true}),
            "mock-alternate",
            "high",
        ),
        (
            6,
            json!({"model": "mock-alternate"}),
            "mock-alternate",
            "default",
        ),
        (7, json!({}), before.model.as_str(), before.effort.as_str()),
    ] {
        host.dispatch(
            Some(source.clone()),
            Request {
                id,
                method: "session.new".into(),
                params,
            },
            &sink,
        )
        .await?;
        let response = response_for(&mut output, id).await?;
        let session = &response["result"]["session"];
        assert_eq!(session["model"], model, "{response}");
        assert_eq!(session["effort"], effort, "{response}");
        let id = session["id"].as_str().context("new session ID missing")?;
        let saved = store.load_session(id)?.context("new session missing")?;
        assert_eq!(saved.model, model);
        assert_eq!(saved.effort, effort);
    }
    assert_eq!(
        serde_json::to_value(store.load_preference(&before.workspace, "mock")?)?,
        preferences
    );
    let after = store.load_session(&source)?.context("source missing")?;
    assert_eq!(after.model, before.model);
    assert_eq!(after.effort, before.effort);
    drop(store);
    host.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Distinguish loaded sessions from saved history without treating a preview as activation.
#[tokio::test]
async fn session_list_reports_live_ownership() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let saved = prepare_new_session(
        std::path::Path::new(&registry.initialize.data_root),
        &registry.initialize.client_id,
        "mock",
        false,
        &source,
        &json!({"name":"saved history"}),
        0,
    )?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    for (request_id, method, params, saved_active) in [
        (2, "session.list", json!({"scope":"all"}), false),
        (3, "session.preview", json!({"session_id":saved.id}), false),
        (4, "session.list", json!({"scope":"all"}), false),
        (
            5,
            "session.pin.set",
            json!({"session_id": saved.id, "pinned": true}),
            false,
        ),
        (
            6,
            "session.archive.set",
            json!({"session_id": saved.id, "archived": true}),
            false,
        ),
        (7, "session.resume", json!({"session_id":saved.id}), true),
        (8, "session.list", json!({"scope":"all"}), true),
    ] {
        Box::pin(host.dispatch(
            (method == "session.resume").then(|| source.clone()),
            Request {
                id: request_id,
                method: method.into(),
                params,
            },
            &sink,
        ))
        .await?;
        let response = response_for(&mut output, request_id).await?;
        assert!(response.get("error").is_none(), "{response}");
        if method == "session.list" {
            let entries = response["result"]
                .as_array()
                .context("session list missing")?;
            let source_entry = entries
                .iter()
                .find(|entry| entry["id"] == source)
                .context("source missing")?;
            let saved_entry = entries
                .iter()
                .find(|entry| entry["id"] == saved.id)
                .context("saved session missing")?;
            assert_eq!(source_entry["active"], true);
            assert_eq!(saved_entry["active"], saved_active);
            assert_eq!(saved_entry["pinned"], request_id == 8);
            assert_eq!(saved_entry["archived"], request_id == 8);
            assert_eq!(saved_entry["has_conversation"], false);
        } else if method == "session.pin.set" {
            assert_eq!(response["result"]["pinned"], true);
        } else if method == "session.archive.set" {
            assert_eq!(response["result"]["archived"], true);
        }
    }
    host.shutdown(Duration::from_secs(5)).await?;

    let restarted = service();
    let mut options = initialize(&fixture, "mock");
    options.session_id = Some(source.clone());
    restarted.open_session(9, options).await?;
    Box::pin(restarted.dispatch(
        Some(source),
        Request {
            id: 10,
            method: "session.list".into(),
            params: json!({"scope":"all"}),
        },
        &sink,
    ))
    .await?;
    let response = response_for(&mut output, 10).await?;
    let entries = response["result"]
        .as_array()
        .context("session list missing after restart")?;
    let saved_entry = entries
        .iter()
        .find(|entry| entry["id"] == saved.id)
        .context("saved history missing after restart")?;
    assert_eq!(
        saved_entry["active"], false,
        "live ownership must not be persisted"
    );
    assert_eq!(saved_entry["pinned"], true, "pins survive a host restart");
    assert_eq!(
        saved_entry["archived"], true,
        "archives survive a host restart"
    );
    restarted.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// A session that `session.new` created is listed, as loaded, by the next listing.
#[tokio::test]
async fn session_list_includes_a_session_new_created() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    host.dispatch(
        Some(source.clone()),
        Request {
            id: 2,
            method: "session.new".into(),
            params: json!({"source_session_id": source}),
        },
        &sink,
    )
    .await?;
    let created = response_for(&mut output, 2).await?;
    let created_id = created["result"]["session"]["id"]
        .as_str()
        .with_context(|| format!("created session missing: {created}"))?
        .to_owned();
    for (request_id, scope) in [(3, "repo"), (4, "all")] {
        host.dispatch(
            None,
            Request {
                id: request_id,
                method: "session.list".into(),
                params: json!({"scope": scope, "workspace": fixture.path()}),
            },
            &sink,
        )
        .await?;
        let response = response_for(&mut output, request_id).await?;
        let entries = response["result"]
            .as_array()
            .with_context(|| format!("session list missing: {response}"))?;
        let created_entry = entries
            .iter()
            .find(|entry| entry["id"] == created_id)
            .with_context(|| format!("new session missing from the {scope} list: {response}"))?;
        assert_eq!(created_entry["active"], true);
    }
    host.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Handoffs the alternate fixture provider received, one per prompt.
type RecordedHandoffs = Arc<std::sync::Mutex<Vec<Option<forge_provider_api::forge::Handoff>>>>;

/// Install a completing `claude` fixture provider that records each prompt's handoff.
fn install_recording_alternate(
    registry: &super::super::SessionControllerRegistry,
) -> Result<(String, RecordedHandoffs, Arc<Semaphore>)> {
    let alternate = forge_providers::registry::select("claude")?;
    let descriptor = forge_providers::registry::descriptor(&alternate)?;
    let handoffs: RecordedHandoffs = Arc::default();
    let prompted = Arc::new(Semaphore::new(0));
    let native = crate::provider::test_support::EventFixtureProvider::new(descriptor, {
        let handoffs = handoffs.clone();
        let prompted = prompted.clone();
        move |request, _, start, _| {
            let handoffs = handoffs.clone();
            let prompted = prompted.clone();
            async move {
                handoffs
                    .lock()
                    .expect("handoff recording poisoned")
                    .push(request.context.handoff.clone());
                start.observed(1).await?;
                prompted.add_permits(1);
                Ok(crate::provider::test_support::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                ))
            }
        }
    });
    native.with_models(vec![serde_json::from_value(json!({
        "id":"alternate-model", "reasoning":[], "context_window":[],
        "vision":false, "is_default":true,
    }))?]);
    crate::broker::test::install_root_provider_fixture(&registry.runtime, native.registration());
    Ok((alternate.to_string(), handoffs, prompted))
}

/// Fork an idle mock chat to the alternate provider: the fork is a fork of the source on the
/// other provider, its first prompt carries `<handoff>` with the source's prompt, its second
/// prompt carries none, and the source still accepts prompts on its own provider.
#[tokio::test]
async fn forking_a_chat_to_another_provider_delivers_the_handoff_once() -> Result<()> {
    Box::pin(verify_provider_fork_handoff()).await
}

async fn verify_provider_fork_handoff() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&source).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    finish_first_exchange(&host, &controller, &source, &sink).await?;
    let (alternate, handoffs, prompted) = install_recording_alternate(&registry)?;

    Box::pin(host.dispatch(
        Some(source.clone()),
        Request {
            id: 20,
            method: "session.new".into(),
            params: json!({
                "source_session_id": source, "provider": alternate,
                "fork": true, "wait_for_provider": true,
            }),
        },
        &sink,
    ))
    .await?;
    let response = response_for(&mut output, 20).await?;
    let fork_id = response["result"]["session"]["id"]
        .as_str()
        .with_context(|| format!("fork session missing: {response}"))?
        .to_owned();
    assert_eq!(response["result"]["session"]["provider"], alternate.as_str());

    let fork = registry.resolve(&fork_id).await?;
    fork.attach_input(&sink).await?;
    for (count, (request_id, input_id, text)) in [
        (21, "fork-first", "Which word did I ask you to remember?"),
        (22, "fork-second", "Thanks."),
    ]
    .into_iter()
    .enumerate()
    {
        Box::pin(submit_input(&host, &fork, &fork_id, request_id, input_id, text, &sink)).await?;
        prompted.acquire().await?.forget();
        settle_exchanges(&fork, &fork_id, count + 1).await?;
    }
    let recorded = handoffs.lock().expect("handoff recording poisoned").clone();
    assert_eq!(recorded.len(), 2, "{recorded:?}");
    let handoff = recorded[0].as_ref().context("first prompt carried no handoff")?;
    assert_eq!(handoff.source_session_id, source);
    assert_eq!(handoff.from_provider, "mock");
    let prompts: Vec<_> = handoff
        .exchanges
        .iter()
        .flat_map(|exchange| &exchange.entries)
        .filter_map(|entry| match entry {
            forge_provider_api::forge::HandoffEntry::Prompt { text, .. } => Some(text.as_str()),
            _ => None,
        })
        .collect();
    assert_eq!(prompts, ["Remember the word harbor"], "{handoff:?}");
    assert!(recorded[1].is_none(), "the handoff was sent twice");

    let timeline = fork_transcript(&host, &fork_id, &sink).await?;
    let inherited = timeline
        .find("Remember the word harbor")
        .context("missing inherited prompt")?;
    let local = timeline
        .find("Which word did I ask you to remember?")
        .context("missing first child prompt")?;
    assert!(inherited < local, "{timeline}");

    // The original chat keeps working on its own provider.
    Box::pin(submit_input(
        &host,
        &controller,
        &source,
        23,
        "source-after-fork",
        "Still here?",
        &sink,
    ))
    .await?;
    settle_exchanges(&controller, &source, 2).await?;
    assert_eq!(controller.provider_handle().descriptor().kind.as_str(), "mock");
    host.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Refuse a provider fork while the source's turn runs with input queued behind it, and refuse
/// one to the same provider, leaving no new session behind.
#[tokio::test]
async fn forking_a_busy_chat_or_to_the_same_provider_is_refused() -> Result<()> {
    Box::pin(verify_busy_provider_fork_refused()).await
}

async fn verify_busy_provider_fork_refused() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&source).await?;
    let script = controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move { while let Ok(Some(_)) = output.recv().await {} });
    let (alternate, handoffs, _) = install_recording_alternate(&registry)?;
    let data_root = std::path::Path::new(&registry.initialize.data_root);
    let sessions_before = SqliteStore::open(data_root)?.list_session(None)?.len();

    let hold = script
        .dispatch(&source, MockResponseCommand::Hold { mode: None, any_session: false })
        .await?;
    let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    Box::pin(submit_input(&host, &controller, &source, 2, "held", "Keep running", &sink)).await?;
    script
        .dispatch(&source, MockResponseCommand::Wait { id: hold_id.clone() })
        .await?;
    Box::pin(submit_input(&host, &controller, &source, 3, "queued", "Then this", &sink)).await?;

    for (id, provider, reason) in [
        (4, alternate.as_str(), "while the chat is working"),
        (5, "mock", "only when the provider differs"),
    ] {
        let refused = Box::pin(host.dispatch(
            Some(source.clone()),
            Request {
                id,
                method: "session.new".into(),
                params: json!({
                    "source_session_id": source, "provider": provider,
                    "fork": true, "wait_for_provider": true,
                }),
            },
            &sink,
        ))
        .await
        .expect_err("a busy or same-provider fork was admitted");
        assert!(format!("{refused:#}").contains(reason), "{refused:#}");
    }
    assert_eq!(
        SqliteStore::open(data_root)?.list_session(None)?.len(),
        sessions_before,
        "a refused fork left a session behind"
    );
    assert!(handoffs.lock().expect("handoff recording poisoned").is_empty());

    script
        .dispatch(&source, MockResponseCommand::Release { id: hold_id })
        .await?;
    settle_exchanges(&controller, &source, 2).await?;
    host.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

/// Stop a live session and reopen its history with an empty queue and authored recall.
#[test]
fn session_stop_preserves_saved_work_until_explicit_resume() -> Result<()> {
    run_on_host_worker(verify_session_stop())
}

fn run_on_host_worker(test: impl Future<Output = Result<()>> + Send + 'static) -> Result<()> {
    // Poll provider futures on a worker with the same stack as the Forge host.
    let runtime = tokio::runtime::Builder::new_multi_thread()
        .worker_threads(1)
        .thread_stack_size(8 * 1024 * 1024)
        .enable_all()
        .build()?;
    runtime.block_on(runtime.spawn(test))?
}

async fn verify_session_stop() -> Result<()> {
    // Hold a provider turn while a second input waits in its queue.
    let fixture = tempfile::tempdir()?;
    crate::checks::configure_fixture(fixture.path());
    let host = service();
    host.open_session(1, initialize(&fixture, "mock")).await?;
    let registry = host.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let old_epoch = controller.observer.runtime_epoch().to_owned();
    let provider = controller.provider_handle();
    let script = provider
        .mock_response_control()
        .context("mock controls missing")?;
    let hold = script
        .dispatch(
            &session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    Box::pin(submit_input(
        &host,
        &controller,
        &session,
        2,
        "running-input",
        "Hold this turn until the session stops",
        &sink,
    ))
    .await?;
    script
        .dispatch(&session, MockResponseCommand::Wait { id: hold_id })
        .await?;
    let queue = Arc::clone(&controller.coordinator.submissions);
    let dispatch = |target, id, method: &str, params| {
        Box::pin(host.dispatch(
            target,
            Request {
                id,
                method: method.to_owned(),
                params,
            },
            &sink,
        ))
    };
    let control_revision = queue.snapshot()?.control_revision;
    dispatch(
        Some(session.clone()),
        3,
        "session.active.input.apply",
        json!({"id":"queued-input","control_revision":control_revision,
            "action":{"kind":"submit","message":{
            "id":"queued-input","text":"Keep this queued","intent":"queue","attachments":[]}}}),
    )
    .await?;
    assert!(response_for(&mut output, 3).await?["error"].is_null());
    let queued = queue.snapshot()?;
    assert!(!queued.suspended);
    assert!(
        queued
            .messages
            .iter()
            .any(|input| input.id == "queued-input")
    );
    drop(controller);

    // Confirm the stop settled execution and reject the late request before listing history.
    dispatch(Some(session.clone()), 4, "session.active.stop", json!({})).await?;
    let stopped = response_for(&mut output, 4).await?;
    assert_eq!(
        stopped["result"],
        json!({"stopped":session,"runtime_epoch":old_epoch}),
        "{stopped}"
    );
    assert!(queue.snapshot()?.suspended);
    drop(queue);
    let history = SqliteStore::read_only(std::path::Path::new(&registry.initialize.data_root))?;
    let exchanges = history.list_exchange(&session)?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(
        exchanges[0].state(),
        crate::exchange::ExchangeState::Cancelled
    );
    dispatch(Some(session.clone()), 5, "session.active.state.get", json!({}))
        .await
        .expect_err("a late state read must not reopen the stopped session");
    dispatch(None, 6, "session.list", json!({"scope":"all"})).await?;
    let listed = response_for(&mut output, 6).await?;
    let entries = listed["result"]
        .as_array()
        .context("session list missing")?;
    let entry = entries
        .iter()
        .find(|entry| entry["id"] == session)
        .context("stopped session missing from saved history")?;
    assert_eq!(entry["active"], false, "{listed}");

    dispatch(
        Some(session.clone()),
        8,
        "session.active.stop",
        json!({}),
    )
    .await?;
    let retried = response_for(&mut output, 8).await?;
    assert_eq!(retried["result"], stopped["result"]);

    // The reopened owner has its own queue. Recall keeps the prompt the previous owner saved.
    dispatch(
        Some(session.clone()),
        7,
        "session.resume",
        json!({"session_id":session}),
    )
    .await?;
    let resumed = response_for(&mut output, 7).await?;
    assert_eq!(resumed["result"]["session"]["id"], session, "{resumed}");
    let reopened = registry.resolve(&session).await?;
    let new_epoch = reopened.observer.runtime_epoch();
    assert_ne!(new_epoch, old_epoch);
    assert_eq!(resumed["result"]["runtime_epoch"], new_epoch);
    let restored = reopened.coordinator.submissions.snapshot()?;
    assert!(restored.messages.is_empty());
    assert!(
        history
            .list_prompt_history()?
            .iter()
            .any(|prompt| prompt.text == "Keep this queued")
    );
    drop(reopened);
    host.shutdown(Duration::from_secs(1)).await?;
    Ok(())
}

/// A deletion that fails after it stopped the target's input evicts that controller, so the
/// session answers requests again and a retried deletion succeeds.
#[tokio::test]
async fn failed_deletion_evicts_the_stopping_controller() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let target = prepare_new_session(
        std::path::Path::new(&registry.initialize.data_root),
        &registry.initialize.client_id,
        "mock",
        false,
        &source,
        &json!({"name":"deletion target"}),
        0,
    )?
    .id;
    let controller = registry.resolve(&target).await?;
    // A subscription that ended in a panic fails deletion after its input is marked stopping.
    let failed_subscription = tokio::spawn(async { panic!("fixture subscription failure") });
    while !failed_subscription.is_finished() {
        tokio::task::yield_now().await;
    }
    *controller.timeout_task.lock().await = Some(failed_subscription);
    drop(controller);

    let (sink, mut output) = forge_protocol::outbound::channel();
    let delete = |id| Request {
        id,
        method: "session.delete".into(),
        params: json!({"session_id": target}),
    };
    let error = service
        .dispatch(Some(source.clone()), delete(2), &sink)
        .await
        .expect_err("the failed subscription fails deletion");
    assert!(
        format!("{error:#}").contains("session subscription failed before deletion"),
        "{error:#}"
    );
    assert!(
        !registry.controller_by_id.read().await.contains_key(&target),
        "a stopping controller must not keep answering for its session"
    );

    service
        .dispatch(Some(source.clone()), delete(3), &sink)
        .await?;
    let deleted = response_for(&mut output, 3).await?;
    assert_eq!(deleted["result"]["deleted"], target.as_str(), "{deleted}");
    service.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// A fork whose response cannot be delivered still runs its native fork, so the child's gate
/// settles instead of holding every later prompt.
#[tokio::test]
async fn undelivered_fork_response_still_settles_the_child() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move { while let Ok(Some(_)) = output.recv().await {} });
    finish_first_exchange(&service, &registry.resolve(&source).await?, &source, &sink).await?;
    let (closed_sink, output) = forge_protocol::outbound::channel();
    drop(output);

    let forked = start_session_fork(
        Arc::clone(&registry),
        source.clone(),
        json!({}),
        Some(2),
        crate::broker::ForkTarget::Conversation,
        &closed_sink,
    )
    .await;
    assert!(
        forked.is_err(),
        "the closed output rejects the fork response"
    );
    let mut fork_task = registry.fork_task.lock().await;
    let mut joined = 0;
    while let Some(result) = fork_task.join_next().await {
        result?;
        joined += 1;
    }
    drop(fork_task);
    assert_eq!(joined, 1, "the fork task must start before delivery");
    assert!(registry.provider_fork_by_id.read().await.is_empty());
    let store = SqliteStore::open(std::path::Path::new(&registry.initialize.data_root))?;
    let child = store
        .list_session(None)?
        .into_iter()
        .find(|session| session.id != source)
        .context("forked child missing")?;
    assert!(
        !matches!(
            child.provider_fork_state,
            ProviderForkState::Preparing { .. }
        ),
        "{:?}",
        child.provider_fork_state
    );
    // No service shutdown: after a successful mock native fork, the source and child exchange
    // owners do not finish within the shutdown deadline, independently of this scenario.
    drop(store);
    reader.abort();
    Ok(())
}

/// A persisted `Preparing` child with no live fork belongs to an interrupted host, and resolving
/// it records the fork as failed instead of leaving the child waiting forever.
#[tokio::test]
async fn resolving_an_interrupted_fork_records_its_failure() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move { while let Ok(Some(_)) = output.recv().await {} });
    finish_first_exchange(&service, &registry.resolve(&source).await?, &source, &sink).await?;
    let (child, _) = super::fork::interrupted_fork(&registry, &source, false, json!({})).await?;
    let state = child.broker.lock().await.provider_fork_state();
    let ProviderForkState::Failed { message, .. } = state else {
        panic!("interrupted fork must fail, found {state:?}");
    };
    assert!(message.contains("interrupted"), "{message}");
    drop(child);
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

/// Full initialization after services-only initialization adopts a session the registry already
/// owns rather than colliding with this process's lock, and keeps every live controller.
#[tokio::test]
async fn full_initialization_adopts_a_session_owned_by_services() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let session_id = {
        let earlier = service();
        let opened = earlier
            .open_session(1, initialize(&fixture, "mock"))
            .await?;
        let session_id = opened.result().context("first open failed")?["session"]["id"]
            .as_str()
            .context("session id missing")?
            .to_owned();
        earlier.shutdown(Duration::from_secs(5)).await?;
        session_id
    };

    let service = service();
    let services = service
        .initialize_services(1, initialize(&fixture, "mock"))
        .await?;
    assert!(services.error().is_none(), "{services:?}");
    let registry = service.registry().await?;
    let owned = registry.resolve(&session_id).await?;

    let opened = service
        .open_session(2, initialize(&fixture, "mock"))
        .await?;
    assert!(opened.error().is_none(), "{:?}", opened.error());
    assert_eq!(
        opened.result().context("open result missing")?["session"]["id"],
        session_id.as_str()
    );
    let registry_after = service.registry().await?;
    assert!(Arc::ptr_eq(&registry, &registry_after), "registry replaced");
    assert!(Arc::ptr_eq(&owned, &registry.resolve(&session_id).await?));
    assert_eq!(registry.initial_session_id(), session_id);
    drop(owned);
    service.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// The storage-reset notice reaches exactly one Harness session start: services-only
/// initialization leaves it pending, the first session start reports it, and a restarted host
/// finds none.
#[tokio::test]
async fn reset_notice_is_reported_by_one_session_start() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let data_root = fixture.path().join("data");
    crate::storage::layout::prepare(&data_root)?;
    let pending = data_root.join("reset-notice.txt");
    std::fs::write(&pending, "Forge reset the old Harness storage layout.")?;

    let first = service();
    let services = first
        .initialize_services(1, initialize(&fixture, "mock"))
        .await?;
    let services = services
        .result()
        .context("services initialization failed")?;
    assert!(services.get("storage_notice").is_none(), "{services}");
    assert!(
        pending.exists(),
        "services-only startup consumed the notice"
    );
    let opened = first.open_session(2, initialize(&fixture, "mock")).await?;
    let opened = opened.result().context("first session start failed")?;
    assert_eq!(
        opened["storage_notice"],
        "Forge reset the old Harness storage layout."
    );
    let session_id = opened["session"]["id"]
        .as_str()
        .context("session id missing")?
        .to_owned();
    first.shutdown(Duration::from_secs(5)).await?;

    let restarted = service();
    let mut options = initialize(&fixture, "mock");
    options.session_id = Some(session_id);
    let reopened = restarted.open_session(3, options).await?;
    let reopened = reopened.result().context("second session start failed")?;
    assert!(
        reopened.get("storage_notice").is_none(),
        "the reset notice was reported again: {}",
        reopened["storage_notice"]
    );
    assert!(!pending.exists());
    restarted.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Reopening settles host loss without capturing workspace edits made while Forge was offline.
#[tokio::test]
async fn reopened_interrupted_exchange_has_no_closing_checkpoint_for_undo() -> Result<()> {
    let workspace = crate::broker::test::git_repository();
    crate::checks::configure_fixture(workspace.path());
    let data = tempfile::tempdir()?;
    let request = |session_id: Option<String>| {
        let mut request: super::super::InitializeRequest = serde_json::from_value(json!({
            "workspace":workspace.path(),
            "data_root":data.path(),
            "client_id":"service-test",
            "provider":{"kind":"mock","command":["mock"]},
        }))
        .unwrap();
        request.session_id = session_id;
        request
    };
    // The first host is dropped without shutdown, which leaves what a killed host leaves.
    let (session_id, exchange_id) = {
        let mut stopped = super::super::HarnessBroker::initialize(request(None))?;
        let exchange =
            crate::broker::test::save_host_interrupted_exchange(&mut stopped, "host-interrupted")
                .await;
        (stopped.snapshot()?.session.id, exchange.id)
    };
    std::fs::write(
        workspace.path().join("seed.txt"),
        "edited while Forge was offline\n",
    )?;

    let restarted = service();
    restarted.initialize_services(1, request(None)).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    restarted
        .dispatch(
            None,
            Request {
                id: 2,
                method: "session.preview".into(),
                params: json!({"session_id":session_id}),
            },
            &sink,
        )
        .await?;
    let response = response_for(&mut output, 2).await?;
    let preview: forge_buffer::patch::BufferSnapshot =
        serde_json::from_value(response["result"].clone())
            .with_context(|| format!("saved preview missing before session startup: {response}"))?;
    assert!(
        preview
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|line| line.contains("Interrupted"))
    );
    let registry = restarted.registry().await?;
    assert!(registry.initial_session_id.get().is_none());
    assert!(registry.controller_by_id.read().await.is_empty());
    let reopened = restarted
        .open_session(3, request(Some(session_id.clone())))
        .await?;
    assert!(reopened.error().is_none(), "{:?}", reopened.error());
    let store = SqliteStore::open(data.path())?;
    let restored = store
        .load_exchange(&exchange_id)?
        .context("the interrupted exchange is missing")?;
    assert_eq!(
        restored.state(),
        crate::exchange::ExchangeState::Interrupted
    );
    assert!(restored.checkpoint_before.is_some());
    assert!(restored.checkpoint_after.is_none());
    restarted
        .dispatch(
            Some(session_id),
            Request {
                id: 4,
                method: "session.active.exchange.rollback.prepare".into(),
                params: json!({"exchange_id":exchange_id}),
            },
            &sink,
        )
        .await?;
    let undo = response_for(&mut output, 4).await?;
    assert_eq!(undo["error"]["code"], "rollback_missing_closing_checkpoint");
    assert!(
        undo["error"]["message"]
            .as_str()
            .is_some_and(|message| message.contains("no closing workspace checkpoint")),
        "{undo}"
    );
    assert_eq!(
        std::fs::read_to_string(workspace.path().join("seed.txt"))?,
        "edited while Forge was offline\n"
    );
    restarted.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
