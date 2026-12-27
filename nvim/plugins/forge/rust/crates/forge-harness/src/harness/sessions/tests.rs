pub(super) mod bootstrap;
mod cancellation;
mod check_results;
mod compaction;
mod input;
mod live_history;
pub(super) mod output;
mod plan_review_workflow;
mod question_replies;
mod session_lifecycle;
mod session_reopen;
mod steering;
mod storage_failure;
mod task_state;

use super::*;
use crate::session::timeline::TimelineChange;
use bootstrap::{initialize, service};
use output::response_for;

/// Take the transcript a view request opened.
fn opened_transcript(
    reply: SessionViewReply,
) -> Result<crate::session::timeline::OpenedTranscript> {
    let SessionViewReply::Transcript(crate::session::timeline::ViewReply::Open(opened)) = reply
    else {
        crate::error::bail!("expected an open transcript")
    };
    Ok(*opened)
}

/// Publish direct document changes from an idle session.
#[tokio::test]
async fn direct_document_changes_share_the_idle_session_batch() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(fixture.path());
    let service = service();
    let opened = service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let opened = opened
        .decode_result::<crate::protocol::session::SessionSnapshot>()?
        .context("session response missing")?;
    let session = opened.session.id.as_str();
    let handle = service.registry().await?.resolve(session).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    handle.attach_editor(&sink)?;

    tokio::time::pause();
    let started = tokio::time::Instant::now();
    for revision in [4, 5] {
        handle
            .services
            .editor
            .send(TimelineChange::status_changed(session.to_owned(), revision))?;
        if revision == 4 {
            tokio::time::advance(Duration::from_millis(40)).await;
        }
    }
    tokio::time::advance(Duration::from_millis(23)).await;
    while let Ok(frame) = output.try_recv() {
        let event: SessionEvent = frame.decode()?;
        assert_ne!(event.event, "document_changed", "early wake: {event:?}");
    }

    let event = tokio::time::timeout(Duration::from_millis(3), async {
        loop {
            let frame = output.recv().await?.context("visual publisher closed")?;
            let event: SessionEvent = frame.decode()?;
            if event.event == "document_changed" {
                return Ok::<_, crate::error::HarnessError>(event);
            }
        }
    })
    .await??;
    assert!((Duration::from_millis(64)..=Duration::from_millis(65)).contains(&started.elapsed()));
    #[derive(Deserialize)]
    struct Change {
        revision: u64,
    }
    assert_eq!(event.decode_payload::<Change>()?.revision, 5);
    while let Ok(frame) = output.try_recv() {
        let event: SessionEvent = frame.decode()?;
        assert_ne!(event.event, "document_changed", "duplicate wake: {event:?}");
    }

    tokio::time::resume();
    service.shutdown(Duration::from_secs(5)).await
}

/// Reject server catalog details addressed to a different or retired binding.
#[tokio::test]
async fn context_inspection_server_catalog_requires_sampled_binding()
-> std::result::Result<(), Box<dyn std::error::Error>> {
    use crate::session::provider::test_support::{EventFixtureProvider, host_fixture_provider};
    use forge_provider_api::catalog::{
        McpDefinition, McpQuery, McpStatus, McpToolDefinition, McpTransportKind,
    };
    use std::sync::atomic::AtomicUsize;

    let fixture = tempfile::tempdir()?;
    let directory = fixture.path().join(".mock");
    std::fs::create_dir(&directory)?;
    std::fs::write(
        directory.join("mcp.json"),
        r#"{"mcpServers":{"fixture-server":{"type":"http","url":"http://localhost/mcp"}}}"#,
    )?;
    let service = service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let handle = registry.resolve(&session_id).await?;
    let detail_count = Arc::new(AtomicUsize::new(0));
    let reading = Arc::new(tokio::sync::Notify::new());
    let answer = Arc::new(tokio::sync::Notify::new());
    let fixture_id = forge_provider_fixtures::catalog()
        .nonselectable_id()
        .context("mock provider id missing")?;
    let descriptor = forge_provider_fixtures::catalog().descriptor(&fixture_id)?;
    let native = EventFixtureProvider::new(descriptor, |_, _, _, _| async {
        panic!("context inspection must not start a turn")
    })
    .with_mcp_answer({
        let detail_count = detail_count.clone();
        let reading = reading.clone();
        let answer = answer.clone();
        move |query| {
            let detail_count = detail_count.clone();
            let reading = reading.clone();
            let answer = answer.clone();
            async move {
                let detail = if let McpQuery::Details { name, .. } = query {
                    assert_eq!(name, "fixture-server");
                    let index = detail_count.fetch_add(1, Ordering::AcqRel);
                    if index == 2 {
                        reading.notify_one();
                        answer.notified().await;
                    }
                    Some(index)
                } else {
                    None
                };
                Ok(vec![McpDefinition {
                    resource_id: None,
                    scope: None,
                    source_path: None,
                    name: "fixture-server".into(),
                    transport: McpTransportKind::Http,
                    enabled: true,
                    status: McpStatus::Connected,
                    status_detail: None,
                    token_count: detail.map(|_| 7000),
                    token_estimated: detail == Some(0),
                    tools: detail
                        .map(|_| {
                            vec![McpToolDefinition {
                                name: "search".into(),
                                description: None,
                            }]
                        })
                        .unwrap_or_default(),
                    tool_error: None,
                }])
            }
        }
    });
    let provider = host_fixture_provider(&handle.services.view.data_root, native);
    handle.services.provider.replace(provider.clone());
    handle
        .session
        .lock()
        .await
        .set_provider_for_test(provider.clone());
    let request = crate::session::provider_request::provider_request(&*handle.session.lock().await,
        crate::session::provider::ProviderInput::from_user_text(""),
        crate::session::provider::PromptMode::Chat,
    )?;
    assert!(provider.thread_open(request).await?.is_some());
    let (sink, mut output) = forge_protocol::outbound::channel();
    let query = |id, params| {
        service.handle_request(
            Some(session_id.clone()),
            Request::new(id, "session.active.provider.context.get", params).unwrap(),
            &sink,
        )
    };

    query(2, context::ContextRequest::Snapshot).await?;
    #[derive(serde::Deserialize)]
    struct ContextReport {
        catalog: context::ContextCatalogTarget,
        resources: Vec<Resource>,
    }
    #[derive(serde::Deserialize)]
    struct Resource {
        label: String,
        can_list_tools: bool,
    }
    #[derive(serde::Deserialize)]
    struct ServerDetails {
        name: String,
        tools: Vec<String>,
        #[serde(deserialize_with = "Option::deserialize")]
        estimated_schema_tokens: Option<u64>,
    }
    let report = response_for(&mut output, 2).await?;
    let report = report
        .decode_result::<ContextReport>()?
        .context("context snapshot missing")?;
    let catalog = &report.catalog;
    assert!(
        report
            .resources
            .iter()
            .any(|row| row.label == "fixture-server" && row.can_list_tools),
        "fixture server cannot list tools"
    );

    let expansion =
        |target: &context::ContextCatalogTarget, name: &str| context::ContextRequest::McpServer {
            target: target.clone(),
            name: name.into(),
        };
    query(3, expansion(catalog, "fixture-server")).await?;
    let details = response_for(&mut output, 3).await?;
    let details = details
        .decode_result::<ServerDetails>()?
        .context("missing server details")?;
    assert_eq!(details.name, "fixture-server");
    assert_eq!(details.tools, ["search"]);
    assert_eq!(details.estimated_schema_tokens, Some(7000));
    query(7, expansion(catalog, "fixture-server")).await?;
    let reported = response_for(&mut output, 7).await?;
    let reported = reported
        .decode_result::<ServerDetails>()?
        .context("missing server details")?;
    assert_eq!(reported.estimated_schema_tokens, None);
    let unselected = query(4, expansion(catalog, "unselected-server"))
        .await
        .unwrap_err();
    assert!(
        unselected.to_string().contains("not selected"),
        "{unselected}"
    );

    let mut stale_catalog = catalog.clone();
    stale_catalog.binding = forge_provider_api::BindingId::new("retired-fixture-binding")?;
    let stale = query(5, expansion(&stale_catalog, "fixture-server"))
        .await
        .unwrap_err();
    assert!(stale.to_string().contains("changed"), "{stale}");

    let catalog_request = handle.services.provider.catalog.read().await.clone();
    let inspection_thread = catalog_request.inspection_thread()?;
    assert_eq!(detail_count.load(Ordering::Acquire), 2);
    let retire = async {
        reading.notified().await;
        let (closed, ()) = tokio::join!(provider.close_thread(&inspection_thread), async {
            while matches!(
                provider.query_context(&catalog_request).await,
                Ok(forge_provider_api::QueryContext::Binding(_))
            ) {
                tokio::task::yield_now().await;
            }
            answer.notify_one();
        });
        closed
    };
    let (retired_query, closed) = tokio::time::timeout(Duration::from_secs(2), async {
        tokio::join!(query(6, expansion(catalog, "fixture-server")), retire)
    })
    .await
    .context("catalog inspection and retirement did not settle")?;
    closed?;
    retired_query.expect_err("a retired binding published a late catalog");
    assert_eq!(detail_count.load(Ordering::Acquire), 3);
    service.shutdown(Duration::from_secs(1)).await?;
    Ok(())
}
