//! Follow managed child links through the host transcript.

use super::bootstrap::{initialize, service};
use super::owner_transition::{settle_exchanges, submit_input};
use crate::buffer::session::PresentationRequest;
use crate::provider::mock_response::MockResponseCommand;
use anyhow::{Context, Result};
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_protocol::{message::Request, outbound};
use forge_provider_api::testing::{TestPromptScript, TestPromptStep, TestPromptTerminal};
use serde_json::json;
use std::time::Duration;

/// A refreshed Main transcript keeps the saved Agents link and opens the child's assignment.
#[tokio::test]
async fn opens_saved_managed_child_after_main_timeline_refresh() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = crate::broker::test::git_repository();
    crate::checks::configure_fixture(workspace.path());
    let profiles = workspace.path().join(".rulesync/subagents");
    std::fs::create_dir_all(&profiles)?;
    std::fs::write(
        profiles.join("reader.md"),
        "---\nname: reader\n---\nRead the workspace.\n",
    )?;
    let service = service();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    service.open_session(1, request).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller.agent_coordinator.set_enabled(true);
    let script = controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let (sink, mut output) = outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_agents(&sink).await?;
    controller.attach_input(&sink).await?;

    let document = DocumentId("managed-agent-navigation".into());
    let view = ViewId("transcript".into());
    let width = WidthProfile::default();
    service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: view.clone(),
                width: width.clone(),
            },
            &sink,
        )
        .await?;
    script
        .dispatch(
            &session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![TestPromptStep::ToolCall {
                        name: "agent_spawn".into(),
                        arguments: json!({"profile":"reader","text":"Inspect the entry point."}),
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    submit_input(
        &service,
        &controller,
        &session_id,
        2,
        "delegate",
        "Delegate an investigation.",
        &sink,
    )
    .await?;
    settle_exchanges(&controller, &session_id, 1).await?;

    // Reconcile the broker's timeline after the parent exchange moved to saved history.
    let refresh = controller
        .broker
        .lock()
        .await
        .dispatch(Request {
            id: 3,
            method: "session.exchange.list".into(),
            params: json!({}),
        })
        .await;
    assert!(
        refresh.response.result().is_some(),
        "{:?}",
        refresh.response
    );

    let store = crate::storage::HistoryReader::current(&controller.data_root)?;
    let parent = store.list_exchange(&session_id)?.remove(0);
    let child = store.list_agent_task(&session_id)?.remove(0);
    let snapshot = || async {
        let result = service
            .document(
                Some(session_id.clone()),
                PresentationRequest::Snapshot {
                    document: document.clone(),
                },
                &sink,
            )
            .await?;
        Ok::<BufferSnapshot, anyhow::Error>(serde_json::from_value(result)?)
    };
    let main = snapshot().await?;
    let agents = format!("{}:agents", parent.id);
    let heading = main
        .block
        .iter()
        .find_map(|block| {
            block
                .metadata
                .node
                .as_ref()
                .filter(|node| node.id.0 == agents)
        })
        .context("saved Agents heading missing")?;
    service
        .document(
            Some(session_id.clone()),
            serde_json::from_value(json!({
                "operation": "node",
                "document": document,
                "view": view,
                "sequence": 1,
                "node": agents,
                "generation": heading.generation,
                "action": "set_expansion",
                "expanded": true,
                "rows": 80,
                "width": width,
            }))?,
            &sink,
        )
        .await?;
    let main = snapshot().await?;
    let leaf = main
        .block
        .iter()
        .find(|block| block.id.0 == format!("{agents}:{}", child.id))
        .context("saved child link missing")?;
    let target = leaf
        .metadata
        .target
        .first()
        .context("child link target missing")?;
    let action = service
        .document(
            Some(session_id.clone()),
            PresentationRequest::Input {
                input: DocumentInput {
                    document: document.clone(),
                    view,
                    revision: main.revision,
                    sequence: InputSequence(1),
                    action: "activate".into(),
                    block: leaf.id.clone(),
                    position: target.range.start,
                    target: Some(target.id.clone()),
                },
            },
            &sink,
        )
        .await?;
    assert_eq!(action["kind"], "agent_exchange");
    assert_eq!(action["exchange_id"].as_str(), Some(child.id.as_str()));
    let child_prompt = format!("{}:prompt", child.id);
    service
        .document(
            Some(session_id.clone()),
            PresentationRequest::SelectAgent {
                document: document.clone(),
                sequence: 1,
                run_id: Some(child.agent_id),
                exchange_id: Some(child.id),
            },
            &sink,
        )
        .await
        .context("saved Agents link failed to open the child timeline")?;
    assert!(!main.block.iter().any(|block| block.id.0 == child_prompt));
    assert!(
        snapshot()
            .await?
            .block
            .iter()
            .any(|block| block.id.0 == child_prompt)
    );
    service
        .document(
            Some(session_id.clone()),
            PresentationRequest::SelectAgent {
                document: document.clone(),
                sequence: 2,
                run_id: None,
                exchange_id: None,
            },
            &sink,
        )
        .await?;
    assert!(
        !snapshot()
            .await?
            .block
            .iter()
            .any(|block| block.id.0 == child_prompt)
    );
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}
