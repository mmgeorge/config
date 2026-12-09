//! Verify the transcript's transition from live activity to saved display rows.

use super::bootstrap::{initialize, service};
use super::owner_transition::{settle_exchanges, submit_input};
use crate::buffer::session::PresentationRequest;
use crate::provider::mock_response::MockResponseCommand;
use anyhow::{Context, Result};
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_provider_api::{
    ReasoningKind,
    testing::{
        TestHoldId, TestMessageContent, TestPromptScript, TestPromptStep, TestPromptTerminal,
    },
};
use serde_json::json;
use std::time::Duration;

/// Keep provider reasoning in status when an open Thought becomes saved history.
#[tokio::test]
async fn settled_and_reopened_thought_excludes_reasoning_summaries() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let scenario = async {
        let document = DocumentId("thought-transcript".into());
        let view = ViewId("transcript".into());
        let width = WidthProfile::default();
        let call = |request| service.document(Some(session.clone()), request, &sink);
        let open = || PresentationRequest::Open {
            document: document.clone(),
            view: view.clone(),
            width: width.clone(),
        };
        let snapshot = || async {
            let value = call(PresentationRequest::Snapshot {
                document: document.clone(),
            })
            .await?;
            Ok::<BufferSnapshot, anyhow::Error>(serde_json::from_value(value)?)
        };
        let expand = |frame: &BufferSnapshot| {
            let node = frame
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| node.kind == forge_buffer::node::NodeKind::Exchange)
                .context("Thought fold missing")?;
            Ok::<PresentationRequest, anyhow::Error>(serde_json::from_value(json!({
                "operation": "node",
                "document": document,
                "view": view,
                "sequence": 1,
                "node": node.id,
                "generation": node.generation,
                "action": "set_expansion",
                "expanded": true,
                "rows": 80,
                "width": width,
            }))?)
        };
        let contains = |frame: &BufferSnapshot, text: &str| {
            frame
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .any(|row| row.contains(text))
        };
        call(open()).await?;

        let barrier = TestHoldId::new("after-live-thought")?;
        let provider = controller.provider_handle();
        let script = provider
            .mock_response_control()
            .context("mock controls missing")?;
        script
            .dispatch(
                &session,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: Default::default(),
                        steps: vec![
                            TestPromptStep::Message {
                                content: TestMessageContent::Reasoning(ReasoningKind::Summary),
                                text: "Status-only reasoning summary".into(),
                            },
                            TestPromptStep::Message {
                                content: TestMessageContent::Reasoning(ReasoningKind::Full),
                                text: "Reasoning-only fixture text".into(),
                            },
                            TestPromptStep::Message {
                                content: TestMessageContent::Commentary,
                                text: "Visible progress update".into(),
                            },
                            TestPromptStep::FileRead {
                                path: "notes.txt".into(),
                            },
                            TestPromptStep::UnclassifiedMessageStart {
                                item: "unclassified".into(),
                                text: "Another progress".into(),
                            },
                            TestPromptStep::MessageDelta {
                                item: "unclassified".into(),
                                text: " update".into(),
                            },
                            TestPromptStep::Barrier {
                                id: barrier.clone(),
                            },
                            TestPromptStep::MessageCompletion {
                                item: "unclassified".into(),
                                content: TestMessageContent::Commentary,
                            },
                            TestPromptStep::Message {
                                content: TestMessageContent::Response,
                                text: "Final answer".into(),
                            },
                        ],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
        submit_input(
            &service,
            &controller,
            &session,
            2,
            "prompt",
            "Review the result",
            &sink,
        )
        .await?;
        script
            .dispatch(
                &session,
                MockResponseCommand::Wait {
                    id: barrier.as_str().into(),
                },
            )
            .await?;
        let live = loop {
            let live = snapshot().await?;
            if contains(&live, "Another progress update") {
                break live;
            }
            tokio::task::yield_now().await;
        };
        assert!(!contains(&live, "Status-only reasoning summary"));
        assert!(!contains(&live, "Reasoning-only fixture text"));
        let display_count: usize = crate::storage::test::raw_connection(&controller.data_root)?
            .query_row(
                "SELECT count(*) FROM exchange_text WHERE kind IS NOT NULL AND text_end_byte > 0",
                [],
                |row| row.get(0),
            )?;
        assert_eq!(
            display_count, 1,
            "only the progress update belongs in saved activity"
        );
        call(expand(&live)?).await?;
        script
            .dispatch(
                &session,
                MockResponseCommand::Release {
                    id: barrier.as_str().into(),
                },
            )
            .await?;
        settle_exchanges(&controller, &session, 1).await?;

        let settled = snapshot().await?;
        assert!(contains(&settled, "Review the result"));
        assert!(contains(&settled, "Visible progress update"));
        assert!(contains(&settled, "Another progress update"));
        assert!(contains(&settled, "Tools"));
        assert!(contains(&settled, "Final answer"));
        assert!(
            !contains(&settled, "Status-only reasoning summary"),
            "settlement displayed reasoning as commentary"
        );
        assert!(!contains(&settled, "Reasoning-only fixture text"));

        call(PresentationRequest::Close {
            document: document.clone(),
        })
        .await?;
        call(open()).await?;
        call(expand(&snapshot().await?)?).await?;
        let reopened = snapshot().await?;
        assert!(contains(&reopened, "Review the result"));
        assert!(contains(&reopened, "Visible progress update"));
        assert!(contains(&reopened, "Another progress update"));
        assert!(contains(&reopened, "Tools"));
        assert!(contains(&reopened, "Final answer"));
        assert!(
            !contains(&reopened, "Status-only reasoning summary"),
            "saved Thought displayed reasoning as commentary"
        );
        assert!(!contains(&reopened, "Reasoning-only fixture text"));
        Ok::<(), anyhow::Error>(())
    }
    .await;
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    scenario
}
