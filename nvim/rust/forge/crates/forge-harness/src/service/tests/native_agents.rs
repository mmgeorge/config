//! Provider-native descendants do not gain a Harness record or interrupt their parent.

use super::bootstrap::{initialize, service};
use super::owner_transition::{settle_exchanges, submit_input};
use crate::exchange::ExchangeOutcome;
use crate::provider::mock_response::MockResponseCommand;
use crate::timeline::TimelineEntry;
use anyhow::{Context, Result};
use serde_json::json;
use std::time::Duration;

/// Discard a native child's lifecycle and scoped output while retaining the root answer.
#[tokio::test]
async fn native_subagent_does_not_admit_a_child_or_fail_the_root_turn() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let scenario = async {
        controller
            .provider_handle()
            .mock_response_control()
            .context("mock controls missing")?
            .dispatch(
                &session_id,
                MockResponseCommand::Script {
                    script: serde_json::from_value(json!({
                        "steps":[
                            {"kind":"native_subagent","name":"search","text":"Found the parser."},
                            {"kind":"message","content":"response","text":"The parser is in src."},
                        ],
                        "terminal":"completed",
                    }))?,
                },
            )
            .await?;
        submit_input(
            &service,
            &controller,
            &session_id,
            10,
            "delegating-input",
            "Find the parser",
            &sink,
        )
        .await?;
        tokio::time::timeout(
            Duration::from_secs(4),
            settle_exchanges(&controller, &session_id, 1),
        )
        .await
        .context("the delegating turn never settled")??;
        let store = crate::storage::SqliteStore::open(&controller.data_root)?;
        let exchanges = store.list_exchange(&session_id)?;
        assert_eq!(
            exchanges[0].finalization_outcome(),
            Some(ExchangeOutcome::Complete),
            "a native subagent failed its delegating turn"
        );
        let agents = store.list_observed_agents(&session_id)?;
        assert!(agents.is_empty(), "native subagent gained a stored agent");
        assert!(
            store.list_agent_task(&session_id)?.is_empty(),
            "native subagent gained an assignment"
        );
        let rows = if store.uses_event_history() {
            let page = store
                .indexed_transcript_page(
                    &session_id,
                    None,
                    8,
                    &forge_buffer::width::WidthProfile::default(),
                )?
                .context("the delegating exchange has no indexed page")?;
            page.entries
                .iter()
                .flat_map(|entry| &entry.entry.block)
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect()
        } else {
            let snapshot = controller.observer.snapshot()?;
            let entry = snapshot
                .timeline
                .iter()
                .find(|entry| matches!(entry, TimelineEntry::Exchange { .. }))
                .context("the delegating exchange has no timeline entry")?;
            crate::buffer::projection::tests::project_rows_expanded(entry)?
        };
        assert!(rows.iter().any(|row| row.contains("The parser is in src.")));
        assert!(!rows.iter().any(|row| row.contains("Found the parser.")));
        Ok::<(), anyhow::Error>(())
    }
    .await;
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    scenario
}
