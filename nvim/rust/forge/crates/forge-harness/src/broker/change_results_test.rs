use super::test::{completed_interaction, git_repository, planning_question_broker};
use super::*;
use crate::exchange::{ExchangeOutcome, ExchangePhase};
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};

async fn initial(broker: &mut HarnessBroker) -> crate::checkpoint::CheckpointRecord {
    let checkpoint = broker
        .checkpoint
        .as_ref()
        .unwrap()
        .capture(
            &broker.store.objects,
            &broker.repositories,
            &broker.session.id,
            1,
        )
        .await
        .unwrap();
    broker.store.save_checkpoint(&checkpoint).unwrap();
    checkpoint
}

fn running(broker: &HarnessBroker, before: &str) -> Exchange {
    let mut exchange = completed_interaction("capture", &broker.session.id, Vec::new());
    exchange.phase = ExchangePhase::Running;
    exchange.checkpoint_before = Some(before.into());
    exchange
}

fn complete_indexed_turn(broker: &mut HarnessBroker, exchange: &mut Exchange) -> Result<()> {
    let address = exchange
        .turn
        .last()
        .context("fixture turn did not start")?
        .provider()
        .clone();
    let native = forge_provider_api::TurnResult::new(
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        80,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let terminal = crate::provider::test_support::completed_turn(address.scope.clone(), native)?;
    let observation = crate::provider::test_support::native_event(
        address.scope,
        ProviderEvent::Turn {
            thread_id: address.thread_id,
            turn_id: address.turn_id,
            event: forge_provider_api::TurnEvent::Completed(terminal),
        },
    );
    assert!(matches!(
        broker.commit_terminal_evidence(exchange, &observation)?,
        Some(AddressedTerminal::Committed(_))
    ));
    Ok(())
}

pub(super) async fn retained_checkpoint_diff(
    broker: &HarnessBroker,
    store: &SqliteStore,
    exchange: &Exchange,
) -> String {
    let load = |role| {
        store
            .load_exchange_checkpoint(exchange, role)
            .unwrap()
            .expect("missing retained checkpoint")
    };
    let before = load(crate::storage::ExchangeCheckpointRole::Initial);
    let after = load(crate::storage::ExchangeCheckpointRole::Closing);
    crate::checkpoint::checkpoint_diff(
        &store.objects,
        &broker.repositories.reads,
        &broker.diff,
        &before,
        &after,
    )
    .await
    .unwrap()
}

fn reopen_indexed_transcript(
    store: &SqliteStore,
    exchange: &Exchange,
) -> (
    crate::buffer::session::SessionPresentation,
    forge_buffer::patch::BufferSnapshot,
) {
    let mut presentation =
        crate::buffer::session::SessionPresentation::new(exchange.session_id.clone());
    presentation.initialize(Vec::new()).unwrap();
    let opened = presentation
        .open_with_history(
            store,
            DocumentId("checkpoint-edits".into()),
            ViewId("checkpoint-edits-view".into()),
            WidthProfile::default(),
        )
        .unwrap();
    (presentation, opened.transcript)
}

fn snapshot_rows(snapshot: &forge_buffer::patch::BufferSnapshot) -> String {
    snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n")
}

#[tokio::test]
async fn captured_workspace_result_survives_formatting_external_edits_and_reopening() {
    let repository = git_repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let indexed = broker.store.uses_event_history();
    let mut exchange = if indexed {
        super::test::save_host_interrupted_exchange(&mut broker, "capture").await
    } else {
        let before = initial(&mut broker).await;
        running(&broker, &before.id)
    };
    let source = repository.path().join("seed.txt");
    std::fs::write(&source, "fn main(){first();}\n").unwrap();
    std::fs::write(&source, "fn main() {\n    first();\n}\n").unwrap();
    std::fs::write(&source, "fn main() {\n    final_call();\n}\n").unwrap();
    std::fs::write(repository.path().join("command.txt"), "command-created\n").unwrap();
    std::fs::write(repository.path().join("external.txt"), "external edit\n").unwrap();
    let transient = repository.path().join("transient.txt");
    std::fs::write(&transient, "temporary\n").unwrap();
    std::fs::remove_file(transient).unwrap();
    if indexed {
        complete_indexed_turn(&mut broker, &mut exchange).unwrap();
    }
    broker
        .capture_final_checkpoint(&mut exchange, ExchangeOutcome::Complete)
        .await
        .unwrap();
    let saved = exchange.checkpoint_diff_text.clone().unwrap();
    assert!(saved.contains("final_call"));
    assert!(saved.contains("command.txt") && saved.contains("external.txt"));
    assert!(!saved.contains("transient.txt"));
    assert!(exchange.attributed_diff_text.is_none());
    std::fs::write(&source, "later unrelated workspace\n").unwrap();
    let store = SqliteStore::read_only(data.path()).unwrap();
    let restored = store.load_exchange(&exchange.id).unwrap().unwrap();
    if indexed {
        assert_eq!(
            retained_checkpoint_diff(&broker, &store, &restored).await,
            saved
        );
        let (presentation, snapshot) = reopen_indexed_transcript(&store, &restored);
        let rendered = snapshot_rows(&snapshot);
        assert!(rendered.contains("Edits 3 files"), "{rendered}");
        assert!(!rendered.contains("command.txt"), "{rendered}");

        let node = snapshot
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == forge_buffer::node::NodeKind::Changes)
            .expect("saved Edits is addressable for expansion");
        let presentation = Arc::new(std::sync::Mutex::new(presentation));
        let request = serde_json::from_value(json!({
            "operation": "node", "document": snapshot.document, "view": "checkpoint-edits-view",
            "sequence": 1, "node": node.id.0, "generation": node.generation,
            "action": "set_expansion", "expanded": true, "rows": 64, "width": WidthProfile::default(),
        })).unwrap();
        crate::buffer::session::diff_view::update(
            Arc::clone(&presentation),
            &request,
            data.path().to_owned(),
            broker.diff.clone(),
            forge_diff::syntax::SyntaxEngine::new(broker.diff.analysis_pool()),
            broker.repositories.clone(),
        )
        .await
        .unwrap()
        .expect("the existing diff worker admitted saved Edits");
        let expanded = presentation
            .lock()
            .unwrap()
            .snapshot(&snapshot.document)
            .unwrap();
        let rendered = snapshot_rows(&expanded);
        assert!(
            rendered.contains("command.txt") && rendered.contains("external.txt"),
            "{rendered}"
        );
        assert!(
            !rendered.contains("later unrelated workspace"),
            "{rendered}"
        );
        return;
    }
    let projected = crate::buffer::projection::project(
        crate::buffer::projection::ProjectionSource::Exchange(&restored),
        &forge_buffer::width::WidthProfile::default(),
        crate::buffer::projection::FIXTURE_NOW_MS,
        false,
        &Default::default(),
        &Default::default(),
        &mut Default::default(),
    )
    .unwrap();
    assert!(
        matches!(&projected.action[&forge_buffer::identity::TargetId("capture:results:changes".into())],
        crate::buffer::projection::TranscriptAction::Diff { text, .. } if text == &saved)
    );
    let rendered = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(rendered.contains("Edits 3 files"));
    assert!(!rendered.contains("later unrelated workspace"));
}

/// Recover a baselined exchange whose host stopped mid-turn, run the finalization that session
/// start runs, and return the restored transcript.
async fn recovered_transcript(edited: bool) -> String {
    let repository = git_repository();
    let data = tempfile::tempdir().unwrap();
    let mut broker = planning_question_broker(repository.path(), data.path(), false);
    let exchange = super::test::save_host_interrupted_exchange(&mut broker, "capture").await;
    if edited {
        std::fs::write(
            repository.path().join("seed.txt"),
            "edited before the stop\n",
        )
        .unwrap();
    }

    broker
        .store
        .interrupt_detached_execution(&broker.session.id)
        .unwrap();
    broker.settle_recovered_finalization().await;

    let restored = broker.store.load_exchange(&exchange.id).unwrap().unwrap();
    assert_eq!(restored.state(), ExchangeState::Interrupted);
    assert!(
        restored.checkpoint_after.is_some(),
        "recovery finished the exchange without its closing checkpoint"
    );
    if broker.store.uses_event_history() {
        let retained = retained_checkpoint_diff(&broker, &broker.store, &restored).await;
        if edited {
            assert!(retained.contains("+edited before the stop"), "{retained}");
        } else {
            assert!(retained.is_empty(), "{retained}");
        }
        let (_, snapshot) = reopen_indexed_transcript(&broker.store, &restored);
        let rendered = snapshot_rows(&snapshot);
        assert!(rendered.contains("Interrupted"), "{rendered}");
        assert!(!rendered.contains("Edits unavailable"), "{rendered}");
        return rendered;
    }
    let projected = crate::buffer::projection::project(
        crate::buffer::projection::ProjectionSource::Exchange(&restored),
        &forge_buffer::width::WidthProfile::default(),
        crate::buffer::projection::FIXTURE_NOW_MS,
        false,
        &Default::default(),
        &Default::default(),
        &mut Default::default(),
    )
    .unwrap();
    let rendered = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(rendered.contains("Interrupted"), "{rendered}");
    assert!(!rendered.contains("Edits unavailable"), "{rendered}");
    rendered
}

/// A host that stops mid-turn leaves a baselined exchange without its closing checkpoint.
/// Recovery keeps that exchange finalizing, and the finalization that session start runs
/// captures the workspace, so an edit made before the stop appears as Edits.
#[tokio::test]
async fn recovered_exchange_reports_edits_made_before_the_stop() {
    let rendered = recovered_transcript(true).await;
    assert!(rendered.contains("Edits 1 file"), "{rendered}");
}

/// The same recovery over an unchanged workspace records an empty comparison, which shows no
/// Edits row instead of reporting missing evidence.
#[tokio::test]
async fn recovered_exchange_over_an_unchanged_workspace_shows_no_edits_row() {
    let rendered = recovered_transcript(false).await;
    assert!(!rendered.contains("Edits"), "{rendered}");
}
