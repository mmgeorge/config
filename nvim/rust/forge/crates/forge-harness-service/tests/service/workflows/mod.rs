use super::{Client, initialize, service, settled};
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};
use forge_harness::buffer::session::PresentationRequest;
use forge_harness::error::{Context, Result};
use forge_harness::{exchange::ExchangeState, session::SessionStore, storage::SqliteStore};
use forge_test::Test;
use std::time::Duration;

mod branches;
mod configuration;
mod delivery;
mod planning;
mod questions;
mod recovery;
mod review;
mod streaming;
mod tasks;

async fn open_transcript(test: &Test) -> Result<DocumentId> {
    let document = DocumentId("transcript".into());
    test.client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("transcript".into()),
                width: WidthProfile::default(),
            },
            &test.client.sink,
        )
        .await?;
    Ok(document)
}

async fn transcript_snapshot(
    test: &Test,
    document: &DocumentId,
) -> Result<forge_buffer::patch::BufferSnapshot> {
    let snapshot = test
        .client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::Snapshot {
                document: document.clone(),
            },
            &test.client.sink,
        )
        .await?;
    snapshot.into_snapshot()
}
