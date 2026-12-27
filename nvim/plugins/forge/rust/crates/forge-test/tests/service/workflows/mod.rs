use {
  super::{Client, initialize, service, settled},
  forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
  },
  forge_harness::{
    error::{Context, Result},
    history::HistoryStore,
    session::{ExchangeState, timeline::ViewRequest},
  },
  forge_test::SessionFixture,
  std::time::Duration,
};

mod branches;
mod configuration;
mod planning;
mod questions;
mod recovery;
mod review;
mod streaming;
mod tasks;
mod tool_retries;

async fn open_transcript(test: &SessionFixture) -> Result<DocumentId> {
  let document = DocumentId("transcript".into());
  test
    .client
    .service
    .view(Some(test.session.clone()), ViewRequest::Open {
      document: document.clone(),
      view: ViewId("transcript".into()),
      width: WidthProfile::default(),
    })
    .await?;
  Ok(document)
}

async fn transcript_snapshot(
  test: &SessionFixture,
  document: &DocumentId,
) -> Result<forge_buffer::patch::BufferSnapshot> {
  let snapshot = test
    .client
    .service
    .view(Some(test.session.clone()), ViewRequest::Snapshot {
      document: document.clone(),
    })
    .await?;
  snapshot.into_snapshot()
}
