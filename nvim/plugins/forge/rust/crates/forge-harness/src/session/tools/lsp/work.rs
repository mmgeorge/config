//! Retain each invocation's blocking mutations independently of their result
//! waiters.
use {
  super::mutation_error::{MutationError, Result},
  std::sync::{Arc, Mutex},
  tokio::sync::oneshot,
  tokio_util::task::TaskTracker,
};

/// Own mutation admission, worker collection, and any unsafe retained failure.
#[derive(Default)]
pub(crate) struct MutationWork {
  workers: TaskTracker,
  failure: Mutex<Option<Arc<MutationError>>>,
}

impl MutationWork {
  /// Get whether collection retained an unsafe or undelivered mutation failure.
  pub(crate) fn failed(&self) -> bool {
    self
      .failure
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .is_some()
  }

  /// Retain the blocking join and its failure even if the invoking tool is
  /// cancelled.
  pub(super) async fn run<T: Clone + Send + 'static>(
    self: &Arc<Self>,
    work: impl FnOnce() -> Result<T> + Send + 'static,
  ) -> Result<T> {
    // Register before checking closure so finish cannot miss an admitted mutation.
    let worker_token = self.workers.token();
    if self.workers.is_closed() {
      return Err(MutationError::Access("Mutation admission is closed."));
    }
    let (sender, receiver) = oneshot::channel();
    let mutations = self.clone();
    let worker = tokio::task::spawn_blocking(work);
    tokio::spawn(async move {
      let _worker_token = worker_token;
      let result = worker
        .await
        .unwrap_or_else(|error| Err(MutationError::Worker(error)));
      let result = result.map_err(Arc::new);
      let uncertain = result
        .as_ref()
        .err()
        .filter(|error| {
          matches!(
            error.as_ref(),
            MutationError::Worker(_)
              | MutationError::Rollback { .. }
              | MutationError::ReportChange(_)
          )
        })
        .cloned();
      let lost = sender.send(result).err().and_then(|result| result.err());
      let mut failure = mutations
        .failure
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
      *failure = failure.take().or(uncertain).or(lost);
    });
    receiver
      .await
      .map_err(|_| MutationError::Access("Mutation result channel closed."))?
      .map_err(MutationError::Retained)
  }

  /// Close admission and wait for all original workers before exposing their
  /// retained failure.
  pub(crate) async fn finish(&self) -> Option<Arc<MutationError>> {
    self.workers.close();
    self.workers.wait().await;
    self
      .failure
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner)
      .clone()
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  /// Dropping the response waiter cannot release collection ahead of a
  /// committed physical change.
  #[tokio::test]
  async fn cancelled_waiter_retains_physical_commit_and_original_archive()
  -> std::result::Result<(), Box<dyn std::error::Error>> {
    let directory = tempfile::tempdir()?;
    let source = directory.path().join("before.txt");
    let destination = directory.path().join("after.txt");
    std::fs::write(&source, "retained")?;
    let owner = Arc::new(MutationWork::default());
    let archive = Arc::new(crate::session::provider::TurnUpdates::default());
    let scope = crate::session::provider::InvocationScope::new(
      crate::session::provider::ThreadIdentity::root("session"),
      "original",
    );
    let change = crate::session::tools::lsp::HostFileChange {
      reservation: None,
      scope,
      call_id: forge_provider_api::host_tools::ToolCallId::new("rename")?,
      native_item_id: None,
      changes: forge_provider_api::ProviderChangeSet::from(vec![
        forge_provider_api::ProviderFileChange {
          path: "before.txt".into(),
          move_path: Some("after.txt".into()),
          kind: forge_provider_api::ProviderChangeKind::Move,
          diff: String::new(),
        },
      ]),
    };
    let (entered, started) = oneshot::channel();
    let (release, held) = std::sync::mpsc::channel();
    let worker_owner = owner.clone();
    let worker_archive = archive.clone();
    let expected = change.clone();
    let reservation = crate::session::checks::CheckReservation::acquire(
      &(directory.path()).join("harness-state"),
      directory.path(),
      crate::workspace_lock::RepositoryAccess::Write,
    )?;
    let waiter = tokio::spawn(async move {
      worker_owner
        .run(move || {
          let _reservation = reservation;
          std::fs::rename(source, destination)?;
          entered.send(()).expect("test observes physical commit");
          held.recv().expect("test releases worker");
          worker_archive
            .record(crate::session::provider::TurnReport {
              host_file_changes: vec![change],
              ..Default::default()
            })
            .map_err(MutationError::ReportChange)?;
          Ok(())
        })
        .await
    });
    started.await?;
    waiter.abort();
    assert!(waiter.await.unwrap_err().is_cancelled());
    let collection = owner.finish();
    tokio::pin!(collection);
    assert!(futures_util::poll!(collection.as_mut()).is_pending());
    assert!(archive.snapshot()?.1.is_empty());
    assert!(
      crate::session::checks::CheckReservation::acquire(
        &(directory.path()).join("harness-state"),
        directory.path(),
        crate::workspace_lock::RepositoryAccess::Read,
      )
      .is_err()
    );
    release.send(())?;
    assert!(collection.await.is_none());
    assert_eq!(std::fs::read_to_string(directory.path().join("after.txt"))?, "retained");
    let (_, updates) = archive.snapshot()?;
    assert_eq!(updates[0].report().host_file_changes, vec![expected]);
    assert!(
      crate::session::checks::CheckReservation::acquire(
        &(directory.path()).join("harness-state"),
        directory.path(),
        crate::workspace_lock::RepositoryAccess::Read,
      )
      .is_ok()
    );
    assert!(owner.finish().await.is_none());
    assert!(owner.run(|| Ok(())).await.is_err());
    Ok(())
  }
}
