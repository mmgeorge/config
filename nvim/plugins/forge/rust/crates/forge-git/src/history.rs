use {
  crate::{
    error::{Context, Result, ensure},
    store::RepositoryStore,
  },
  std::path::PathBuf,
};

/// Read a commit message by full object ID and trim its trailing line endings.
pub async fn commit_message(
  store: &RepositoryStore,
  workspace: PathBuf,
  oid: String,
) -> Result<String> {
  ensure!(
    (oid.len() == 40 || oid.len() == 64) && oid.bytes().all(|byte| byte.is_ascii_hexdigit()),
    "commit message requires an exact object identity"
  );
  let repository = store
    .open(workspace)
    .await?
    .context("commit message requires a Git repository")?;
  let result = store
    .read(repository, move |local, cancellation| {
      cancellation.check()?;
      let oid = gix::ObjectId::from_hex(oid.as_bytes())?;
      let commit = local.find_object(oid)?.try_into_commit()?;
      cancellation.check()?;
      Ok(
        String::from_utf8_lossy(commit.message_raw()?.as_ref())
          .trim_end_matches(['\r', '\n'])
          .to_owned(),
      )
    })
    .await?;
  Ok(result.value)
}

/// Complete message of one reachable commit, in newest-first traversal order.
pub struct HistoryCommit {
  /// Commit object identity.
  pub id: String,
  /// Complete message including its body.
  pub message: String,
}

/// Read a requested number of recent commits without limiting message sizes.
pub fn recent(
  repository: &gix::Repository,
  head: gix::ObjectId,
  count: usize,
  check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<HistoryCommit>> {
  let commit = repository.find_object(head)?.try_into_commit()?;
  let walk = commit
    .ancestors()
    .sorting(gix::revision::walk::Sorting::ByCommitTime(
      gix::traverse::commit::simple::CommitTimeOrder::NewestFirst,
    ))
    .all()?;
  let mut history = Vec::new();
  for entry in walk.take(count) {
    check()?;
    let entry = entry?;
    let commit = repository.find_object(entry.id)?.try_into_commit()?;
    history.push(HistoryCommit {
      id: entry.id.to_string(),
      message: String::from_utf8(commit.message_raw()?.to_vec())
        .context("Decode Git commit message as UTF-8")?,
    });
  }
  Ok(history)
}
