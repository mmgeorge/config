use super::*;

/// A pooled handle is reused, sees committed writes, and closes with the
/// writer.
#[test]
fn pooled_reads_see_committed_writes_and_release_the_root() -> Result<()> {
  let root = tempfile::tempdir()?;
  let original_path = dunce::canonicalize(root.path())?;
  let workspace = original_path.to_str().expect("fixture workspace path");
  #[expect(clippy::disallowed_methods, reason = "initialize history before a reader opens it")]
  HistoryStore::open(root.path())?.save_session(&super::super::test::session("session", workspace))?;
  let (rename, lookup) = {
    (
      "UPDATE session SET workspace_path='D:/renamed' WHERE id='session'",
      "SELECT workspace_path FROM session WHERE id='session'",
    )
  };
  assert!(ReadStore::current(root.path())?.pool.upgrade().is_none());

  let writer = HistoryWriter::for_root(root.path())?;
  let original: String = ReadStore::current(root.path())?
    .connection()
    .query_row(lookup, [], |row| row.get(0))?;
  assert_eq!(original, workspace);
  assert_eq!(writer.reader_pool().lock().unwrap().len(), 1);
  writer.commit(None, |transaction| {
    transaction.execute(rename, [])?;
    Ok(())
  })?;
  let workspace: Option<String> = ReadStore::current(root.path())?
    .connection()
    .query_row(lookup, [], |row| row.get(0))?;
  assert_eq!(workspace.as_deref(), Some("D:/renamed"));
  assert_eq!(writer.reader_pool().lock().unwrap().len(), 1);
  drop(ReadStore::current(root.path())?);
  assert_eq!(writer.reader_pool().lock().unwrap().len(), 1, "the handle was not reused");

  let first = ReadStore::current(root.path())?;
  let second = ReadStore::current(root.path())?;
  drop(first);
  assert_eq!(writer.reader_pool().lock().unwrap().len(), 1);
  drop(writer);
  assert!(second.pool.upgrade().is_none());
  assert!(ReadStore::current(root.path())?.pool.upgrade().is_none());
  Ok(())
}
