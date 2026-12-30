use {super::*, crate::history::test::session};

/// Open two sessions and a separate read-only connection.
fn fixture() -> Result<(tempfile::TempDir, HistoryWriter, super::super::ReadStore)> {
  let root = tempfile::tempdir()?;
  let writer = HistoryWriter::for_root(root.path())?;
  {
    let mut store = writer.lease()?;
    for id in ["session", "other"] {
      store.save_session(&session(id, "D:/work"))?;
    }
  }
  let reader = super::super::ReadStore::current(root.path())?;
  Ok((root, writer, reader))
}

fn insert_notice(connection: &Connection, session: &str, message: &str) -> StorageResult<()> {
  connection.execute(
    "INSERT INTO notice (session_id, display_at_ms, kind, heading) VALUES (?1, 0, 0, ?2)",
    [session, message],
  )?;
  Ok(())
}

fn notices(reader: &Connection) -> Result<Vec<String>> {
  let mut statement = reader.prepare("SELECT heading FROM notice ORDER BY id")?;
  let rows = statement.query_map([], |row| row.get(0))?;
  Ok(rows.collect::<rusqlite::Result<_>>()?)
}

#[test]
fn replacement_writer_reuses_live_session_from_an_existing_reader() -> Result<()> {
  let (root, writer, reader) = fixture()?;
  let session = writer.lease()?.live_session("session")?;
  assert!(Arc::ptr_eq(&session, &reader.live_session("session")?));

  drop(writer);
  assert!(HistoryWriter::started(root.path()).is_none());
  let replacement = HistoryWriter::for_root(root.path())?;
  assert!(Arc::ptr_eq(&session, &replacement.lease()?.live_session("session")?));

  drop(session);
  assert!(reader.existing_live_session("session")?.is_none());
  Ok(())
}

/// Insert a notice whose missing owner SQLite verifies at commit.
fn defer_missing_owner(transaction: &HistoryTransaction<'_>) -> StorageResult<()> {
  transaction.pragma_update(None, "defer_foreign_keys", "ON")?;
  insert_notice(transaction, "missing", "orphan")
}

/// Reject every rollback on this connection so the writer cannot confirm one.
fn deny_rollback(connection: &Connection) -> StorageResult<()> {
  use rusqlite::hooks::{AuthAction, AuthContext, Authorization, TransactionOperation};

  connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
    AuthAction::Savepoint {
      operation: TransactionOperation::Rollback,
      ..
    }
    | AuthAction::Transaction {
      operation: TransactionOperation::Rollback,
    } => Authorization::Deny,
    _ => Authorization::Allow,
  }))?;
  Ok(())
}

#[test]
fn view_input_requires_an_open_session_and_appears_after_commit() -> Result<()> {
  let (_root, writer, _reader) = fixture()?;
  assert!(
    writer
      .commit(None, |transaction| transaction.save_view_input("session", "format"))
      .is_err()
  );
  let first = Arc::default();
  writer.attach_pending("session", &first)?;
  assert!(
    writer
      .commit(None, |transaction| {
        transaction.save_view_input("session", "format")?;
        defer_missing_owner(transaction)
      })
      .is_err()
  );
  assert!(first.view_inputs().is_empty());
  writer.commit(None, |transaction| transaction.save_view_input("session", "format"))?;
  assert_eq!(first.view_inputs(), ["format"]);
  Ok(())
}

#[test]
fn replaced_session_cannot_claim_pending_input() -> Result<()> {
  let (_root, writer, _reader) = fixture()?;
  let first = Arc::default();
  writer.attach_pending("session", &first)?;
  let replacement = Arc::default();
  writer.attach_pending("session", &replacement)?;
  let message = PendingMessage::prepare(
    "format".into(),
    "session".into(),
    &forge_exchange::input::ProviderInput::from_user_text("Format the report"),
  )?;
  assert!(writer.lease()?.claim_pending(&first, message).is_err());
  assert!(first.is_empty());
  assert!(replacement.is_empty());
  Ok(())
}

/// Threads that wait for the store receive it in the order they asked.
#[test]
fn waiting_threads_take_the_lease_in_order() -> Result<()> {
  let (_root, writer, reader) = fixture()?;
  let held = writer.lease()?;
  let waiting = ["first", "second"].map(|message| {
    let tickets = writer.state.lock_queue().next_ticket;
    let waiter = writer.clone();
    let thread = std::thread::spawn(move || {
      waiter.commit(None, |transaction| insert_notice(transaction, "session", message))
    });
    while writer.state.lock_queue().next_ticket == tickets {
      std::thread::yield_now();
    }
    thread
  });
  assert!(notices(reader.connection())?.is_empty());
  drop(held);
  for thread in waiting {
    thread.join().unwrap()?;
  }
  assert_eq!(notices(reader.connection())?, ["first", "second"]);
  Ok(())
}

#[test]
fn a_second_lease_on_one_thread_fails_instead_of_deadlocking() -> Result<()> {
  let root = tempfile::tempdir()?;
  let writer = HistoryWriter::for_root(root.path())?;
  let lease = writer.lease()?;
  let error = writer.lease().err().expect("the second lease was granted");
  assert!(error.to_string().contains("already holds"), "{error}");
  drop(lease);
  drop(writer.lease()?);
  Ok(())
}

/// A panic discards its write and returns the store without an open
/// transaction.
#[test]
fn panicking_write_rolls_back_and_returns_the_store() -> Result<()> {
  let (_root, writer, reader) = fixture()?;
  let panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
    writer.commit(Some("session"), |transaction| -> StorageResult<()> {
      insert_notice(transaction, "session", "discarded")?;
      panic!("fixture write panic");
    })
  }));
  assert!(panicked.is_err());
  assert!(writer.lease()?.connection().is_autocommit());
  writer
    .commit(Some("session"), |transaction| insert_notice(transaction, "session", "retried"))?;
  assert_eq!(notices(reader.connection())?, ["retried"]);
  Ok(())
}

/// Block settled writes to a blocked session while other sessions can still
/// commit.
#[test]
fn unresolved_history_write_blocks_only_its_session() -> Result<()> {
  let (_root, writer, reader) = fixture()?;
  let failures = writer.failed();
  writer.block_session(
    "session",
    Arc::new(StorageError::InvalidState("commit result unavailable".into())),
  );
  let refused = writer
    .commit(Some("session"), |transaction| insert_notice(transaction, "session", "refused"))
    .expect_err("fenced session should refuse writes");
  assert!(refused.chain().any(|cause| cause.is::<HistoryWriteError>()));
  writer
    .commit(Some("other"), |transaction| insert_notice(transaction, "other", "unrelated"))?;
  assert_eq!(notices(reader.connection())?, ["unrelated"]);
  assert!(
    writer
      .failure("session")
      .is_some_and(|failure| failure.to_string().contains("commit result unavailable"))
  );
  assert!(writer.failure("other").is_none());
  assert!(failures.has_changed().unwrap());
  Ok(())
}

/// A rejected write whose rollback succeeds leaves its session retryable.
#[test]
fn rolled_back_write_does_not_block_its_session() -> Result<()> {
  let (_root, writer, reader) = fixture()?;
  let refused = writer.commit(Some("session"), |transaction| -> StorageResult<()> {
    insert_notice(transaction, "session", "discarded")?;
    forge_history::bail!("refused");
  });
  assert!(refused.is_err());
  let error = writer
    .commit(Some("session"), defer_missing_owner)
    .unwrap_err();
  assert!(
    error
      .to_string()
      .contains("FOREIGN KEY constraint failed")
  );
  assert!(notices(reader.connection())?.is_empty());
  assert!(writer.failure("session").is_none());
  writer
    .commit(Some("session"), |transaction| insert_notice(transaction, "session", "retried"))?;
  assert_eq!(notices(reader.connection())?, ["retried"]);
  Ok(())
}

/// An unconfirmed rollback blocks its session with the failure returned to
/// the caller.
#[test]
fn failed_rollback_blocks_its_session_with_both_sqlite_failures() -> Result<()> {
  let (_root, writer, _reader) = fixture()?;
  let error = writer
    .commit(Some("session"), |transaction| {
      deny_rollback(transaction)?;
      insert_notice(transaction, "missing", "orphan")
    })
    .unwrap_err();
  let crate::HarnessError::StorageError(storage) = &error else {
    panic!("the caller did not receive a storage failure");
  };
  let StorageError::Shared(reported) = storage.as_ref()
  else {
    panic!("the caller did not receive the shared typed failure");
  };
  assert!(matches!(reported.0.as_ref(), StorageError::RollbackFailure { .. }));
  let failure = writer
    .failure("session")
    .expect("unconfirmed rollback blocks writes");
  assert!(Arc::ptr_eq(&reported.0, &failure.source.0));
  for diagnostic in [storage.chain_display(), failure.source.0.chain_display()] {
    assert!(diagnostic.contains("FOREIGN KEY constraint failed"));
    assert!(diagnostic.contains("not authorized"));
  }
  assert!(writer.failure("other").is_none());
  Ok(())
}
