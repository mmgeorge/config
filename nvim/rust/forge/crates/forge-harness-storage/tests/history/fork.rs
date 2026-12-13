use anyhow::Result;
use forge_harness_storage::session::{
    record::{ForkRecord, create_fork, fork, session_parent, update_fork},
    row::ProviderForkPoint,
};

/// Keep a completed fork's source turn across a persisted state transition.
#[test]
fn fork_record_keeps_the_selected_turn_after_native_success() -> Result<()> {
    let mut connection = super::database(&[])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '.', 'source', 0, NULL, 'mock', '{}', 0, 0, 0),
                ('fork', '.', 'fork', 5, 'source', 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 0, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (7, 1, 'mock', 0, 0);",
    )?;
    let waiting = ForkRecord::WaitingForTurn { source_turn_id: 7 };
    create_fork(&transaction, "fork", &waiting)?;
    assert_eq!(fork(&transaction, "fork")?, Some(waiting));
    let point = ProviderForkPoint {
        provider_session_id: Some("native-thread".into()),
        checkpoint_id: Some("native-checkpoint".into()),
    };
    let preparing = ForkRecord::Preparing {
        source_turn_id: Some(7),
        point: point.clone(),
    };
    update_fork(&transaction, "fork", &preparing)?;
    let failed = ForkRecord::Failed {
        source_turn_id: Some(7),
        point,
        error: "provider refused".into(),
    };
    update_fork(&transaction, "fork", &failed)?;
    assert_eq!(fork(&transaction, "fork")?, Some(failed));
    assert!(
        update_fork(
            &transaction,
            "fork",
            &ForkRecord::Ready {
                source_turn_id: None
            }
        )
        .is_err()
    );
    assert!(
        update_fork(
            &transaction,
            "fork",
            &ForkRecord::ReadyCopied {
                source_turn_id: None
            },
        )
        .is_err()
    );
    let copied = ForkRecord::ReadyCopied {
        source_turn_id: Some(7),
    };
    update_fork(&transaction, "fork", &copied)?;
    transaction.commit()?;
    assert_eq!(fork(&connection, "fork")?, Some(copied));
    assert_eq!(
        session_parent(&connection, "fork")?.0.history_source(),
        Some("source")
    );
    Ok(())
}
