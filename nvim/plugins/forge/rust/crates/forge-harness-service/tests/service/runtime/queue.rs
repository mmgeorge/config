use forge_harness::error::{Context, Result};
use forge_harness::protocol::input::{
    ApplyInput, GetInput, InputAction, InputId, InputEditId, InputStatus, InputIntent, InputMessage, InputKind,
    InputSnapshot,
};
use forge_provider_api::{ProviderErrorKind, testing::TestPromptTerminal};
use forge_test::SessionFixture;

fn message<'a>(queue: &'a InputSnapshot, id: &str) -> Result<&'a InputMessage> {
    queue
        .messages
        .iter()
        .find(|message| message.id.as_str() == id)
        .with_context(|| format!("missing {id}"))
}

async fn edit(
    test: &mut SessionFixture,
    operation: &str,
    action: InputAction,
) -> Result<InputSnapshot> {
    let response = test
        .client
        .rpc(Some(&test.session), ApplyInput::new(operation, action))
        .await?;
    if let Some(error) = response.error {
        forge_harness::bail!("{error}")
    }
    response.snapshot.context("missing queue snapshot")
}

fn reserve(id: &InputId, revision: u64, reservation: &str) -> InputAction {
    InputAction::Reserve {
        id: id.clone(),
        revision,
        reservation: InputEditId::new(reservation).unwrap(),
    }
}

#[tokio::test]
async fn queue_edits_reject_stale_revisions_and_keep_other_reservations() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    test.client.hold_turn(&test.session).await?;
    for id in ["earlier", "later"] {
        let queued = test.client.queue(&test.session, id, id).await?;
        let queued = message(&queued, id)?;
        edit(
            &mut test,
            &format!("reserve-{id}"),
            reserve(&queued.id, queued.revision, "editor"),
        )
        .await?;
    }
    let released = edit(
        &mut test,
        "release",
        InputAction::Release {
            id: Some(InputId::new("earlier")?),
            reservation: InputEditId::new("editor")?,
        },
    )
    .await?;
    assert!(message(&released, "earlier")?.reservation().is_none());
    assert_eq!(message(&released, "later")?.reservation(), Some("editor"));
    let queued = edit(
        &mut test,
        "compact",
        InputAction::Compact {
            id: InputId::new("compact")?,
        },
    )
    .await?;
    let compact = message(&queued, "compact")?;
    let earlier = message(&queued, "earlier")?;
    for (id, revision) in [(&earlier.id, 1), (&compact.id, compact.revision)] {
        let request = ApplyInput::new(
            format!("invalid-{}", id.as_str()),
            reserve(id, revision, "other"),
        );
        let rejected = test.client.rpc(Some(&test.session), request).await?;
        assert!(rejected.error.is_some(), "{rejected:?}");
    }
    let remaining = edit(
        &mut test,
        "remove-compact",
        InputAction::Remove {
            id: compact.id.clone(),
            revision: compact.revision,
        },
    )
    .await?;
    assert!(message(&remaining, "compact").is_err());
    assert_eq!(message(&remaining, "later")?.reservation(), Some("editor"));
    test.shutdown().await
}

/// A failed history commit must leave the active editor queue and its existing draft unchanged.
#[tokio::test]
async fn rejected_prompt_insert_preserves_existing_drafts() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    rejected_prompt_send(&mut test).await?;
    let before = test
        .client
        .queue(&test.session, "first", "Retain this draft")
        .await?;
    let failure = test.reject_write(forge_test::storage::WriteFailure::Prompt)?;
    let mut request = ApplyInput::submit("refused-draft", "refused-draft", InputIntent::Queue)?;
    request.operation.id = "refused-operation".into();
    let refused = test
        .client
        .rpc_response(Some(&test.session), request)
        .await?;
    failure.restore()?;
    assert_eq!(
        refused
            .error()
            .context("draft unexpectedly committed")?
            .code,
        "command_outcome_uncommitted",
        "{refused:?}"
    );
    let after = test.client.rpc(Some(&test.session), GetInput {}).await?;
    let retained = message(&after, "first")?;
    let original = message(&before, "first")?;
    assert_eq!(retained.text, original.text);
    assert_eq!(retained.revision, original.revision);
    assert_eq!(retained.status(), original.status());
    assert!(message(&after, "refused-draft").is_err());
    assert_eq!(after.control_revision, before.control_revision);
    test.shutdown().await
}

async fn rejected_prompt_send(test: &mut SessionFixture) -> Result<InputSnapshot> {
    test.provider()
        .outcome(
            [],
            TestPromptTerminal::RejectedBeforeDispatch(ProviderErrorKind::Runtime),
        )
        .await?;
    test.client
        .submit(&test.session, "original", "Retry this request")
        .await?;
    let failed = loop {
        let snapshot = test.client.rpc(Some(&test.session), GetInput {}).await?;
        if message(&snapshot, "original")
            .is_ok_and(|entry| entry.status() == InputStatus::Failed)
        {
            break snapshot;
        }
        tokio::task::yield_now().await;
    };
    Ok(failed)
}

/// Only an explicit retry resumes a failed draft. Forged control input must leave the pause intact.
#[tokio::test]
async fn retry_after_a_failed_send_resumes_the_original_prompt_before_queued_work() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let failed = rejected_prompt_send(&mut test).await?;
    assert!(failed.suspended);
    let snapshot = test
        .client
        .queue(&test.session, "later", "Follow up")
        .await?;
    assert!(snapshot.suspended);
    let original = message(&snapshot, "original")?;
    let mut retry = ApplyInput::new(
        "retry",
        InputAction::Retry {
            id: original.id.clone(),
            revision: original.revision,
        },
    );
    retry.operation.control_revision = snapshot.control_revision;
    let retried = test.client.rpc(Some(&test.session), retry).await?;
    assert!(
        !retried
            .snapshot
            .context("missing retry snapshot")?
            .suspended
    );
    loop {
        let completed: Vec<_> = test
            .store
            .list_exchange(&test.session)?
            .into_iter()
            .filter(|exchange| exchange.state() == forge_harness::session::ExchangeState::Complete)
            .filter_map(|exchange| exchange.input_message_id)
            .collect();
        if completed.iter().any(|id| id == "later") {
            assert_eq!(completed, ["original", "later"]);
            break;
        }
        tokio::task::yield_now().await;
    }
    test.shutdown().await
}

#[tokio::test]
async fn editor_cannot_forge_a_check_result() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let mut request = ApplyInput::submit("forged", "forged", InputIntent::Auto)?;
    let InputAction::Submit { message: draft } = &mut request.operation.action else {
        unreachable!()
    };
    draft.kind = InputKind::CheckResult {
        exchange_id: "exchange".into(),
        run_id: "run".into(),
    };
    let error = test
        .client
        .rpc_response(Some(&test.session), request)
        .await
        .expect_err("editor supplied a host-only result");
    assert!(
        format!("{error:#}").contains("only be generated by Harness"),
        "{error:#}"
    );
    let snapshot = test.client.rpc(Some(&test.session), GetInput {}).await?;
    assert!(message(&snapshot, "forged").is_err());
    test.shutdown().await
}
