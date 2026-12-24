use super::{Client, initialize, service};
use forge_harness::error::{Context, Result};
use forge_harness::{
    attachment::PromptDraft,
    protocol::{
        input::{ApplyInput, GetInput, InputIntent},
        session::{NewSessionRequest, RecallPrompt, RecordPrompt, SessionSnapshot},
    },
};
use serde::Deserialize;
use std::time::Duration;

/// Recall authored drafts across sessions in order, preserving each selected file span.
#[tokio::test]
async fn composer_recall_seeks_one_draft_across_sessions() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;

    #[derive(Deserialize)]
    struct ComposerStartup {
        prompt_recall: bool,
        #[serde(default, deserialize_with = "history_present")]
        prompt_history: bool,
    }
    fn history_present<'de, D: serde::Deserializer<'de>>(input: D) -> Result<bool, D::Error> {
        serde::de::IgnoredAny::deserialize(input).map(|_| true)
    }
    let initial = opened
        .decode_result::<SessionSnapshot>()?
        .context("session result missing")?;
    let session = initial.session.id.as_str();
    let composer = opened
        .decode_result::<ComposerStartup>()?
        .context("session result missing")?;
    assert!(composer.prompt_recall);
    assert!(!composer.prompt_history);

    let mut client = Client::new(&service);
    let request = NewSessionRequest {
        name: Some("Other composer".into()),
        ..NewSessionRequest::default()
    };
    let created = client.rpc(Some(session), request).await?;
    let other = created.session.id.as_str();
    assert_ne!(session, other);
    let source = fixture.path().join("recalled.png");
    std::fs::write(&source, b"\x89PNG\r\n\x1a\nrecalled image")?;
    let older = PromptDraft {
        text: "café 東京".into(),
        attachments: vec![source],
    };
    let newer = PromptDraft {
        text: "/local".into(),
        attachments: Vec::new(),
    };
    for (id, draft) in [(other, &older), (session, &newer)] {
        assert!(
            client
                .rpc(Some(id), RecordPrompt(draft.clone()))
                .await?
                .recorded
        );
    }
    let mut before = None;
    for draft in [newer, older] {
        let request = RecallPrompt {
            before: before.clone(),
        };
        let entry = client
            .rpc(Some(session), request)
            .await?
            .entry
            .context("missing recalled draft")?;
        assert_eq!(entry.draft, draft);
        assert_ne!(Some(&entry.cursor), before.as_ref());
        before = Some(entry.cursor);
    }
    let end = client.rpc(Some(session), RecallPrompt { before }).await?;
    assert!(end.entry.is_none());
    service.sessions.shutdown(Duration::from_secs(1)).await
}

#[tokio::test]
async fn malformed_recall_cursor_is_rejected() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let malformed = test
        .client
        .rpc(
            Some(&test.session),
            RecallPrompt {
                before: Some("0".into()),
            },
        )
        .await
        .expect_err("invalid recall cursor succeeded");
    assert!(format!("{malformed:#}").contains("invalid prompt recall cursor"));
    test.shutdown().await
}

/// Replaying a transformed submission must retain exactly one original draft after restart.
#[tokio::test]
async fn transformed_composer_admission_retains_one_original_draft() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let mut initialize = initialize(&fixture)?;
    let host = service();
    let opened = host.open_session(1, initialize.clone()).await?;
    let initial = opened
        .decode_result::<SessionSnapshot>()?
        .context("session missing")?;
    let session = initial.session.id.as_str();
    let mut client = Client::new(&host);
    let source = fixture.path().join("prompt.png");
    std::fs::write(&source, b"\x89PNG\r\n\x1a\nrecalled image")?;
    let original = PromptDraft {
        text: "/model mock café 東京".into(),
        attachments: vec![source.clone()],
    };
    let expanded = PromptDraft {
        text: "café 東京".into(),
        attachments: vec![source],
    };
    let owner = Some(session);
    let queue = client.rpc(owner, GetInput {}).await?;
    let submit = |authored| -> Result<_> {
        let mut request = ApplyInput::submit_draft(
            "submit-transformed",
            "transformed",
            InputIntent::Queue,
            expanded.clone(),
            Some(authored),
        )?;
        request.operation.control_revision = queue.control_revision;
        Ok(request)
    };
    let receipt = client.rpc(owner, submit(original.clone())?).await?;
    assert!(receipt.error.is_none(), "{receipt:?}");
    let replay = client.rpc(owner, submit(original.clone())?).await?;
    assert_eq!(replay.operation_id.as_deref(), Some("submit-transformed"));
    let [replayed] = replay.upsert.as_slice() else {
        forge_harness::bail!("expected one replayed submission")
    };
    let [submitted] = receipt.upsert.as_slice() else {
        forge_harness::bail!("expected one original submission")
    };
    assert_eq!(replayed.id, submitted.id);
    assert_eq!(replayed.revision, submitted.revision);
    assert_eq!(replayed.text, submitted.text);
    assert_eq!(replayed.attachments, submitted.attachments);
    assert!(replayed.authored_draft().is_none());
    assert_eq!(submitted.text, "café 東京");
    assert!(submitted.authored_draft().is_none());
    let conflict = submit(PromptDraft {
        text: "changed".into(),
        ..original.clone()
    })?;
    let response = client.rpc_response(owner, conflict).await?;
    assert_eq!(
        response.error().context("conflict accepted")?.code,
        "command_identity_conflict"
    );
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    drop(client);
    drop(host);

    initialize.session_id = Some(session.to_owned());
    let reopened = service();
    let startup = reopened.open_session(2, initialize).await?;
    let resumed = startup
        .decode_result::<SessionSnapshot>()?
        .context("reopen failed")?;
    assert_eq!(resumed.session.id, session);
    let mut client = Client::new(&reopened);
    let queue = client.rpc(owner, GetInput {}).await?;
    assert!(queue.messages.is_empty());
    let entry = client
        .rpc(owner, RecallPrompt::default())
        .await?
        .entry
        .context("lost original draft")?;
    assert_eq!(entry.draft, original);
    let earlier = client
        .rpc(
            owner,
            RecallPrompt {
                before: Some(entry.cursor.clone()),
            },
        )
        .await?;
    assert!(earlier.entry.is_none());
    let mut request = ApplyInput::submit_draft(
        "submit-from-recall",
        "from-recall",
        InputIntent::Queue,
        expanded,
        Some(entry.draft),
    )?;
    request.operation.control_revision = queue.control_revision;
    let receipt = client.rpc(owner, request).await?;
    assert!(receipt.error.is_none(), "{receipt:?}");
    let latest = client
        .rpc(owner, RecallPrompt::default())
        .await?
        .entry
        .context("lost recalled submission")?;
    assert_eq!(latest.draft, original);
    assert_ne!(latest.cursor, entry.cursor);
    reopened.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
