use super::{initialize, response_for, service};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::time::Duration;

/// Recall authored drafts across sessions in order, preserving each selected file span.
#[tokio::test]
async fn composer_recall_seeks_one_draft_across_sessions() -> Result<()> {
    use forge_harness::attachment::PromptDraft;

    let fixture = tempfile::tempdir()?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let startup = opened.result().context("session result missing")?;
    let session = startup["session"]["id"]
        .as_str()
        .context("session id missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    service
        .dispatch(
            Some(session.into()),
            Request {
                id: 7,
                method: "session.new".into(),
                params: json!({"name":"Other composer"}),
            },
            &sink,
        )
        .await?;
    let created = response_for(&mut output, 7).await?;
    let other = created["result"]["session"]["id"]
        .as_str()
        .context("other composer session missing")?;
    assert_ne!(session, other);
    let source = fixture.path().join("recalled.png");
    std::fs::write(&source, b"\x89PNG\r\n\x1a\nrecalled image")?;
    let selected = source.clone();
    let older = PromptDraft {
        text: "café 東京".to_owned(),
        attachments: vec![selected],
    };
    let older = serde_json::to_value(older)?;
    service
        .dispatch(
            Some(other.into()),
            Request {
                id: 8,
                method: "session.active.prompt.history.record".into(),
                params: older.clone(),
            },
            &sink,
        )
        .await?;
    assert_eq!(
        response_for(&mut output, 8).await?["result"],
        json!({"recorded":true})
    );
    let newer = json!({"text":"/local","attachments":[]});
    service
        .dispatch(
            Some(session.into()),
            Request {
                id: 2,
                method: "session.active.prompt.history.record".into(),
                params: newer.clone(),
            },
            &sink,
        )
        .await?;
    let recorded = response_for(&mut output, 2).await?;
    {
        assert_eq!(startup["prompt_recall"], true);
        assert!(startup.get("prompt_history").is_none());
        assert_eq!(recorded["result"], json!({"recorded":true}));

        let mut before = None;
        for (id, draft) in [(3, Some(&newer)), (4, Some(&older)), (5, None)] {
            let params = before
                .as_ref()
                .map_or_else(|| json!({}), |cursor| json!({"before":cursor}));
            service
                .dispatch(
                    Some(session.into()),
                    Request {
                        id,
                        method: "session.prompt.history.recall".into(),
                        params,
                    },
                    &sink,
                )
                .await?;
            let response = response_for(&mut output, id).await?;
            let entry = &response["result"]["entry"];
            if let Some(draft) = draft {
                assert_eq!(&entry["draft"], draft);
                let cursor = entry["cursor"].as_str().context("recall cursor missing")?;
                assert_ne!(Some(cursor), before.as_deref());
                before = Some(cursor.to_owned());
            } else {
                assert_eq!(response["result"], json!({"entry":null}));
            }
        }
        let malformed = service
            .dispatch(
                Some(session.into()),
                Request {
                    id: 6,
                    method: "session.prompt.history.recall".into(),
                    params: json!({"before":"0"}),
                },
                &sink,
            )
            .await
            .expect_err("invalid recall cursor succeeded");
        assert!(format!("{malformed:#}").contains("invalid prompt recall cursor"));
    }
    service.sessions.shutdown(Duration::from_secs(1)).await?;
    Ok(())
}
