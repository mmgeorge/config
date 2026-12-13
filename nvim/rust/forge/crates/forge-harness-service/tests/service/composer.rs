use super::{Client, initialize, service};
use anyhow::{Context, Result};
use serde_json::json;
use std::time::Duration;

/// Recall authored drafts across sessions in order, preserving each selected file span.
#[tokio::test]
async fn composer_recall_seeks_one_draft_across_sessions() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let startup = opened.result().context("session result missing")?;
    let session = startup["session"]["id"]
        .as_str()
        .context("session id missing")?;
    assert_eq!(startup["prompt_recall"], true);
    assert!(startup.get("prompt_history").is_none());

    let mut client = Client::new(&service);
    let created = client
        .call(
            Some(session),
            "session.new",
            json!({"name":"Other composer"}),
        )
        .await?;
    let other = created["session"]["id"]
        .as_str()
        .context("other composer session missing")?;
    assert_ne!(session, other);
    let source = fixture.path().join("recalled.png");
    std::fs::write(&source, b"\x89PNG\r\n\x1a\nrecalled image")?;
    let older = json!({"text":"café 東京","attachments":[source]});
    let newer = json!({"text":"/local","attachments":[]});
    for (id, draft) in [(other, &older), (session, &newer)] {
        let recorded = client
            .call(
                Some(id),
                "session.active.prompt.history.record",
                draft.clone(),
            )
            .await?;
        assert_eq!(recorded, json!({"recorded":true}));
    }
    let mut before = None;
    for draft in [&newer, &older] {
        let params = before
            .as_ref()
            .map_or_else(|| json!({}), |cursor| json!({"before":cursor}));
        let response = client
            .call(Some(session), "session.prompt.history.recall", params)
            .await?;
        let entry = &response["entry"];
        assert_eq!(&entry["draft"], draft);
        let cursor = entry["cursor"].as_str().context("recall cursor missing")?;
        assert_ne!(Some(cursor), before.as_deref());
        before = Some(cursor.to_owned());
    }
    let end = client
        .call(
            Some(session),
            "session.prompt.history.recall",
            json!({"before":before}),
        )
        .await?;
    assert_eq!(end, json!({"entry":null}));
    service.sessions.shutdown(Duration::from_secs(1)).await
}

#[tokio::test]
async fn malformed_recall_cursor_is_rejected() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let malformed = test
        .client
        .request(
            Some(&test.session),
            "session.prompt.history.recall",
            json!({"before":"0"}),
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
    let session = opened.result().context("session missing")?["session"]["id"]
        .as_str()
        .context("id missing")?;
    let mut client = Client::new(&host);
    let source = fixture.path().join("prompt.png");
    std::fs::write(&source, b"\x89PNG\r\n\x1a\nrecalled image")?;
    let original = json!({"text":"/model mock café 東京", "attachments":[source]});
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    let mut params = json!({
        "id":"submit-transformed", "control_revision":queue["control_revision"],
        "action":{"kind":"submit","message":{
            "id":"transformed","text":"café 東京","intent":"queue","attachments":[source],"authored":original
        }}
    });
    let submit = "session.active.input.apply";
    let receipt = client.call(Some(session), submit, params.clone()).await?;
    assert!(receipt["error"].is_null(), "{receipt}");
    // A replay includes a fresh queue snapshot as delivery advances.
    let replay = client.call(Some(session), submit, params.clone()).await?;
    assert_eq!(replay["operation_id"], "submit-transformed");
    assert_eq!(replay["upsert"], receipt["upsert"]);
    let submitted = &receipt["upsert"][0];
    assert_eq!(submitted["text"], "café 東京");
    assert!(submitted.get("authored").is_none());
    let mut conflict = params.clone();
    conflict["action"]["message"]["authored"]["text"] = json!("changed");
    let rejected = client.request(Some(session), submit, conflict).await?;
    assert_eq!(
        rejected["error"]["code"], "command_identity_conflict",
        "{rejected}"
    );
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    drop(client);
    drop(host);

    initialize.session_id = Some(session.to_owned());
    let reopened = service();
    let startup = reopened.open_session(2, initialize).await?;
    assert_eq!(
        startup.result().context("reopen failed")?["session"]["id"],
        session
    );
    let mut client = Client::new(&reopened);
    let queue = client
        .call(Some(session), "session.active.input.get", json!({}))
        .await?;
    assert_eq!(queue["messages"], json!([]));
    let recall = "session.prompt.history.recall";
    let entry = client.call(Some(session), recall, json!({})).await?;
    assert_eq!(entry["entry"]["draft"], original);
    let cursor = &entry["entry"]["cursor"];
    let earlier = client
        .call(Some(session), recall, json!({"before":cursor}))
        .await?;
    assert!(earlier["entry"].is_null());
    params["id"] = json!("submit-from-recall");
    params["control_revision"] = queue["control_revision"].clone();
    params["action"]["message"]["id"] = json!("from-recall");
    let receipt = client.call(Some(session), submit, params).await?;
    assert!(receipt["error"].is_null(), "{receipt}");
    let latest = client.call(Some(session), recall, json!({})).await?;
    assert_eq!(latest["entry"]["draft"], original);
    assert_ne!(&latest["entry"]["cursor"], cursor);
    reopened.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
