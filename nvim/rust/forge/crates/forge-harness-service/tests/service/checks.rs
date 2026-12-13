use super::{initialize, response_for, service};
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::{Value, json};
use std::time::Duration;

/// Delete only the named check at the revision the editor confirmed.
#[tokio::test]
async fn check_deletion_preserves_other_definitions_and_rejects_stale_requests() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    std::fs::create_dir(fixture.path().join(".forge"))?;
    let original = json!({
        "checks": [
            {"name": "keep", "builtin": "rust-nextest"},
            {"name": "remove", "builtin": "rust-nextest", "ignore": true}
        ],
        "other": {"setting": true}
    });
    let source = serde_json::to_vec(&original)?;
    let revision = forge_plan::digest(&source);
    std::fs::write(&path, &source)?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let session_id = opened.result().context("session result missing")?["session"]["id"]
        .as_str()
        .context("session id missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    for (request_id, check_id, expected_revision, error) in [
        (
            2,
            "remove",
            "stale",
            Some(".forge/checks.json configuration changed"),
        ),
        (3, "missing", revision.as_str(), Some("unknown check")),
        (4, "remove", revision.as_str(), None),
    ] {
        service
            .dispatch(
                Some(session_id.into()),
                Request {
                    id: request_id,
                    method: "session.active.check.delete".into(),
                    params: json!({"check_id":check_id, "expected_revision":expected_revision}),
                },
                &sink,
            )
            .await?;
        let response = response_for(&mut output, request_id).await?;
        if let Some(error) = error {
            let message = response["error"]["message"].as_str().unwrap_or("");
            assert!(message.contains(error), "{response}");
            assert_eq!(std::fs::read(&path)?, source);
        } else {
            assert!(response.get("error").is_none(), "{response}");
        }
    }
    let mut expected = original;
    expected["checks"].as_array_mut().unwrap().remove(1);
    let saved: Value = serde_json::from_slice(&std::fs::read(&path)?)?;
    assert_eq!(saved, expected);
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
