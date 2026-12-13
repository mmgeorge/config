use super::{Client, initialize, service};
use anyhow::{Context, Result};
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
    let mut client = Client::new(&service);
    for (check_id, expected_revision, error) in [
        (
            "remove",
            "stale",
            Some(".forge/checks.json configuration changed"),
        ),
        ("missing", revision.as_str(), Some("unknown check")),
        ("remove", revision.as_str(), None),
    ] {
        let response = client
            .request(
                Some(session_id),
                "session.active.check.delete",
                json!({"check_id":check_id, "expected_revision":expected_revision}),
            )
            .await?;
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

/// Ignoring a check changes the execution catalog without writing the workspace definition.
#[tokio::test]
async fn check_ignore_updates_preferences_and_execution_catalog() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let legacy = fixture.path().join(".forge.json");
    let path = fixture.path().join(forge_checks::config::CHECK_CONFIG_PATH);
    let expected = json!({
        "checks": [
            {"name": "build", "command": {"type": "build", "run": {
                "select": [{"type": "all", "argv": ["unused"]}]
            }}},
            {"name": "tests", "builtin": "rust-nextest", "ignore": true}
        ]
    });
    let legacy_source = serde_json::to_vec(&json!({
        "checks": expected["checks"], "branch_prefix": "work/"
    }))?;
    std::fs::write(&legacy, &legacy_source)?;
    let service = service();
    let opened = service.open_session(1, initialize(&fixture)?).await?;
    let session = opened.result().context("session result missing")?["session"]["id"]
        .as_str()
        .context("session id missing")?;
    let mut client = Client::new(&service);
    service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    let hold = client.hold_turn(session).await?;
    let revision = forge_plan::digest(&serde_json::to_vec(&expected)?);
    let method = "session.active.check.ignore.set";
    let params =
        |ignore: bool| json!({"check_id":"build","expected_revision":revision,"ignore":ignore});
    for ignore in [true, false, true] {
        let catalog = client.call(Some(session), method, params(ignore)).await?;
        assert_eq!(catalog["definitions"][0]["ignore"], ignore);
        assert_eq!(catalog["definitions"][1]["ignore"], false);
        assert_eq!(
            catalog["snapshot"]["explicit"].as_array().unwrap().len(),
            if ignore { 1 } else { 2 }
        );
        assert_eq!(catalog["revision"], revision);
        assert!(!path.exists());
        assert_eq!(std::fs::read(&legacy)?, legacy_source);
    }
    #[cfg(unix)]
    {
        let shared = tempfile::tempdir()?;
        let shared_config = serde_json::to_vec(&expected)?;
        std::fs::write(shared.path().join("checks.json"), &shared_config)?;
        std::os::unix::fs::symlink(shared.path(), fixture.path().join(".forge"))?;
        let catalog = client.call(Some(session), method, params(false)).await?;
        assert_eq!(catalog["definitions"][0]["ignore"], false);
        assert_eq!(std::fs::read(&path)?, shared_config);
    }
    client
        .mock(session, json!({"operation":"release","id":hold["id"]}))
        .await?;
    service.sessions.shutdown(Duration::from_secs(5)).await
}
