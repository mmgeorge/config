use super::{Client, initialize, service};
use anyhow::{Context, Result};
use serde_json::json;
use std::time::Duration;

/// A feature edit is visible immediately but takes effect only on the next host launch.
#[tokio::test]
async fn provider_features_are_validated_and_frozen_until_restart() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let query = json!({"provider_features_only":true});
    for restarted in [false, true] {
        let host = service();
        host.initialize_services(1, initialize(&fixture)?).await?;
        let mut client = Client::new(&host);
        if !restarted {
            for (provider, feature) in [("copilot", "async_compaction"), ("codex", "goals")] {
                let error = client
                    .call(
                        None,
                        "settings.update",
                        json!({
                            "provider":provider, "expected_revision":0,
                            "provider_settings":{"features":{(feature):true}}
                        }),
                    )
                    .await
                    .unwrap_err();
                assert!(
                    format!("{error:#}").contains("unknown or managed feature"),
                    "{error:#}"
                );
            }
            client
                .call(
                    None,
                    "settings.update",
                    json!({
                        "provider":"codex","expected_revision":0,
                        "provider_settings":{"features":{"async_compaction":true}}
                    }),
                )
                .await?;
        }
        let settings = client.call(None, "settings.get", query.clone()).await?;
        assert_eq!(settings["revision"], 1);
        let feature = settings["provider_features"]
            .as_array()
            .context("missing features")?
            .iter()
            .find(|row| row["provider"] == "codex" && row["feature"]["id"] == "async_compaction")
            .context("missing compaction feature")?;
        assert_eq!(feature["saved"], true);
        assert_eq!(feature["running"], restarted);
        host.sessions.shutdown(Duration::from_secs(5)).await?;
    }
    Ok(())
}

/// Editing defaults creates no conversation and preserves choices in open sessions.
#[tokio::test]
async fn newer_global_defaults_supersede_workspace_choices_only_for_new_sessions() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    host.initialize_services(1, initialize(&fixture)?).await?;
    let mut client = Client::new(&host);
    let defaults = client
        .call(
            None,
            "settings.get",
            json!({"provider":"mock","include_models":true}),
        )
        .await?;
    assert!(defaults["model_catalog"]["models"].is_array());
    let saved = client
        .call(
            None,
            "settings.update",
            json!({
                "scope":"global","expected_revision":defaults["revision"],
                "desired":{"approval_mode":"deny","subagent_limit":12,"show_token_usage":false}
            }),
        )
        .await?;
    client
        .call(
            None,
            "settings.update",
            json!({
                "provider":"mock","expected_revision":saved["revision"],
                "provider_settings":{"model":"mock-model","effort":"low"}
            }),
        )
        .await?;
    let sessions = client
        .call(None, "session.list", json!({"scope":"all"}))
        .await?;
    assert_eq!(sessions, json!([]));
    let opened = host.open_session(2, initialize(&fixture)?).await?;
    let initial = opened.result().context("missing initial snapshot")?;
    assert_eq!(initial["subagent_limit"], 12);
    assert_eq!(initial["show_token_usage"], false);
    assert_eq!(initial["session"]["approval_mode"], "deny");
    assert_eq!(initial["session"]["model"], "mock-model");
    assert_eq!(initial["session"]["effort"], "low");
    let session = initial["session"]["id"]
        .as_str()
        .context("missing session ID")?;
    client
        .call(
            Some(session),
            "session.active.configure",
            json!({"effort":"high"}),
        )
        .await?;
    let inherited = client.call(Some(session), "session.new", json!({})).await?;
    assert_eq!(inherited["session"]["effort"], "high");
    let global = client
        .call(None, "settings.get", json!({"provider":"mock"}))
        .await?;
    assert_eq!(global["provider"]["effort"], "low");
    let saved = client
        .call(
            None,
            "settings.update",
            json!({
                "scope":"global","expected_revision":global["revision"],
                "desired":{"approval_mode":"ask","subagent_limit":20}
            }),
        )
        .await?;
    client
        .call(
            None,
            "settings.update",
            json!({
                "provider":"mock","expected_revision":saved["revision"],
                "provider_settings":{"effort":"medium"}
            }),
        )
        .await?;
    let resumed = client
        .call(
            Some(session),
            "session.resume",
            json!({"session_id":session}),
        )
        .await?;
    assert_eq!(resumed["session"]["approval_mode"], "deny");
    assert_eq!(resumed["session"]["effort"], "high");
    let next = client.call(Some(session), "session.new", json!({})).await?;
    assert_eq!(next["subagent_limit"], 20);
    assert_eq!(next["session"]["approval_mode"], "ask");
    assert_eq!(next["session"]["effort"], "medium");
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}

/// Mixed dialog and slash-command edits must preserve the session's own timeout and write scope.
#[tokio::test]
async fn session_overrides_survive_permission_changes_without_changing_defaults() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let host = service();
    let opened = host.open_session(1, initialize(&fixture)?).await?;
    let initial = opened.result().context("missing initial snapshot")?;
    let id = initial["session"]["id"]
        .as_str()
        .context("missing session ID")?;
    let mut client = Client::new(&host);
    let session = Some(id);
    let timeout = json!({"amount":45,"unit":"s"});
    client
        .call(
            session,
            "session.active.input.timeout.configure",
            json!({"approval_timeout":timeout}),
        )
        .await?;
    let permission = "session.active.command.apply";
    let toggle = json!({"action":"permission","change":{"kind":"enable_yolo"}});
    for _ in 0..2 {
        let changed = client.call(session, permission, toggle.clone()).await?;
        assert_eq!(changed["state"], "completed", "{changed}");
    }
    let resume = json!({"session_id":id});
    let snapshot = client
        .call(session, "session.resume", resume.clone())
        .await?;
    let mut access = snapshot["session"]["access"].clone();
    access["write_access"] = json!("workspace");
    client
        .call(
            session,
            "session.active.configure",
            json!({
                "access":access,"subagent_limit":24,"show_transcript_guides":false
            }),
        )
        .await?;
    let changed = client
        .call(
            session,
            permission,
            json!({
                "action":"permission","change":{"kind":"set_approval","mode":"ask"}
            }),
        )
        .await?;
    assert_eq!(changed["state"], "completed", "{changed}");
    let current = client.call(session, "session.resume", resume).await?;
    assert_eq!(current["session"]["access"]["write_access"], "workspace");
    assert_eq!(current["access_preference"]["write_access"], "workspace");
    assert_eq!(current["session"]["approval_timeout"], timeout);
    assert_eq!(current["subagent_limit"], 24);
    assert_eq!(current["show_transcript_guides"], false);
    let saved = client.call(session, "settings.get", json!({})).await?;
    for (key, expected) in [
        ("subagent_limit", json!(24)),
        ("show_transcript_guides", json!(false)),
        ("approval_timeout", timeout),
    ] {
        assert_eq!(saved["layers"]["session"][key], expected, "{key}");
        assert!(saved["layers"]["global"][key].is_null(), "{key}");
    }
    let sibling = client.call(session, "session.new", json!({})).await?;
    assert_eq!(sibling["show_transcript_guides"], true);
    assert_eq!(sibling["subagent_limit"], 8);
    let sibling_id = sibling["session"]["id"]
        .as_str()
        .context("missing sibling ID")?;
    let other = client
        .call(Some(sibling_id), "settings.get", json!({}))
        .await?;
    assert!(other["desired"]["approval_timeout"].is_null());
    host.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
