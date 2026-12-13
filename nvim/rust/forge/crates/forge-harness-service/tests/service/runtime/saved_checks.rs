use super::{
    super::{Client, service, settled},
    native::capture,
};
use anyhow::{Context, Result};
use forge_harness::{
    checks::{CheckRun, CheckState},
    session::{HarnessSession, SessionStore},
    storage::{SqliteStore, objects, state},
};
use forge_harness_storage::check::runtime::{admit_live_check, finish_live_check};
use forge_provider_fixtures::call_tool;
use serde_json::json;
use std::{path::Path, time::Duration};

/// Save check results through the history writer, without executing a check command.
fn save_results(data: &Path, source: HarnessSession, elsewhere: &Path) -> Result<()> {
    #[expect(
        clippy::disallowed_methods,
        reason = "seed independent session owners for saved check history"
    )]
    let mut store = SqliteStore::open(data)?;
    #[expect(
        clippy::disallowed_methods,
        reason = "bind the synthetic check results to existing disposable history"
    )]
    let mut database = rusqlite::Connection::open(state::database(data))?;
    let objects = objects::open(data)?;
    for (id, ordinal) in [("same", 1), ("foreign", 2), ("deleted", 3)] {
        let mut owner = source.clone();
        owner.id = id.into();
        owner.primary_agent_id = forge_thread_identity::primary_agent_id(id);
        if id == "foreign" {
            owner.workspace = elsewhere.display().to_string();
        }
        store.save_session(&owner)?;
        database.execute(
            "INSERT INTO exchange (id,session_id,state,opened_at_ms,opening_kind) VALUES (?1,?2,1,1,0)",
            rusqlite::params![ordinal,id]
        )?;
        let mut run: CheckRun = serde_json::from_value(json!({
            "id":id,"owner":{"kind":"exchange","session_id":id,"exchange_id":ordinal.to_string(),"node_count":0},
            "revision":0,"shell":"system","workspace":".","environment_digest":"fixture",
            "started_at_ms":30,"state":"running","workspace_digest":{},
            "commands":[{"id":"prepare","command":"prepare","selected":true,"state":"passed","output_bytes":0},
                {"id":"lint","command":"lint","selected":true,"state":"running","output_bytes":0}],
            "progress":forge_plan::verification::SemanticProgress::default()
        }))?;
        admit_live_check(&mut database, &objects, &run, None)?;
        run.commands[1].result = Some(serde_json::from_value(json!({
            "category":"diagnostics","selection":{"paths":[]},"widened":null,
            "targets":(0..101).map(|index|json!({"id":format!("target-{index}"),"status":"passed","duration_ms":null})).collect::<Vec<_>>(),
            "diagnostics":[{"severity":"error","message":"界".repeat(22_000),"path":"lib.rs"}],
            "artifacts":[["target/app","binary"]],"truncated":{"error":2},"truncated_bytes":0,
            "error":null,"protocol_error":null,"exit":1,"cancelled":false,"unsupported":false
        }))?);
        run.commands[1].state = CheckState::Failed;
        run.commands[1].completed_at_ms = Some(40);
        run.completed_at_ms = Some(40);
        run.state = CheckState::Failed;
        finish_live_check(&mut database, &objects, &run, false)?;
    }
    store.delete_session("deleted")?;
    Ok(())
}

#[tokio::test]
async fn saved_check_detail_pages_only_runs_owned_by_this_workspace() -> Result<()> {
    let root = tempfile::tempdir()?;
    let other = tempfile::tempdir()?;
    let (_registration, mut turns) = capture(&root)?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    save_results(
        &root.path().join("data"),
        store.load_session(&session)?.context("session missing")?,
        other.path(),
    )?;
    client
        .submit(&session, "details", "Read the saved verification")
        .await?;
    let (turn, _, release) = turns.recv().await.context("missing provider callback")?;
    drop(turns);
    let detail = |args| call_tool(&turn, "check_detail", args);
    let mut args = json!({"run_id":"same","results":true});
    let first = detail(args.clone()).await?;
    assert_eq!(first["command_id"], "lint", "{first}");
    assert_eq!(
        first["results"][0]["message"]
            .as_str()
            .context("diagnostic missing")?
            .len(),
        65_535
    );
    assert_eq!(first["preview_omitted_bytes"], 465);
    assert_eq!(first["counts"]["diagnostics"], 3);
    let cursor = first["next_cursor"].clone();
    for invalid in [
        json!({"run_id":"foreign","results":true}),
        json!({"run_id":"deleted","results":true}),
        json!({"run_id":"same","results":false,"cursor":cursor}),
    ] {
        if let Ok(result) = detail(invalid).await {
            assert!(result.get("run_id").is_none(), "{result}");
        }
    }
    args["cursor"] = cursor;
    let mut seen = std::collections::BTreeSet::new();
    loop {
        let page = detail(args.clone()).await?;
        if page["collection"] == "artifacts" {
            assert_eq!(page["artifacts"].as_array().map(Vec::len), Some(1));
            assert!(page["next_cursor"].is_null());
            break;
        }
        for item in page["targets"].as_array().context("expected target page")? {
            assert!(seen.insert(item["id"].as_str().context("missing target")?.to_owned()));
        }
        args["cursor"] = page["next_cursor"].clone();
    }
    assert_eq!(seen.len(), 101);
    let _ = release.send(());
    drop(turn);
    settled(&store, &session, 1).await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}
