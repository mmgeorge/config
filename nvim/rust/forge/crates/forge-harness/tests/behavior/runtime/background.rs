use anyhow::{Context, Result};
use forge_diff::{cache::CacheLimits, engine::DiffEngine};
use forge_git::store::RepositoryStore;
use forge_harness::generation::{BackgroundContext, BackgroundManager, BackgroundRequest};
use serde_json::json;
use std::sync::Arc;

/// Create a mock background request for the fixture repository.
async fn background_request(
    root: &std::path::Path,
    workspace: &std::path::Path,
    repositories: &RepositoryStore,
) -> Result<BackgroundRequest> {
    Ok(BackgroundRequest {
        cancellation: forge_harness::generation::CancellationToken::new(),
        purpose: forge_harness::provider::TextGeneration::CommitMessage,
        config: serde_json::from_value(json!({
            "data_root":root.join("data"),
            "provider":{"kind":"mock","command":[]},
            "model":"mock-model",
            "auto_compaction":{"enabled":false,"threshold_tokens":100000}
        }))?,
        context: BackgroundContext::read(repositories, &workspace.to_string_lossy()).await?,
        input: "A test diff".into(),
        delivery: None,
    })
}

/// Independent hosts own separate conversations while a viewer can reopen either transcript.
#[tokio::test]
async fn background_hosts_keep_separate_conversations_and_reopen_each_others_history() -> Result<()>
{
    let root = tempfile::tempdir()?;
    let workspace = root.path().join("workspace");
    std::fs::create_dir_all(&workspace)?;
    forge_git::test_support::init_repository(&workspace);
    let repositories = Arc::new(RepositoryStore::default());
    let diff = DiffEngine::new(CacheLimits::default(), 1);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(diff.analysis_pool());
    let manager = || {
        BackgroundManager::new(
            forge_provider_fixtures::catalog(),
            repositories.clone(),
            diff.clone(),
            syntax.clone(),
        )
    };
    let writer = manager();
    let reader = manager();
    let request = || background_request(root.path(), &workspace, &repositories);
    let first = writer.generate(request().await?).await?;
    let timeline = |operation| {
        json!({
            "data_root":root.path().join("data"), "workspace":workspace,
            "session_id":first.session_id, "presentation":operation,
        })
    };
    let open = |name: &str| {
        json!({
            "operation":"open","document":name,"view":name,
            "width":forge_buffer::width::WidthProfile::default()
        })
    };
    let opened = writer.timeline(timeline(open("writer"))).await?;
    let revision = opened["result"]["transcript"]["revision"]
        .as_u64()
        .context("missing timeline revision")?;
    let second = reader.generate(request().await?).await?;
    assert_ne!(second.session_id, first.session_id);
    forge_git::test_support::set_head_branch(&workspace, "other");
    let next = writer.generate(request().await?).await?;
    assert_eq!(next.session_id, first.session_id);
    let synced = writer
        .timeline(timeline(json!({
            "operation":"sync","document":"writer","revision":revision
        })))
        .await?;
    assert!(
        synced["result"]["patch"]
            .as_array()
            .is_some_and(|patch| !patch.is_empty())
            || !synced["result"]["snapshot"].is_null(),
        "{synced}"
    );
    writer.shutdown().await?;
    let reopened = reader.timeline(timeline(open("reader"))).await?;
    assert!(
        reopened["result"]["transcript"]["block"]
            .to_string()
            .contains("Current Background task: commit_message"),
        "{reopened}"
    );
    reader.shutdown().await
}
