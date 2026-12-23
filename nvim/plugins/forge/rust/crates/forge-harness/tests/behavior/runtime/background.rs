use forge_buffer::identity::{DocumentId, ViewId};
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result};
use forge_harness::generation::{
    BackgroundContext, BackgroundManager, BackgroundPresentation, BackgroundRequest,
    BackgroundTimelineRequest,
};
use forge_harness::session::presentation::session::PresentationRequest;
use forge_harness::settings::TextGenerationConfig;
use std::sync::Arc;

/// Reject model output that could select a different namespace or filesystem path.
#[test]
fn worktree_branch_generation_accepts_only_two_words() -> Result<()> {
    let purpose = forge_harness::session::provider::TextGeneration::WorktreeBranch;
    assert_eq!(purpose.validate(" Garden-Watering\n")?, "garden-watering");
    for invalid in [
        "../orchard",
        "team/pear-crop",
        "fruit",
        "a-b-c",
        "a-b\nc-d",
        "-b",
        "a-1",
    ] {
        assert!(purpose.validate(invalid).is_err(), "{invalid:?}");
    }
    Ok(())
}

/// Create a mock background request for the fixture repository.
async fn background_request(
    root: &std::path::Path,
    workspace: &std::path::Path,
    repositories: &RepositoryStore,
) -> Result<BackgroundRequest> {
    Ok(BackgroundRequest {
        cancellation: forge_harness::generation::CancellationToken::new(),
        purpose: forge_harness::session::provider::TextGeneration::CommitMessage,
        config: TextGenerationConfig {
            data_root: root.join("data"),
            provider: forge_harness::session::provider::ProviderLaunch {
                kind: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .context("missing mock provider")?,
                command: Vec::new(),
            },
            model: "mock-model".into(),
            reasoning_effort: None,
            service_tier: Default::default(),
            auto_compaction: forge_harness::session::AutoCompaction {
                enabled: false,
                threshold_tokens: 100000,
            },
        },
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
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
        1,
    );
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
    let timeline = |operation| BackgroundTimelineRequest {
        data_root: root.path().join("data"),
        workspace: workspace.to_string_lossy().into_owned(),
        session_id: Some(first.session_id.clone()),
        presentation: Some(operation),
        ..Default::default()
    };
    let open = |name: &str| PresentationRequest::Open {
        document: DocumentId(name.into()),
        view: ViewId(name.into()),
        width: Default::default(),
    };
    let opened = writer.timeline(timeline(open("writer"))).await?;
    let Some(BackgroundPresentation::Open(opened)) = opened.presentation() else {
        return Err(forge_harness::HarnessError::Rejected(
            "missing writer transcript".into(),
        ));
    };
    let revision = opened.transcript.revision;
    let second = reader.generate(request().await?).await?;
    assert_ne!(second.session_id, first.session_id);
    forge_git::test_support::set_head_branch(&workspace, "other");
    let next = writer.generate(request().await?).await?;
    assert_eq!(next.session_id, first.session_id);
    let synced = writer
        .timeline(timeline(PresentationRequest::Sync {
            document: DocumentId("writer".into()),
            revision,
        }))
        .await?;
    let Some(BackgroundPresentation::Sync(synced)) = synced.presentation() else {
        return Err(forge_harness::HarnessError::Rejected(
            "missing writer sync".into(),
        ));
    };
    assert!(!synced.patch.is_empty() || synced.snapshot.is_some());
    writer.shutdown().await?;
    let reopened = reader.timeline(timeline(open("reader"))).await?;
    let Some(BackgroundPresentation::Open(reopened)) = reopened.presentation() else {
        return Err(forge_harness::HarnessError::Rejected(
            "missing reopened transcript".into(),
        ));
    };
    assert!(
        reopened
            .transcript
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .any(|row| row.contains("Current Background task: commit_message"))
    );
    reader.shutdown().await
}
