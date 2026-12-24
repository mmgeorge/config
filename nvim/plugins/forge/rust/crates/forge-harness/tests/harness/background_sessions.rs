use forge_buffer::identity::{DocumentId, ViewId};
use forge_buffer::width::WidthProfile;
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result};
use forge_harness::background::{
    BackgroundContext, BackgroundSessions, BackgroundViewReply, BackgroundRequest,
    BackgroundTimelineRequest,
};
use forge_harness::session::timeline::ViewRequest;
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
        cancellation: forge_harness::background::CancellationToken::new(),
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
        },
        context: BackgroundContext::read(repositories, &workspace.to_string_lossy()).await?,
        input: "A test diff".into(),
        progress: None,
    })
}

/// Independent hosts own separate conversations while a viewer can reopen either transcript.
#[tokio::test]
async fn background_sessions_keep_separate_threads_and_share_saved_history() -> Result<()>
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
        BackgroundSessions::new(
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
        view: Some(operation),
        ..Default::default()
    };
    let open = |name: &str| ViewRequest::Open {
        document: DocumentId(name.into()),
        view: ViewId(name.into()),
        width: Default::default(),
    };
    let opened = writer.timeline(timeline(open("writer"))).await?;
    let Some(BackgroundViewReply::Open(opened)) = opened.view() else {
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
        .timeline(timeline(ViewRequest::Sync {
            document: DocumentId("writer".into()),
            revision,
        }))
        .await?;
    let Some(BackgroundViewReply::Sync(synced)) = synced.view() else {
        return Err(forge_harness::HarnessError::Rejected(
            "missing writer sync".into(),
        ));
    };
    assert!(!synced.patch.is_empty() || synced.snapshot.is_some());
    writer.shutdown().await?;
    let reopened = reader.timeline(timeline(open("reader"))).await?;
    let Some(BackgroundViewReply::Open(reopened)) = reopened.view() else {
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

#[tokio::test]
async fn background_highlight_cannot_decorate_a_reopened_document() -> Result<()> {
    use forge_diff::engine::DiffEngine;
    use forge_harness::session::timeline::ViewReply;
    use forge_syntax::{
        profile::{Measurement, ProfileSink},
        syntax::SourceAnalysis,
        workers::{AnalysisPool, PoolLimits},
    };
    use std::sync::{Mutex, mpsc};
    use tokio::sync::oneshot;

    // Pause the first parse before the host receives its result. Dropping the
    // resume sender also releases the worker if a request fails.
    struct PauseParse(Mutex<Option<(oneshot::Sender<()>, mpsc::Receiver<()>)>>);
    impl ProfileSink for PauseParse {
        fn enabled(&self) -> bool {
            true
        }

        fn record(&self, measurement: Measurement) {
            if measurement.phase == "syntax.parse" {
                let pause = self.0.lock().unwrap().take();
                if let Some((started, resume)) = pause {
                    let _ = started.send(());
                    let _ = resume.recv();
                }
            }
        }
    }

    let root = tempfile::tempdir()?;
    let workspace = root.path().join("orchard");
    std::fs::create_dir_all(&workspace)?;
    forge_git::test_support::init_repository(&workspace);
    let repositories = Arc::new(RepositoryStore::default());
    let pause = Arc::new(PauseParse(Mutex::new(None)));
    let syntax = SourceAnalysis::new(Arc::new(
        AnalysisPool::new(PoolLimits { workers: 1, jobs: 1 }).with_profiler(pause.clone()),
    ));
    let diff = DiffEngine::new(
        Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
        1,
    );
    let background = BackgroundSessions::new(
        forge_provider_fixtures::catalog(), repositories.clone(), diff, syntax,
    );
    let mut input = background_request(root.path(), &workspace, &repositories).await?;
    input.input = "```rust\nfn reap() {}\n```".into();
    let session = background.generate(input).await?;
    let document = DocumentId("harvest".into());
    let request = |operation| BackgroundTimelineRequest {
        data_root: root.path().join("data"),
        workspace: workspace.to_string_lossy().into_owned(),
        session_id: Some(session.session_id.clone()),
        view: Some(operation),
    };
    let open = || request(ViewRequest::Open {
        document: document.clone(),
        view: ViewId("harvest-view".into()),
        width: WidthProfile::default(),
    });
    let highlight = || request(ViewRequest::Highlight { document: document.clone() });
    let highlighted = || async {
        let reply = background.timeline(request(ViewRequest::Snapshot {
            document: document.clone(),
        })).await?;
        let Some(BackgroundViewReply::View(ViewReply::Snapshot { snapshot, .. })) =
            reply.view()
        else {
            forge_harness::bail!("missing Background transcript snapshot");
        };
        Ok::<_, forge_harness::HarnessError>(snapshot.block.iter().any(|block| {
            block.text.rows().any(|row| row.contains("fn reap"))
                && block.metadata.visible_decoration.iter().any(|span| span.capture.ends_with(".rust"))
        }))
    };

    background.timeline(open()).await?;
    let (started, paused) = oneshot::channel();
    let (resume, release) = mpsc::channel();
    *pause.0.lock().unwrap() = Some((started, release));
    let old = background.timeline(highlight());
    tokio::pin!(old);
    tokio::select! {
        arrived = paused => arrived.map_err(|_| "syntax worker exited before parsing")?,
        result = &mut old => {
            result?;
            forge_harness::bail!("syntax request finished before it reached the parse barrier");
        }
    }
    background.timeline(request(ViewRequest::Close { document: document.clone() })).await?;
    background.timeline(open()).await?;
    resume.send(()).map_err(|_| "syntax worker exited before release")?;
    old.await?;

    assert!(!highlighted().await?, "late syntax decorated the replacement document");
    background.timeline(highlight()).await?;
    assert!(highlighted().await?, "current syntax failed to decorate the document");
    background.shutdown().await
}
