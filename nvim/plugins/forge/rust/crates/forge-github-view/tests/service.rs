use std::future::Future;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use forge_buffer::edit::RegionEdit;
use forge_buffer::identity::{DocumentId, EditSequence, RegionId};
use forge_github::comment::*;
use forge_github::header::{HeaderEdit, HeaderValues};
use forge_github::metadata::RepositoryUsers;
use forge_github::model::{GithubRepositoryId, IssueDetail};
use forge_github::pull_request::*;
use forge_github::remote::ReviewReceipt;
use forge_github::remote::{
    GithubRemote, IssueDetailRequest, IssuePage, IssuePageRequest, RemoteError, RemoteFailureKind,
};
use forge_github::review_mutation::ReviewMutationOutcome;
use forge_github::service::GithubService;
use forge_github_view::service::ReviewService;
use tokio::sync::Semaphore;

use serde::Serialize;

use forge_github::review_api::{
    Branch, BranchRepository, ChangedFile, CommitDetails, CommitRecord, CommitSignature, Overview,
    RequestedReviewers, RequestedTeam, RequestedUser, ReviewRecord,
};

/// Build the overview page for a local or forked test branch.
fn overview(
    title: &str,
    base: &str,
    head: &str,
    repository: Option<&str>,
    state: Option<&str>,
    html_url: Option<&str>,
) -> ReviewRecord {
    ReviewRecord::Overview(Overview {
        number: 7,
        node_id: Some("PR_test".into()),
        title: title.into(),
        state: state.map(str::to_owned),
        html_url: html_url.map(str::to_owned),
        base: Some(Branch {
            sha: Some(base.into()),
            r#ref: None,
            repo: None,
        }),
        head: Some(Branch {
            sha: Some(head.into()),
            r#ref: None,
            repo: repository.map(|full_name| BranchRepository {
                full_name: full_name.into(),
            }),
        }),
        ..Default::default()
    })
}

/// Describe a file as the pull request files endpoint would report it.
fn changed_file(
    filename: &str,
    sha: &str,
    previous_filename: Option<&str>,
    patch: Option<&str>,
    replaced: Option<u64>,
) -> ReviewRecord {
    ReviewRecord::File(ChangedFile {
        filename: filename.into(),
        sha: sha.into(),
        status: if previous_filename.is_some() {
            "renamed".into()
        } else {
            "modified".into()
        },
        previous_filename: previous_filename.map(str::to_owned),
        patch: patch.map(str::to_owned),
        html_url: None,
        additions: replaced,
        deletions: replaced,
    })
}

fn commit_record(sha: &str, message: &str, date: &str) -> ReviewRecord {
    ReviewRecord::Commit(CommitRecord {
        sha: sha.into(),
        commit: CommitDetails {
            message: message.into(),
            committer: Some(CommitSignature { date: date.into() }),
            author: None,
        },
        html_url: None,
    })
}

#[derive(Serialize)]
struct ReviewTransition {
    action: &'static str,
    reply: forge_github_view::service::ReviewActionResult,
    expected: forge_github_view::service::ReviewMaterialization,
}

#[derive(Serialize)]
struct Recording {
    initial: forge_github_view::service::ReviewMaterialization,
    transition: Vec<ReviewTransition>,
}

/// Decode the receipt GitHub returns after writing a comment.
fn comment_receipt(state: &CommentState) -> ReviewReceipt {
    serde_json::from_value(serde_json::json!({
        "id": state.database_id,
        "node_id": state.id,
        "body": state.body,
        "html_url": state.url,
        "user": { "node_id": "ACTOR_test" },
    }))
    .unwrap()
}

#[derive(Serialize)]
struct WalkthroughEntry {
    path: &'static str,
    symbol: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    title: Option<&'static str>,
    comment: &'static str,
}

struct TestRemote {
    header: Mutex<Option<HeaderValues>>,
    header_writes: Mutex<Vec<HeaderEdit>>,
    section_barrier: Mutex<Option<Arc<tokio::sync::Barrier>>>,
    section_page: Mutex<std::collections::VecDeque<forge_github::review_api::ReviewPage>>,
    recovery: tempfile::TempDir,
    state: Mutex<PullRequestState>,
    comment: Mutex<Option<CommentState>>,
    comment_writes: AtomicUsize,
    submission: Mutex<Vec<forge_github::review_mutation::ReviewMutationRequest>>,
    reviewer_writes: Mutex<Vec<forge_github::review_mutation::ReviewMutation>>,
    /// Apply a reviewer removal, then refuse the addition that follows it.
    refuse_added_reviewer: AtomicBool,
    entered: Semaphore,
    release: Semaphore,
    hold: AtomicBool,
    uncertain: AtomicBool,
    reject: AtomicBool,
    panic: AtomicBool,
}

impl GithubRemote for TestRemote {
    fn read_header(
        &self,
        _: GithubRepositoryId,
        _: u64,
        _: Option<String>,
    ) -> Pin<Box<dyn Future<Output = Result<HeaderValues, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            self.header
                .lock()
                .unwrap()
                .clone()
                .ok_or_else(|| RemoteError {
                    kind: RemoteFailureKind::Transport,
                    message: "Metadata unavailable".into(),
                    source: None,
                })
        })
    }

    fn read_actor(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::remote::RemoteActor, RemoteError>> + Send + '_,
        >,
    > {
        Box::pin(async {
            Ok(forge_github::remote::RemoteActor {
                login: "viewer".into(),
                node_id: "ACTOR_test".into(),
            })
        })
    }
    fn read_pull_request(
        &self,
        _: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = Result<PullRequestState, RemoteError>> + Send + '_>> {
        Box::pin(async { Ok(self.state.lock().unwrap().clone()) })
    }
    fn read_repository_users(
        &self,
        _: GithubRepositoryId,
    ) -> Pin<Box<dyn Future<Output = Result<RepositoryUsers, RemoteError>> + Send + '_>> {
        panic!("unexpected metadata read")
    }
    fn read_issues(
        &self,
        _: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssuePage, RemoteError>> + Send + '_>> {
        panic!("unexpected issue read")
    }
    fn read_issue_detail(
        &self,
        _: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = Result<IssueDetail, RemoteError>> + Send + '_>> {
        panic!("unexpected detail read")
    }

    /// Refuse a field that changed on GitHub, as the production client does before sending.
    fn validate_header(
        &self,
        _: GithubRepositoryId,
        _: u64,
        edit: HeaderEdit,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(async move {
            let Some(header) = self.header.lock().unwrap().clone() else {
                return Ok(());
            };
            edit.pending(&header)
                .map(|_| ())
                .map_err(|error| RemoteError {
                    kind: RemoteFailureKind::InvalidResponse,
                    message: error.to_string(),
                    source: None,
                })
        })
    }

    fn read_comment(
        &self,
        _: CommentTarget,
    ) -> Pin<Box<dyn Future<Output = Result<Option<CommentState>, RemoteError>> + Send + '_>> {
        Box::pin(async { Ok(self.comment.lock().unwrap().clone()) })
    }

    fn read_review(
        &self,
        request: forge_github::review_api::ReviewReadRequest,
    ) -> Pin<
        Box<
            dyn Future<Output = Result<forge_github::review_api::ReviewPage, RemoteError>>
                + Send
                + '_,
        >,
    > {
        Box::pin(async move {
            let barrier = self.section_barrier.lock().unwrap().clone();
            if let Some(barrier) = barrier {
                barrier.wait().await;
            }
            if matches!(
                request.view,
                forge_github::review_api::ReviewSection::EditableFields
            ) {
                return Ok(forge_github::review_api::ReviewPage {
                    records: vec![ReviewRecord::EditableFields(
                        self.state.lock().unwrap().clone(),
                    )],
                    next_cursor: None,
                    complete: true,
                });
            }
            let mut pages = self.section_page.lock().unwrap();
            let index = pages
                .iter()
                .position(|page| {
                    page.records
                        .first()
                        .is_some_and(|record| match request.view {
                            forge_github::review_api::ReviewSection::Overview => {
                                matches!(record, ReviewRecord::Overview(_))
                            }
                            forge_github::review_api::ReviewSection::RequestedReviewers => {
                                matches!(record, ReviewRecord::RequestedReviewers(_))
                            }
                            _ => false,
                        })
                })
                .unwrap_or(0);
            pages.remove(index).ok_or(RemoteError {
                source: None,
                kind: RemoteFailureKind::InvalidResponse,
                message: "no queued section page".into(),
            })
        })
    }

    fn read_review_write_result(
        &self,
        request: forge_github::review_mutation::ReviewMutationRequest,
        _: u64,
    ) -> Pin<Box<dyn Future<Output = Result<ReviewReceipt, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            if matches!(
                request.mutation,
                forge_github::review_mutation::ReviewMutation::ReviewerChange { .. }
            ) {
                return Err(RemoteError {
                    source: None,
                    kind: RemoteFailureKind::InvalidResponse,
                    message: "this operation requires explicit unknown closure or operation-specific reconciliation".into(),
                });
            }
            let comment = self
                .comment
                .lock()
                .unwrap()
                .clone()
                .ok_or_else(|| RemoteError {
                    source: None,
                    kind: RemoteFailureKind::InvalidResponse,
                    message: "comment missing".into(),
                })?;
            let expected = match &request.mutation {
                forge_github::review_mutation::ReviewMutation::ConversationCreate { body }
                | forge_github::review_mutation::ReviewMutation::ConversationEdit {
                    body, ..
                } => Some(body),
                _ => None,
            };
            if expected.is_none_or(|body| body != &comment.body) {
                return Err(RemoteError {
                    source: None,
                    kind: RemoteFailureKind::InvalidResponse,
                    message: "remote comment differs from captured intent".into(),
                });
            }
            Ok(comment_receipt(&comment))
        })
    }
    fn validate_review_write(
        &self,
        request: forge_github::review_mutation::ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(async move {
            if request
                .parent_node_id
                .as_ref()
                .is_some_and(|node_id| self.state.lock().unwrap().node_id != *node_id)
            {
                return Err(RemoteError {
                    source: None,
                    kind: RemoteFailureKind::InvalidResponse,
                    message: "captured parent identity changed".into(),
                });
            }
            Ok(())
        })
    }
    fn plan_review_write(
        &self,
        request: forge_github::review_mutation::ReviewMutationRequest,
    ) -> Pin<
        Box<
            dyn Future<
                    Output = Result<
                        Vec<forge_github::review_mutation::ReviewMutation>,
                        RemoteError,
                    >,
                > + Send
                + '_,
        >,
    > {
        Box::pin(async move {
            use forge_github::review_mutation::ReviewMutation;
            match request.mutation {
                ReviewMutation::ReviewerChange { add, remove }
                    if self.refuse_added_reviewer.load(Ordering::Acquire) =>
                {
                    Ok(vec![
                        ReviewMutation::ReviewerRemove {
                            reviewer: remove.reviewer,
                            team: remove.team,
                        },
                        ReviewMutation::ReviewerAdd {
                            reviewer: add.reviewer,
                            team: add.team,
                        },
                    ])
                }
                mutation => Ok(vec![mutation]),
            }
        })
    }
    fn mutate_review(
        &self,
        request: forge_github::review_mutation::ReviewMutationRequest,
    ) -> Pin<
        Box<dyn Future<Output = forge_github::review_mutation::ReviewMutationOutcome> + Send + '_>,
    > {
        Box::pin(async move {
            use forge_github::review_mutation::ReviewMutation;
            if let ReviewMutation::HeaderEdit { edit } = &request.mutation {
                return self.write_header(edit).await;
            }
            match request.mutation {
                ReviewMutation::ReviewerRemove { .. } => {
                    return ReviewMutationOutcome::Confirmed(ReviewReceipt::Requested(
                        RequestedReviewers {
                            users: vec![],
                            teams: vec![],
                        },
                    ));
                }
                ReviewMutation::ReviewerAdd { .. } => {
                    return ReviewMutationOutcome::Rejected(remote_failure());
                }
                _ => {}
            }
            if matches!(request.mutation, ReviewMutation::ReviewerChange { .. }) {
                self.reviewer_writes
                    .lock()
                    .unwrap()
                    .push(request.mutation.clone());
                self.entered.add_permits(1);
                if self.hold.load(Ordering::Acquire) {
                    self.release.acquire().await.unwrap().forget();
                }
                let failure = || RemoteError {
                    source: None,
                    kind: RemoteFailureKind::Transport,
                    message: "reviewer write failed".into(),
                };
                if self.reject.load(Ordering::Acquire) {
                    return ReviewMutationOutcome::Rejected(failure());
                }
                if self.uncertain.load(Ordering::Acquire) {
                    return ReviewMutationOutcome::OutcomeUnknown(failure());
                }
                return ReviewMutationOutcome::Confirmed(ReviewReceipt::Requested(
                    RequestedReviewers {
                        users: vec![RequestedUser {
                            login: "bob".into(),
                        }],
                        teams: vec![],
                    },
                ));
            }
            if matches!(request.mutation, ReviewMutation::ReviewSubmit { .. }) {
                self.submission.lock().unwrap().push(request.clone());
                self.entered.add_permits(1);
                assert!(!self.panic.load(Ordering::Acquire), "injected host exit");
                if self.hold.load(Ordering::Acquire) {
                    self.release.acquire().await.unwrap().forget();
                }
                let failure = || RemoteError {
                    source: None,
                    kind: RemoteFailureKind::Unauthorized,
                    message: "injected review submission failure".into(),
                };
                if self.reject.load(Ordering::Acquire) {
                    return ReviewMutationOutcome::Rejected(failure());
                }
                if self.uncertain.load(Ordering::Acquire) {
                    return ReviewMutationOutcome::OutcomeUnknown(failure());
                }
                return ReviewMutationOutcome::Confirmed(ReviewReceipt::review(
                    901,
                    Some("COMMENTED".into()),
                    Some("summary".into()),
                ));
            }
            match request.mutation {
                ReviewMutation::ConversationEdit { body, .. } => {
                    self.write_comment(Some(body)).await
                }
                ReviewMutation::ConversationDelete { .. } => self.write_comment(None).await,
                _ => panic!("unexpected durable review mutation"),
            }
        })
    }
}

fn remote() -> Arc<TestRemote> {
    Arc::new(TestRemote {
        header: Mutex::new(None),
        header_writes: Mutex::new(Vec::new()),
        section_barrier: Mutex::new(None),
        section_page: Mutex::new(std::collections::VecDeque::new()),
        recovery: tempfile::tempdir().unwrap(),
        comment: Mutex::new(Some(comment_state())),
        comment_writes: AtomicUsize::new(0),
        submission: Mutex::new(Vec::new()),
        reviewer_writes: Mutex::new(Vec::new()),
        refuse_added_reviewer: AtomicBool::new(false),
        state: Mutex::new(PullRequestState {
            node_id: "PR_test".into(),
            number: 7,
            state: PullRequestLifecycle::Open,
            is_draft: false,
            title: Some("Initial title".into()),
            body: Some("Initial body".into()),
        }),
        entered: Semaphore::new(0),
        release: Semaphore::new(0),
        hold: AtomicBool::new(false),
        uncertain: AtomicBool::new(false),
        reject: AtomicBool::new(false),
        panic: AtomicBool::new(false),
    })
}

fn github(remote: &TestRemote) -> GithubService {
    let service = GithubService::default();
    service
        .configure_recovery(remote.recovery.path().join("forge/recovery/github/v1"))
        .unwrap();
    service
}

fn commit_file(root: &std::path::Path, path: &str, contents: &[u8], message: &str) -> String {
    let file = root.join(path);
    std::fs::create_dir_all(file.parent().unwrap()).unwrap();
    std::fs::write(file, contents).unwrap();
    forge_git::test_support::stage_and_commit(root, &[path], message).to_string()
}

async fn open_sections(
    service: &ReviewService,
    remote: &Arc<TestRemote>,
    sections: &[forge_github_view::service::ReviewSectionKind],
) -> DocumentId {
    let document = service
        .open_pr(remote.clone(), target())
        .await
        .unwrap()
        .document;
    for &section in sections {
        service
            .read_section(
                &document,
                remote.recovery.path().to_path_buf(),
                remote.clone(),
                section,
                None,
            )
            .await
            .unwrap();
    }
    document
}

async fn open_files(service: &ReviewService, remote: &Arc<TestRemote>) -> DocumentId {
    use forge_github_view::service::ReviewSectionKind::{Files, Overview};
    open_sections(service, remote, &[Overview, Files]).await
}

async fn review_frame(
    service: &ReviewService,
    document: &DocumentId,
) -> forge_github_view::service::ReviewMaterialization {
    service
        .materialize(document, Default::default())
        .await
        .unwrap()
}

fn analysis_service(remote: &TestRemote) -> ReviewService {
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 2,
            jobs: 2,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    ReviewService::with_engines(github(remote), Arc::default(), diff, syntax)
}

/// Serve a pull request that extracts one function in `source.rs`.
fn extracted_function_remote() -> Arc<TestRemote> {
    use forge_github::review_api::ReviewPage;
    let remote = remote();
    let directory = remote.recovery.path().to_path_buf();
    forge_git::test_support::init_repository(&directory);
    let base = commit_file(
        &directory,
        "source.rs",
        b"fn a() {\n    setup();\n    x1();\n    x2();\n    x3();\n    x4();\n    finish();\n}\n",
        "before extraction",
    );
    let head = commit_file(
        &directory,
        "source.rs",
        b"fn a() {\n    setup();\n    helper();\n    finish();\n}\n\nfn helper() {\n    x1();\n    x2();\n    x3();\n    x4();\n}\n",
        "extract helper",
    );
    let blob = forge_git::test_support::resolve_revision(&directory, "HEAD:source.rs").to_string();
    let patch = "@@ -1,8 +1,12 @@\n fn a() {\n     setup();\n+    helper();\n+    finish();\n+}\n+\n+fn helper() {\n     x1();\n     x2();\n     x3();\n     x4();\n-    finish();\n }";
    remote.section_page.lock().unwrap().extend([
        ReviewPage {
            records: vec![overview(
                "Extract helper",
                &base,
                &head,
                Some("owner/repo"),
                Some("open"),
                None,
            )],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![changed_file("source.rs", &blob, None, Some(patch), None)],
            next_cursor: None,
            complete: true,
        },
    ]);
    remote
}

async fn extracted_function_review() -> (Arc<TestRemote>, ReviewService, DocumentId) {
    let remote = extracted_function_remote();
    let service = analysis_service(&remote);
    let document = open_files(&service, &remote).await;
    let directory = remote.recovery.path().to_path_buf();
    service
        .read_file(&document, directory, "source.rs".into())
        .await
        .unwrap();
    (remote, service, document)
}

#[tokio::test]
async fn extracted_function_preserves_pull_request_inline_comment_sides() {
    use forge_github_view::comments::CommentSide;
    let (_remote, service, document) = extracted_function_review().await;
    let frame = review_frame(&service, &document).await;
    let left: Vec<_> = frame
        .inline_anchor
        .values()
        .filter(|anchor| anchor.side == CommentSide::Left)
        .collect();
    assert!(
        left.iter()
            .all(|anchor| !(3..=6).contains(&anchor.first_line)),
        "{left:?}"
    );
    assert!(left.iter().any(|anchor| anchor.first_line == 7), "{left:?}");
    assert!(
        frame
            .inline_anchor
            .values()
            .any(|anchor| { anchor.side == CommentSide::Right && anchor.first_line == 3 })
    );
}

#[tokio::test]
async fn opening_a_file_reports_why_its_code_is_not_highlighted() {
    use forge_buffer::identity::{InputSequence, ViewId};
    let remote = extracted_function_remote();
    let syntax = forge_syntax::syntax::SourceAnalysis::new(Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 2,
            jobs: 2,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    let service =
        ReviewService::with_engines(github(&remote), Arc::default(), diff, syntax.clone());
    let document = open_files(&service, &remote).await;
    let frame = review_frame(&service, &document).await;
    let view = ViewId("review".into());
    service
        .view(&document, view.clone(), Default::default())
        .await
        .unwrap();
    let (heading, target) = frame
        .snapshot
        .block
        .iter()
        .find_map(|block| {
            let mut targets = block.metadata.target.iter();
            let target = targets.find(|target| target.id.0.ends_with(":open-diff"))?;
            Some((block, target))
        })
        .unwrap();
    syntax.close();
    let reply = service
        .act(
            forge_buffer::input::DocumentInput {
                document: document.clone(),
                revision: frame.snapshot.revision,
                view,
                sequence: InputSequence(1),
                action: "expand".into(),
                block: heading.id.clone(),
                position: target.range.start,
                target: Some(target.id.clone()),
            },
            remote.recovery.path().to_path_buf(),
        )
        .await
        .unwrap();
    assert!(!reply.patch.is_empty());
    assert_eq!(
        reply.syntax_diagnostic.as_deref(),
        Some("Syntax highlighting unavailable: Closed")
    );
}

async fn changed_lines(
    service: &ReviewService,
    document: &DocumentId,
) -> (
    forge_github_view::service::ReviewMaterialization,
    Vec<forge_buffer::identity::BlockId>,
) {
    service.begin_batched(document).await.unwrap();
    let frame = review_frame(service, document).await;
    let changed: Vec<_> = frame
        .snapshot
        .block
        .iter()
        .filter(|b| {
            matches!(
                b.metadata.change_scope.as_ref().map(|s| &s.target),
                Some(forge_buffer::change::ChangeTarget::Line { .. })
            )
        })
        .map(|b| b.id.clone())
        .collect();
    (frame, changed)
}

#[tokio::test]
async fn viewing_one_line_preserves_siblings_and_anchors_across_review_modes() {
    let (_remote, service, document) = extracted_function_review().await;
    let (frame, changed) = changed_lines(&service, &document).await;
    let select = |revision, block, visual| forge_github_view::service::ReviewSelection::Blocks {
        revision,
        selected_blocks: vec![block],
        visual,
    };
    service
        .set_viewed(
            &document,
            select(frame.snapshot.revision, changed[0].clone(), true),
            true,
        )
        .await
        .unwrap();
    let moved = review_frame(&service, &document).await;
    let position = |id: &str| {
        moved
            .snapshot
            .block
            .iter()
            .position(|b| b.id.0 == id)
            .unwrap()
    };
    let boundary = position("section:Files:Viewed:heading");
    assert!(position(&changed[0].0) > boundary && position(&changed[1].0) < boundary);
    assert_eq!(moved.inline_anchor, frame.inline_anchor);
    service.show_overview(&document).await.unwrap();
    let overview = review_frame(&service, &document).await;
    assert_eq!(overview.inline_anchor, frame.inline_anchor);
    assert!(
        changed
            .iter()
            .all(|id| overview.snapshot.block.iter().any(|row| &row.id == id))
    );
    service.begin_batched(&document).await.unwrap();
    let resumed = review_frame(&service, &document).await;
    assert_eq!(resumed.snapshot.block, moved.snapshot.block);
    service
        .set_viewed(
            &document,
            select(resumed.snapshot.revision, changed[0].clone(), true),
            false,
        )
        .await
        .unwrap();
    let restored = review_frame(&service, &document).await;
    assert_eq!(restored.snapshot.block, frame.snapshot.block);
}

#[tokio::test]
async fn normal_viewed_command_moves_only_the_selected_raw_hunk() {
    let (_remote, service, document) = extracted_function_review().await;
    let (frame, changed) = changed_lines(&service, &document).await;
    service
        .set_viewed(
            &document,
            forge_github_view::service::ReviewSelection::Blocks {
                revision: frame.snapshot.revision,
                selected_blocks: vec![changed[0].clone()],
                visual: false,
            },
            true,
        )
        .await
        .unwrap();
    let hunk = review_frame(&service, &document).await;
    let boundary = hunk
        .snapshot
        .block
        .iter()
        .position(|b| b.id.0 == "section:Files:Viewed:heading")
        .unwrap();
    let moved = &hunk.snapshot.block[boundary + 1..];
    assert!(
        moved.iter().any(|b| b.id == changed[1]),
        "normal S did not move the rest of the raw hunk"
    );
    assert!(
        hunk.snapshot.block[..boundary]
            .iter()
            .any(|b| b.id == *changed.last().unwrap()),
        "normal S also moved a different raw hunk"
    );
}

/// A PR description with a heading, a bullet, and emphasis keeps its
/// tree-sitter syntax highlights but carries no `conceal`, `source_overlay`, or
/// `source_highlight` marks, because the editor draws rendered Markdown itself.
#[tokio::test]
async fn pr_description_keeps_syntax_highlights_without_rendered_mode_marks() {
    let remote = remote();
    remote.state.lock().unwrap().body = Some("## Heading\n- item with **bold** text".into());
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 2,
            jobs: 2,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    let service = ReviewService::with_engines(github(&remote), Arc::default(), diff, syntax);
    let opened = service.open_pr(remote.clone(), target()).await.unwrap();
    let frame = service
        .materialize(&opened.document, Default::default())
        .await
        .unwrap();
    let body = frame
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "region:body")
        .expect("description block");
    assert_eq!(body.text.row(0), Some("## Heading"));
    assert!(
        !body.metadata.visible_decoration.is_empty(),
        "description lost its syntax highlights"
    );
    assert!(
        body.metadata.conceal.is_empty(),
        "{:?}",
        body.metadata.conceal
    );
    assert!(
        body.metadata.source_overlay.is_empty(),
        "{:?}",
        body.metadata.source_overlay
    );
    assert!(
        body.metadata.source_highlight.is_empty(),
        "{:?}",
        body.metadata.source_highlight
    );
}

async fn diff_transitions(
    service: &ReviewService,
    document: &DocumentId,
    directory: &std::path::Path,
    view: &forge_buffer::identity::ViewId,
    initial: &forge_github_view::service::ReviewMaterialization,
    first_commit: Option<&str>,
    mut check: impl FnMut(usize, &forge_github_view::service::ReviewMaterialization),
) -> Vec<ReviewTransition> {
    use forge_buffer::{block::TextPosition, identity::InputSequence, input::DocumentInput};

    let first_sequence = if first_commit.is_some() { 3 } else { 2 };
    let mut transitions: Vec<ReviewTransition> = Vec::new();
    for (sequence, action) in [
        "toggle_presentation",
        "source_expand",
        "toggle_visibility",
        "toggle_presentation",
        "toggle_visibility",
    ]
    .into_iter()
    .enumerate()
    {
        let frame = transitions
            .last()
            .map_or(initial, |transition| &transition.expected);
        let selected = if action == "source_expand" {
            frame
                .snapshot
                .block
                .iter()
                .find(|block| {
                    block.text.row(0) == Some("pub fn visible()")
                        && first_commit.is_none_or(|commit| {
                            block.id.0.starts_with(&format!("commit:{commit}:"))
                        })
                })
                .unwrap()
        } else {
            &frame.snapshot.block[0]
        };
        let reply = service
            .act(
                DocumentInput {
                    document: document.clone(),
                    revision: frame.snapshot.revision,
                    view: view.clone(),
                    sequence: InputSequence(sequence as u64 + first_sequence),
                    action: action.into(),
                    block: selected.id.clone(),
                    position: TextPosition { row: 0, column: 0 },
                    target: None,
                },
                directory.to_path_buf(),
            )
            .await
            .unwrap();
        for patch in &reply.patch {
            patch.validate().unwrap();
        }
        let expected = review_frame(service, document).await;
        check(sequence, &expected);
        transitions.push(ReviewTransition {
            action,
            reply,
            expected,
        });
    }
    transitions
}

#[tokio::test]
async fn expanding_review_context_keeps_comment_addresses_and_does_not_write() {
    use forge_buffer::{
        block::TextPosition,
        identity::{InputSequence, ViewId},
        input::DocumentInput,
    };
    use forge_github::review_api::ReviewPage;
    let remote = remote();
    let directory = remote.recovery.path().to_path_buf();
    forge_git::test_support::init_repository(&directory);
    let middle = (0..42)
        .map(|line| format!("line {line}\n"))
        .collect::<String>();
    let base = commit_file(
        &directory,
        "source.rs",
        format!("old\n{middle}end\n").as_bytes(),
        "before",
    );
    let head = commit_file(
        &directory,
        "source.rs",
        format!("new\n{middle}last\n").as_bytes(),
        "after",
    );
    let blob = forge_git::test_support::resolve_revision(&directory, "HEAD:source.rs").to_string();
    remote.section_page.lock().unwrap().extend([
        ReviewPage {
            records: vec![overview(
                "Review",
                &base,
                &head,
                Some("owner/repo"),
                Some("open"),
                None,
            )],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![changed_file("source.rs", &blob, None, None, Some(2))],
            next_cursor: None,
            complete: true,
        },
    ]);
    let service = analysis_service(&remote);
    let document = open_files(&service, &remote).await;
    let view = ViewId("review-gap".into());
    service
        .view(&document, view.clone(), Default::default())
        .await
        .unwrap();
    service
        .read_file(&document, directory.clone(), "source.rs".into())
        .await
        .unwrap();
    let before = review_frame(&service, &document).await;
    let bar = before
        .snapshot
        .block
        .iter()
        .find(|block| !block.metadata.gaps.is_empty())
        .expect("shared context");
    assert!(bar.metadata.target.is_empty() && bar.metadata.change_scope.is_none());
    let gap = &bar.metadata.gaps[0];
    let request = DocumentInput {
        document: document.clone(),
        view,
        revision: before.snapshot.revision,
        sequence: InputSequence(1),
        action: format!("source_gap:up:{}:{}", gap.remaining, gap.id),
        block: bar.id.clone(),
        position: TextPosition { row: 0, column: 0 },
        target: None,
    };
    let result = service
        .act(request.clone(), directory.clone())
        .await
        .unwrap();
    assert!(result.command.is_none());
    assert_eq!(result.patch.len(), 1);
    let after = review_frame(&service, &document).await;
    let retained = after
        .snapshot
        .block
        .iter()
        .find(|block| block.id == bar.id)
        .unwrap();
    assert_eq!(retained.metadata.gaps[0].remaining + 10, gap.remaining);
    for (id, anchor) in before.inline_anchor {
        assert_eq!(after.inline_anchor.get(&id), Some(&anchor));
    }
    assert!(service.act(request, directory).await.is_err());
    let (combined, changes) = changed_lines(&service, &document).await;
    assert!(
        combined
            .snapshot
            .block
            .iter()
            .any(|block| block.id == bar.id)
    );
    service
        .set_viewed(
            &document,
            forge_github_view::service::ReviewSelection::Blocks {
                revision: combined.snapshot.revision,
                selected_blocks: vec![changes[0].clone()],
                visual: false,
            },
            true,
        )
        .await
        .unwrap();
    let split = review_frame(&service, &document).await;
    assert!(
        split
            .snapshot
            .block
            .iter()
            .all(|block| block.metadata.gaps.is_empty())
    );
}

#[tokio::test]
async fn file_diff_controls_share_visibility_and_preserve_lazy_source_actions() {
    use forge_buffer::{
        identity::{InputSequence, ViewId},
        input::DocumentInput,
    };
    use forge_diff::DiffVisibility;
    use forge_diff_view::view::DiffPresentation;
    use forge_github::review_api::ReviewPage;
    let remote = remote_with_header();
    let directory = remote.recovery.path().to_path_buf();
    forge_git::test_support::init_repository(&directory);
    let base = commit_file(
        &directory,
        "source.rs",
        b"pub fn visible() {\n    previous();\n}\nfn hidden() {\n    old_private();\n}\n",
        "base",
    );
    let head = commit_file(
        &directory,
        "source.rs",
        b"pub fn visible() {\n    updated();\n}\nfn hidden() {\n    new_private();\n}\n",
        "head",
    );
    let blob = forge_git::test_support::resolve_revision(&directory, "HEAD:source.rs").to_string();
    remote.section_page.lock().unwrap().extend([
        ReviewPage {
            records: vec![overview(
                "Initial title",
                &base,
                &head,
                Some("fork/project"),
                Some("open"),
                Some("https://example.invalid/owner/repo/pull/7"),
            )],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![changed_file("source.rs", &blob, None, None, Some(2))],
            next_cursor: None,
            complete: true,
        },
    ]);
    let service = analysis_service(&remote);
    let document = open_files(&service, &remote).await;
    let view = ViewId("semantic-file-controls".into());
    service
        .view(&document, view.clone(), Default::default())
        .await
        .unwrap();
    let frame = review_frame(&service, &document).await;
    let header = frame
        .snapshot
        .block
        .iter()
        .find(|block| {
            block
                .text
                .row(0)
                .is_some_and(|row| row.contains("source.rs"))
        })
        .unwrap();
    let target = header.metadata.target.first().unwrap();
    let reply = service
        .act(
            DocumentInput {
                document: document.clone(),
                revision: frame.snapshot.revision,
                view: view.clone(),
                sequence: InputSequence(1),
                action: "expand".into(),
                block: header.id.clone(),
                position: target.range.start,
                target: Some(target.id.clone()),
            },
            directory.clone(),
        )
        .await
        .unwrap();
    assert_eq!(reply.patch.len(), 1);
    assert_eq!(reply.timing.unwrap().path.as_deref(), Some("source.rs"));
    let frame = review_frame(&service, &document).await;
    assert_eq!(frame.diff_view.visibility, DiffVisibility::All);
    assert_eq!(frame.diff_view.presentation, DiffPresentation::Full);
    assert!(
        frame
            .snapshot
            .block
            .iter()
            .any(|block| block.text.row(0) == Some("    new_private();"))
    );
    let initial = frame;
    let transition = diff_transitions(
        &service,
        &document,
        &directory,
        &view,
        &initial,
        None,
        |sequence, frame| {
            let contains = |text: &str| {
                frame
                    .snapshot
                    .block
                    .iter()
                    .any(|block| block.text.wire_rows().iter().any(|row| row.contains(text)))
            };
            match sequence {
                0 => {
                    assert_eq!(frame.diff_view.presentation, DiffPresentation::Semantic);
                    assert!(!contains("updated()") && !contains("new_private()"));
                    let heading = frame
                        .snapshot
                        .block
                        .iter()
                        .find(|block| block.text.row(0) == Some("pub fn visible()"))
                        .unwrap();
                    assert!(heading.metadata.fold[0].closed);
                    assert_eq!(heading.metadata.fold[0].collapsed_suffix, None);
                    assert!(heading.metadata.gutter.iter().any(|gutter| {
                        gutter.chunk.iter().any(|chunk| chunk.text.contains('~'))
                    }));
                }
                1 => {
                    assert!(contains("updated()") && !contains("new_private()"));
                    let added = frame
                        .snapshot
                        .block
                        .iter()
                        .find(|block| block.text.row(0) == Some("    updated();"))
                        .unwrap();
                    assert!(!added.metadata.target.is_empty());
                }
                2 => {
                    assert_eq!(frame.diff_view.visibility, DiffVisibility::Public);
                    assert!(contains("updated()") && !contains("hidden"));
                }
                3 => {
                    assert_eq!(frame.diff_view.presentation, DiffPresentation::Full);
                    assert_eq!(frame.diff_view.visibility, DiffVisibility::Public);
                    assert!(contains("updated()") && !contains("new_private()"));
                }
                4 => assert!(contains("updated()") && contains("new_private()")),
                _ => unreachable!(),
            }
        },
    )
    .await;
    forge_test_support::protocol::assert_matches_recording_with_commits(
        "review-semantic.json",
        &Recording {
            initial,
            transition,
        },
        &[(&base, 'a'), (&head, 'b')],
    );
}

async fn notes_review() -> (
    Arc<TestRemote>,
    ReviewService,
    DocumentId,
    Arc<forge_diff::engine::DiffEngine>,
) {
    use forge_github::review_api::ReviewPage;
    use forge_github_view::service::ReviewSectionKind;
    let remote = remote();
    let directory = remote.recovery.path().to_path_buf();
    forge_git::test_support::init_repository(&directory);
    let notes = |prefix| {
        (0..180)
            .map(|row| format!("{prefix} {row}\n"))
            .collect::<String>()
    };
    let base = commit_file(&directory, "notes.txt", notes("old").as_bytes(), "base");
    let head = commit_file(&directory, "notes.txt", notes("new").as_bytes(), "head");
    let blob = forge_git::test_support::resolve_revision(&directory, "HEAD:notes.txt").to_string();
    remote.section_page.lock().unwrap().extend([
        ReviewPage {
            records: vec![overview(
                "Initial title",
                &base,
                &head,
                Some("fork/project"),
                Some("open"),
                Some("https://example.invalid/owner/repo/pull/7"),
            )],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![changed_file("notes.txt", &blob, None, None, Some(180))],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![],
            next_cursor: None,
            complete: true,
        },
    ]);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 2,
            jobs: 2,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    let service =
        ReviewService::with_engines(github(&remote), Arc::default(), diff.clone(), syntax);
    let document = open_sections(
        &service,
        &remote,
        &[
            ReviewSectionKind::Overview,
            ReviewSectionKind::Files,
            ReviewSectionKind::Checks,
        ],
    )
    .await;
    (remote, service, document, diff)
}

#[tokio::test]
async fn collapsed_review_header_owns_the_deferred_file_body() {
    let (_remote, service, document, _diff) = notes_review().await;
    let initial = review_frame(&service, &document).await;
    let file_header = initial
        .snapshot
        .block
        .iter()
        .find(|block| {
            block
                .text
                .wire_rows()
                .iter()
                .any(|row| row.contains("notes.txt"))
        })
        .expect("materialized review should contain the file header");
    let file_body_fold = file_header
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id.0.starts_with("review:item:section:Files"))
        .expect("file header should own its diff body fold");
    assert!(file_body_fold.closed, "file entries should start collapsed");
    assert_eq!(
        file_header.text.wire_rows(),
        ["Modified notes.txt +180 -180"]
    );
    let deferred = initial
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0.ends_with(":deferred"))
        .expect("deferred diff body");
    assert_eq!(file_body_fold.end.block, deferred.id);
    assert_eq!(file_body_fold.end.position.row, deferred.text.row_count());
    assert!(
        !initial
            .snapshot
            .block
            .iter()
            .any(|block| block.text.wire_rows() == ["Open working file"])
    );
}

#[tokio::test]
async fn status_without_loaded_metadata_has_no_action() {
    let (_remote, service, document, _diff) = notes_review().await;
    let initial = review_frame(&service, &document).await;
    let status = initial
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "overview:Status")
        .unwrap();
    assert!(status.metadata.target.is_empty());
}

#[tokio::test]
async fn immutable_file_continuation_publishes_only_new_rows_after_an_edit() {
    let (remote, service, document, diff) = notes_review().await;
    let directory = remote.recovery.path().to_path_buf();
    review_frame(&service, &document).await;
    let view = forge_buffer::identity::ViewId("review-visual-fixture".into());
    service
        .view(&document, view.clone(), Default::default())
        .await
        .unwrap();
    let first = service
        .read_file(&document, directory.clone(), "notes.txt".into())
        .await
        .unwrap();
    assert!(first.file.more);
    let edit = |region: &str, sequence, text: &str| RegionEdit {
        document: document.clone(),
        region: RegionId(region.into()),
        base: forge_buffer::identity::RegionRevision(0),
        sequence: EditSequence(sequence),
        text: text.into(),
    };
    let before = review_frame(&service, &document).await.snapshot.revision;
    service
        .save_capture(
            &document,
            vec![
                edit("title", 1, "Newer local title"),
                edit("body", 2, "Newer local body\nAdditional body row"),
            ],
            None,
        )
        .await
        .unwrap();
    // The next frame publishes the accepted header text without replacing file rows.
    let patch = review_frame(&service, &document).await.patch.unwrap();
    assert_eq!(patch.base, before);
    assert!(patch.block_edit.is_empty());
    assert!(patch.metadata_edit.iter().all(|edit| matches!(
        edit.block.0.as_str(),
        "region:title" | "label:body" | "region:body"
    )));
    let mut revision = patch.next;
    for sequence in 1..=2 {
        let frame = review_frame(&service, &document).await;
        assert!(frame.patch.is_none());
        let selected = frame
            .snapshot
            .block
            .iter()
            .find(|block| block.id.0.ends_with(":more"))
            .unwrap();
        let delivered = service
            .act(
                forge_buffer::input::DocumentInput {
                    document: document.clone(),
                    revision: frame.snapshot.revision,
                    view: view.clone(),
                    sequence: forge_buffer::identity::InputSequence(sequence),
                    action: "activate".into(),
                    block: selected.id.clone(),
                    position: forge_buffer::block::TextPosition { row: 0, column: 0 },
                    target: Some(selected.metadata.target[0].id.clone()),
                },
                directory.clone(),
            )
            .await
            .unwrap();
        assert_eq!(delivered.patch.len(), 1);
        let patch = &delivered.patch[0];
        assert_eq!(patch.base, revision);
        revision = patch.next;
        patch.validate().unwrap();
        assert!(!delivered.inline_anchor.is_empty());
        let frame = review_frame(&service, &document).await;
        for (identity, anchor) in &delivered.inline_anchor {
            assert_eq!(frame.inline_anchor.get(identity), Some(anchor));
            assert_eq!(anchor.path, "notes.txt");
        }
    }
    let materialized = review_frame(&service, &document).await;
    assert!(
        !materialized
            .snapshot
            .block
            .iter()
            .any(|block| block.id.0.ends_with(":more"))
    );
    assert!(materialized.patch.is_none());
    let rows = materialized
        .snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    assert_eq!(
        rows.iter().filter(|row| row.starts_with("old ")).count(),
        180
    );
    assert_eq!(
        rows.iter().filter(|row| row.starts_with("new ")).count(),
        180
    );
    assert!(rows.contains(&"Title:       Newer local title"));
    assert!(rows.contains(&"Additional body row"));
    assert_eq!(diff.usage().pool.admitted_jobs, 0);
}

#[tokio::test]
async fn materialized_analysis_rejects_text_changed_while_queued() {
    use forge_buffer::width::WidthProfile;
    use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkBudget, WorkPriority};
    let remote = remote();
    let pool = Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    }));
    let service = ReviewService::with_analysis(github(&remote), pool.clone());
    let opened = service.open_pr(remote.clone(), target()).await.unwrap();
    let (release, held) = std::sync::mpsc::channel();
    let blocker = pool
        .reserve(WorkPriority::Foreground, WorkBudget::new(None))
        .unwrap();
    blocker.submit(move |_| {
        held.recv().unwrap();
    });
    let rendering = {
        let service = service.clone();
        let document = opened.document.clone();
        tokio::spawn(async move {
            service
                .materialize(&document, WidthProfile::default())
                .await
        })
    };
    async {
        while pool.usage().admitted_jobs != 2 {
            tokio::task::yield_now().await;
        }
    }
    .await;
    let newer = field_capture(&service, &opened.document, "body", "newer queued text");
    service
        .save_capture(&opened.document, vec![newer], None)
        .await
        .unwrap();
    release.send(()).unwrap();
    assert!(
        rendering
            .await
            .unwrap()
            .unwrap_err()
            .to_string()
            .contains("superseded")
    );
    let current = service
        .materialize(&opened.document, WidthProfile::default())
        .await
        .unwrap();
    let body = current
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "region:body")
        .unwrap();
    assert_eq!(body.text.wire_rows(), vec!["newer queued text"]);
    service.close_document(&opened.document).unwrap();
}

fn target() -> PullRequestTarget {
    PullRequestTarget {
        repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        number: 7,
        node_id: "PR_test".into(),
    }
}

#[tokio::test]
async fn rejected_local_text_survives_document_and_service_replacement() {
    let remote = remote();
    let first = ReviewService::new(github(&remote));
    let original = first.open_pr(remote.clone(), target()).await.unwrap();
    let edit = |region: &str, sequence, text: &str| RegionEdit {
        document: original.document.clone(),
        region: RegionId(region.into()),
        base: forge_buffer::identity::RegionRevision(0),
        sequence: EditSequence(sequence),
        text: text.into(),
    };
    remote.reject.store(true, Ordering::Release);
    let rejected = first
        .save_capture(
            &original.document,
            vec![
                edit("body", 100, "unsent\r\nbody\n"),
                edit("title", 200, "Initial title"),
            ],
            None,
        )
        .await
        .unwrap();
    assert_eq!(
        rejected.remote.unwrap().outcome,
        forge_github::pull_request::PullRequestOutcome::Rejected
    );
    remote.reject.store(false, Ordering::Release);
    first.close_document(&original.document).unwrap();
    assert_eq!(
        first.shutdown(Duration::from_secs(1)).await.unfinished_jobs,
        0
    );
    let replacement = ReviewService::new(github(&remote));
    remote.state.lock().unwrap().title = Some("Fresh remote title".into());
    remote.state.lock().unwrap().body = Some("External body".into());
    let reopened = replacement.open_pr(remote.clone(), target()).await.unwrap();
    let body = reopened
        .field
        .iter()
        .find(|field| field.region.0 == "body")
        .unwrap();
    assert_eq!(body.text, "unsent\r\nbody\n");
    assert_eq!(body.baseline, "Initial body");
    assert_eq!(body.sequence, EditSequence(100));
    let title = reopened
        .field
        .iter()
        .find(|field| field.region.0 == "title")
        .unwrap();
    assert_eq!(
        (title.text.as_str(), title.sequence),
        ("Fresh remote title", EditSequence(200))
    );
    assert!(body.dirty);
    assert!(
        replacement
            .save_capture(&reopened.document, vec![], None)
            .await
            .is_err(),
        "reopened remote conflict was overwritten"
    );
    assert_eq!(remote.header_writes.lock().unwrap().len(), 1);
}

#[tokio::test]
async fn uncertain_pr_capture_survives_restart_and_settles_without_reposting() {
    let remote = remote_with_header();
    let first = ReviewService::new(github(&remote));
    let opened = first.open_pr(remote.clone(), target()).await.unwrap();
    let captured = field_capture(&first, &opened.document, "body", "captured body");
    remote.uncertain.store(true, Ordering::Release);
    let _ = first
        .save_capture(
            &opened.document,
            vec![RegionEdit {
                sequence: EditSequence(100),
                ..captured
            }],
            None,
        )
        .await;
    let snapshot = first.snapshot(&opened.document).unwrap();
    assert!(snapshot.uncertain);
    let newer = field_capture(&first, &opened.document, "body", "newer body");
    first
        .comment(
            &opened.document,
            vec![RegionEdit {
                sequence: EditSequence(200),
                ..newer
            }],
            load_comment(),
        )
        .await
        .unwrap();
    first.close_document(&opened.document).unwrap();
    let replacement = ReviewService::new(github(&remote));
    let reopened = replacement.open_pr(remote.clone(), target()).await.unwrap();
    assert!(reopened.uncertain);
    let body = reopened
        .field
        .iter()
        .find(|field| field.region.0 == "body")
        .unwrap();
    assert_eq!(body.sequence, EditSequence(200));
    assert!(
        replacement
            .save_capture(&reopened.document, vec![], None)
            .await
            .is_err()
    );
    let settled = replacement.reconcile(&reopened.document).await.unwrap();
    assert!(!settled.uncertain);
    let body = settled
        .field
        .iter()
        .find(|field| field.region.0 == "body")
        .unwrap();
    assert_eq!(
        (body.text.as_str(), body.baseline.as_str()),
        ("newer body", "captured body")
    );
    assert!(body.dirty);
    assert_eq!(body.sequence, EditSequence(200));
    replacement.close_document(&reopened.document).unwrap();
    let third = ReviewService::new(github(&remote));
    let reopened = third.open_pr(remote.clone(), target()).await.unwrap();
    assert!(!reopened.uncertain);
    assert_eq!(
        reopened
            .field
            .iter()
            .find(|field| field.region.0 == "body")
            .unwrap()
            .sequence,
        EditSequence(200)
    );
    assert_eq!(remote.header_writes.lock().unwrap().len(), 1);
}

fn field_capture(
    service: &ReviewService,
    document: &DocumentId,
    region: &str,
    text: &str,
) -> RegionEdit {
    let snapshot = service.snapshot(document).unwrap();
    let field = snapshot
        .field
        .iter()
        .find(|field| field.region.0 == region)
        .unwrap();
    RegionEdit {
        document: document.clone(),
        region: RegionId(region.into()),
        base: field.revision,
        sequence: EditSequence(field.sequence.0 + 1),
        text: text.into(),
    }
}

/// Hold unsent text in a document by capturing it with a command that only reads the remote.
async fn change(service: &ReviewService, document: &DocumentId, region: &str, text: &str) {
    let edit = field_capture(service, document, region, text);
    service
        .comment(document, vec![edit], load_comment())
        .await
        .unwrap();
}

async fn entered(remote: &TestRemote) {
    remote.entered.acquire().await.unwrap().forget();
}

#[tokio::test]
async fn held_save_rejects_concurrent_edits_and_batches_dirty_fields() {
    let remote = remote();
    let service = ReviewService::new(github(&remote));
    let initial = service.open_pr(remote.clone(), target()).await.unwrap();
    assert!(
        service
            .save_capture(&initial.document, vec![], None)
            .await
            .unwrap()
            .remote
            .is_none()
    );
    let title = field_capture(&service, &initial.document, "title", "Submitted title");
    let body = field_capture(&service, &initial.document, "body", "Î»\n  body\n");
    remote.hold.store(true, Ordering::Release);
    let owner = service.clone();
    let document = initial.document.clone();
    let saving =
        tokio::spawn(async move { owner.save_capture(&document, vec![title, body], None).await });
    entered(&remote).await;
    assert!(
        service
            .save_capture(&initial.document, vec![], None)
            .await
            .is_err()
    );
    let before = service.snapshot(&initial.document).unwrap();
    let body = before
        .field
        .iter()
        .find(|field| field.region.0 == "body")
        .unwrap();
    let rejected = RegionEdit {
        document: initial.document.clone(),
        region: body.region.clone(),
        base: body.revision,
        sequence: EditSequence(body.sequence.0 + 1),
        text: "rejected concurrent capture".into(),
    };
    assert!(
        service
            .save_capture(&initial.document, vec![rejected], None)
            .await
            .is_err()
    );
    let rejected_comment = RegionEdit {
        document: initial.document.clone(),
        region: body.region.clone(),
        base: body.revision,
        sequence: EditSequence(body.sequence.0 + 1),
        text: "rejected comment capture".into(),
    };
    assert!(
        service
            .comment(&initial.document, vec![rejected_comment], load_comment())
            .await
            .is_err()
    );
    assert!(
        service
            .submit_batched(
                &initial.document,
                forge_github_view::review::ReviewDraftRevision(String::new()),
                "rejected submission summary".into(),
                forge_github_view::review::ReviewVerdict::Comment,
            )
            .await
            .is_err()
    );
    assert_eq!(service.snapshot(&initial.document).unwrap(), before);
    remote.release.add_permits(1);
    let result = saving.await.unwrap().unwrap();
    assert!(result.snapshot.field.iter().all(|field| !field.dirty));
    assert_eq!(result.snapshot.field[1].baseline, "Î»\n  body\n");
    let submitted = result.snapshot.field[1].baseline.clone();
    assert_eq!(remote.header_writes.lock().unwrap().len(), 1);
    remote.hold.store(false, Ordering::Release);
    let newer = field_capture(&service, &initial.document, "body", "newer native text");
    let result = service
        .save_capture(&initial.document, vec![newer], None)
        .await
        .unwrap();
    assert!(result.snapshot.field.iter().all(|field| !field.dirty));
    let mut expected = HeaderEdit::pull_request("PR_test");
    expected
        .set("body", &submitted, "newer native text")
        .unwrap();
    assert_eq!(remote.header_writes.lock().unwrap()[1], expected);
}

fn comment_state() -> CommentState {
    CommentState {
        id: "COMMENT_test".into(),
        database_id: 123,
        body: "comment old".into(),
        url: "https://github.com/owner/repo/pull/7#issuecomment-123".into(),
        viewer_did_author: true,
    }
}

impl TestRemote {
    /// Replace the fixture comment body, or delete the comment when the body is absent.
    async fn write_comment(&self, body: Option<String>) -> ReviewMutationOutcome {
        self.comment_writes.fetch_add(1, Ordering::AcqRel);
        self.entered.add_permits(1);
        if self.hold.load(Ordering::Acquire) {
            self.release.acquire().await.unwrap().forget();
        }
        assert!(
            !self.panic.load(Ordering::Acquire),
            "injected comment panic"
        );
        let failure = || RemoteError {
            source: None,
            kind: RemoteFailureKind::Unauthorized,
            message: "injected comment failure".into(),
        };
        if self.reject.load(Ordering::Acquire) {
            return ReviewMutationOutcome::Rejected(failure());
        }
        let mut state = self.comment.lock().unwrap();
        match body {
            Some(body) => state.as_mut().unwrap().body = body,
            None => *state = None,
        }
        if self.uncertain.load(Ordering::Acquire) {
            return ReviewMutationOutcome::OutcomeUnknown(failure());
        }
        ReviewMutationOutcome::Confirmed(
            state.as_ref().map_or(ReviewReceipt::Empty, comment_receipt),
        )
    }

    /// Apply the title and body of one header write to the fixture pull request.
    async fn write_header(&self, edit: &HeaderEdit) -> ReviewMutationOutcome {
        self.header_writes.lock().unwrap().push(edit.clone());
        if let Some(refusal) = self.dispatch().await {
            return refusal;
        }
        let edit = serde_json::to_value(edit).unwrap();
        for change in edit["changes"].as_array().unwrap() {
            let text = change["text"].as_str().unwrap().to_owned();
            let mut state = self.state.lock().unwrap();
            let mut header = self.header.lock().unwrap();
            match change["field"].as_str().unwrap() {
                "title" => {
                    state.title = Some(text.clone());
                    if let Some(header) = header.as_mut() {
                        header.title = text;
                    }
                }
                "body" => {
                    state.body = Some(text.clone());
                    if let Some(header) = header.as_mut() {
                        header.body = text;
                    }
                }
                _ => {}
            }
        }
        self.reply(ReviewReceipt::Empty)
    }

    /// Announce a pull request write, then wait, panic or refuse as the test requested.
    async fn dispatch(&self) -> Option<ReviewMutationOutcome> {
        self.entered.add_permits(1);
        if self.hold.load(Ordering::Acquire) {
            self.release.acquire().await.unwrap().forget();
        }
        assert!(!self.panic.load(Ordering::Acquire), "injected remote panic");
        self.reject
            .load(Ordering::Acquire)
            .then(|| ReviewMutationOutcome::Rejected(remote_failure()))
    }

    /// Report an applied write, or lose the reply when the test requested it.
    fn reply(&self, receipt: ReviewReceipt) -> ReviewMutationOutcome {
        if self.uncertain.load(Ordering::Acquire) {
            return ReviewMutationOutcome::OutcomeUnknown(remote_failure());
        }
        ReviewMutationOutcome::Confirmed(receipt)
    }
}

fn remote_failure() -> RemoteError {
    RemoteError {
        source: None,
        kind: RemoteFailureKind::Unauthorized,
        message: "injected remote failure".into(),
    }
}

fn load_comment() -> forge_github_view::review::ReviewCommentCommand {
    forge_github_view::review::ReviewCommentCommand::Load {
        target: Box::new(CommentTarget {
            pull_request: target(),
            node_id: "COMMENT_test".into(),
            database_id: 123,
        }),
    }
}

fn comment_capture(
    snapshot: &forge_github_view::review::ReviewCommentSnapshot,
    text: &str,
) -> RegionEdit {
    RegionEdit {
        document: snapshot.document.clone(),
        region: snapshot.region.clone(),
        base: snapshot.revision,
        sequence: EditSequence(snapshot.sequence.0 + 1),
        text: text.into(),
    }
}

/// Build the conversation page for the editable published comment.
fn conversation_page() -> forge_github::review_api::ReviewPage {
    use forge_github::review_api::{ConversationComment, ReviewId, ReviewPage, ReviewUser};
    let comment = comment_state();
    ReviewPage {
        records: vec![ReviewRecord::Comment(ConversationComment {
            id: ReviewId::Number(comment.database_id),
            node_id: Some(comment.id),
            body: Some(comment.body),
            html_url: Some(comment.url),
            user: Some(ReviewUser {
                login: Some("viewer".into()),
                node_id: None,
            }),
            updated_at: None,
            created_at: None,
        })],
        next_cursor: None,
        complete: true,
    }
}

/// Keep the original conversation row when a composer loads its source.
#[tokio::test]
async fn loading_a_conversation_comment_does_not_add_a_second_body() {
    use forge_github_view::service::ReviewSectionKind;
    let remote = remote();
    remote
        .section_page
        .lock()
        .unwrap()
        .push_back(conversation_page());
    let service = analysis_service(&remote);
    let document = open_sections(&service, &remote, &[ReviewSectionKind::Conversation]).await;
    let initial = review_frame(&service, &document).await;
    assert!(
        initial
            .snapshot
            .block
            .iter()
            .any(|block| block.id.0.starts_with("section:Conversation:")
                && block.id.0.ends_with(":body"))
    );
    let loaded = service
        .comment(&document, vec![], load_comment())
        .await
        .unwrap();
    assert!(
        loaded.patch.is_none(),
        "import inserted a duplicate comment"
    );
    let frame = review_frame(&service, &document).await;
    assert!(
        !frame
            .snapshot
            .block
            .iter()
            .any(|block| block.id.0 == format!("region:{}", loaded.snapshot.region.0))
    );
}

/// A confirmed delete leaves no editable change for the next save.
#[tokio::test]
async fn confirmed_comment_deletion_is_clean() {
    use forge_github_view::{comments::CommentSaveAction, review::ReviewCommentCommand};
    let remote = remote();
    let service = ReviewService::new(github(&remote));
    let document = service
        .open_pr(remote.clone(), target())
        .await
        .unwrap()
        .document;
    let loaded = service
        .comment(&document, vec![], load_comment())
        .await
        .unwrap();
    let deleted = service
        .comment(
            &document,
            vec![],
            ReviewCommentCommand::Save {
                comment: loaded.snapshot.comment,
                action: CommentSaveAction::Delete,
            },
        )
        .await
        .unwrap();
    assert!(deleted.snapshot.deleted);
    assert!(!deleted.snapshot.dirty);
}

#[tokio::test]
async fn comment_refresh_conflict_keeps_the_local_edit_and_blocks_its_save() {
    use forge_github_view::{comments::CommentSaveAction, review::ReviewCommentCommand};
    let remote = remote();
    let service = ReviewService::new(github(&remote));
    let document = service
        .open_pr(remote.clone(), target())
        .await
        .unwrap()
        .document;
    let loaded = service
        .comment(&document, vec![], load_comment())
        .await
        .unwrap()
        .snapshot;
    remote.comment.lock().unwrap().as_mut().unwrap().body = "remote edit".into();
    let refreshed = service
        .comment(
            &document,
            vec![comment_capture(&loaded, "local draft")],
            load_comment(),
        )
        .await
        .unwrap()
        .snapshot;
    assert_eq!(refreshed.comment, loaded.comment);
    assert_eq!(refreshed.text, "local draft");
    assert_eq!(refreshed.conflict.as_deref(), Some("remote edit"));
    assert!(
        service
            .comment(
                &document,
                vec![],
                ReviewCommentCommand::Save {
                    comment: loaded.comment,
                    action: CommentSaveAction::Save
                }
            )
            .await
            .is_err()
    );
    assert_eq!(remote.comment_writes.load(Ordering::Acquire), 0);
}

#[tokio::test]
async fn immutable_file_analysis_uses_merge_base_and_fork_head_sources() {
    use forge_github::review_api::ReviewPage;
    use forge_github_view::service::ReviewSectionKind;
    let remote = remote();
    let directory = remote.recovery.path().to_path_buf();
    use forge_git::test_support::{
        create_branch, init_repository, reset_index_to_head, resolve_revision, set_head_branch,
        stage_and_commit,
    };
    init_repository(&directory);
    commit_file(&directory, "src/old.rs", b"fn old() {}\n", "ancestor");
    create_branch(&directory, "topic");
    let base = commit_file(&directory, "base.txt", b"base only\n", "base");
    set_head_branch(&directory, "topic");
    reset_index_to_head(&directory);
    std::fs::remove_file(directory.join("src/old.rs")).unwrap();
    std::fs::write(directory.join("src/new.rs"), b"fn new() {}\n").unwrap();
    let head = stage_and_commit(&directory, &["src/old.rs", "src/new.rs"], "rename").to_string();
    let blob = resolve_revision(&directory, "HEAD:src/new.rs").to_string();
    let ahead = commit_file(
        &directory,
        "src/new.rs",
        b"fn ahead() {}\n",
        "ahead of published head",
    );
    std::fs::write(directory.join("src/new.rs"), b"fn dirty() {}\n").unwrap();
    remote.section_page.lock().unwrap().extend([
        ReviewPage {
            records: vec![overview(
                "Title",
                &base,
                &head,
                Some("fork/project"),
                None,
                None,
            )],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![changed_file(
                "src/new.rs",
                &blob,
                Some("src/old.rs"),
                None,
                None,
            )],
            next_cursor: None,
            complete: true,
        },
    ]);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 2,
            jobs: 2,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    let service = ReviewService::with_engines(
        github(&remote),
        Arc::default(),
        diff.clone(),
        syntax.clone(),
    );
    let document = open_files(&service, &remote).await;
    let frame = review_frame(&service, &document).await;
    for (kind, object) in [("commit", &head), ("blob", &blob)] {
        let path = directory
            .join(".git/objects")
            .join(&object[..2])
            .join(&object[2..]);
        let bytes = std::fs::read(&path).unwrap();
        std::fs::remove_file(&path).unwrap();
        let failure = service
            .read_file(&document, directory.clone(), "src/new.rs".into())
            .await
            .unwrap_err();
        assert!(
            failure
                .to_string()
                .contains(&format!("Fetch {kind} {object}"))
        );
        std::fs::write(path, bytes).unwrap();
    }
    let file = service
        .read_file(&document, directory.clone(), "src/new.rs".into())
        .await
        .unwrap();
    assert_eq!(file.patch.as_ref().unwrap().base, frame.snapshot.revision);
    assert_eq!(file.file.new_blob.as_deref(), Some(blob.as_str()));
    assert!(
        file.file.syntax_diagnostic.is_none(),
        "{:?}",
        file.file.syntax_diagnostic
    );
    assert_eq!(
        file.timing.as_ref().unwrap().path.as_deref(),
        Some("src/new.rs")
    );
    assert_eq!(diff.usage().active_jobs, 0);
    assert_eq!(diff.usage().pool.admitted_jobs, 0);
    assert_eq!(syntax.usage().active_jobs, 0);
    let rendered = review_frame(&service, &document).await;
    assert!(rendered.patch.is_none());
    assert!(
        rendered
            .snapshot
            .block
            .iter()
            .any(|block| block.text.wire_rows() == vec!["fn old() {}"])
    );
    assert!(
        rendered
            .snapshot
            .block
            .iter()
            .any(|block| block.text.wire_rows() == vec!["fn new() {}"])
    );
    assert!(
        rendered
            .inline_anchor
            .values()
            .any(|anchor| anchor.revision == head)
    );
    remote.section_page.lock().unwrap().push_back(ReviewPage {
        records: vec![overview(
            "Title",
            &base,
            &ahead,
            Some("fork/project"),
            None,
            None,
        )],
        next_cursor: None,
        complete: true,
    });
    service
        .read_section(
            &document,
            directory,
            remote,
            ReviewSectionKind::Overview,
            None,
        )
        .await
        .unwrap();
    let refreshed = review_frame(&service, &document).await;
    assert!(refreshed.inline_anchor.is_empty());
    assert!(
        refreshed
            .snapshot
            .block
            .iter()
            .all(|block| block.text.row(0) != Some("fn new() {}"))
    );
}

#[tokio::test]
async fn stored_review_summary_survives_issue_and_field_writes() {
    use forge_buffer::change::{ChangeLine, ChangeRange, ChangeScope, ChangeTarget};
    use forge_buffer::identity::RegionRevision;
    use forge_diff_view::presentation::file_review::ReviewProgress;
    use forge_github::recovery::{RecoveryResource, RecoveryResourceKind};
    use forge_github_view::draft::DraftFields;
    use forge_github_view::review::{
        ReviewField, ReviewFields, SavedReviewProgress, StoredSummary,
    };
    #[derive(Serialize)]
    struct InvalidDraft {
        review_summary: StoredSummary,
        review_progress_v2: InvalidProgress,
    }
    #[derive(Serialize)]
    struct InvalidProgress {
        progress: [(); 0],
    }

    let remote = remote();
    let store = github(&remote);
    let resource = RecoveryResource {
        repository: target().repository,
        kind: RecoveryResourceKind::PullRequest,
        number: target().number,
    };
    let mut draft = DraftFields::new("owner/repo".into(), 7);
    let summary = StoredSummary {
        summary: ReviewField {
            region: RegionId("review_summary".into()),
            revision: RegionRevision(1),
            sequence: EditSequence(1),
            text: "Keep this finding".into(),
            baseline: "Keep this finding".into(),
            dirty: false,
            uncertain: false,
        },
    };
    draft.review.review_summary = Some(Some(summary.clone()));
    store
        .review_draft_write(resource.clone(), draft.clone())
        .await
        .unwrap();
    let service = ReviewService::new(github(&remote));
    let restored = service.open_pr(remote.clone(), target()).await.unwrap();
    let resumed = service.begin_batched(&restored.document).await.unwrap();
    assert_eq!(resumed.draft.summary, "Keep this finding");
    assert_eq!(
        store
            .review_draft::<ReviewFields>(resource.clone())
            .await
            .unwrap(),
        Some(draft.clone())
    );
    // An issue-only update at the same number must leave review-owned fields intact.
    let issue = forge_github::draft::IssueDraft {
        version: 2,
        fresh_required: false,
        node_id: "issue-7".into(),
        operation_id: None,
        field: ["title", "body", "assignees"]
            .into_iter()
            .map(|name| {
                (
                    name.to_owned(),
                    forge_github::draft::IssueDraftField {
                        text: format!("Unsent {name}"),
                        baseline: String::new(),
                        revision: 1,
                        sequence: 1,
                        remote: None,
                        uncertain: false,
                        pending: None,
                    },
                )
            })
            .collect(),
    };
    let issue_patch = DraftFields::for_issue(&resource.repository, resource.number, issue.clone());
    store
        .review_draft_write(resource.clone(), issue_patch)
        .await
        .unwrap();
    service.show_overview(&restored.document).await.unwrap();
    change(&service, &restored.document, "title", "Edited title").await;
    let saved = store
        .review_draft::<ReviewFields>(resource.clone())
        .await
        .unwrap()
        .unwrap();
    // A PR field edit writes only published fields, so the stored review draft is untouched.
    assert_eq!(saved.issue_document, Some(issue));
    assert_eq!(saved.review.review_summary, Some(Some(summary.clone())));
    let resumed = service.begin_batched(&restored.document).await.unwrap();
    assert_eq!(resumed.draft.summary, "Keep this finding");
    assert_eq!(
        store
            .review_draft::<ReviewFields>(resource.clone())
            .await
            .unwrap(),
        Some(saved)
    );
    service.close_document(&restored.document).unwrap();
    let mut progress = ReviewProgress::default();
    progress.apply(
        &ChangeScope {
            file: "src/lib.rs".into(),
            target: ChangeTarget::Line {
                range: ChangeRange {
                    before: 0..0,
                    after: 1..2,
                },
                line: ChangeLine::After(1),
            },
        },
        true,
        true,
    );
    let progress = SavedReviewProgress {
        progress,
        comparison: Some(forge_github_view::service::ReviewComparisonIdentity {
            base_commit: "a".repeat(40),
            head_commit: "b".repeat(40),
        }),
    };
    let mut progress_patch = DraftFields::new("owner/repo".into(), 7);
    progress_patch.review.review_progress_v2 = Some(Some(progress.clone()));
    store
        .review_draft_write(resource.clone(), progress_patch)
        .await
        .unwrap();
    let reopened = service.open_pr(remote.clone(), target()).await.unwrap();
    service.show_overview(&reopened.document).await.unwrap();
    change(&service, &reopened.document, "title", "Second title").await;
    service.close_document(&reopened.document).unwrap();
    let saved = store
        .review_draft::<ReviewFields>(resource.clone())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(saved.review.review_progress_v2, Some(Some(progress)));
    let invalid = InvalidDraft {
        review_summary: summary,
        review_progress_v2: InvalidProgress { progress: [] },
    };
    let path = remote
        .recovery
        .path()
        .join("forge/github/github.com/repos/owner/repo/reviews/7/review.json");
    serde_json::to_writer(std::fs::File::create(path).unwrap(), &invalid).unwrap();
    let error = service.open_pr(remote, target()).await.unwrap_err();
    assert!(
        error
            .to_string()
            .contains("decode saved PR review progress")
    );
}

fn draft_anchor(revision: char, line: u64) -> forge_github_view::comments::CommentAnchor {
    forge_github_view::comments::CommentAnchor {
        revision: revision.to_string().repeat(40),
        path: "src/lib.rs".into(),
        side: forge_github_view::comments::CommentSide::Right,
        first_line: line,
        last_line: line,
    }
}

/// Opens the PR, reads its Overview so the PR head `b…` is retained, and enters Review.
async fn review_at_head(
    remote: &Arc<TestRemote>,
) -> (
    ReviewService,
    DocumentId,
    forge_github_view::review::ReviewDraftState,
) {
    use forge_syntax::workers::{AnalysisPool, PoolLimits};
    let service = ReviewService::with_analysis(
        github(remote),
        Arc::new(AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 8,
        })),
    );
    let document = service
        .open_pr(remote.clone(), target())
        .await
        .unwrap()
        .document;
    read_head(&service, &document, remote).await;
    let draft = service.begin_batched(&document).await.unwrap().draft;
    (service, document, draft)
}

/// Provide a complete metadata response for editor recordings and field edits.
fn remote_with_header() -> Arc<TestRemote> {
    let remote = remote();
    *remote.header.lock().unwrap() = Some(HeaderValues {
        title: "Initial title".into(),
        body: "Initial body".into(),
        status: "Open".into(),
        assignees: "@alice".into(),
        labels: "bug".into(),
        milestone: "v1".into(),
        base: "main".into(),
    });
    remote
}

/// Open an editable PR with complete metadata and a known head commit.
async fn editable_header() -> (Arc<TestRemote>, ReviewService, DocumentId) {
    let remote = remote_with_header();
    let service = analysis_service(&remote);
    let document = service
        .open_pr(remote.clone(), target())
        .await
        .unwrap()
        .document;
    read_head(&service, &document, &remote).await;
    (remote, service, document)
}

#[tokio::test]
async fn pr_metadata_keeps_labels_outside_values_and_protects_batched_review() {
    let (_remote, service, document) = editable_header().await;
    let frame = review_frame(&service, &document).await;
    for (region, label, text) in [
        ("title", "Title:", "Initial title"),
        ("base", "Base:", "main"),
        ("labels", "Labels:", "bug"),
        ("status", "Status:", "Open"),
        ("milestone", "Milestone:", "v1"),
        ("assignees", "Assignees:", "@alice"),
    ] {
        let row = frame
            .snapshot
            .block
            .iter()
            .find(|block| block.id.0 == format!("region:{region}"))
            .unwrap();
        assert_eq!(row.text.wire_rows(), [format!("{label:<13}{text}")]);
        assert_eq!(row.metadata.editable_region[0].id.0, region);
        assert!(row.metadata.gutter.is_empty());
        let range = &row.metadata.editable_region[0].range;
        assert_eq!(range.start.column, 13);
        assert_eq!(range.end.column, 13 + text.len());
        assert_eq!(row.metadata.decoration[0].capture, "ForgeStatusLabel");
        assert_eq!(row.metadata.decoration[0].range.end, range.start);
        assert_eq!(&row.metadata.decoration[1].range, range);
    }

    service.begin_batched(&document).await.unwrap();
    let review = review_frame(&service, &document).await;
    let editable = review
        .snapshot
        .block
        .iter()
        .flat_map(|row| &row.metadata.editable_region)
        .map(|field| field.id.0.as_str())
        .collect::<Vec<_>>();
    assert!(editable.is_empty());
    let rows = &review.snapshot.block;
    assert!(rows[0].text.wire_rows()[0].contains("owner/repo#7 · Initial title"));
    assert!(rows[1].text.wire_rows()[0].contains("main"));
    assert_eq!(rows[2].id.0, "overview:Head");
    assert!(rows[3].text.wire_rows()[0].contains("0 inline comments, no final comment"));
    assert!(
        rows.iter()
            .any(|row| row.text.wire_rows()[0].starts_with("Unviewed Changes"))
    );
    assert!(
        !rows
            .iter()
            .any(|row| row.id.0.starts_with("section:Checks"))
    );
    assert!(service.save_capture(&document, vec![], None).await.is_err());
}

#[tokio::test]
async fn pr_description_displays_logical_lines_without_rewriting_source() {
    let remote = remote();
    let source = "alpha\r\n\r\nbeta\nend\rhere\r\n";
    remote.state.lock().unwrap().body = Some(source.into());
    let service = analysis_service(&remote);
    let opened = service.open_pr(remote.clone(), target()).await.unwrap();
    let frame = review_frame(&service, &opened.document).await;
    let body = frame
        .snapshot
        .block
        .iter()
        .find(|row| row.id.0 == "region:body")
        .unwrap();
    assert_eq!(
        body.text.wire_rows(),
        ["alpha", "", "beta", "end\rhere", ""]
    );
    assert_eq!(
        frame
            .field
            .iter()
            .find(|field| field.region.0 == "body")
            .unwrap()
            .baseline,
        source
    );
}

#[tokio::test]
async fn pr_head_opens_the_full_remote_commit_from_a_short_sha() {
    let (remote, service, document) = editable_header().await;
    let frame = review_frame(&service, &document).await;
    let row = frame
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "overview:Head")
        .unwrap();
    assert_eq!(row.text.wire_rows(), ["bbbbbbb"]);
    let view = forge_buffer::identity::ViewId("head-action".into());
    service
        .view(&document, view.clone(), Default::default())
        .await
        .unwrap();
    let action = service
        .act(
            forge_buffer::input::DocumentInput {
                document,
                view,
                revision: frame.snapshot.revision,
                sequence: forge_buffer::identity::InputSequence(1),
                action: "open".into(),
                block: row.id.clone(),
                position: forge_buffer::block::TextPosition { row: 0, column: 3 },
                target: Some(row.metadata.target[0].id.clone()),
            },
            remote.recovery.path().into(),
        )
        .await
        .unwrap();
    assert!(matches!(
        action.command.unwrap().operation,
        forge_github_view::service::ReviewEditorOperation::OpenCommit { oid, .. }
            if oid == "b".repeat(40)
    ));
}

#[tokio::test]
async fn saving_the_pr_title_guards_its_baseline_and_leaves_other_drafts_alone() {
    let remote = remote();
    let (service, document) = reviewer_document(&remote).await;
    change(&service, &document, "body", "Draft body").await;
    change(&service, &document, "reviewers", "@viewer").await;
    let title = field_capture(&service, &document, "title", "Renamed");
    let saved = service
        .save_capture(&document, vec![title], Some(RegionId("title".into())))
        .await
        .unwrap();
    let mut expected = HeaderEdit::pull_request("PR_test");
    expected.set("title", "Initial title", "Renamed").unwrap();
    assert_eq!(remote.header_writes.lock().unwrap().as_slice(), &[expected]);
    assert!(remote.reviewer_writes.lock().unwrap().is_empty());
    let dirty = saved
        .snapshot
        .field
        .iter()
        .filter(|field| field.dirty)
        .map(|field| field.region.0.as_str())
        .collect::<Vec<_>>();
    assert_eq!(dirty, ["body", "reviewers"]);
}

#[tokio::test]
async fn accepting_reviewers_leaves_the_description_unsent() {
    let remote = remote();
    let (service, document) = reviewer_document(&remote).await;
    change(&service, &document, "body", "Draft body").await;
    let reviewers = field_capture(&service, &document, "reviewers", "@bob @owner/core");
    let saved = service
        .save_capture(
            &document,
            vec![reviewers],
            Some(RegionId("reviewers".into())),
        )
        .await
        .unwrap();
    assert_eq!(remote.reviewer_writes.lock().unwrap().len(), 1);
    assert!(remote.header_writes.lock().unwrap().is_empty());
    assert!(
        saved
            .snapshot
            .field
            .iter()
            .any(|field| field.region.0 == "body" && field.dirty)
    );
}

/// GitHub removed alice before it refused bob, so the reviewers it still has are not known.
#[tokio::test]
async fn a_refused_reviewer_stays_uncertain_after_another_was_removed() {
    let remote = remote();
    let (service, document) = reviewer_document(&remote).await;
    remote.refuse_added_reviewer.store(true, Ordering::Release);
    let reviewers = field_capture(&service, &document, "reviewers", "@bob");
    let saved = service
        .save_capture(
            &document,
            vec![reviewers],
            Some(RegionId("reviewers".into())),
        )
        .await
        .unwrap();
    let field = saved
        .snapshot
        .field
        .iter()
        .find(|field| field.region.0 == "reviewers")
        .unwrap();
    assert!(field.dirty && field.uncertain);
}

#[tokio::test]
async fn scoped_pr_save_rejects_extra_edits_before_accepting_any() {
    let (remote, service, document) = editable_header().await;
    let title = field_capture(&service, &document, "title", "Renamed");
    let body = field_capture(&service, &document, "body", "Unrelated");
    let result = service
        .save_capture(&document, vec![title, body], Some(RegionId("title".into())))
        .await;
    assert!(result.is_err());
    assert!(
        service
            .snapshot(&document)
            .unwrap()
            .field
            .iter()
            .all(|field| !field.dirty)
    );
    assert!(remote.header_writes.lock().unwrap().is_empty());
}

#[tokio::test]
async fn pr_metadata_save_captures_only_changes_and_preserves_quoted_labels() {
    let (remote, service, document) = editable_header().await;
    change(&service, &document, "labels", r#"bug, "docs, examples""#).await;
    change(&service, &document, "milestone", "").await;
    change(&service, &document, "assignees", "@ALICE").await;
    change(&service, &document, "title", "Rename").await;
    let saved = service.save_capture(&document, vec![], None).await.unwrap();
    assert!(saved.snapshot.field.iter().all(|field| !field.dirty));
    let mut expected = HeaderEdit::pull_request("PR_test");
    expected.set("title", "Initial title", "Rename").unwrap();
    expected
        .set("labels", "bug", r#"bug, "docs, examples""#)
        .unwrap();
    expected.set("milestone", "v1", "").unwrap();
    assert_eq!(remote.header_writes.lock().unwrap().as_slice(), &[expected]);
}

#[tokio::test]
async fn whole_document_save_refuses_a_title_changed_on_github_and_keeps_the_draft() {
    let (remote, service, document) = editable_header().await;
    remote.header.lock().unwrap().as_mut().unwrap().title = "Renamed elsewhere".into();
    let title = field_capture(&service, &document, "title", "Renamed here");
    let failure = service
        .save_capture(&document, vec![title], None)
        .await
        .unwrap_err();
    assert!(
        failure.to_string().contains("changed on GitHub"),
        "{failure}"
    );
    assert!(remote.header_writes.lock().unwrap().is_empty());
    assert!(!service.snapshot(&document).unwrap().uncertain);
    service.close_document(&document).unwrap();
    let replacement = analysis_service(&remote);
    let restored = replacement.open_pr(remote.clone(), target()).await.unwrap();
    let title = restored
        .field
        .iter()
        .find(|field| field.region.0 == "title")
        .unwrap();
    assert!(title.dirty && !title.uncertain);
    assert_eq!(title.text, "Renamed here");
}

#[tokio::test]
async fn uncertain_pr_metadata_reconciles_after_reopen_without_reposting() {
    let (remote, service, document) = editable_header().await;
    change(&service, &document, "status", "Draft").await;
    change(&service, &document, "base", "next").await;
    change(&service, &document, "labels", "docs, bug").await;
    remote.uncertain.store(true, Ordering::Release);
    assert!(
        service
            .save_capture(&document, vec![], None)
            .await
            .unwrap()
            .snapshot
            .uncertain
    );
    service.close_document(&document).unwrap();
    let replacement = analysis_service(&remote);
    let restored = replacement.open_pr(remote.clone(), target()).await.unwrap();
    {
        let mut header = remote.header.lock().unwrap();
        let remote_header = header.as_mut().unwrap();
        remote_header.status = "Draft".into();
        remote_header.labels = "bug, docs, external".into();
    }
    let snapshot = replacement.reconcile(&restored.document).await.unwrap();
    let dirty = snapshot
        .field
        .iter()
        .filter(|field| field.dirty)
        .map(|field| field.region.0.as_str())
        .collect::<Vec<_>>();
    assert_eq!(dirty, ["base"]);
    assert_eq!(remote.header_writes.lock().unwrap().len(), 1);
}

async fn read_head(service: &ReviewService, document: &DocumentId, remote: &Arc<TestRemote>) {
    remote
        .section_page
        .lock()
        .unwrap()
        .push_back(forge_github::review_api::ReviewPage {
            records: vec![overview(
                "Initial title",
                &"a".repeat(40),
                &"b".repeat(40),
                None,
                Some("open"),
                Some("https://github.com/owner/repo/pull/7"),
            )],
            next_cursor: None,
            complete: true,
        });
    service
        .read_section(
            document,
            remote.recovery.path().into(),
            remote.clone(),
            forge_github_view::service::ReviewSectionKind::Overview,
            None,
        )
        .await
        .unwrap();
}

async fn apply(
    service: &ReviewService,
    document: &DocumentId,
    revision: &forge_github_view::review::ReviewDraftRevision,
    draft: forge_github_view::review::ReviewDraftOperation,
) -> forge_github_view::review::ReviewDraftUpdate {
    service
        .apply_draft(document, revision.clone(), draft)
        .await
        .unwrap()
}

fn inline_draft(line: u64, text: &str) -> forge_github_view::review::ReviewDraftOperation {
    forge_github_view::review::ReviewDraftOperation::Upsert {
        comment: None,
        anchor: Some(draft_anchor('b', line)),
        text: text.into(),
    }
}

fn stored_draft(remote: &TestRemote) -> std::path::PathBuf {
    remote
        .recovery
        .path()
        .join("forge/github/github.com/repos/owner/repo/reviews/7/review.json")
}

#[tokio::test]
async fn draft_operations_save_locally_without_remote_writes() {
    use forge_github_view::review::{ReviewDraftApplyOutcome, ReviewDraftOperation};
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let summary = apply(
        &service,
        &document,
        &draft.revision,
        ReviewDraftOperation::Summary {
            text: "Summary".into(),
        },
    )
    .await;
    assert_eq!(summary.outcome, ReviewDraftApplyOutcome::Saved);
    assert_ne!(summary.draft.revision, draft.revision);
    let inline = apply(
        &service,
        &document,
        &summary.draft.revision,
        inline_draft(4, "Finding"),
    )
    .await;
    let second = apply(
        &service,
        &document,
        &inline.draft.revision,
        inline_draft(3, "Second finding"),
    )
    .await;
    assert_eq!(second.draft.comment.len(), 2);
    assert_eq!(second.draft.comment[1].anchor, draft_anchor('b', 3));
    let deleted = apply(
        &service,
        &document,
        &second.draft.revision,
        ReviewDraftOperation::Delete {
            comment: inline.comment.unwrap(),
        },
    )
    .await;
    assert_eq!(deleted.draft.comment.len(), 1);
    assert_eq!(deleted.draft.summary, "Summary");
    assert_ne!(deleted.draft.revision, second.draft.revision);
    assert!(remote.submission.lock().unwrap().is_empty());
    assert_eq!(remote.comment_writes.load(Ordering::Acquire), 0);
}

#[tokio::test]
async fn saved_draft_reopens_with_its_text_and_anchors() {
    use forge_github_view::review::ReviewDraftOperation;
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let summary = apply(
        &service,
        &document,
        &draft.revision,
        ReviewDraftOperation::Summary {
            text: "Keep me".into(),
        },
    )
    .await;
    let inline = apply(
        &service,
        &document,
        &summary.draft.revision,
        inline_draft(4, "Finding"),
    )
    .await;
    let saved = apply(
        &service,
        &document,
        &inline.draft.revision,
        inline_draft(3, "Second finding"),
    )
    .await;
    service.close_document(&document).unwrap();
    let (_, _, reopened) = review_at_head(&remote).await;
    assert_eq!(reopened.revision, saved.draft.revision);
    assert_eq!(reopened.summary, "Keep me");
    let pairs = |state: &forge_github_view::review::ReviewDraftState| {
        state
            .comment
            .iter()
            .map(|card| (card.comment, card.anchor.clone(), card.text.clone()))
            .collect::<Vec<_>>()
    };
    assert_eq!(pairs(&reopened), pairs(&saved.draft));
}

#[tokio::test]
async fn stale_draft_revision_returns_conflict_and_keeps_the_stored_draft() {
    use forge_github_view::review::ReviewDraftApplyOutcome;
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let first = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(4, "First"),
    )
    .await;
    let stored = std::fs::read(stored_draft(&remote)).unwrap();
    let second = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(5, "Second"),
    )
    .await;
    assert_eq!(second.outcome, ReviewDraftApplyOutcome::Conflict);
    assert_eq!(second.draft.revision, first.draft.revision);
    assert_eq!(second.draft.comment.len(), 1);
    assert_eq!(std::fs::read(stored_draft(&remote)).unwrap(), stored);
}

#[tokio::test]
async fn draft_write_failure_keeps_the_last_durable_draft() {
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let saved = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(4, "Durable"),
    )
    .await;
    let path = stored_draft(&remote);
    let durable = std::fs::read(&path).unwrap();
    std::fs::write(&path, b"{ malformed").unwrap();
    assert!(
        service
            .apply_draft(
                &document,
                saved.draft.revision.clone(),
                inline_draft(5, "Lost")
            )
            .await
            .is_err()
    );
    assert_eq!(std::fs::read(&path).unwrap(), b"{ malformed");
    std::fs::write(&path, durable).unwrap();
    let reloaded = service.begin_batched(&document).await.unwrap().draft;
    assert_eq!(reloaded.revision, saved.draft.revision);
    assert_eq!(reloaded.comment.len(), 1);
    assert_eq!(reloaded.comment[0].text, "Durable");
}

#[tokio::test]
async fn viewed_progress_and_published_settlement_preserve_draft_comments() {
    use forge_github_view::{comments::CommentSaveAction, review::ReviewCommentCommand};
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let saved = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(4, "Kept"),
    )
    .await;
    service
        .set_viewed(
            &document,
            forge_github_view::service::ReviewSelection::Path {
                path: "src/lib.rs".into(),
            },
            true,
        )
        .await
        .unwrap();
    let published = service
        .comment(&document, vec![], load_comment())
        .await
        .unwrap()
        .snapshot;
    *remote.comment.lock().unwrap() = Some(CommentState {
        body: "edited published".into(),
        ..comment_state()
    });
    service
        .comment(
            &document,
            vec![comment_capture(&published, "edited published")],
            ReviewCommentCommand::Save {
                comment: published.comment,
                action: CommentSaveAction::Save,
            },
        )
        .await
        .unwrap();
    service.close_document(&document).unwrap();
    let (_, _, reopened) = review_at_head(&remote).await;
    assert_eq!(reopened.revision, saved.draft.revision);
    assert_eq!(reopened.comment[0].text, "Kept");
}

#[tokio::test]
async fn submission_captures_unsaved_summary_and_saved_comments_in_one_review_write() {
    use forge_github::review_mutation::{ReviewEvent, ReviewMutation};
    use forge_github_view::review::ReviewVerdict;
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let first = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(4, "Inline finding"),
    )
    .await;
    let second = apply(
        &service,
        &document,
        &first.draft.revision,
        inline_draft(6, "Second finding"),
    )
    .await;
    let delivered = service
        .submit_batched(
            &document,
            second.draft.revision.clone(),
            "Summary".into(),
            ReviewVerdict::Comment,
        )
        .await
        .unwrap();
    assert_eq!(delivered.outcome, "confirmed");
    assert!(delivered.draft.comment.is_empty());
    assert_eq!(delivered.draft.summary, "");
    assert!(delivered.draft.submission.is_none());
    let submitted = remote.submission.lock().unwrap();
    assert_eq!(submitted.len(), 1);
    let ReviewMutation::ReviewSubmit {
        body,
        event,
        comment,
        ..
    } = &submitted[0].mutation
    else {
        panic!("missing review submission");
    };
    assert_eq!(body, "Summary");
    assert!(matches!(event, ReviewEvent::Comment));
    assert_eq!(comment.len(), 2);
    assert_eq!(comment[0].body, "Inline finding");
    assert_eq!(comment[0].path, "src/lib.rs");
}

#[tokio::test]
async fn submission_blocks_stale_anchors_without_remote_writes() {
    use forge_github_view::review::{ReviewDraftOperation, ReviewSubmissionBlock, ReviewVerdict};
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let stale = apply(
        &service,
        &document,
        &draft.revision,
        ReviewDraftOperation::Upsert {
            comment: None,
            anchor: Some(draft_anchor('c', 4)),
            text: "Old head".into(),
        },
    )
    .await;
    assert!(stale.draft.comment[0].stale);
    let delivered = service
        .submit_batched(
            &document,
            stale.draft.revision.clone(),
            "S".into(),
            ReviewVerdict::Comment,
        )
        .await
        .unwrap();
    assert_eq!(delivered.outcome, "blocked");
    assert!(
        matches!(&delivered.block, Some(ReviewSubmissionBlock::StaleAnchor { comment })
        if comment == &vec![stale.comment.unwrap()])
    );
    assert!(remote.submission.lock().unwrap().is_empty());
    let edited = apply(
        &service,
        &document,
        &stale.draft.revision,
        inline_draft(5, "Still editable"),
    )
    .await;
    assert_eq!(
        edited.outcome,
        forge_github_view::review::ReviewDraftApplyOutcome::Saved
    );
}

#[tokio::test]
async fn submission_with_conflicting_revision_makes_no_remote_write() {
    use forge_github_view::review::ReviewVerdict;
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(4, "Finding"),
    )
    .await;
    let delivered = service
        .submit_batched(
            &document,
            draft.revision.clone(),
            "S".into(),
            ReviewVerdict::Comment,
        )
        .await
        .unwrap();
    assert_eq!(delivered.outcome, "conflict");
    assert!(remote.submission.lock().unwrap().is_empty());
}

#[tokio::test]
async fn submission_waits_behind_an_unrelated_unresolved_mutation() {
    use forge_github_view::{
        comments::CommentSaveAction,
        review::{ReviewCommentCommand, ReviewVerdict},
    };
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let saved = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(4, "Finding"),
    )
    .await;
    let published = service
        .comment(&document, vec![], load_comment())
        .await
        .unwrap()
        .snapshot;
    remote.uncertain.store(true, Ordering::Release);
    let _ = service
        .comment(
            &document,
            vec![comment_capture(&published, "uncertain edit")],
            ReviewCommentCommand::Save {
                comment: published.comment,
                action: CommentSaveAction::Save,
            },
        )
        .await;
    remote.uncertain.store(false, Ordering::Release);
    let delivered = service
        .submit_batched(
            &document,
            saved.draft.revision.clone(),
            "S".into(),
            ReviewVerdict::Comment,
        )
        .await;
    assert!(delivered.is_err() || delivered.unwrap().outcome != "confirmed");
    assert!(remote.submission.lock().unwrap().is_empty());
    let reloaded = service.begin_batched(&document).await.unwrap().draft;
    let edited = apply(
        &service,
        &document,
        &reloaded.revision,
        inline_draft(5, "Local save"),
    )
    .await;
    assert_eq!(
        edited.outcome,
        forge_github_view::review::ReviewDraftApplyOutcome::Saved
    );
}

#[tokio::test]
async fn rejected_submission_unlocks_the_intact_draft() {
    use forge_github_view::review::{ReviewDraftApplyOutcome, ReviewDraftOperation, ReviewVerdict};
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let summary = apply(
        &service,
        &document,
        &draft.revision,
        ReviewDraftOperation::Summary {
            text: "Summary".into(),
        },
    )
    .await;
    let saved = apply(
        &service,
        &document,
        &summary.draft.revision,
        inline_draft(4, "Finding"),
    )
    .await;
    remote.reject.store(true, Ordering::Release);
    let delivered = service
        .submit_batched(
            &document,
            saved.draft.revision.clone(),
            "Summary".into(),
            ReviewVerdict::Comment,
        )
        .await
        .unwrap();
    remote.reject.store(false, Ordering::Release);
    assert_eq!(delivered.outcome, "rejected");
    assert!(delivered.message.is_some());
    assert_eq!(delivered.draft.comment.len(), 1);
    assert_eq!(delivered.draft.summary, "Summary");
    assert!(delivered.draft.submission.is_none());
    let edited = apply(
        &service,
        &document,
        &delivered.draft.revision,
        inline_draft(5, "Later"),
    )
    .await;
    assert_eq!(edited.outcome, ReviewDraftApplyOutcome::Saved);
}

#[tokio::test]
async fn unknown_submission_outcome_locks_the_draft_until_the_user_answers() {
    for posted in [true, false] {
        let remote = remote();
        let (service, document, draft) = review_at_head(&remote).await;
        let comment = inline_draft(4, "Finding");
        let saved = apply(&service, &document, &draft.revision, comment).await;
        remote.uncertain.store(true, Ordering::Release);
        let delivered = submit_summary(&service, &document, saved.draft.revision)
            .await
            .unwrap();
        remote.uncertain.store(false, Ordering::Release);
        assert_eq!(delivered.outcome, "outcome_unknown");
        assert!(delivered.message.is_some());
        assert_eq!(delivered.draft.comment.len(), 1);
        let operation = delivered.draft.submission.unwrap().operation_id;

        let revision = delivered.draft.revision;
        let edit = service.apply_draft(&document, revision.clone(), inline_draft(5, "Later"));
        assert!(edit.await.is_err());
        assert!(submit_summary(&service, &document, revision).await.is_err());
        assert_eq!(remote.submission.lock().unwrap().len(), 1);

        let settled = service
            .recover_batched_submission(&document, operation, posted)
            .await
            .unwrap()
            .draft;
        assert!(settled.submission.is_none());
        if posted {
            assert!(settled.comment.is_empty());
            assert_eq!(settled.summary, "");
            continue;
        }
        assert_eq!(settled.comment[0].text, "Finding");
        assert_eq!(settled.summary, "S");
        let resent = submit_summary(&service, &document, settled.revision)
            .await
            .unwrap();
        assert_eq!(resent.outcome, "confirmed");
        assert_eq!(remote.submission.lock().unwrap().len(), 2);
    }
}

#[tokio::test]
async fn submission_interrupted_by_a_host_restart_reopens_locked() {
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let comment = inline_draft(4, "Finding");
    let saved = apply(&service, &document, &draft.revision, comment).await;
    remote.panic.store(true, Ordering::Release);
    let interrupted = submit_summary(&service, &document, saved.draft.revision)
        .await
        .unwrap();
    assert_eq!(interrupted.outcome, "outcome_unknown");
    remote.panic.store(false, Ordering::Release);

    let (service, document, reopened) = review_at_head(&remote).await;
    let operation = reopened.submission.unwrap().operation_id;
    assert_eq!(reopened.comment.len(), 1);
    assert!(
        submit_summary(&service, &document, reopened.revision)
            .await
            .is_err()
    );
    assert_eq!(remote.submission.lock().unwrap().len(), 1);
    service
        .recover_batched_submission(&document, operation, true)
        .await
        .unwrap();

    let (_, _, settled) = review_at_head(&remote).await;
    assert!(settled.submission.is_none());
    assert!(settled.comment.is_empty());
}

/// GitHub confirmed the review, so an answer that it was not posted must not unlock it for resending.
#[tokio::test]
async fn submission_with_an_unsaved_result_is_never_sent_again() {
    let remote = remote();
    let (service, document, operation) = unsaved_submission(&remote).await;

    let reloaded = service.begin_batched(&document).await.unwrap().draft;
    assert!(reloaded.submission.is_some());
    let refused = submit_summary(&service, &document, reloaded.revision)
        .await
        .unwrap_err();
    assert_eq!(
        refused.to_string(),
        "review outcome requires explicit recovery"
    );
    let settled = service
        .recover_batched_submission(&document, operation, false)
        .await
        .unwrap()
        .draft;
    assert!(settled.submission.is_none());
    assert!(settled.comment.is_empty());
    assert_eq!(remote.submission.lock().unwrap().len(), 1);
}

#[tokio::test]
async fn confirmed_submission_keeps_a_comment_saved_while_it_was_sent() {
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let comment = inline_draft(4, "Submitted");
    let saved = apply(&service, &document, &draft.revision, comment).await;
    let (other_service, other_document, _) = review_at_head(&remote).await;
    remote.hold.store(true, Ordering::Release);
    let submitting =
        tokio::spawn(
            async move { submit_summary(&service, &document, saved.draft.revision).await },
        );
    entered(&remote).await;
    let later = || inline_draft(5, "Saved later");
    let current = apply(&other_service, &other_document, &draft.revision, later()).await;
    apply(
        &other_service,
        &other_document,
        &current.draft.revision,
        later(),
    )
    .await;
    remote.hold.store(false, Ordering::Release);
    remote.release.add_permits(1);
    let delivered = submitting.await.unwrap().unwrap();
    assert_eq!(delivered.outcome, "confirmed");
    assert_eq!(delivered.draft.comment.len(), 1);
    assert_eq!(delivered.draft.comment[0].text, "Saved later");
}

async fn submit_summary(
    service: &ReviewService,
    document: &DocumentId,
    revision: forge_github_view::review::ReviewDraftRevision,
) -> forge_github_view::error::Result<forge_github_view::service::ReviewSubmissionResult> {
    let verdict = forge_github_view::review::ReviewVerdict::Comment;
    service
        .submit_batched(document, revision, "S".into(), verdict)
        .await
}

/// Submit a draft whose result cannot be saved, and get the operation that needs recovery.
async fn unsaved_submission(remote: &Arc<TestRemote>) -> (ReviewService, DocumentId, String) {
    let (service, document, draft) = review_at_head(remote).await;
    let comment = inline_draft(4, "Finding");
    let saved = apply(&service, &document, &draft.revision, comment).await;
    remote.hold.store(true, Ordering::Release);
    let (owner, submitted) = (service.clone(), document.clone());
    let submitting =
        tokio::spawn(async move { submit_summary(&owner, &submitted, saved.draft.revision).await });
    entered(remote).await;
    let path = stored_draft(remote);
    let durable = std::fs::read(&path).unwrap();
    std::fs::write(&path, b"{ malformed").unwrap();
    remote.hold.store(false, Ordering::Release);
    remote.release.add_permits(1);
    let delivered = submitting.await.unwrap().unwrap();
    std::fs::write(&path, durable).unwrap();
    assert_eq!(delivered.outcome, "settlement_failed");
    let operation = delivered.draft.submission.unwrap().operation_id;
    (service, document, operation)
}

#[tokio::test]
async fn batched_review_submits_the_restored_draft() {
    use forge_github::review_mutation::ReviewMutation;
    use forge_github_view::review::ReviewVerdict;
    let remote = remote();
    let (service, document, draft) = review_at_head(&remote).await;
    let saved = apply(
        &service,
        &document,
        &draft.revision,
        inline_draft(3, "Finding stays local until submit."),
    )
    .await;
    assert!(remote.submission.lock().unwrap().is_empty());
    service.close_document(&document).unwrap();

    let (service, document, restored) = review_at_head(&remote).await;
    assert_eq!(
        restored.comment[0].text,
        "Finding stays local until submit."
    );
    let result = service
        .submit_batched(
            &document,
            restored.revision.clone(),
            String::new(),
            ReviewVerdict::Comment,
        )
        .await
        .unwrap();
    assert_eq!(result.outcome, "confirmed");
    let submitted = remote.submission.lock().unwrap();
    assert_eq!(submitted.len(), 1);
    let ReviewMutation::ReviewSubmit {
        comment, commit_id, ..
    } = &submitted[0].mutation
    else {
        panic!("expected a captured review submission");
    };
    assert_eq!(comment.len(), 1);
    assert_eq!(comment[0].line, 3);
    assert_eq!(comment[0].body, "Finding stays local until submit.");
    assert_eq!(commit_id.as_deref(), Some("b".repeat(40).as_str()));
    assert_eq!(saved.draft.comment.len(), 1);
}

/// Opens an editable reviewer field through the same section boundary used by the PR header.
async fn reviewer_document(remote: &Arc<TestRemote>) -> (ReviewService, DocumentId) {
    use forge_syntax::workers::{AnalysisPool, PoolLimits};
    let service = ReviewService::with_analysis(
        github(remote),
        Arc::new(AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 8,
        })),
    );
    let opened = service.open_pr(remote.clone(), target()).await.unwrap();
    remote
        .section_page
        .lock()
        .unwrap()
        .push_back(forge_github::review_api::ReviewPage {
            records: vec![ReviewRecord::RequestedReviewers(RequestedReviewers {
                users: vec![RequestedUser {
                    login: "alice".into(),
                }],
                teams: vec![RequestedTeam {
                    slug: "core".into(),
                }],
            })],
            next_cursor: None,
            complete: true,
        });
    service
        .read_section(
            &opened.document,
            remote.recovery.path().into(),
            remote.clone(),
            forge_github_view::service::ReviewSectionKind::RequestedReviewers,
            None,
        )
        .await
        .unwrap();
    (service, opened.document)
}

#[tokio::test]
async fn reviewer_picker_lists_only_users_and_teams_in_the_value_range() {
    let remote = remote();
    let (service, document) = reviewer_document(&remote).await;
    change(&service, &document, "reviewers", "@bob @owner/core").await;
    let frame = review_frame(&service, &document).await;
    let reviewers = frame
        .snapshot
        .block
        .iter()
        .find(|block| block.id.0 == "region:reviewers")
        .unwrap();
    assert_eq!(reviewers.text.row(0), Some("Reviewers:   @bob @owner/core"));
    assert_eq!(reviewers.metadata.editable_region[0].range.start.column, 13);
}

#[tokio::test]
async fn reviewer_save_preserves_teams_and_restores_a_later_draft() {
    let remote = remote();
    let (service, document) = reviewer_document(&remote).await;
    change(&service, &document, "title", "Edited title").await;
    change(&service, &document, "body", "Edited description").await;
    change(&service, &document, "reviewers", "@bob @owner/core").await;
    let saved = service.save_capture(&document, vec![], None).await.unwrap();
    assert!(saved.snapshot.field.iter().all(|field| !field.dirty));
    let writes = remote.reviewer_writes.lock().unwrap().clone();
    let forge_github::review_mutation::ReviewMutation::ReviewerChange { add, remove } = &writes[0]
    else {
        panic!("reviewer mutation missing")
    };
    assert_eq!(add.reviewer, ["bob"]);
    assert_eq!(remove.reviewer, ["alice"]);
    assert!(add.team.is_empty() && remove.team.is_empty());
    assert_eq!(
        remote.header_writes.lock().unwrap().len(),
        1,
        "title and description must share one mutation"
    );
    let carol = field_capture(&service, &document, "reviewers", "@carol @owner/core");
    remote.hold.store(true, Ordering::Release);
    remote
        .entered
        .forget_permits(remote.entered.available_permits());
    let saving = {
        let service = service.clone();
        let document = document.clone();
        tokio::spawn(async move { service.save_capture(&document, vec![carol], None).await })
    };
    remote.entered.acquire().await.unwrap().forget();
    let concurrent = field_capture(&service, &document, "reviewers", "@dave @owner/core");
    assert!(
        service
            .save_capture(&document, vec![concurrent], None)
            .await
            .is_err()
    );
    remote.release.add_permits(1);
    let saved = saving.await.unwrap().unwrap();
    assert!(saved.snapshot.field.iter().all(|field| !field.dirty));
    change(&service, &document, "reviewers", "@dave @owner/core").await;
    let draft = service.snapshot(&document).unwrap();
    let field = draft
        .field
        .iter()
        .find(|field| field.region.0 == "reviewers")
        .unwrap();
    assert!(field.dirty);
    assert_eq!(field.baseline, "@carol @owner/core");
    assert_eq!(field.text, "@dave @owner/core");
    service.close_document(&document).unwrap();
    let replacement = ReviewService::new(github(&remote));
    let restored = replacement.open_pr(remote.clone(), target()).await.unwrap();
    let field = restored
        .field
        .iter()
        .find(|field| field.region.0 == "reviewers")
        .unwrap();
    assert!(field.dirty);
    assert_eq!(field.text, "@dave @owner/core");
    assert_eq!(field.baseline, "@carol @owner/core");
    replacement.close();
    service.close();
}

#[tokio::test]
async fn commit_diff_controls_isolate_immutable_sources_and_preserve_them_on_refresh() {
    use forge_buffer::{
        identity::{InputSequence, ViewId},
        input::DocumentInput,
    };
    use forge_diff::DiffVisibility;
    use forge_diff_view::view::DiffPresentation;
    use forge_github::review_api::ReviewPage;
    use forge_github_view::service::ReviewSectionKind;
    let remote = remote_with_header();
    let source = |public: &str, private: &str| {
        format!("pub fn visible() {{\n    {public}();\n}}\nfn hidden() {{\n    {private}();\n}}\n")
            .into_bytes()
    };
    let directory = remote.recovery.path().to_path_buf();
    use forge_git::test_support::{
        create_branch, init_repository, reset_index_to_head, resolve_revision, set_head_branch,
    };
    init_repository(&directory);
    commit_file(
        &directory,
        "source.rs",
        &source("previous", "old_private"),
        "ancestor",
    );
    create_branch(&directory, "base");
    create_branch(&directory, "pr");
    let first = commit_file(
        &directory,
        "source.rs",
        &source("first_commit", "first_private"),
        "first commit",
    );
    set_head_branch(&directory, "base");
    reset_index_to_head(&directory);
    let second = commit_file(
        &directory,
        "source.rs",
        &source("second_commit", "second_private"),
        "second commit",
    );
    set_head_branch(&directory, "pr");
    reset_index_to_head(&directory);
    let head = commit_file(
        &directory,
        "source.rs",
        &source("pr_current", "pr_private"),
        "PR head",
    );
    let blob = resolve_revision(&directory, "HEAD:source.rs").to_string();
    remote.section_page.lock().unwrap().extend([
        ReviewPage {
            records: vec![overview(
                "Initial title",
                &second,
                &head,
                Some("owner/repo"),
                Some("open"),
                None,
            )],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![changed_file("source.rs", &blob, None, None, None)],
            next_cursor: None,
            complete: true,
        },
        ReviewPage {
            records: vec![
                commit_record(&first, "first commit", "1 day ago"),
                commit_record(&second, "second commit", "2 days ago"),
            ],
            next_cursor: None,
            complete: true,
        },
    ]);
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 2,
            jobs: 2,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    let service = ReviewService::with_engines(
        github(&remote),
        Arc::default(),
        diff.clone(),
        syntax.clone(),
    );
    let document = open_sections(
        &service,
        &remote,
        &[
            ReviewSectionKind::Overview,
            ReviewSectionKind::Files,
            ReviewSectionKind::Commits,
        ],
    )
    .await;
    let view = ViewId("semantic-commit-controls".into());
    service
        .view(&document, view.clone(), Default::default())
        .await
        .unwrap();
    service
        .read_file(&document, directory.clone(), "source.rs".into())
        .await
        .unwrap();
    for (sequence, commit) in [first.clone(), second.clone()].into_iter().enumerate() {
        let frame = service
            .materialize(&document, Default::default())
            .await
            .unwrap();
        let block = frame
            .snapshot
            .block
            .iter()
            .find(|block| {
                block
                    .metadata
                    .target
                    .iter()
                    .any(|target| target.id.0.ends_with(":diff"))
                    && block
                        .text
                        .wire_rows()
                        .iter()
                        .any(|row| row.starts_with(&commit[..7]))
            })
            .unwrap();
        let target = block
            .metadata
            .target
            .iter()
            .find(|target| target.id.0.ends_with(":diff"))
            .unwrap();
        let reply = service
            .act(
                DocumentInput {
                    document: document.clone(),
                    revision: frame.snapshot.revision,
                    view: view.clone(),
                    sequence: InputSequence(sequence as u64 + 1),
                    action: "expand".into(),
                    block: block.id.clone(),
                    position: target.range.start,
                    target: Some(target.id.clone()),
                },
                directory.clone(),
            )
            .await
            .unwrap();
        assert_eq!(reply.patch.len(), 1);
        assert_eq!(
            reply.timing.unwrap().commit.as_deref(),
            Some(commit.as_str())
        );
        assert!(
            service
                .read_commit_diff(&document, directory.clone(), commit, block.id.clone())
                .await
                .unwrap()
                .patch
                .is_none()
        );
    }
    let frame = review_frame(&service, &document).await;
    let contains = |frame: &forge_github_view::service::ReviewMaterialization, text: &str| {
        frame
            .snapshot
            .block
            .iter()
            .any(|block| block.text.wire_rows().iter().any(|row| row.contains(text)))
    };
    for text in [
        "pr_current",
        "pr_private",
        "first_commit",
        "first_private",
        "second_commit",
        "second_private",
    ] {
        assert!(contains(&frame, text), "{text}");
    }
    assert!(!contains(&frame, "sparse_current"));
    let initial = frame;
    let transitions = diff_transitions(
        &service,
        &document,
        &directory,
        &view,
        &initial,
        Some(&first),
        |sequence, frame| {
            assert!(
                frame.patch.is_none(),
                "refresh must retain the published commit bodies"
            );
            match sequence {
                0 => {
                    assert_eq!(frame.diff_view.presentation, DiffPresentation::Semantic);
                    assert!(
                        !contains(frame, "first_commit")
                            && !contains(frame, "second_commit")
                            && !contains(frame, "pr_current")
                    );
                    let headings = frame
                        .snapshot
                        .block
                        .iter()
                        .filter(|block| block.text.row(0) == Some("pub fn visible()"))
                        .collect::<Vec<_>>();
                    assert_eq!(headings.len(), 3);
                    for heading in headings {
                        assert!(heading.metadata.fold[0].closed);
                        assert_eq!(heading.metadata.fold[0].collapsed_suffix, None);
                    }
                }
                1 => {
                    assert!(contains(frame, "first_commit"));
                    assert!(!contains(frame, "second_commit") && !contains(frame, "pr_current"));
                }
                2 => {
                    assert_eq!(frame.diff_view.visibility, DiffVisibility::Public);
                    assert!(!contains(frame, "hidden") && contains(frame, "first_commit"));
                }
                3 => {
                    assert_eq!(frame.diff_view.presentation, DiffPresentation::Full);
                    for text in ["first_commit", "second_commit", "pr_current"] {
                        assert!(contains(frame, text));
                    }
                    assert!(!contains(frame, "first_private"));
                }
                4 => {
                    for text in ["first_private", "second_private", "pr_private"] {
                        assert!(contains(frame, text));
                    }
                }
                _ => unreachable!(),
            }
            assert!(
                frame
                    .inline_anchor
                    .keys()
                    .all(|target| !target.0.starts_with("commit:")),
                "commit rows cannot create current PR comments"
            );
        },
    )
    .await;
    assert_eq!(diff.usage().pool.admitted_jobs, 0);
    assert_eq!(syntax.usage().active_jobs, 0);
    forge_test_support::protocol::assert_matches_recording_with_commits(
        "review-commit-semantic.json",
        &Recording {
            initial,
            transition: transitions,
        },
        &[(&second, 'a'), (&head, 'b'), (&first, 'f')],
    );
}

#[tokio::test]
async fn local_commit_diff_reads_the_first_parent_and_binary_patch() {
    use forge_git::{
        RepositoryPath,
        revision::pinned,
        snapshot::{ChangeKind, PathState},
        store::RepositoryStore,
        test_support::{
            create_branch, init_repository, reset_index_to_head, resolve_revision, set_head_branch,
            stage_and_commit, write_commit,
        },
    };
    let directory = tempfile::tempdir().unwrap();
    let root = directory.path();
    init_repository(root);
    std::fs::write(root.join("old.txt"), "rename this file\n").unwrap();
    std::fs::write(root.join("deleted.txt"), "delete this file\n").unwrap();
    std::fs::write(root.join("image.bin"), [0, 1]).unwrap();
    let ancestor = stage_and_commit(root, &["old.txt", "deleted.txt", "image.bin"], "root");
    create_branch(root, "side");
    let first = commit_file(root, "first.txt", b"first parent only\n", "first parent");
    set_head_branch(root, "side");
    reset_index_to_head(root);
    std::fs::rename(root.join("old.txt"), root.join("new.txt")).unwrap();
    std::fs::remove_file(root.join("deleted.txt")).unwrap();
    std::fs::write(root.join("added.txt"), "add this file\n").unwrap();
    std::fs::write(root.join("image.bin"), [0, 2]).unwrap();
    let side = stage_and_commit(
        root,
        &[
            "old.txt",
            "new.txt",
            "deleted.txt",
            "added.txt",
            "image.bin",
        ],
        "side",
    );
    let tree = resolve_revision(root, "HEAD^{tree}");
    let first_parent = resolve_revision(root, &first);
    let merge = write_commit(root, tree, &[first_parent, side], "merge");
    let empty = write_commit(root, tree, &[merge], "empty commit").to_string();
    let merge = merge.to_string();

    let store = RepositoryStore::default();
    let repository = store.open(root.to_path_buf()).await.unwrap().unwrap();
    let root_changes =
        pinned::commit_changes(&store, Arc::clone(&repository), ancestor.to_string())
            .await
            .unwrap();
    assert!(root_changes.parent.is_none());
    assert!(root_changes.paths.is_empty());
    let empty_changes = pinned::commit_changes(&store, Arc::clone(&repository), empty)
        .await
        .unwrap();
    assert_eq!(empty_changes.parent.as_deref(), Some(merge.as_str()));
    assert!(empty_changes.paths.is_empty());
    let changes = pinned::commit_changes(&store, Arc::clone(&repository), merge.clone())
        .await
        .unwrap();
    assert_eq!(changes.parent.as_deref(), Some(first.as_str()));
    let path = |name| {
        changes
            .paths
            .iter()
            .find(|record| record.path.raw() == name)
            .unwrap()
    };
    assert_eq!(path(b"added.txt".as_slice()).staged, ChangeKind::Added);
    assert_eq!(path(b"deleted.txt").staged, ChangeKind::Deleted);
    assert_eq!(path(b"first.txt").staged, ChangeKind::Deleted);
    assert_eq!(path(b"image.bin").staged, ChangeKind::Modified);
    let renamed = path(b"new.txt");
    assert_eq!(renamed.staged, ChangeKind::Renamed);
    assert!(
        matches!(&renamed.state, PathState::Tracked { relocation: Some(change), .. } if change.origin.raw() == b"old.txt")
    );

    let binary = RepositoryPath::new(b"image.bin".to_vec()).unwrap();
    let patch = pinned::patch(&store, repository, first, merge, binary.clone(), binary)
        .await
        .unwrap();
    assert!(patch.contains("Binary files"));
}

struct WalkthroughReview {
    remote: Arc<TestRemote>,
    service: ReviewService,
    document: DocumentId,
    base: String,
    head: String,
    blob: String,
}

fn walkthrough_overview(base: &str, head: &str) -> forge_github::review_api::ReviewPage {
    use forge_github::review_api::ReviewPage;
    ReviewPage {
        records: vec![overview(
            "Initial title",
            base,
            head,
            Some("fork/project"),
            Some("open"),
            Some("https://example.invalid/owner/repo/pull/7"),
        )],
        next_cursor: None,
        complete: true,
    }
}

fn walkthrough_files(blob: &str) -> forge_github::review_api::ReviewPage {
    use forge_github::review_api::ReviewPage;
    ReviewPage {
        records: vec![changed_file("source.rs", blob, None, None, Some(2))],
        next_cursor: None,
        complete: true,
    }
}

async fn walkthrough_review() -> WalkthroughReview {
    let remote = remote();
    let directory = remote.recovery.path().to_path_buf();
    forge_git::test_support::init_repository(&directory);
    let base = commit_file(
        &directory,
        "source.rs",
        b"pub fn visible() {\n    previous();\n}\nfn hidden() {\n    old_private();\n}\nfn unchanged() {\n    same();\n}\n",
        "base",
    );
    let head = commit_file(
        &directory,
        "source.rs",
        b"pub fn visible() {\n    updated();\n}\nfn hidden() {\n    new_private();\n}\nfn unchanged() {\n    same();\n}\n",
        "head",
    );
    let blob = forge_git::test_support::resolve_revision(&directory, "HEAD:source.rs").to_string();
    remote
        .section_page
        .lock()
        .unwrap()
        .extend([walkthrough_overview(&base, &head), walkthrough_files(&blob)]);
    let service = analysis_service(&remote);
    let document = open_files(&service, &remote).await;
    WalkthroughReview {
        remote,
        service,
        document,
        base,
        head,
        blob,
    }
}

#[tokio::test]
async fn walkthrough_prompt_names_the_compared_revisions_and_changed_file() {
    let WalkthroughReview {
        remote,
        service,
        document,
        base,
        head,
        ..
    } = walkthrough_review().await;
    let directory = remote.recovery.path().to_path_buf();
    let frame = review_frame(&service, &document).await;
    assert!(frame.walkthrough.is_none());

    let prompt = service
        .walkthrough_prompt(&document, directory.clone())
        .unwrap();
    assert_eq!(prompt.head, head);
    assert!(prompt.prompt.contains("- `source.rs` (modified)"));
    assert!(prompt.prompt.contains(&format!("git diff {base}...{head}")));
}

#[tokio::test]
async fn rejected_walkthrough_publishes_read_rows_and_reports_every_bad_entry() {
    let WalkthroughReview {
        remote,
        service,
        document,
        head,
        ..
    } = walkthrough_review().await;
    let directory = remote.recovery.path().to_path_buf();
    let initial = review_frame(&service, &document).await;
    let rejected = service
        .walkthrough_set(
            &document,
            directory.clone(),
            head.clone(),
            serde_json::to_string(&[
                WalkthroughEntry {
                    path: "source.rs",
                    symbol: "unchanged",
                    title: Some("Keep same"),
                    comment: "Unchanged.",
                },
                WalkthroughEntry {
                    path: "missing.rs",
                    symbol: "",
                    title: None,
                    comment: "Absent.",
                },
                WalkthroughEntry {
                    path: "source.rs",
                    symbol: "hidden",
                    title: None,
                    comment: " ",
                },
            ])
            .unwrap(),
        )
        .await
        .unwrap();
    assert_eq!(
        rejected.diagnostic,
        [
            "entry 2: `missing.rs` is not a changed file of this pull request",
            "entry 1: `unchanged` names no single changed declaration in `source.rs`. Changed declarations: visible, hidden",
            "entry 3: `comment` must contain text and no NUL bytes",
        ]
    );
    assert!(rejected.walkthrough.is_none());
    assert_eq!(rejected.patch.len(), 1);
    assert_eq!(rejected.patch[0].base, initial.snapshot.revision);
    assert!(
        review_frame(&service, &document)
            .await
            .walkthrough
            .is_none()
    );
}

#[tokio::test]
async fn walkthrough_rejects_malformed_or_empty_answers_before_comparing_heads() {
    let WalkthroughReview {
        remote,
        service,
        document,
        base,
        head,
        ..
    } = walkthrough_review().await;
    let directory = remote.recovery.path().to_path_buf();
    let malformed = service
        .walkthrough_set(
            &document,
            directory.clone(),
            head.clone(),
            "not json".into(),
        )
        .await
        .unwrap();
    assert!(malformed.diagnostic[0].starts_with("invalid walkthrough JSON:"));
    assert!(
        service
            .walkthrough_set(&document, directory.clone(), base.clone(), "[]".into())
            .await
            .unwrap()
            .diagnostic[0]
            .contains("no entries")
    );
}

#[tokio::test]
async fn walkthrough_rejects_an_answer_for_an_earlier_head() {
    let WalkthroughReview {
        remote,
        service,
        document,
        base,
        ..
    } = walkthrough_review().await;
    let directory = remote.recovery.path().to_path_buf();
    let earlier_head = service
        .walkthrough_set(
            &document,
            directory.clone(),
            base.clone(),
            serde_json::to_string(&[WalkthroughEntry {
                path: "source.rs",
                symbol: "",
                title: None,
                comment: "Whole file.",
            }])
            .unwrap(),
        )
        .await
        .unwrap_err();
    assert!(earlier_head.to_string().contains("head changed"));
}

async fn save_walkthrough(
    review: &WalkthroughReview,
) -> forge_github_view::service::WalkthroughPresentation {
    let directory = review.remote.recovery.path().to_path_buf();
    let stored = review
        .service
        .walkthrough_set(
            &review.document,
            directory.clone(),
            review.head.clone(),
            format!(
                "```json\n{}\n```",
                serde_json::to_string(&[
                    WalkthroughEntry {
                        path: "source.rs",
                        symbol: "hidden",
                        title: Some(" Replace private call "),
                        comment: "Calls the new helper."
                    },
                    WalkthroughEntry {
                        path: "source.rs",
                        symbol: "",
                        title: None,
                        comment: "Both functions change."
                    },
                ])
                .unwrap()
            ),
        )
        .await
        .unwrap();
    assert!(stored.diagnostic.is_empty(), "{:?}", stored.diagnostic);
    stored.walkthrough.unwrap()
}

#[tokio::test]
async fn walkthrough_anchors_changed_declarations_and_reveals_published_rows_once() {
    use forge_github_view::service::WalkthroughSide;
    let review = walkthrough_review().await;
    let walkthrough = save_walkthrough(&review).await;
    let WalkthroughReview {
        remote,
        service,
        document,
        ..
    } = review;
    let directory = remote.recovery.path().to_path_buf();
    assert!(!walkthrough.stale);
    let step = &walkthrough.step[0];
    assert_eq!(step.step.symbol, "hidden");
    assert_eq!(step.step.title.as_deref(), Some("Replace private call"));
    assert_eq!(step.step.side, WalkthroughSide::After);
    assert_eq!(
        (step.step.anchor, step.step.first, step.step.last),
        (Some(3), 3, 5)
    );
    let whole = &walkthrough.step[1].step;
    assert_eq!(
        (whole.symbol.as_str(), whole.anchor, whole.first, whole.last),
        ("", None, 0, 8)
    );
    let frame = review_frame(&service, &document).await;
    assert_eq!(frame.walkthrough.as_ref().unwrap().step.len(), 2);
    let signature = format!("{}:source:3:3", step.scope);
    assert!(
        frame
            .snapshot
            .block
            .iter()
            .any(|block| block.id.0 == signature)
    );
    let revealed = service
        .walkthrough_reveal(&document, directory.clone(), 0)
        .await
        .unwrap();
    assert!(revealed.patch.is_empty());
    assert!(
        service
            .walkthrough_reveal(&document, directory.clone(), 2)
            .await
            .is_err()
    );
}

#[tokio::test]
async fn walkthrough_anchors_changed_declarations_and_survives_reopening() {
    let review = walkthrough_review().await;
    let walkthrough = save_walkthrough(&review).await;
    let WalkthroughReview {
        remote,
        service,
        head,
        base,
        blob,
        ..
    } = review;
    let directory = remote.recovery.path().to_path_buf();
    remote
        .section_page
        .lock()
        .unwrap()
        .extend([walkthrough_overview(&base, &head), walkthrough_files(&blob)]);
    let reopened = open_files(&service, &remote).await;
    let frame = review_frame(&service, &reopened).await;
    let restored = frame.walkthrough.unwrap();
    assert!(!restored.stale);
    assert_eq!(restored.step[0].step, walkthrough.step[0].step);
    let revealed = service
        .walkthrough_reveal(&reopened, directory.clone(), 0)
        .await
        .unwrap();
    assert_eq!(revealed.patch.len(), 1);
}

#[tokio::test]
async fn moved_head_marks_stored_walkthrough_stale_and_blocks_reveal() {
    use forge_github_view::service::ReviewSectionKind;
    let review = walkthrough_review().await;
    save_walkthrough(&review).await;
    let WalkthroughReview {
        remote,
        service,
        base,
        ..
    } = review;
    let directory = remote.recovery.path().to_path_buf();
    remote
        .section_page
        .lock()
        .unwrap()
        .push_back(walkthrough_overview(&base, &base));
    let moved = open_sections(&service, &remote, &[ReviewSectionKind::Overview]).await;
    let frame = review_frame(&service, &moved).await;
    let stale = frame.walkthrough.unwrap();
    assert!(stale.stale && stale.step.is_empty());
    assert!(
        service
            .walkthrough_reveal(&moved, directory, 0)
            .await
            .is_err()
    );
}
