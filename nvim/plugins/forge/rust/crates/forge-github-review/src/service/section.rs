use std::path::PathBuf;
use std::sync::Arc;

use crate::error::{Context, Result, ReviewDocumentError, ensure};
use forge_buffer::identity::DocumentId;
use forge_diff_view::presentation::file_review::{FileReviewSection, ReviewProgress};
use forge_github::review_api::{
    GithubReviewRemote, ReviewId, ReviewReadRequest, ReviewRecord, ReviewSection,
};
use serde::{Deserialize, Serialize};

use super::ReviewService;

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum ReviewSectionKind {
    Overview,
    Commits,
    Files,
    Reviews,
    Conversation,
    ReviewComments,
    Threads,
    Checks,
    RequestedReviewers,
}

#[derive(Debug, Serialize)]
pub struct ReviewSectionItem {
    pub identity: String,
    pub title: String,
    pub body: Option<String>,
    pub url: Option<String>,
    pub detail: Vec<(String, String)>,
    pub source: Option<ReviewFileSource>,
    pub comparison: Option<ReviewComparisonIdentity>,
    pub commit: Option<ReviewCommitPresentation>,
    pub check: Option<ReviewCheckPresentation>,
    pub review: Option<ReviewSummaryPresentation>,
    pub thread: Option<Arc<super::thread::ReviewThread>>,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ReviewCommitPresentation {
    pub sha: String,
    pub headline: String,
    pub committed_at: String,
}

#[derive(Clone, Debug, Serialize, PartialEq, Eq)]
pub struct ReviewCheckPresentation {
    pub name: String,
    pub state: String,
    pub workflow: Option<String>,
}

#[derive(Clone, Debug, Serialize, PartialEq, Eq)]
pub struct ReviewSummaryPresentation {
    pub author: String,
    pub state: String,
    pub submitted_at: String,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ReviewComparisonIdentity {
    pub base_commit: String,
    pub head_commit: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct ReviewFileSource {
    pub path: String,
    pub status: String,
    pub previous_path: Option<String>,
    pub blob: String,
    pub patch: Option<String>,
}

#[derive(Clone, Debug, Default, Serialize)]
pub struct ReviewSectionTiming {
    #[serde(flatten)]
    measured: Option<SectionMeasurement>,
}

#[derive(Clone, Debug, Serialize)]
struct SectionMeasurement {
    admission_us: u64,
    remote_us: u64,
    analysis_us: u64,
    publication_wait_us: u64,
    total_us: u64,
}

#[derive(Clone, Debug, Default, Serialize)]
pub struct ReviewSectionState {
    /// Durations in microseconds for the latest section request.
    pub timing: ReviewSectionTiming,
    pub item: Vec<Arc<ReviewSectionItem>>,
    pub next_cursor: Option<String>,
    pub complete: bool,
    pub loading: bool,
    pub diagnostic: Option<String>,
    #[serde(skip)]
    pub(crate) bytes: usize,
    #[serde(skip)]
    pub(super) charge: Option<Arc<SectionCharge>>,
}

#[derive(Debug)]
pub(super) struct SectionCharge {
    budget: Arc<std::sync::atomic::AtomicUsize>,
    bytes: usize,
}

impl SectionCharge {
    pub(super) fn reserve(
        budget: Arc<std::sync::atomic::AtomicUsize>,
        bytes: usize,
    ) -> Result<Arc<Self>> {
        use std::sync::atomic::Ordering;
        budget
            .try_update(Ordering::AcqRel, Ordering::Acquire, |used| {
                used.checked_add(bytes)
            })
            .map_err(|_| {
                ReviewDocumentError::Invalid(
                    "review section retained-byte accounting overflow".to_owned(),
                )
            })?;
        Ok(Arc::new(Self { budget, bytes }))
    }
}

impl Drop for SectionCharge {
    fn drop(&mut self) {
        self.budget
            .fetch_sub(self.bytes, std::sync::atomic::Ordering::AcqRel);
    }
}

impl ReviewSectionKind {
    pub(crate) fn label(self) -> &'static str {
        match self {
            Self::Overview => "Pull request",
            Self::Commits => "Recent Commits",
            Self::Files => "Files",
            Self::Reviews => "Reviews",
            Self::Conversation => "Conversation",
            Self::ReviewComments => "Review comments",
            Self::Threads => "Review threads",
            Self::Checks => "Checks",
            Self::RequestedReviewers => "Requested reviewers",
        }
    }

    fn remote(self) -> ReviewSection {
        match self {
            Self::Overview => ReviewSection::Overview,
            Self::Commits => ReviewSection::Commits,
            Self::Files => ReviewSection::Files,
            Self::Reviews => ReviewSection::Reviews,
            Self::Conversation => ReviewSection::Conversation,
            Self::ReviewComments => ReviewSection::ReviewComments,
            Self::Threads => ReviewSection::Threads,
            Self::Checks => ReviewSection::Checks,
            Self::RequestedReviewers => ReviewSection::RequestedReviewers,
        }
    }
}

impl ReviewSectionState {
    pub(super) fn partition_files(
        self,
        viewed_file: &ReviewProgress,
    ) -> [(FileReviewSection, Self); 2] {
        let Self {
            timing,
            item,
            next_cursor,
            complete,
            loading,
            diagnostic,
            bytes,
            charge,
        } = self;
        use forge_diff_view::view::grouping::{Partition, ReviewGrouping, review_heading};
        let grouping = ReviewGrouping(|item| {
            review_heading(viewed_file, item, |item: &Arc<ReviewSectionItem>| {
                item.source.as_ref().map(|source| source.path.as_str())
            })
        });
        let [(_, unviewed_item), (_, viewed_item)] = grouping.sections(item);
        let viewed = Self {
            timing: timing.clone(),
            item: viewed_item,
            next_cursor: None,
            complete: true,
            loading: false,
            diagnostic: None,
            bytes: 0,
            charge: None,
        };
        let unviewed = Self {
            timing,
            item: unviewed_item,
            next_cursor,
            complete,
            loading,
            diagnostic,
            bytes,
            charge,
        };
        [
            (FileReviewSection::Unviewed, unviewed),
            (FileReviewSection::Viewed, viewed),
        ]
    }
}

impl ReviewService {
    /// Returns bounded phase timings without section content.
    pub fn section_timings(
        &self,
        id: &DocumentId,
    ) -> Result<std::collections::BTreeMap<String, ReviewSectionTiming>> {
        let owner = self.owner(id)?;
        let document = owner.document.lock().expect("review document poisoned");
        Ok(document
            .section
            .iter()
            .map(|(kind, state)| (format!("{kind:?}"), state.timing.clone()))
            .collect())
    }

    /// Load the header and report whether a previously loaded comparison changed.
    pub async fn header(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        remote: Arc<dyn GithubReviewRemote>,
    ) -> Result<bool> {
        let previous = self
            .owner(id)?
            .document
            .lock()
            .expect("review document poisoned")
            .comparison()
            .cloned();
        let (overview, reviewer) = tokio::join!(
            self.read_section(
                id,
                directory.clone(),
                remote.clone(),
                ReviewSectionKind::Overview,
                None
            ),
            self.read_section(
                id,
                directory,
                remote,
                ReviewSectionKind::RequestedReviewers,
                None
            ),
        );
        let overview = overview?;
        ensure!(
            overview.complete && overview.item.len() == 1,
            "PR header requires one complete overview"
        );
        ensure!(
            reviewer?.complete,
            "PR header reviewer metadata is incomplete"
        );
        let current = overview
            .item
            .first()
            .and_then(|item| item.comparison.as_ref());
        Ok(previous.is_some() && current != previous.as_ref())
    }

    /// Loads independent overview sections concurrently and retains each successful result.
    pub async fn load(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        remote: Arc<dyn GithubReviewRemote>,
    ) -> Vec<crate::error::ReviewDocumentError> {
        let read =
            |section| self.read_section(id, directory.clone(), remote.clone(), section, None);
        let (file, check, conversation, commit) = tokio::join!(
            read(ReviewSectionKind::Files),
            read(ReviewSectionKind::Checks),
            read(ReviewSectionKind::Conversation),
            read(ReviewSectionKind::Commits),
        );
        [file, check, conversation, commit]
            .into_iter()
            .filter_map(std::result::Result::err)
            .collect()
    }

    pub async fn read_section(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        remote: Arc<dyn GithubReviewRemote>,
        section: ReviewSectionKind,
        cursor: Option<String>,
    ) -> Result<ReviewSectionState> {
        let started = std::time::Instant::now();
        let owner = self.owner(id)?;
        owner.validate_directory(&directory)?;
        let analysis = self
            .analysis
            .clone()
            .context("review analysis service is unavailable")?;
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("review section admission is full")?;
        let (request, parent_node) = {
            let _section_projection = owner.section_projection.lock().await;
            let mut document = owner.document.lock().expect("review document poisoned");
            document.section_revision = document
                .section_revision
                .checked_add(1)
                .context("review section revision exhausted")?;
            let target = document.target.clone();
            let state = document.section.entry(section).or_default();
            ensure!(!state.loading, "review section read is already running");
            ensure!(
                cursor.is_none() || cursor == state.next_cursor,
                "review section cursor is stale"
            );
            state.loading = true;
            state.diagnostic = None;
            (
                ReviewReadRequest {
                    repository: target.repository,
                    number: target.number,
                    view: section.remote(),
                    cursor: cursor.clone(),
                },
                target.node_id,
            )
        };
        let service = self.clone();
        let rollback = owner.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        let spawned = self.spawn(async move {
            let _admission = admission;
            let number = request.number;
            let remote_started = std::time::Instant::now();
            let initial = owner
                .initial_page
                .lock()
                .expect("review initial page poisoned")
                .remove(&section);
            let refresh_fields = section == ReviewSectionKind::Overview
                && (initial.is_none()
                    || owner
                        .document
                        .lock()
                        .expect("review document poisoned")
                        .section
                        .get(&section)
                        .is_some_and(|state| !state.item.is_empty()));
            let metadata_repository = request.repository.clone();
            let (observed, metadata) = tokio::join!(
                async {
                    match initial {
                        Some(page) => Ok(page),
                        None => service.github.review_page(directory, remote, request).await,
                    }
                },
                async {
                    if section == ReviewSectionKind::Overview {
                        Some(
                            owner
                                .remote
                                .read_header(metadata_repository, number, Some(parent_node.clone()))
                                .await,
                        )
                    } else {
                        None
                    }
                }
            );
            let remote_us = remote_started.elapsed().as_micros() as u64;
            let analysis_started = std::time::Instant::now();
            let observed = async {
                let page = observed?;
                ensure!(
                    page.records.len() <= 100 && page.complete == page.next_cursor.is_none(),
                    "review section page has invalid completion"
                );
                ensure!(
                    page.next_cursor.is_none() || page.next_cursor != cursor,
                    "review section cursor did not advance"
                );
                let permit = analysis
                    .reserve(
                        forge_syntax::workers::WorkPriority::Foreground,
                        forge_syntax::workers::WorkBudget::new(0, None),
                    )
                    .map_err(ReviewDocumentError::AnalysisAdmission)?;
                let ticket = permit.ticket();
                let (sender, receiver) = tokio::sync::oneshot::channel();
                permit.submit(move |_| {
                    let result = (|| {
                        let bytes = serde_json::to_vec(&page.records)?.len();
                        let fields = match page.records.first() {
                            Some(ReviewRecord::Overview(record)) if refresh_fields => {
                                Some(forge_github::pull_request::PullRequestEdit {
                                    title: Some(record.title.clone()),
                                    body: record.body.clone(),
                                })
                            }
                            _ => None,
                        };
                        let item = page
                            .records
                            .into_iter()
                            .map(|record| {
                                normalize(section, record, number, &parent_node).map(Arc::new)
                            })
                            .collect::<Result<Vec<_>>>()?;
                        Ok::<_, ReviewDocumentError>((
                            item,
                            bytes,
                            page.next_cursor,
                            page.complete,
                            fields,
                        ))
                    })();
                    let _ = sender.send(result);
                });
                let result = receiver
                    .await
                    .context("review section analysis ended without a result");
                ticket.completed().await;
                result?
            }
            .await;
            let analysis_us = analysis_started.elapsed().as_micros() as u64;
            let publication_started = std::time::Instant::now();
            let _section_projection = owner.section_projection.lock().await;
            let timing = ReviewSectionTiming {
                measured: Some(SectionMeasurement {
                    admission_us: remote_started.duration_since(started).as_micros() as u64,
                    remote_us,
                    analysis_us,
                    publication_wait_us: publication_started.elapsed().as_micros() as u64,
                    total_us: started.elapsed().as_micros() as u64,
                }),
            };
            let result = (|| {
                let mut document = owner.document.lock().expect("review document poisoned");
                document.section_revision = document
                    .section_revision
                    .checked_add(1)
                    .context("review section revision exhausted")?;
                let outcome = (|| {
                    let (item, page_bytes, next_cursor, complete, fields) = observed?;
                    let previous = document.section.get(&section).expect("admitted section");
                    let mut candidate = if cursor.is_some() {
                        previous.clone()
                    } else {
                        ReviewSectionState::default()
                    };
                    candidate.item.extend(item);
                    candidate.bytes = candidate
                        .bytes
                        .checked_add(page_bytes)
                        .context("section byte count overflow")?;
                    let mut identities = std::collections::HashSet::new();
                    ensure!(
                        candidate
                            .item
                            .iter()
                            .all(|item| identities.insert(item.identity.clone())),
                        "review section contains duplicate identities"
                    );
                    candidate.next_cursor = next_cursor;
                    candidate.complete = complete;
                    candidate.loading = false;
                    candidate.timing = timing.clone();
                    candidate.diagnostic = None;
                    candidate.charge = Some(SectionCharge::reserve(
                        service.section_bytes.clone(),
                        candidate.bytes,
                    )?);
                    if section == ReviewSectionKind::RequestedReviewers && complete {
                        let detail = candidate
                            .item
                            .iter()
                            .flat_map(|item| item.detail.clone())
                            .collect::<Vec<_>>();
                        document.refresh_reviewers(&detail)?;
                    }
                    match metadata {
                        Some(Ok(values)) if complete => document.refresh_metadata(values)?,
                        other => {
                            if let Some(Err(error)) = other {
                                candidate.diagnostic =
                                    Some(format!("PR metadata unavailable: {error}"));
                            }
                            if let Some(fields) = fields {
                                document.refresh_fields(fields)?;
                            }
                        }
                    }
                    Ok::<_, ReviewDocumentError>(candidate)
                })();
                match outcome {
                    Ok(candidate) => {
                        if section == ReviewSectionKind::Overview {
                            if !candidate.complete || candidate.diagnostic.is_some() {
                                document.invalidate_metadata();
                            }
                            document.observe_fresh_head();
                            let comparison = candidate
                                .item
                                .first()
                                .and_then(|item| item.comparison.as_ref());
                            if document.comparison() != comparison {
                                for file in std::mem::take(&mut document.file).into_values() {
                                    for target in file.target.keys() {
                                        document.projection_target.remove(target);
                                    }
                                }
                                for commit in
                                    std::mem::take(&mut document.commit_view).into_values()
                                {
                                    for (target, _) in commit.targets() {
                                        document.projection_target.remove(target);
                                    }
                                }
                            }
                        }
                        document.section.insert(section, candidate.clone());
                        Ok(candidate)
                    }
                    Err(failure) => {
                        if section == ReviewSectionKind::Overview {
                            document.invalidate_metadata();
                        }
                        let state = document
                            .section
                            .get_mut(&section)
                            .expect("admitted section");
                        state.loading = false;
                        state.timing = timing;
                        state.diagnostic = Some(failure.to_string());
                        Err(failure)
                    }
                }
            })();
            let _ = sender.send(result);
        });
        if let Err(failure) = spawned {
            if let Some(state) = rollback
                .document
                .lock()
                .expect("review document poisoned")
                .section
                .get_mut(&section)
            {
                state.loading = false;
                state.diagnostic = Some(failure.to_string());
            }
            return Err(failure);
        }
        receiver
            .await
            .context("review section ended without a result")?
    }
}

fn required(value: String, key: &str) -> Result<String> {
    ensure!(!value.contains('\0'), "review record omitted {key}");
    Ok(value)
}

fn identity(id: ReviewId) -> Result<String> {
    match id {
        ReviewId::String(value) if !value.is_empty() => Ok(value),
        ReviewId::Number(value) if value > 0 => Ok(value.to_string()),
        _ => crate::error::bail!("review record omitted stable identity"),
    }
}

fn normalize(
    kind: ReviewSectionKind,
    record: ReviewRecord,
    number: u64,
    node_id: &str,
) -> Result<ReviewSectionItem> {
    let mut item = ReviewSectionItem {
        identity: String::new(),
        title: String::new(),
        body: None,
        url: None,
        detail: Vec::new(),
        source: None,
        comparison: None,
        commit: None,
        check: None,
        review: None,
        thread: None,
    };
    match (kind, record) {
        (ReviewSectionKind::Overview, ReviewRecord::Overview(record)) => {
            ensure!(record.number == number, "PR section identity changed");
            item.commit = record.head_commit.map(|commit| ReviewCommitPresentation {
                sha: commit.sha,
                headline: commit.headline,
                committed_at: commit.committed_at,
            });
            item.identity = node_id.into();
            required(record.title, "title")?;
            item.title = format!("PR #{number}");
            item.url = record.html_url;
            let base = record.base.as_ref();
            let head = record.head.as_ref();
            let base_commit = base.and_then(|branch| branch.sha.as_ref());
            let head_commit = head.and_then(|branch| branch.sha.as_ref());
            if let (Some(base_commit), Some(head_commit)) = (base_commit, head_commit) {
                item.comparison = Some(ReviewComparisonIdentity {
                    base_commit: base_commit.clone(),
                    head_commit: head_commit.clone(),
                });
            }
            for (label, value) in [
                ("State", record.state.as_ref()),
                (
                    "Author",
                    record.user.as_ref().and_then(|user| user.login.as_ref()),
                ),
                ("Base", base.and_then(|branch| branch.r#ref.as_ref())),
                ("Head", head.and_then(|branch| branch.r#ref.as_ref())),
                ("Base commit", base_commit),
                ("Head commit", head_commit),
                (
                    "Milestone",
                    record.milestone.as_ref().map(|milestone| &milestone.title),
                ),
                ("Created", record.created_at.as_ref()),
                ("Updated", record.updated_at.as_ref()),
            ] {
                if let Some(value) = value {
                    item.detail.push((label.into(), value.clone()));
                }
            }
            if record.draft == Some(true) {
                item.detail.push(("Draft".into(), "Yes".into()));
            }
            for label in record.labels {
                item.detail
                    .push(("Label".into(), required(label.name, "name")?));
            }
            for assignee in record.assignees {
                item.detail
                    .push(("Assignee".into(), required(assignee.login, "login")?));
            }
        }
        (ReviewSectionKind::Commits, ReviewRecord::Commit(record)) => {
            let sha = required(record.sha, "sha")?;
            let message = record.commit.message;
            ensure!(!message.contains('\0'), "commit message contains NUL");
            let headline = message.lines().next().unwrap_or("").trim_end().to_owned();
            let committed_at = record
                .commit
                .committer
                .or(record.commit.author)
                .context("commit date is missing")?
                .date;
            item.identity = sha.clone();
            item.title = headline.clone();
            item.url = record.html_url;
            item.commit = Some(ReviewCommitPresentation {
                sha,
                headline,
                committed_at,
            });
        }
        (ReviewSectionKind::Files, ReviewRecord::File(record)) => {
            let path = required(record.filename, "filename")?;
            ensure!(
                !path.is_empty() && !path.contains(['\r', '\n']),
                "invalid review file path"
            );
            item.identity = path.clone();
            item.title = path.clone();
            item.url = record.html_url;
            let status = required(record.status, "status")?;
            item.detail.push(("status".into(), status.clone()));
            item.source = Some(ReviewFileSource {
                path,
                status,
                previous_path: record.previous_filename,
                blob: required(record.sha, "sha")?,
                patch: record.patch,
            });
            for (key, count) in [
                ("additions", record.additions),
                ("deletions", record.deletions),
            ] {
                if let Some(count) = count {
                    item.detail.push((key.into(), count.to_string()));
                }
            }
        }
        (ReviewSectionKind::RequestedReviewers, ReviewRecord::RequestedReviewers(record)) => {
            item.identity = "requested-reviewers".into();
            item.title = kind.label().into();
            item.detail = super::snapshot::reviewer_details(record)?;
        }
        (ReviewSectionKind::Checks, ReviewRecord::Check(record)) => {
            item.identity = identity(record.id)?;
            item.title = record
                .name
                .or(record.context)
                .context("check name is missing")?;
            item.url = record.details_url.or(record.target_url);
            for (key, value) in [
                ("status", &record.status),
                ("conclusion", &record.conclusion),
                ("state", &record.state),
            ] {
                if let Some(value) = value {
                    item.detail.push((key.into(), value.clone()));
                }
            }
            let state = record
                .conclusion
                .filter(|value| !value.is_empty())
                .or(record.state)
                .or(record.status)
                .unwrap_or_default();
            let workflow = record
                .workflow_name
                .or_else(|| record.workflow.map(|workflow| workflow.name))
                .or_else(|| {
                    record
                        .check_suite?
                        .workflow_run?
                        .workflow
                        .map(|workflow| workflow.name)
                })
                .as_deref()
                .map(str::trim)
                .filter(|value| !value.is_empty() && *value != item.title)
                .map(str::to_owned);
            item.check = Some(ReviewCheckPresentation {
                name: item.title.clone(),
                state,
                workflow,
            });
        }
        (ReviewSectionKind::Threads, ReviewRecord::Thread(record)) => {
            item.thread = Some(Arc::new(super::thread::decode(&record)?));
            item.identity = record.id;
            item.title = record.path;
            item.detail
                .push(("isResolved".into(), record.is_resolved.to_string()));
            item.detail
                .push(("isOutdated".into(), record.is_outdated.to_string()));
            for (key, line) in [("line", record.line), ("startLine", record.start_line)] {
                item.detail.push((
                    key.into(),
                    line.map_or_else(|| "null".into(), |line| line.to_string()),
                ));
            }
        }
        (
            ReviewSectionKind::Reviews
            | ReviewSectionKind::Conversation
            | ReviewSectionKind::ReviewComments,
            ReviewRecord::Review(record),
        ) => {
            item.identity = identity(record.id)?;
            item.title = record
                .user
                .and_then(|user| user.login)
                .context("comment author is missing")?;
            item.body = Some(record.body.unwrap_or_default());
            item.url = record.html_url;
            if kind == ReviewSectionKind::Conversation
                && let Some(node) = record.node_id
            {
                item.detail.push(("node_id".into(), node));
            }
            if kind == ReviewSectionKind::Reviews {
                item.review = Some(ReviewSummaryPresentation {
                    author: item.title.clone(),
                    state: record.state.clone().unwrap_or_default(),
                    submitted_at: record
                        .submitted_at
                        .or_else(|| record.updated_at.clone())
                        .or_else(|| record.created_at.clone())
                        .unwrap_or_default(),
                });
            }
            for (key, value) in [
                ("state", record.state),
                ("path", record.path),
                ("line", record.line.map(|line| line.to_string())),
                ("side", record.side),
                ("commit_id", record.commit_id),
                (
                    "in_reply_to_id",
                    record.in_reply_to_id.map(|id| id.to_string()),
                ),
                ("created_at", record.created_at),
                ("updated_at", record.updated_at),
            ] {
                if let Some(value) = value {
                    item.detail.push((key.into(), value));
                }
            }
        }
        _ => crate::error::bail!("review response does not match the requested section"),
    }
    Ok(item)
}
