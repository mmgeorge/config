use std::sync::Arc;

use forge_diff_view::presentation::file_review::{FileReviewSection, ReviewProgress};
use forge_github::review_api::ReviewSection;
use serde::{Deserialize, Serialize};

use crate::error::{GithubViewError, Result};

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
    pub thread: Option<Arc<ReviewThread>>,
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
    pub(crate) measured: Option<SectionMeasurement>,
}

#[derive(Clone, Debug, Serialize)]
pub(crate) struct SectionMeasurement {
    pub(crate) admission_us: u64,
    pub(crate) remote_us: u64,
    pub(crate) analysis_us: u64,
    /// Time waiting to acquire the section render lock.
    #[serde(rename = "publication_wait_us")]
    pub(crate) section_render_lock_wait_us: u64,
    pub(crate) total_us: u64,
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
    pub(crate) charge: Option<Arc<SectionCharge>>,
}

#[derive(Debug)]
pub(crate) struct SectionCharge {
    budget: Arc<std::sync::atomic::AtomicUsize>,
    bytes: usize,
}

impl SectionCharge {
    pub(crate) fn reserve(
        budget: Arc<std::sync::atomic::AtomicUsize>,
        bytes: usize,
    ) -> Result<Arc<Self>> {
        use std::sync::atomic::Ordering;
        budget
            .try_update(Ordering::AcqRel, Ordering::Acquire, |used| {
                used.checked_add(bytes)
            })
            .map_err(|_| {
                GithubViewError::Invalid(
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

    pub(crate) fn remote(self) -> ReviewSection {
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
    pub(crate) fn partition_files(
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
        use forge_diff_view::view::grouping::{review_heading, review_sections};
        let place = |item| {
            review_heading(viewed_file, item, |item: &Arc<ReviewSectionItem>| {
                item.source.as_ref().map(|source| source.path.as_str())
            })
        };
        let [(_, unviewed_item), (_, viewed_item)] = review_sections(item, place);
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

#[derive(Clone, Debug, Serialize)]
pub struct ReviewThread {
    pub node_id: String,
    pub path: String,
    pub resolved: bool,
    pub outdated: bool,
    pub side: crate::comments::CommentSide,
    pub line: Option<u64>,
    pub start_line: Option<u64>,
    pub original_line: Option<u64>,
    pub original_start_line: Option<u64>,
    pub can_reply: bool,
    pub can_resolve: bool,
    pub can_unresolve: bool,
    pub comment: Vec<Arc<ReviewThreadComment>>,
    pub next_cursor: Option<String>,
    pub total_comments: usize,
    #[serde(skip)]
    pub(crate) additional_bytes: usize,
}

#[derive(Debug, Serialize)]
pub struct ReviewThreadComment {
    pub node_id: String,
    pub database_id: u64,
    pub author: Option<String>,
    pub viewer_did_author: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub created_at: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub updated_at: Option<String>,
    pub body: String,
    pub url: String,
    pub commit: Option<String>,
    pub original_commit: Option<String>,
    pub line: Option<u64>,
    pub original_line: Option<u64>,
    pub start_line: Option<u64>,
    pub original_start_line: Option<u64>,
    pub diff_hunk: String,
    pub review_node_id: Option<String>,
    pub review_state: Option<String>,
}
