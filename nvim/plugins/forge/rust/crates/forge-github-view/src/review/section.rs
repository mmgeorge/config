use std::sync::Arc;

use forge_diff_view::presentation::file_review::{FileReviewSection, ReviewProgress};
use forge_github::review_api::ReviewSection;
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum ReviewSectionKind {
    Overview,
    Commits,
    Files,
    Conversation,
    Checks,
    RequestedReviewers,
}

#[derive(Debug)]
pub(crate) struct ReviewSectionItem {
    pub(crate) identity: String,
    pub(crate) title: String,
    pub(crate) body: Option<String>,
    pub(crate) url: Option<String>,
    pub(crate) detail: Vec<(String, String)>,
    pub(crate) source: Option<ReviewFileSource>,
    pub(crate) comparison: Option<ReviewComparisonIdentity>,
    pub(crate) commit: Option<ReviewCommitPresentation>,
    pub(crate) check: Option<ReviewCheckPresentation>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct ReviewCommitPresentation {
    pub(crate) sha: String,
    pub(crate) headline: String,
    pub(crate) committed_at: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct ReviewCheckPresentation {
    pub(crate) name: String,
    pub(crate) state: String,
    pub(crate) workflow: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
pub struct ReviewComparisonIdentity {
    pub base_commit: String,
    pub head_commit: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct ReviewFileSource {
    pub(crate) path: String,
    pub(crate) status: String,
    pub(crate) previous_path: Option<String>,
    pub(crate) blob: String,
    pub(crate) patch: Option<String>,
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

#[derive(Clone, Debug, Default)]
pub struct ReviewSectionState {
    /// Durations in microseconds for the latest section request.
    pub timing: ReviewSectionTiming,
    pub(crate) item: Vec<Arc<ReviewSectionItem>>,
    pub(crate) next_cursor: Option<String>,
    pub(crate) complete: bool,
    pub(crate) loading: bool,
    pub(crate) diagnostic: Option<String>,
    /// Encoded size of the loaded records, used to size the render budget.
    pub(crate) bytes: usize,
}

impl ReviewSectionKind {
    pub(crate) fn label(self) -> &'static str {
        match self {
            Self::Overview => "Pull request",
            Self::Commits => "Recent Commits",
            Self::Files => "Files",
            Self::Conversation => "Conversation",
            Self::Checks => "Checks",
            Self::RequestedReviewers => "Requested reviewers",
        }
    }

    pub(crate) fn remote(self) -> ReviewSection {
        match self {
            Self::Overview => ReviewSection::Overview,
            Self::Commits => ReviewSection::Commits,
            Self::Files => ReviewSection::Files,
            Self::Conversation => ReviewSection::Conversation,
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
        };
        let unviewed = Self {
            timing,
            item: unviewed_item,
            next_cursor,
            complete,
            loading,
            diagnostic,
            bytes,
        };
        [
            (FileReviewSection::Unviewed, unviewed),
            (FileReviewSection::Viewed, viewed),
        ]
    }
}
