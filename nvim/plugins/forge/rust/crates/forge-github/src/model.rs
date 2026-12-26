use serde::{Deserialize, Serialize};

/// Normalizes a DNS hostname and rejects URL, port, path, and option syntax.
pub(crate) fn normalize_hostname(hostname: &str) -> Result<String, String> {
    let hostname = hostname.trim().trim_end_matches('.').to_ascii_lowercase();
    if hostname.is_empty()
        || hostname.len() > 253
        || hostname.split('.').any(|label| {
            label.is_empty()
                || label.len() > 63
                || label.starts_with('-')
                || label.ends_with('-')
                || !label
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
        })
    {
        return Err("invalid GitHub hostname".into());
    }
    Ok(hostname)
}

/// Validated remote identity independent of a local checkout or cache path.
#[derive(Clone, Debug, Eq, Hash, PartialEq, Deserialize, Serialize)]
#[serde(try_from = "RepositoryIdentityInput")]
pub struct GithubRepositoryId {
    hostname: String,
    owner: String,
    name: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RepositoryIdentityInput {
    hostname: String,
    owner: String,
    name: String,
}

impl TryFrom<RepositoryIdentityInput> for GithubRepositoryId {
    type Error = String;

    fn try_from(input: RepositoryIdentityInput) -> Result<Self, Self::Error> {
        Self::new(&input.hostname, &input.owner, &input.name)
    }
}

impl GithubRepositoryId {
    /// Normalizes ASCII hostname, owner, and repository components and rejects URL/path syntax.
    pub fn new(hostname: &str, owner: &str, name: &str) -> Result<Self, String> {
        let hostname = normalize_hostname(hostname)?;
        let owner = owner.trim().to_ascii_lowercase();
        let name = name.trim().to_ascii_lowercase();
        if owner.is_empty()
            || owner.len() > 100
            || owner.starts_with('-')
            || owner.ends_with('-')
            || !owner
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
        {
            return Err("invalid GitHub repository owner".into());
        }
        if name.is_empty()
            || name.len() > 100
            || matches!(name.as_str(), "." | "..")
            || !name
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.'))
        {
            return Err("invalid GitHub repository name".into());
        }
        Ok(Self {
            hostname,
            owner,
            name,
        })
    }

    /// Returns the normalized remote host used for request routing.
    pub fn hostname(&self) -> &str {
        &self.hostname
    }

    /// Returns the validated owner component without reparsing a repository path.
    pub fn owner(&self) -> &str {
        &self.owner
    }

    /// Returns the validated repository component independently of its owner.
    pub(crate) fn name(&self) -> &str {
        &self.name
    }

    /// Returns owner/name in the existing persisted issue-record format.
    pub fn repository_name(&self) -> String {
        format!("{}/{}", self.owner, self.name)
    }
}

/// Remote issue history selected for page-level synchronization.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum SyncScope {
    /// Open issues only.
    Open,
    /// Open and closed issues.
    All,
}

/// Remote label metadata stored with an issue.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct LabelRecord {
    /// Remote label name.
    pub(crate) name: String,
    #[serde(default)]
    /// Optional remote label color.
    pub(crate) color: Option<String>,
    #[serde(default)]
    /// Optional remote label description.
    pub(crate) description: Option<String>,
}

/// Store picker fields without retaining the issue discussion.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct IssueMetadata {
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub memberships: Vec<IssueProject>,
    pub node_id: String,
    pub author: String,
    pub assignees: Vec<String>,
    pub milestone: String,
    pub issue_type: String,
    pub projects: Vec<String>,
    pub project_titles: Vec<String>,
    pub comments_count: usize,
    pub body_edited: bool,
    pub state_reason: Option<String>,
    pub parent: Option<u64>,
    pub sub_issues_count: usize,
}

/// A project membership and its assigned field values at sync time.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct IssueProject {
    pub item_id: String,
    pub project_id: String,
    pub owner: String,
    pub number: u64,
    pub title: String,
    pub fields: Vec<ProjectValue>,
}

/// One value per scalar field or selected option.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ProjectValue {
    pub id: String,
    pub name: String,
    pub kind: ProjectValueKind,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProjectValueKind {
    Text(String),
    Number(f64),
    Date(String),
    SingleSelect { id: String, name: String },
    MultiSelect { id: String, name: String },
    Iteration { id: String, name: String },
}

/// Cached issue metadata and optional Markdown description.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct IssueRecord {
    /// Repository owner/name stored in lowercase by IssueStore.
    pub repo: String,
    /// Repository-local issue number supplied by GitHub.
    pub number: u64,
    /// Remote issue title at the last cache update.
    pub title: String,
    /// Remote issue state.
    pub state: String,
    /// Remote issue URL.
    pub url: String,
    #[serde(default)]
    /// Optional remote creation timestamp.
    pub created_at: Option<String>,
    #[serde(default)]
    /// Optional remote last-update timestamp used to order issue records.
    pub updated_at: Option<String>,
    #[serde(default)]
    /// Optional remote issue body.
    pub body: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub metadata: Option<IssueMetadata>,
    #[serde(default)]
    /// Remote labels attached to the cached issue.
    pub labels: Vec<LabelRecord>,
}

/// Issue fields shown in lists, without the description.
#[derive(Clone, Debug, Serialize)]
pub struct IssueSummary {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) metadata: Option<IssueMetadata>,
    /// Repository owner/name stored in lowercase by IssueStore.
    pub(crate) repo: String,
    /// Repository-local issue number supplied by GitHub.
    pub number: u64,
    /// Remote issue title at the last cache update.
    pub title: String,
    /// Remote issue state.
    pub state: String,
    /// Remote issue URL.
    pub(crate) url: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Optional remote creation timestamp.
    pub(crate) created_at: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    /// Optional remote last-update timestamp used to order issue records.
    pub(crate) updated_at: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    /// Remote labels attached to the cached issue.
    pub(crate) labels: Vec<LabelRecord>,
}

/// Identify an issue that closed without downloading its description.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ClosedIssue {
    pub number: u64,
    pub updated_at: String,
}

/// One remote page and its cursor and high-water update.
#[derive(Clone, Debug, Default)]
pub struct PageInput {
    pub closed: Vec<ClosedIssue>,
    /// Issue records belonging to this page.
    pub issues: Vec<IssueRecord>,
    /// Remote cursor for the next history page.
    pub cursor: Option<String>,
    /// Whether the remote page has a successor.
    pub has_next_page: bool,
    /// Optional remote count for the selected history scope.
    pub total_count: Option<u64>,
    /// Whether this page completes the selected history.
    pub completed: bool,
    /// Optional newest remote update timestamp in this page.
    pub high_water: Option<String>,
    /// Optional timestamp of the completed remote check.
    pub checked_at: Option<i64>,
}

/// Persisted open and all synchronization progress for one repository.
#[derive(Clone, Debug, Default)]
pub struct RepoSyncState {
    /// Persisted cursor for open-issue history.
    pub open_cursor: Option<String>,
    /// Persisted cursor for all-issue history.
    pub(crate) all_cursor: Option<String>,
    /// Records committed with the open history cursor.
    pub(crate) open_fetched: Option<usize>,
    /// Records committed with the all-issue history cursor.
    pub(crate) all_fetched: Option<usize>,
    /// Whether initial open-issue history completed.
    pub open_historical_complete: bool,
    /// Whether initial all-issue history completed.
    pub(crate) all_historical_complete: bool,
    /// Newest remote update timestamp from open-issue sync.
    pub open_high_water: Option<String>,
    /// Newest remote update timestamp from all-issue sync.
    pub(crate) all_high_water: Option<String>,
    /// Last remote open-issue count.
    pub(crate) open_total_count: Option<u64>,
    /// Last remote all-issue count.
    pub(crate) all_total_count: Option<u64>,
    /// Timestamp of the last open-issue check.
    pub(crate) last_open_checked_at: Option<i64>,
    /// Timestamp of the last all-issue check.
    pub(crate) last_all_checked_at: Option<i64>,
}

/// One open issue as title annotations and `#` suggestions read it.
#[derive(Debug, Serialize)]
pub struct OpenIssue {
    pub number: u64,
    pub title: String,
    /// Label names separated by spaces, absent for an unlabeled issue.
    pub(crate) labels: Option<String>,
}

/// Normalized issue content shared by remote reads and the detail cache.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct IssueDetail {
    pub kind: String,
    /// Only body edits count. GitHub also changes updatedAt for metadata and replies.
    #[serde(default)]
    pub body_edited: bool,
    pub node_id: String,
    pub repo: String,
    pub number: u64,
    pub title: String,
    pub body: String,
    pub url: String,
    pub state: String,
    pub author: String,
    pub created_at: String,
    pub updated_at: String,
    pub labels: Vec<String>,
    pub assignees: Vec<String>,
    pub milestone: String,
    pub projects: Vec<String>,
    pub comments_count: usize,
    pub comments: Vec<ConversationComment>,
    pub subscription: String,
    pub is_draft: bool,
}

/// Remote issue conversation content with a source URL for navigation.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ConversationComment {
    /// REST comment ID when GitHub confirms the viewer wrote this message.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub editable_id: Option<u64>,
    pub body: String,
    pub author: String,
    pub created_at: String,
    pub updated_at: String,
    pub url: String,
}
