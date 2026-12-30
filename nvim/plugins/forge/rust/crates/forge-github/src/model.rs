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
pub(crate) struct GithubRepositoryId {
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
  /// Normalizes ASCII hostname, owner, and repository components and rejects
  /// URL/path syntax.
  pub(crate) fn new(hostname: &str, owner: &str, name: &str) -> Result<Self, String> {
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
  pub(crate) fn hostname(&self) -> &str {
    &self.hostname
  }

  /// Returns the validated owner component without reparsing a repository path.
  pub(crate) fn owner(&self) -> &str {
    &self.owner
  }

  /// Returns the validated repository component independently of its owner.
  pub(crate) fn name(&self) -> &str {
    &self.name
  }

  /// Returns owner/name in the existing persisted issue-record format.
  pub(crate) fn repository_name(&self) -> String {
    format!("{}/{}", self.owner, self.name)
  }
}

/// Remote issue history selected for page-level synchronization.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum SyncScope {
  /// Open issues only.
  Open,
  /// Open and closed issues.
  All,
}

/// Remote label metadata stored with an issue.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct LabelRecord {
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
pub(crate) struct IssueMetadata {
  #[serde(default, skip_serializing_if = "Vec::is_empty")]
  pub(crate) memberships: Vec<IssueProject>,
  pub(crate) node_id: String,
  pub(crate) author: String,
  pub(crate) assignees: Vec<String>,
  pub(crate) milestone: String,
  pub(crate) issue_type: String,
  pub(crate) projects: Vec<String>,
  pub(crate) project_titles: Vec<String>,
  pub(crate) comments_count: usize,
  pub(crate) body_edited: bool,
  pub(crate) state_reason: Option<String>,
  pub(crate) parent: Option<u64>,
  pub(crate) sub_issues_count: usize,
}

/// A project membership and its assigned field values at sync time.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct IssueProject {
  pub(crate) item_id: String,
  pub(crate) project_id: String,
  pub(crate) owner: String,
  pub(crate) number: u64,
  pub(crate) title: String,
  pub(crate) fields: Vec<ProjectValue>,
}

/// One value per scalar field or selected option.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ProjectValue {
  pub(crate) id: String,
  pub(crate) name: String,
  pub(crate) kind: ProjectValueKind,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum ProjectValueKind {
  Text(String),
  Number(f64),
  Date(String),
  SingleSelect { id: String, name: String },
  MultiSelect { id: String, name: String },
  Iteration { id: String, name: String },
}

/// Cached issue metadata and optional Markdown description.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct IssueRecord {
  /// Repository owner/name stored in lowercase by IssueStore.
  pub(crate) repo: String,
  /// Repository-local issue number supplied by GitHub.
  pub(crate) number: u64,
  /// Remote issue title at the last cache update.
  pub(crate) title: String,
  /// Remote issue state.
  pub(crate) state: String,
  /// Remote issue URL.
  pub(crate) url: String,
  #[serde(default)]
  /// Optional remote creation timestamp.
  pub(crate) created_at: Option<String>,
  #[serde(default)]
  /// Optional remote last-update timestamp used to order issue records.
  pub(crate) updated_at: Option<String>,
  #[serde(default)]
  /// Optional remote issue body.
  pub(crate) body: Option<String>,
  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub(crate) metadata: Option<IssueMetadata>,
  #[serde(default)]
  /// Remote labels attached to the cached issue.
  pub(crate) labels: Vec<LabelRecord>,
}

/// Issue fields shown in lists, without the description.
#[derive(Clone, Debug, Serialize)]
pub(crate) struct IssueSummary {
  #[serde(skip_serializing_if = "Option::is_none")]
  pub(crate) metadata: Option<IssueMetadata>,
  /// Repository owner/name stored in lowercase by IssueStore.
  pub(crate) repo: String,
  /// Repository-local issue number supplied by GitHub.
  pub(crate) number: u64,
  /// Remote issue title at the last cache update.
  pub(crate) title: String,
  /// Remote issue state.
  pub(crate) state: String,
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
pub(crate) struct ClosedIssue {
  pub(crate) number: u64,
  pub(crate) updated_at: String,
}

/// One remote page and its cursor and high-water update.
#[derive(Clone, Debug, Default)]
pub(crate) struct PageInput {
  pub(crate) closed: Vec<ClosedIssue>,
  /// Issue records belonging to this page.
  pub(crate) issues: Vec<IssueRecord>,
  /// Remote cursor for the next history page.
  pub(crate) cursor: Option<String>,
  /// Whether the remote page has a successor.
  pub(crate) has_next_page: bool,
  /// Optional remote count for the selected history scope.
  pub(crate) total_count: Option<u64>,
  /// Whether this page completes the selected history.
  pub(crate) completed: bool,
  /// Optional newest remote update timestamp in this page.
  pub(crate) high_water: Option<String>,
  /// Optional timestamp of the completed remote check.
  pub(crate) checked_at: Option<i64>,
}

/// Persisted open and all synchronization progress for one repository.
#[derive(Clone, Debug, Default)]
pub(crate) struct RepoSyncState {
  /// Persisted cursor for open-issue history.
  pub(crate) open_cursor: Option<String>,
  /// Persisted cursor for all-issue history.
  pub(crate) all_cursor: Option<String>,
  /// Records committed with the open history cursor.
  pub(crate) open_fetched: Option<usize>,
  /// Records committed with the all-issue history cursor.
  pub(crate) all_fetched: Option<usize>,
  /// Whether initial open-issue history completed.
  pub(crate) open_historical_complete: bool,
  /// Whether initial all-issue history completed.
  pub(crate) all_historical_complete: bool,
  /// Newest remote update timestamp from open-issue sync.
  pub(crate) open_high_water: Option<String>,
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
pub(crate) struct OpenIssue {
  pub(crate) number: u64,
  pub(crate) title: String,
  /// Label names separated by spaces, absent for an unlabeled issue.
  pub(crate) labels: Option<String>,
}

/// Normalized issue content shared by remote reads and the detail cache.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct IssueDetail {
  pub(crate) kind: String,
  /// Only body edits count. GitHub also changes updatedAt for metadata and
  /// replies.
  #[serde(default)]
  pub(crate) body_edited: bool,
  pub(crate) node_id: String,
  pub(crate) repo: String,
  pub(crate) number: u64,
  pub(crate) title: String,
  pub(crate) body: String,
  pub(crate) url: String,
  pub(crate) state: String,
  pub(crate) author: String,
  pub(crate) created_at: String,
  pub(crate) updated_at: String,
  pub(crate) labels: Vec<String>,
  pub(crate) assignees: Vec<String>,
  pub(crate) milestone: String,
  pub(crate) projects: Vec<String>,
  pub(crate) comments_count: usize,
  pub(crate) comments: Vec<ConversationComment>,
  pub(crate) subscription: String,
  pub(crate) is_draft: bool,
}

/// Remote issue conversation content with a source URL for navigation.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct ConversationComment {
  /// REST comment ID when GitHub confirms the viewer wrote this message.
  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub(crate) editable_id: Option<u64>,
  pub(crate) body: String,
  pub(crate) author: String,
  pub(crate) created_at: String,
  pub(crate) updated_at: String,
  pub(crate) url: String,
}
