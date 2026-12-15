//! Page repository notifications and execute explicit picker actions.

use crate::error::{Context, GithubError, Result, ensure};
use crate::model::GithubRepositoryId;
use crate::recovery::{RecoveryPhase, RecoveryResource, RecoveryResourceKind};
use crate::remote::RemoteFailure;
use crate::review_mutation::{GithubReviewWriteRemote, ReviewMutation, ReviewMutationRequest};
use crate::service::GithubService;
use serde::{Deserialize, Serialize};
use std::{
    collections::HashSet, future::Future, num::NonZeroU64, path::PathBuf, pin::Pin, sync::Arc,
};

/// GitHub's page size before filtering unsupported subjects.
pub const NOTIFICATION_PAGE_SIZE: usize = 100;

/// An action requested by the user or a visible row's comment count read.
#[derive(Clone, Copy, Debug, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum NotificationAction {
    /// Read the issue conversation count without changing thread state.
    Count,
    /// Mark the notification read.
    Read,
    /// Move the notification to Done.
    Done,
    /// Delete the conversation subscription.
    Unsubscribe,
}

/// Supported picker tabs, using GitHub's spelling.
#[derive(Clone, Copy, Debug, Serialize, PartialEq, Eq)]
pub enum NotificationKind {
    /// A GitHub issue.
    Issue,
    /// A GitHub pull request.
    PullRequest,
}

/// Read the inbox and subject counts through the same host as the mutation queue.
pub trait GithubNotificationRemote: GithubReviewWriteRemote {
    /// Read the comment count of one numbered issue or pull request.
    fn notification_count(
        &self,
        repository: GithubRepositoryId,
        number: NonZeroU64,
    ) -> Pin<Box<dyn Future<Output = Result<u64, RemoteFailure>> + Send + '_>>;

    /// Read one participating page from GitHub.
    fn notification_page(
        &self,
        request: NotificationReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<NotificationPage, RemoteFailure>> + Send + '_>>;
}

/// A notification thread ID is distinct from the issue or pull request number.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct NotificationActionParams {
    /// Workspace for shared request admission.
    pub directory: PathBuf,
    /// Target repository checked before every write.
    pub repository: GithubRepositoryId,
    /// Canonical decimal thread ID, kept as text across the Lua boundary.
    pub id: String,
    /// Requested operation.
    pub action: NotificationAction,
    /// Subject number supplied only for the count read.
    pub number: Option<NonZeroU64>,
}

/// Successful writes have no additional result fields.
#[derive(Debug, Serialize)]
pub struct NotificationActionResult {
    /// Conversation comment count for a count request.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub comments: Option<u64>,
}

/// One page of notifications in the repository inbox or archive.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct NotificationReadRequest {
    /// Selected repository.
    pub repository: GithubRepositoryId,
    /// Select Done threads instead of the inbox.
    pub archived: bool,
    /// One-based REST page, starting at one when omitted.
    pub cursor: Option<std::num::NonZeroU32>,
}

impl NotificationReadRequest {
    /// Include read threads while keeping inbox and archive disjoint.
    pub fn endpoint(&self) -> String {
        format!(
            "repos/{}/notifications?all=true&is_done={}&participating=true&per_page={NOTIFICATION_PAGE_SIZE}&page={}",
            self.repository.repository_name(),
            self.archived,
            self.cursor.map_or(1, std::num::NonZeroU32::get)
        )
    }
}

/// A numbered issue or PR notification from the selected repository.
#[derive(Clone, Debug, Serialize, PartialEq, Eq)]
pub struct NotificationRecord {
    /// Canonical decimal thread identity.
    pub id: String,
    /// Subject repository.
    pub repository: GithubRepositoryId,
    /// Subject title.
    pub title: String,
    /// Subject kind for picker tab selection.
    pub kind: NotificationKind,
    /// GitHub's read state before local overrides.
    pub unread: bool,
    /// Reason for the notification.
    pub reason: String,
    /// Most recent notification timestamp.
    pub updated_at: String,
    /// Issue or PR number.
    pub number: u64,
    /// Validated URL for the selected subject.
    pub browser_url: String,
}

/// A filtered page may be empty while further pages exist.
#[derive(Clone, Debug, Serialize)]
pub struct NotificationPage {
    /// Supported notifications in remote order.
    pub record: Vec<NotificationRecord>,
    /// Next page to request.
    pub next_cursor: Option<u32>,
    /// Whether GitHub supplied a final page.
    pub complete: bool,
}

#[derive(Deserialize)]
struct Notification {
    id: String,
    repository: Repository,
    subject: Subject,
    unread: bool,
    reason: String,
    updated_at: String,
}

#[derive(Deserialize)]
struct Repository {
    full_name: String,
}

#[derive(Deserialize)]
struct Subject {
    title: String,
    #[serde(rename = "type")]
    kind: String,
    url: Option<String>,
}

impl GithubService {
    /// Run a count read or an explicit mutation under shared admission.
    pub async fn notification_action(
        &self,
        remote: Arc<dyn GithubNotificationRemote>,
        params: NotificationActionParams,
    ) -> Result<NotificationActionResult> {
        let NotificationActionParams {
            directory,
            repository,
            id,
            action,
            number,
        } = params;
        let thread = thread_id(&id)?;
        let mutation = match action {
            NotificationAction::Count => {
                let number = number.context("notification count requires a subject number")?;
                let comments = self
                    .run_remote(directory, "notification count", move |_| async move {
                        remote
                            .notification_count(repository, number)
                            .await
                            .map_err(GithubError::from)
                    })
                    .await?;
                return Ok(NotificationActionResult {
                    comments: Some(comments),
                });
            }
            NotificationAction::Read => ReviewMutation::NotificationRead,
            NotificationAction::Done => ReviewMutation::NotificationDone,
            NotificationAction::Unsubscribe => ReviewMutation::NotificationUnsubscribe,
        };
        ensure!(
            number.is_none(),
            "notification writes use only the thread ID"
        );
        let resource = RecoveryResource {
            repository: repository.clone(),
            kind: RecoveryResourceKind::Notification,
            number: thread,
        };
        let actor_remote = Arc::clone(&remote);
        let actor = self
            .run_remote(directory, "notification actor", move |_| async move {
                actor_remote
                    .read_actor(repository)
                    .await
                    .map_err(GithubError::from)
            })
            .await?;
        let request = ReviewMutationRequest {
            resource,
            operation_id: uuid::Uuid::new_v4().to_string(),
            actor_node_id: actor.node_id,
            parent_node_id: None,
            edit_sequence: None,
            draft_target: None,
            mutation,
        };
        let record = self.review_mutation(remote, request).await?;
        let failure = match record.state {
            RecoveryPhase::Confirmed { .. } => None,
            RecoveryPhase::Rejected { diagnostic } => Some(diagnostic),
            RecoveryPhase::OutcomeUnknown { diagnostic } => {
                return Err(GithubError::Invalid(format!(
                    "Notification {id} outcome unknown: {diagnostic}"
                )));
            }
            RecoveryPhase::Prepared
            | RecoveryPhase::DispatchPossible
            | RecoveryPhase::UserLinked { .. }
            | RecoveryPhase::UserClosedUnknown { .. } => {
                return Err(GithubError::Invalid(
                    "Unexpected notification write outcome".into(),
                ));
            }
        };
        self.recovery_acknowledge(record.resource, record.capture.operation_id)
            .await?;
        if let Some(diagnostic) = failure {
            return Err(GithubError::Invalid(diagnostic));
        }
        Ok(NotificationActionResult { comments: None })
    }

    /// Read one participating page with shared remote job admission.
    pub async fn notification_page(
        &self,
        directory: PathBuf,
        remote: Arc<dyn GithubNotificationRemote>,
        request: NotificationReadRequest,
    ) -> Result<NotificationPage> {
        self.run_remote(directory, "notification read", move |_| async move {
            remote
                .notification_page(request)
                .await
                .map_err(GithubError::from)
        })
        .await
    }
}

/// Use the raw page length for pagination even when every subject is filtered out.
pub fn decode_page(bytes: &[u8], request: &NotificationReadRequest) -> Result<NotificationPage> {
    let raw: Vec<Notification> = serde_json::from_slice(bytes)?;
    let next_cursor = if raw.len() >= NOTIFICATION_PAGE_SIZE {
        Some(
            request
                .cursor
                .map_or(1, std::num::NonZeroU32::get)
                .checked_add(1)
                .context("notification cursor overflow")?,
        )
    } else {
        None
    };
    let mut identity = HashSet::new();
    let mut record = Vec::with_capacity(raw.len());
    for raw in raw {
        let (kind, browser) = match raw.subject.kind.as_str() {
            "Issue" => (NotificationKind::Issue, "issues"),
            "PullRequest" => (NotificationKind::PullRequest, "pull"),
            _ => continue,
        };
        let repository = &request.repository;
        ensure!(
            raw.repository
                .full_name
                .eq_ignore_ascii_case(&repository.repository_name()),
            "notification belongs to another repository"
        );
        ensure!(
            identity.insert(thread_id(&raw.id)?),
            "notification page repeats an identity"
        );
        let Some(url) = raw.subject.url else { continue };
        let route = validate_endpoint(&url, repository)?.context("missing notification route")?;
        let number = route
            .strip_prefix(&format!("repos/{}/", repository.repository_name()))
            .and_then(|suffix| suffix.split_once('/'))
            .filter(|(path, _)| {
                *path == "issues" || (kind == NotificationKind::PullRequest && *path == "pulls")
            })
            .map(|(_, value)| value)
            .and_then(|value| value.parse::<NonZeroU64>().ok())
            .context("notification subject does not match its kind or number")?
            .get();
        for field in [&raw.subject.title, &raw.reason, &raw.updated_at] {
            ensure!(!field.contains('\0'), "notification text contains NUL");
        }
        record.push(NotificationRecord {
            id: raw.id,
            repository: repository.clone(),
            title: raw.subject.title,
            kind,
            unread: raw.unread,
            reason: raw.reason,
            updated_at: raw.updated_at,
            number,
            browser_url: format!(
                "https://{}/{}/{browser}/{number}",
                repository.hostname(),
                repository.repository_name()
            ),
        });
    }
    Ok(NotificationPage {
        complete: next_cursor.is_none(),
        record,
        next_cursor,
    })
}

/// Reject signs, zero and aliases before admitting a thread mutation.
fn thread_id(value: &str) -> Result<u64> {
    let id = value
        .parse::<NonZeroU64>()
        .ok()
        .context("notification identity is invalid")?;
    ensure!(
        id.to_string() == value,
        "notification identity is not canonical decimal"
    );
    Ok(id.get())
}

/// Validate the host and repository before using a notification route.
fn validate_endpoint(value: &str, repository: &GithubRepositoryId) -> Result<Option<String>> {
    if value.is_empty() {
        return Ok(None);
    }
    let prefix = crate::remote::rest_prefix(repository.hostname());
    let route = value
        .strip_prefix(&prefix)
        .context("notification endpoint belongs to another host")?;
    let repository_prefix = format!("repos/{}/", repository.repository_name());
    ensure!(
        route.len() <= 2048
            && route
                .get(..repository_prefix.len())
                .is_some_and(|prefix| prefix.eq_ignore_ascii_case(&repository_prefix))
            && route.split('/').all(|part| {
                !part.is_empty()
                    && part != "."
                    && part != ".."
                    && part.bytes().all(|byte| {
                        byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.')
                    })
            }),
        "notification endpoint escapes its repository"
    );
    Ok(Some(format!(
        "{}{}",
        repository_prefix,
        &route[repository_prefix.len()..]
    )))
}
