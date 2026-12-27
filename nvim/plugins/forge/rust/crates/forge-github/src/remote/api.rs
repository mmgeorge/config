use std::future::Future;
use std::num::NonZeroU64;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use crate::error::{Context, GithubError, Result, ensure};
use reqwest::header::{ACCEPT, AUTHORIZATION, CONTENT_TYPE, HeaderMap, LINK, USER_AGENT};
use reqwest::{Method, StatusCode};
use serde::{Deserialize, Serialize};
use tokio::sync::Semaphore;

use super::{
    GithubRemote, IssueDetailRequest, IssuePage, IssuePageRequest, RemoteError, RemoteFailureKind,
};
use crate::comment::{CommentState, CommentTarget};
use crate::notification::{GithubNotificationRemote, NotificationChange, NotificationPage, NotificationReadRequest};
use crate::remote::{ChoiceField, ConversationHead};
use creation::CreationContext;
use projects::Projects;
use upload_image::UploadedImage;
use crate::error::RequestNotSentError;
use crate::model::{GithubRepositoryId, IssueDetail};
use crate::pull_request::{PullRequestState, PullRequestTarget};
use crate::review_api::{ReviewPage, ReviewReadRequest};
use crate::review_mutation::{ReviewMutation, ReviewMutationOutcome, ReviewMutationRequest};

mod actor;
mod choices;
mod comment;
mod creation;
mod detail;
mod header;
mod index;
mod notification;
pub(crate) mod project_change;
pub mod projects;
mod pull_request;
mod review;
mod review_mutation;
pub use review_mutation::ReviewReceipt;
mod token;
mod upload_image;
mod users;

use token::TokenStore;

const MAX_DIAGNOSTIC_BYTES: usize = 64 * 1024;
const MAX_CONCURRENT_REQUESTS: u32 = 4;
const REQUEST_TIMEOUT: Duration = Duration::from_secs(120);
const DEFAULT_ACCEPT: &str = "application/vnd.github+json";

/// Sends GitHub REST and GraphQL requests over one pooled HTTPS client.
///
/// At most four requests run at once across all checkouts and hosts. Each request carries the
/// token `gh auth token` reports for its host; `gh` is never launched per request. Dropping a
/// request future cancels it, so admission never outlives its caller. A request whose bytes may
/// have reached GitHub fails as sent, and mutation callers treat that failure as uncertain.
pub struct GithubClient {
    http: reqwest::Client,
    admission: Semaphore,
    closed: AtomicBool,
    tokens: TokenStore,
}

/// Reports whether a transport error proves its request never reached GitHub.
pub(super) fn request_not_sent(error: &GithubError) -> bool {
    error.request_not_sent_kind().is_some()
}

enum ApiEndpoint {
    Graphql,
    Rest(String),
    Attachment(reqwest::Url),
}

/// One GitHub request with explicit host routing.
pub(super) struct ApiRequest {
    hostname: String,
    method: Method,
    endpoint: ApiEndpoint,
    body: Option<Vec<u8>>,
}

#[derive(Serialize)]
struct GraphQuery<'a, Variables> {
    query: &'a str,
    variables: Variables,
}

#[derive(Serialize)]
struct MutationVariables<Input> {
    input: Input,
}

#[derive(Serialize)]
struct NodeVariables<'a> {
    id: &'a str,
}

impl ApiRequest {
    /// Posts one GraphQL document with its variables.
    pub(super) fn graphql(hostname: &str, payload: &impl Serialize) -> Self {
        Self {
            hostname: hostname.into(),
            method: Method::POST,
            endpoint: ApiEndpoint::Graphql,
            body: Some(serde_json::to_vec(payload).expect("serialize GraphQL request")),
        }
    }

    /// Reads one REST route, relative to the host's API root, such as `repos/owner/name/pulls/1`.
    pub(super) fn get(hostname: &str, route: impl Into<String>) -> Self {
        Self {
            hostname: hostname.into(),
            method: Method::GET,
            endpoint: ApiEndpoint::Rest(route.into()),
            body: None,
        }
    }

    pub(super) fn with_method(mut self, method: Method) -> Self {
        self.method = method;
        self
    }

    pub(super) fn with_json(mut self, body: &impl Serialize) -> Self {
        self.body = Some(serde_json::to_vec(body).expect("serialize GitHub REST request"));
        self
    }

    fn url(&self) -> String {
        match &self.endpoint {
            ApiEndpoint::Graphql => graphql_url(&self.hostname),
            ApiEndpoint::Attachment(url) => url.to_string(),
            ApiEndpoint::Rest(route) => {
                format!(
                    "{}{}",
                    rest_prefix(&self.hostname),
                    route.trim_start_matches('/')
                )
            }
        }
    }
}

/// Returns the REST API root for a GitHub host, ending in `/`.
pub(crate) fn rest_prefix(hostname: &str) -> String {
    if hostname == "github.com" {
        "https://api.github.com/".to_owned()
    } else {
        format!("https://{hostname}/api/v3/")
    }
}

fn graphql_url(hostname: &str) -> String {
    if hostname == "github.com" {
        "https://api.github.com/graphql".to_owned()
    } else {
        format!("https://{hostname}/api/graphql")
    }
}

/// The client error GitHub answered with instead of acting on the request.
#[derive(Debug, thiserror::Error)]
#[error("GitHub refused the request with HTTP {0}")]
struct RequestRefusedError(StatusCode);

/// Report whether GitHub answered this request with a definite refusal.
pub(super) fn request_refused(error: &RemoteError) -> bool {
    error
        .source
        .as_deref()
        .is_some_and(|source| source.is::<RequestRefusedError>())
}

/// A complete GitHub response, including failures, for its decoder to classify.
pub(super) struct ApiResponse {
    status: StatusCode,
    headers: HeaderMap,
    graphql: bool,
    body: Vec<u8>,
}

impl ApiResponse {
    /// Returns the body of a successful response.
    ///
    /// A non-success status, or a GraphQL response that reports errors, becomes a classified
    /// failure that keeps GitHub's diagnostic text.
    pub(super) fn into_success(self) -> std::result::Result<Vec<u8>, RemoteError> {
        let graph_failure = if self.graphql {
            serde_json::from_slice::<GraphFailures>(&self.body)
                .map(|response| response.errors)
                .unwrap_or_default()
        } else {
            Vec::new()
        };
        if self.status.is_success() && graph_failure.is_empty() {
            return Ok(self.body);
        }
        let mut message = if self.status.is_success() {
            String::from("GitHub GraphQL returned errors:")
        } else {
            diagnostic(&format!("GitHub returned HTTP {}", self.status))
        };
        if graph_failure.is_empty() {
            append_diagnostic(&mut message, "\n");
            append_diagnostic(&mut message, &String::from_utf8_lossy(&self.body));
        } else {
            append_graph_failures(&mut message, &graph_failure);
        }
        let refused = self.status.is_client_error() && self.status != StatusCode::REQUEST_TIMEOUT;
        Err(RemoteError {
            source: refused.then(|| -> std::sync::Arc<dyn std::error::Error + Send + Sync> {
                std::sync::Arc::new(RequestRefusedError(self.status))
            }),
            kind: classify_failure(self.status, &self.headers, &graph_failure),
            message,
        })
    }

    /// Decodes a successful JSON body.
    pub(super) fn into_json<Decoded: serde::de::DeserializeOwned>(
        self,
    ) -> std::result::Result<Decoded, RemoteError> {
        serde_json::from_slice(&self.into_success()?).map_err(|failure| RemoteError {
            kind: RemoteFailureKind::InvalidResponse,
            message: diagnostic(&format!("GitHub returned invalid JSON: {failure}")),
            source: Some(std::sync::Arc::new(failure)),
        })
    }
}

#[derive(Deserialize)]
struct GraphFailures {
    #[serde(default)]
    errors: Vec<GraphFailure>,
}

#[derive(Deserialize)]
struct GraphResponse<Data> {
    data: Option<Data>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct GraphPageInfo {
    has_next_page: bool,
    end_cursor: Option<String>,
}

#[derive(Deserialize)]
struct GraphFailure {
    message: String,
    #[serde(rename = "type")]
    kind: Option<String>,
}

impl GithubClient {
    /// Builds the HTTPS client without reading credentials or contacting GitHub.
    pub fn new(gh_executable: PathBuf) -> Result<Self> {
        ensure!(
            !gh_executable.as_os_str().is_empty(),
            "gh executable must not be empty"
        );
        let http = reqwest::Client::builder()
            .redirect(reqwest::redirect::Policy::custom(|attempt| {
                if attempt.previous().first().and_then(reqwest::Url::host_str)
                    == Some("uploads.github.com")
                {
                    attempt.stop()
                } else {
                    reqwest::redirect::Policy::default().redirect(attempt)
                }
            }))
            .timeout(REQUEST_TIMEOUT)
            .build()
            .context("build GitHub HTTP client")?;
        Ok(Self {
            http,
            admission: Semaphore::new(MAX_CONCURRENT_REQUESTS as usize),
            closed: AtomicBool::new(false),
            tokens: TokenStore::new(gh_executable),
        })
    }

    /// Rejects new requests and waits for admitted requests to finish until the deadline.
    pub async fn shutdown(&self, deadline: Duration) -> Result<()> {
        self.closed.store(true, Ordering::SeqCst);
        let drained = tokio::time::timeout(
            deadline,
            self.admission.acquire_many(MAX_CONCURRENT_REQUESTS),
        )
        .await;
        ensure!(
            matches!(drained, Ok(Ok(_))),
            "{} GitHub requests were still running at shutdown",
            MAX_CONCURRENT_REQUESTS as usize - self.admission.available_permits()
        );
        Ok(())
    }

    /// Sends one request and decodes its response.
    ///
    /// The outer error reports a transport failure. It is a [`RequestNotSentError`] only when the
    /// request provably never reached GitHub. The inner result is the decoder's verdict on a
    /// complete response.
    pub(super) async fn send<Response>(
        &self,
        request: ApiRequest,
        decode: impl FnOnce(ApiResponse) -> std::result::Result<Response, RemoteError>,
    ) -> Result<std::result::Result<Response, RemoteError>> {
        let _permit = self.admit().await?;
        Ok(decode(self.exchange(&request, request.url()).await?))
    }

    /// Follow REST pagination under one admission permit and decode each page at the HTTP boundary.
    async fn pages<Page: serde::de::DeserializeOwned>(
        &self,
        request: ApiRequest,
    ) -> Result<std::result::Result<Vec<Page>, RemoteError>> {
        let _permit = self.admit().await?;
        let api_root = rest_prefix(&request.hostname);
        let mut pages = Vec::new();
        let mut url = request.url();
        loop {
            let response = self.exchange(&request, url).await?;
            let next = next_page(&response.headers);
            if !response.status.is_success() || !response.body.is_empty() {
                match response.into_json() {
                    Ok(page) => pages.push(page),
                    Err(failure) => return Ok(Err(failure)),
                }
            }
            let Some(next) = next else {
                return Ok(Ok(pages));
            };
            ensure!(
                next.starts_with(&api_root),
                "GitHub pagination left the API host: {next}"
            );
            url = next;
        }
    }

    async fn admit(&self) -> Result<tokio::sync::SemaphorePermit<'_>> {
        let not_sent = RequestNotSentError::new;
        if self.closed.load(Ordering::SeqCst) {
            return Err(not_sent(
                RemoteFailureKind::Busy,
                "GitHub client is shutting down".into(),
            )
            .into());
        }
        Ok(self.admission.acquire().await.map_err(|_| {
            not_sent(
                RemoteFailureKind::Busy,
                "GitHub client is shutting down".into(),
            )
        })?)
    }

    /// Sends one HTTP exchange, refreshing a rejected token once.
    ///
    /// GitHub answers 401 before acting on a request, so the single retry is safe for writes.
    async fn exchange(&self, request: &ApiRequest, url: String) -> Result<ApiResponse> {
        let mut refreshed = false;
        loop {
            let token = self.tokens.token(&request.hostname).await?;
            let mut builder = self
                .http
                .request(request.method.clone(), &url)
                .header(USER_AGENT, "forge")
                .header(ACCEPT, DEFAULT_ACCEPT)
                .header("X-GitHub-Api-Version", "2022-11-28")
                .header(AUTHORIZATION, format!("Bearer {token}"));
            if let Some(body) = &request.body {
                let content_type = match request.endpoint {
                    ApiEndpoint::Attachment(_) => "application/octet-stream",
                    _ => "application/json",
                };
                builder = builder
                    .header(CONTENT_TYPE, content_type)
                    .body(body.clone());
            }
            let response = match builder.send().await {
                Ok(response) => response,
                Err(failure) if failure.is_connect() || failure.is_builder() => {
                    return Err(RequestNotSentError {
                        kind: RemoteFailureKind::Transport,
                        message: diagnostic(&format!("GitHub request was not sent: {failure}")),
                    }
                    .into());
                }
                Err(failure) => {
                    return Err(GithubError::from(failure).context("GitHub request failed"));
                }
            };
            if response.status() == StatusCode::UNAUTHORIZED && !refreshed {
                self.tokens.invalidate(&request.hostname, &token).await;
                refreshed = true;
                continue;
            }
            let status = response.status();
            let headers = response.headers().clone();
            let body = response
                .bytes()
                .await
                .context("read GitHub response body")?
                .to_vec();
            return Ok(ApiResponse {
                status,
                headers,
                graphql: matches!(request.endpoint, ApiEndpoint::Graphql),
                body,
            });
        }
    }

    /// Upload a dropped file to github.com only if its SHA-256 still matches the drop.
    pub async fn upload_image(
        &self,
        repository: &GithubRepositoryId,
        path: PathBuf,
        digest: String,
    ) -> Result<UploadedImage> {
        ensure!(
            repository.hostname() == "github.com",
            "image uploads require github.com"
        );
        upload_image::upload(self, repository, path, digest).await
    }

    /// Load memberships, including closed projects, and the repository and owner catalogs.
    /// Credentials without project scope can still identify the issue or PR.
    pub async fn projects(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
    ) -> Result<Projects, RemoteError> {
        projects::read_projects(self, repository, number, projects::ProjectRead::Picker)
            .await
    }

    /// Read the latest top-level comment directly from GitHub, bypassing document caches.
    /// Missing or inconsistent identities fail the read even if the conversation looks empty.
    pub async fn conversation_head(
        &self,
        repository: &GithubRepositoryId,
        number: u64,
    ) -> Result<ConversationHead, RemoteError> {
        if number == 0 || i32::try_from(number).is_err() {
            return Err(detail::invalid_response(
                "Invalid GitHub issue or pull request number",
            ));
        }
        detail::read_conversation_head(self, repository, number).await
    }

    /// Captures the repository, branch, and head commit that a new pull request starts from.
    pub async fn creation_context(&self, directory: PathBuf) -> Result<CreationContext> {
        let checkout = std::path::absolute(directory)?;
        creation::resolve_checkout(self, checkout).await
    }

    /// Read every page before delivering unescaped values in GitHub's order.
    ///
    /// Reviewer choices list logins followed by owner/team slugs. Team discovery
    /// needs additional permissions, so an unavailable team list leaves user choices intact.
    pub async fn header_choices(
        &self,
        repository: &GithubRepositoryId,
        field: ChoiceField,
    ) -> Result<Vec<String>, RemoteError> {
        let collection = match field {
            ChoiceField::Assignees => "assignees?per_page=100",
            ChoiceField::Reviewers => "collaborators?affiliation=all&per_page=100",
            ChoiceField::Labels => "labels?per_page=100",
            ChoiceField::Milestone => "milestones?state=open&per_page=100",
            ChoiceField::Base => "branches?per_page=100",
        };
        choices::read_collection(self, repository, field, collection).await
    }
}

fn next_page(headers: &HeaderMap) -> Option<String> {
    let link = headers.get(LINK)?.to_str().ok()?;
    link.split(',').find_map(|entry| {
        let (target, parameters) = entry.split_once(';')?;
        parameters
            .split(';')
            .any(|parameter| parameter.trim() == "rel=\"next\"")
            .then(|| {
                target
                    .trim()
                    .trim_start_matches('<')
                    .trim_end_matches('>')
                    .to_owned()
            })
    })
}

impl GithubNotificationRemote for GithubClient {
    fn notification_count(
        &self,
        repository: GithubRepositoryId,
        number: NonZeroU64,
    ) -> Pin<Box<dyn Future<Output = Result<u64, RemoteError>> + Send + '_>> {
        Box::pin(notification::notification_count(self, repository, number))
    }

    fn notification_page(
        &self,
        request: NotificationReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<NotificationPage, RemoteError>> + Send + '_>> {
        Box::pin(notification::notification_page(self, request))
    }

    fn change_notification(
        &self,
        repository: GithubRepositoryId,
        thread: u64,
        change: NotificationChange,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(notification::change_notification_at(self, repository, thread, change))
    }
}

impl GithubRemote for GithubClient {
    fn read_header(
        &self,
        repository: crate::model::GithubRepositoryId,
        number: u64,
        node_id: Option<String>,
    ) -> Pin<Box<dyn Future<Output = Result<crate::header::HeaderValues, RemoteError>> + Send + '_>>
    {
        Box::pin(async move {
            header::read_header_at(self, &repository, number, node_id.as_deref())
                .await
                .map(|header| header.values())
        })
    }

    fn validate_header(
        &self,
        repository: crate::model::GithubRepositoryId,
        number: u64,
        edit: crate::header::HeaderEdit,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(async move {
            header::prepare_header(self, &repository, number, &edit, None)
                .await
                .map(|_| ())
        })
    }

    fn read_actor(
        &self,
        repository: crate::model::GithubRepositoryId,
    ) -> Pin<
        Box<dyn Future<Output = std::result::Result<super::RemoteActor, RemoteError>> + Send + '_>,
    > {
        Box::pin(actor::read_actor_at(self, repository))
    }

    fn read_pull_request(
        &self,
        target: PullRequestTarget,
    ) -> Pin<Box<dyn Future<Output = std::result::Result<PullRequestState, RemoteError>> + Send + '_>>
    {
        Box::pin(pull_request::read_pr(self, target))
    }

    fn read_repository_users(
        &self,
        repository: crate::model::GithubRepositoryId,
    ) -> Pin<
        Box<
            dyn Future<Output = std::result::Result<crate::metadata::RepositoryUsers, RemoteError>>
                + Send
                + '_,
        >,
    > {
        Box::pin(users::read_users(self, repository))
    }

    fn read_issues(
        &self,
        request: IssuePageRequest,
    ) -> Pin<Box<dyn Future<Output = std::result::Result<IssuePage, RemoteError>> + Send + '_>>
    {
        Box::pin(async move { remote_result(index::read_page(self, request).await) })
    }

    fn read_issue_detail(
        &self,
        request: IssueDetailRequest,
    ) -> Pin<Box<dyn Future<Output = std::result::Result<IssueDetail, RemoteError>> + Send + '_>>
    {
        Box::pin(async move { remote_result(detail::read_detail(self, request).await) })
    }

    fn read_comment(
        &self,
        target: CommentTarget,
    ) -> Pin<
        Box<
            dyn Future<Output = std::result::Result<Option<CommentState>, RemoteError>> + Send + '_,
        >,
    > {
        Box::pin(comment::read_comment_at(self, target))
    }

    fn read_review(
        &self,
        request: ReviewReadRequest,
    ) -> Pin<Box<dyn Future<Output = std::result::Result<ReviewPage, RemoteError>> + Send + '_>>
    {
        Box::pin(review::read_review_at(self, request))
    }

    fn plan_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<
        Box<dyn Future<Output = std::result::Result<Vec<ReviewMutation>, RemoteError>> + Send + '_>,
    > {
        Box::pin(review_mutation::plan_review_write_at(self, request))
    }

    fn read_review_write_result(
        &self,
        request: ReviewMutationRequest,
        remote_id: u64,
    ) -> Pin<Box<dyn Future<Output = std::result::Result<ReviewReceipt, RemoteError>> + Send + '_>>
    {
        Box::pin(review_mutation::read_review_write_result_at(self, request, remote_id))
    }

    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = std::result::Result<(), RemoteError>> + Send + '_>> {
        Box::pin(review_mutation::validate_review_write_at(self, request))
    }

    fn mutate_review(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = ReviewMutationOutcome> + Send + '_>> {
        Box::pin(review_mutation::mutate_review_at(self, request))
    }
}

/// Converts a transport failure into a remote failure, keeping the not-sent failure's category.
fn remote_result<Response>(
    result: Result<std::result::Result<Response, RemoteError>>,
) -> std::result::Result<Response, RemoteError> {
    result.unwrap_or_else(|failure| {
        Err(RemoteError {
            kind: failure
                .request_not_sent_kind()
                .unwrap_or(RemoteFailureKind::Transport),
            message: diagnostic(&format!("{failure:#}")),
            source: Some(std::sync::Arc::new(failure)),
        })
    })
}

fn append_graph_failures(message: &mut String, failure: &[GraphFailure]) {
    for failure in failure {
        if message.len() >= MAX_DIAGNOSTIC_BYTES {
            break;
        }
        append_diagnostic(message, "\n");
        append_diagnostic(message, failure.kind.as_deref().unwrap_or("GraphQL"));
        append_diagnostic(message, ": ");
        append_diagnostic(message, &failure.message);
    }
}

fn append_diagnostic(message: &mut String, addition: &str) {
    let suffix = "\n[diagnostic truncated]";
    if message.ends_with(suffix) {
        return;
    }
    if message.len() + addition.len() <= MAX_DIAGNOSTIC_BYTES {
        message.push_str(addition);
        return;
    }
    let prefix_limit = MAX_DIAGNOSTIC_BYTES - suffix.len();
    if message.len() > prefix_limit {
        let mut boundary = prefix_limit;
        while !message.is_char_boundary(boundary) {
            boundary -= 1;
        }
        message.truncate(boundary);
    }
    let mut boundary = addition.len().min(prefix_limit - message.len());
    while !addition.is_char_boundary(boundary) {
        boundary -= 1;
    }
    message.push_str(&addition[..boundary]);
    message.push_str(suffix);
}

/// Classifies a failed response from GitHub's documented status codes, rate-limit headers, and
/// GraphQL error types.
fn classify_failure(
    status: StatusCode,
    headers: &HeaderMap,
    graph_failure: &[GraphFailure],
) -> RemoteFailureKind {
    let graph_kind = |kind: &str| {
        graph_failure
            .iter()
            .any(|failure| failure.kind.as_deref() == Some(kind))
    };
    let rate_exhausted = headers
        .get("x-ratelimit-remaining")
        .and_then(|value| value.to_str().ok())
        == Some("0")
        || headers.contains_key("retry-after");
    if status == StatusCode::TOO_MANY_REQUESTS
        || (status == StatusCode::FORBIDDEN && rate_exhausted)
        || graph_kind("RATE_LIMITED")
    {
        RemoteFailureKind::RateLimited
    } else if status == StatusCode::UNAUTHORIZED {
        RemoteFailureKind::Unauthorized
    } else if status == StatusCode::NOT_FOUND || graph_kind("NOT_FOUND") {
        RemoteFailureKind::NotFound
    } else {
        RemoteFailureKind::Transport
    }
}

fn diagnostic(message: &str) -> String {
    if message.len() <= MAX_DIAGNOSTIC_BYTES {
        return message.into();
    }
    let suffix = "\n[diagnostic truncated]";
    let mut boundary = MAX_DIAGNOSTIC_BYTES - suffix.len();
    while !message.is_char_boundary(boundary) {
        boundary -= 1;
    }
    format!("{}{suffix}", &message[..boundary])
}
