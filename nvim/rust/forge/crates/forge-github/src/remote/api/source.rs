use serde::{Deserialize, de::IgnoredAny};

use super::{ApiRequest, GithubClient, remote_result};
use crate::remote::{RemoteFailure, RemoteFailureKind};
use crate::review_source::{
    ReviewCommitDetail, ReviewCommitDetailRequest, ReviewCommitFile, ReviewComparison,
    ReviewComparisonRequest, ReviewSource, ReviewSourceRequest, valid_object_id,
};

const SOURCE_QUERY: &str = "query($owner:String!,$name:String!,$commit:String!,$expression:String!){repository(owner:$owner,name:$name){commit:object(expression:$commit){__typename oid} source:object(expression:$expression){__typename oid ... on Blob{byteSize}}}}";

#[derive(serde::Serialize)]
struct SourceVariables<'a> {
    owner: &'a str,
    name: &'a str,
    commit: &'a str,
    expression: String,
}

#[derive(Deserialize)]
struct ComparisonResponse {
    base_commit: Option<CommitIdentity>,
    merge_base_commit: Option<CommitIdentity>,
}

#[derive(Deserialize)]
struct CommitIdentity {
    sha: Option<String>,
}

#[derive(Deserialize)]
struct CommitPage {
    sha: Option<String>,
    parents: Option<Vec<CommitIdentity>>,
    commit: Option<CommitMessage>,
    files: Option<Vec<CommitFile>>,
}

#[derive(Deserialize)]
struct CommitMessage {
    message: Option<String>,
}

#[derive(Deserialize)]
struct CommitFile {
    filename: Option<String>,
    previous_filename: Option<String>,
    status: Option<String>,
    patch: Option<String>,
}

#[derive(Deserialize)]
struct SourceResponse {
    errors: Option<Vec<IgnoredAny>>,
    data: Option<SourceData>,
}

#[derive(Deserialize)]
struct SourceData {
    repository: Option<SourceRepository>,
}

#[derive(Deserialize)]
struct SourceRepository {
    commit: Option<GitObject>,
    #[serde(default)]
    source: SourceLookup,
}

/// GitHub returns null for a missing path. An omitted selection is a broken response.
#[derive(Default, Deserialize)]
#[serde(untagged)]
enum SourceLookup {
    #[default]
    #[serde(skip)]
    Omitted,
    Missing,
    Found(GitObject),
}

#[derive(Deserialize)]
struct GitObject {
    #[serde(rename = "__typename")]
    kind: Option<String>,
    oid: Option<String>,
    #[serde(rename = "byteSize")]
    byte_size: Option<u64>,
}

impl GithubClient {
    pub(super) async fn read_commit_detail_at(
        &self,
        request: ReviewCommitDetailRequest,
    ) -> Result<ReviewCommitDetail, RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()))?;
        let api_request = ApiRequest::get(
            request.repository.hostname(),
            format!(
                "repos/{}/commits/{}",
                request.repository.repository_name(),
                request.commit
            ),
        )
        .all_pages();
        remote_result(
            self.send(api_request, move |response| {
                decode_commit_pages(response.into_json()?, &request.commit)
            })
            .await,
        )
    }

    pub(super) async fn read_source_at(
        &self,
        request: ReviewSourceRequest,
    ) -> Result<ReviewSource, RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()))?;
        let repository_name = request.repository.repository_name();
        let (owner, name) = repository_name
            .split_once('/')
            .ok_or_else(|| invalid("repository omits owner"))?;
        let payload = super::GraphQuery {
            query: SOURCE_QUERY,
            variables: SourceVariables {
                owner,
                name,
                commit: &request.commit,
                expression: format!("{}:{}", request.commit, request.path),
            },
        };
        let commit = request.commit.clone();
        let identity = remote_result(
            self.send(
                ApiRequest::graphql(request.repository.hostname(), &payload),
                move |response| decode_identity(response.into_json()?, &commit),
            )
            .await,
        )?;
        let Some((blob, size)) = identity else {
            return Ok(ReviewSource {
                request,
                blob: None,
                bytes: Vec::new(),
            });
        };
        let api_request = ApiRequest::get(
            request.repository.hostname(),
            format!(
                "repos/{}/git/blobs/{blob}",
                request.repository.repository_name()
            ),
        )
        .with_accept("application/vnd.github.raw+json");
        let bytes = remote_result(
            self.send(api_request, move |response| {
                let bytes = response.into_success()?;
                if bytes.len() != size {
                    return Err(invalid("Git blob size changed from immutable metadata"));
                }
                Ok(bytes)
            })
            .await,
        )?;
        Ok(ReviewSource {
            request,
            blob: Some(blob),
            bytes,
        })
    }

    pub(super) async fn read_comparison_at(
        &self,
        request: ReviewComparisonRequest,
    ) -> Result<ReviewComparison, RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()))?;
        let api_request = ApiRequest::get(
            request.repository.hostname(),
            format!(
                "repos/{}/compare/{}...{}?per_page=1",
                request.repository.repository_name(),
                request.base,
                request.head
            ),
        );
        remote_result(
            self.send(api_request, move |response| {
                let comparison: ComparisonResponse = response.into_json()?;
                let base = comparison.base_commit.and_then(|commit| commit.sha);
                let merge_base = comparison
                    .merge_base_commit
                    .and_then(|commit| commit.sha)
                    .filter(|identity| valid_object_id(identity))
                    .ok_or_else(|| invalid("comparison omitted immutable merge base"))?;
                if base.as_deref() != Some(request.base.as_str()) {
                    return Err(invalid("comparison changed captured base commit"));
                }
                Ok(ReviewComparison {
                    base: request.base,
                    head: request.head,
                    merge_base,
                })
            })
            .await,
        )
    }
}

fn decode_commit_pages(
    pages: Vec<CommitPage>,
    requested_commit: &str,
) -> Result<ReviewCommitDetail, RemoteFailure> {
    let mut detail: Option<ReviewCommitDetail> = None;
    for page in pages {
        let mut next = decode_commit_detail(page, requested_commit)?;
        if let Some(previous) = &mut detail {
            if previous.parent != next.parent || previous.subject != next.subject {
                return Err(invalid("commit detail metadata changed during pagination"));
            }
            previous.file.append(&mut next.file);
        } else {
            detail = Some(next);
        }
    }
    detail.ok_or_else(|| invalid("commit detail pages are empty"))
}

fn decode_commit_detail(
    page: CommitPage,
    requested_commit: &str,
) -> Result<ReviewCommitDetail, RemoteFailure> {
    let commit = page
        .sha
        .filter(|commit| commit == requested_commit && valid_object_id(commit))
        .ok_or_else(|| invalid("commit detail changed captured commit identity"))?;
    let parents = page
        .parents
        .ok_or_else(|| invalid("commit detail omitted parent identities"))?;
    let parent = parents
        .into_iter()
        .next()
        .map(|parent| {
            parent
                .sha
                .filter(|identity| valid_object_id(identity))
                .ok_or_else(|| invalid("commit detail contains an invalid parent identity"))
        })
        .transpose()?;
    let message = page
        .commit
        .and_then(|commit| commit.message)
        .ok_or_else(|| invalid("commit detail omitted its message"))?;
    let subject = message
        .lines()
        .next()
        .unwrap_or_default()
        .trim_end_matches('\r');
    if subject.is_empty() {
        return Err(invalid("commit detail has an invalid subject"));
    }
    let file = page
        .files
        .ok_or_else(|| invalid("commit detail omitted changed files"))?
        .into_iter()
        .map(|file| {
            let path = file
                .filename
                .filter(|path| valid_path(path))
                .ok_or_else(|| invalid("commit detail contains an invalid file path"))?;
            if file
                .previous_filename
                .as_deref()
                .is_some_and(|path| !valid_path(path))
            {
                return Err(invalid("commit detail contains an invalid previous path"));
            }
            let status = file
                .status
                .filter(|status| {
                    matches!(
                        status.as_str(),
                        "added"
                            | "removed"
                            | "modified"
                            | "renamed"
                            | "copied"
                            | "changed"
                            | "unchanged"
                    )
                })
                .ok_or_else(|| invalid("commit detail contains an invalid file status"))?;
            Ok(ReviewCommitFile {
                path,
                previous_path: file.previous_filename,
                status,
                patch: file.patch,
            })
        })
        .collect::<Result<Vec<_>, RemoteFailure>>()?;
    Ok(ReviewCommitDetail {
        commit,
        parent,
        subject: subject.into(),
        file,
    })
}

fn valid_path(path: &str) -> bool {
    !path.is_empty()
        && !path.contains('\0')
        && !path.starts_with('/')
        && path.split('/').all(|part| !matches!(part, "" | "." | ".."))
}

fn decode_identity(
    response: SourceResponse,
    commit: &str,
) -> Result<Option<(String, usize)>, RemoteFailure> {
    if response.errors.is_some_and(|errors| !errors.is_empty()) {
        return Err(invalid("immutable source GraphQL read returned errors"));
    }
    let repository = response
        .data
        .and_then(|data| data.repository)
        .ok_or_else(|| invalid("immutable source repository is unavailable"))?;
    if !repository.commit.is_some_and(|object| {
        object.kind.as_deref() == Some("Commit") && object.oid.as_deref() == Some(commit)
    }) {
        return Err(invalid("immutable source commit is unavailable"));
    }
    let source = match repository.source {
        SourceLookup::Omitted => return Err(invalid("source lookup omitted result")),
        SourceLookup::Missing => return Ok(None),
        SourceLookup::Found(source) => source,
    };
    if source.kind.as_deref() != Some("Blob") {
        return Err(invalid("repository path is not a Git blob"));
    }
    let blob = source
        .oid
        .filter(|identity| valid_object_id(identity))
        .ok_or_else(|| invalid("source omitted immutable blob identity"))?;
    let size = source
        .byte_size
        .and_then(|size| usize::try_from(size).ok())
        .ok_or_else(|| {
            invalid("source byteSize is missing or exceeds this platform's addressable size")
        })?;
    Ok(Some((blob, size)))
}

fn invalid(message: impl Into<String>) -> RemoteFailure {
    RemoteFailure {
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}
