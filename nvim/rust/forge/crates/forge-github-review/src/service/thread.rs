use crate::error::{Context, Result, ensure};
use forge_github::review_api::{ReviewRecord, ReviewThreadRecord, ThreadComment, ThreadCommit};
use serde::Serialize;
use std::sync::Arc;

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
    additional_bytes: usize,
}

#[derive(Debug, Serialize)]
pub struct ReviewThreadDelivery {
    #[serde(serialize_with = "serialize_thread_summary")]
    pub thread: Arc<ReviewThread>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub patch: Option<forge_buffer::patch::BufferPatch>,
    #[serde(skip)]
    _charge: Arc<super::section::SectionCharge>,
}

fn serialize_thread_summary<Serializer: serde::Serializer>(
    thread: &Arc<ReviewThread>,
    serializer: Serializer,
) -> std::result::Result<Serializer::Ok, Serializer::Error> {
    use serde::ser::SerializeStruct;
    let mut summary = serializer.serialize_struct("ReviewThreadSummary", 4)?;
    summary.serialize_field("node_id", &thread.node_id)?;
    summary.serialize_field("loaded_comments", &thread.comment.len())?;
    summary.serialize_field("total_comments", &thread.total_comments)?;
    summary.serialize_field("next_cursor", &thread.next_cursor)?;
    summary.end()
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

impl super::ReviewService {
    pub async fn read_thread(
        &self,
        document_id: &forge_buffer::identity::DocumentId,
        directory: std::path::PathBuf,
        remote: Arc<dyn forge_github::review_api::GithubReviewRemote>,
        thread_node_id: String,
        cursor: Option<String>,
    ) -> Result<ReviewThreadDelivery> {
        use super::{ReviewSectionItem, ReviewSectionKind};
        use forge_github::review_api::{ReviewReadRequest, ReviewSection};
        let owner = self.owner(document_id)?;
        owner.validate_directory(&directory)?;
        let analysis = self
            .analysis
            .clone()
            .context("thread analysis service is unavailable")?;
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("thread job admission is full")?;
        let continuation = cursor.is_some();
        let (request, captured_section, captured, index, width) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            let section = document
                .section
                .get(&ReviewSectionKind::Threads)
                .context("thread section is not retained")?;
            let (index, thread) = section
                .item
                .iter()
                .enumerate()
                .find_map(|(index, item)| {
                    item.thread
                        .as_ref()
                        .filter(|thread| thread.node_id == thread_node_id)
                        .map(|thread| (index, thread.clone()))
                })
                .context("thread is not retained by this document")?;
            ensure!(
                cursor.is_none() || cursor == thread.next_cursor,
                "thread cursor is stale"
            );
            let captured_section = section.clone();
            let request = ReviewReadRequest {
                repository: document.target.repository.clone(),
                number: document.target.number,
                view: ReviewSection::ThreadComments {
                    thread_node_id: thread_node_id.clone(),
                },
                cursor: cursor.clone(),
            };
            ensure!(
                document.thread_loading.insert(thread_node_id.clone()),
                "thread read is already running"
            );
            (
                request,
                captured_section,
                thread,
                index,
                document.projection_width.clone(),
            )
        };
        let service = self.clone();
        let rollback = owner.clone();
        let rollback_thread = thread_node_id.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        let spawned = self.spawn(async move {
            let _admission = admission;
            let observed = async {
                let page = service
                    .github
                    .review_page(directory, remote, request)
                    .await?;
                ensure!(
                    page.records.len() <= 100 && page.complete == page.next_cursor.is_none(),
                    "thread page completion is invalid"
                );
                ensure!(
                    page.next_cursor.is_none() || page.next_cursor != cursor,
                    "thread cursor did not advance"
                );
                let permit = analysis
                    .reserve(
                        forge_syntax::workers::WorkPriority::Foreground,
                        forge_syntax::workers::WorkBudget::new(8 * 1024 * 1024, None),
                    )
                    .map_err(|failure| {
                        ReviewDocumentError::Invalid(format!("thread analysis admission failed: {failure:?}"))
                    })?;
                let ticket = permit.ticket();
                let previous = captured.clone();
                let projection_width = width.clone();
                let (sender, receiver) = tokio::sync::oneshot::channel();
                permit.submit(move |_| {
                    let result = (|| {
                        let bytes = serde_json::to_vec(&page.records)?.len();
                        let mut candidate = (*previous).clone();
                        if cursor.is_none() {
                            candidate.comment.clear();
                            candidate.additional_bytes = 0;
                        }
                        candidate.comment.extend(
                            page.records
                                .iter()
                                .map(|record| match record {
                                    ReviewRecord::ThreadComment(comment) => {
                                        decode_comment(comment).map(Arc::new)
                                    }
                                    _ => crate::error::bail!("unexpected record in thread comments"),
                                })
                                .collect::<Result<Vec<_>>>()?,
                        );
                        let mut identity = std::collections::HashSet::new();
                        let mut database_identity = std::collections::HashSet::new();
                        ensure!(
                            candidate
                                .comment
                                .iter()
                                .all(|comment| identity.insert(&comment.node_id)
                                    && database_identity.insert(comment.database_id)),
                            "thread contains duplicate comments"
                        );
                        ensure!(
                            candidate.comment.len() <= candidate.total_comments
                                && (!page.complete
                                    || candidate.comment.len() == candidate.total_comments),
                            "thread membership changed during pagination"
                        );
                        candidate.additional_bytes = candidate
                            .additional_bytes
                            .checked_add(bytes)
                            .context("thread byte count overflow")?;
                        candidate.next_cursor = page.next_cursor;
                        let projected = projection_width
                            .as_ref()
                            .map(|width| {
                                super::thread_projection::render_range(
                                    &candidate,
                                    width,
                                    if continuation {
                                        previous.comment.len()
                                    } else {
                                        0
                                    },
                                    !continuation,
                                )
                            })
                            .transpose()?;
                        Ok::<_, ReviewDocumentError>((candidate, projected))
                    })();
                    let _ = sender.send(result);
                });
                let result = receiver
                    .await
                    .context("thread analysis ended without a result");
                ticket.completed().await;
                result?
            }
            .await;
            let _publication = owner.publication.lock().await;
            let result = (|| {
                let mut document = owner.document.lock().expect("review document poisoned");
                document.thread_loading.remove(&thread_node_id);
                let (thread, projected) = observed?;
                ensure!(
                    document.projection_width == width,
                    "thread presentation width changed during read"
                );
                let thread = Arc::new(thread);
                let previous = document
                    .section
                    .get(&ReviewSectionKind::Threads)
                    .context("thread section was removed")?;
                let item = previous.item.get(index).context("thread section changed")?;
                ensure!(
                    item.thread
                        .as_ref()
                        .is_some_and(|thread| Arc::ptr_eq(thread, &captured)),
                    "thread capture was superseded"
                );
                let bytes = previous
                    .bytes
                    .checked_sub(captured.additional_bytes)
                    .and_then(|bytes| bytes.checked_add(thread.additional_bytes))
                    .context("thread section byte count overflow")?;
                let charge =
                    super::section::SectionCharge::reserve(service.section_bytes.clone(), bytes)?;
                let mut section = previous.clone();
                section.item[index] = Arc::new(ReviewSectionItem {
                    identity: item.identity.clone(),
                    title: item.title.clone(),
                    body: item.body.clone(),
                    url: item.url.clone(),
                    detail: item.detail.clone(),
                    source: item.source.clone(),
                    comparison: item.comparison.clone(),
                    commit: item.commit.clone(),
                    check: item.check.clone(),
                    review: item.review.clone(),
                    thread: Some(thread.clone()),
                });
                section.bytes = bytes;
                section.charge = Some(charge.clone());
                let next_revision = document
                    .section_revision
                    .checked_add(1)
                    .context("review section revision exhausted")?;
                let patch = projected
                    .map(|projected| {
                        document.project_thread(&thread_node_id, continuation, projected)
                    })
                    .transpose()?
                    .flatten();
                document.section_revision = next_revision;
                document.section.insert(ReviewSectionKind::Threads, section);
                Ok(ReviewThreadDelivery {
                    thread,
                    patch,
                    _charge: charge,
                })
            })();
            drop(captured_section);
            drop(_publication);
            drop(_admission);
            let _ = sender.send(result);
        });
        if let Err(failure) = spawned {
            rollback
                .document
                .lock()
                .expect("review document poisoned")
                .thread_loading
                .remove(&rollback_thread);
            return Err(failure);
        }
        receiver
            .await
            .context("thread read ended without a result")?
    }
}

pub(super) fn decode(record: &ReviewThreadRecord) -> Result<ReviewThread> {
    let connection = &record.comments;
    let nodes = &connection.nodes;
    let total_comments = connection.total_count;
    ensure!(
        total_comments > 0 && nodes.len() <= 100 && nodes.len() as u64 <= total_comments,
        "thread comment count exceeds limits"
    );
    let more = connection.page_info.has_next_page;
    let next_cursor = if more {
        let cursor = connection
            .page_info
            .end_cursor
            .as_deref()
            .context("thread comment cursor is missing")?;
        Some(string(cursor, 4096)?)
    } else {
        None
    };
    ensure!(
        more || nodes.len() as u64 == total_comments,
        "thread comments are incomplete"
    );
    let comment = nodes
        .iter()
        .map(|record| decode_comment(record).map(Arc::new))
        .collect::<Result<Vec<_>>>()?;
    let mut identity = std::collections::HashSet::new();
    ensure!(
        comment
            .iter()
            .all(|comment| identity.insert(&comment.node_id)),
        "duplicate thread comment"
    );
    let path = string(&record.path, 4096)?;
    forge_git::identity::RepositoryPath::new(path.as_bytes().to_vec())?;
    let side = match record.diff_side.as_str() {
        "LEFT" => crate::comments::CommentSide::Left,
        "RIGHT" => crate::comments::CommentSide::Right,
        _ => crate::error::bail!("thread diff side is missing"),
    };
    Ok(ReviewThread {
        node_id: string(&record.id, 256)?,
        path,
        resolved: record.is_resolved,
        outdated: record.is_outdated,
        side,
        line: line(record.line)?,
        start_line: line(record.start_line)?,
        original_line: line(record.original_line)?,
        original_start_line: line(record.original_start_line)?,
        can_reply: record.viewer_can_reply,
        can_resolve: record.viewer_can_resolve,
        can_unresolve: record.viewer_can_unresolve,
        comment,
        next_cursor,
        total_comments: total_comments as usize,
        additional_bytes: 0,
    })
}

fn decode_comment(record: &ThreadComment) -> Result<ReviewThreadComment> {
    ensure!(
        record.database_id > 0,
        "thread comment numeric identity is invalid"
    );
    ensure!(
        !record.body.contains('\0'),
        "thread comment body exceeds limits"
    );
    let diff_hunk = record.diff_hunk.as_deref().unwrap_or("");
    ensure!(
        !diff_hunk.contains('\0'),
        "thread diff context exceeds limits"
    );
    for timestamp in record.created_at.iter().chain(&record.updated_at) {
        ensure!(
            !timestamp.contains('\0'),
            "thread comment timestamp contains NUL"
        );
    }
    let review = record.pull_request_review.as_ref();
    Ok(ReviewThreadComment {
        node_id: string(&record.id, 256)?,
        database_id: record.database_id,
        author: record.author.as_ref().map(|author| author.login.clone()),
        viewer_did_author: record.viewer_did_author,
        created_at: record.created_at.clone(),
        updated_at: record.updated_at.clone(),
        body: record.body.clone(),
        url: string(&record.url, 4096)?,
        commit: commit(record.commit.as_ref())?,
        original_commit: commit(record.original_commit.as_ref())?,
        line: line(record.line)?,
        original_line: line(record.original_line)?,
        start_line: line(record.start_line)?,
        original_start_line: line(record.original_start_line)?,
        diff_hunk: diff_hunk.into(),
        review_node_id: review.and_then(|review| review.id.clone()),
        review_state: review.and_then(|review| review.state.clone()),
    })
}

fn string(value: &str, maximum: usize) -> Result<String> {
    ensure!(
        !value.is_empty() && value.len() <= maximum && !value.contains('\0'),
        "invalid thread string field"
    );
    Ok(value.into())
}

fn line(value: Option<u64>) -> Result<Option<u64>> {
    if let Some(line) = value {
        ensure!(
            line > 0 && line <= forge_buffer::MAX_COUNTER,
            "thread source line exceeds exact editor integer range"
        );
    }
    Ok(value)
}

fn commit(record: Option<&ThreadCommit>) -> Result<Option<String>> {
    let Some(record) = record else {
        return Ok(None);
    };
    let commit = &record.oid;
    ensure!(
        (commit.len() == 40 || commit.len() == 64)
            && commit.bytes().all(|byte| byte.is_ascii_hexdigit()),
        "thread commit requires a full immutable identity"
    );
    Ok(Some(commit.clone()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_github::review_api::{ThreadComments, ThreadPageInfo, ThreadReview};

    /// Model a partially loaded thread anchored to an earlier revision.
    fn record() -> ReviewThreadRecord {
        ReviewThreadRecord {
            id: "THREAD_1".into(),
            path: "src/lib.rs".into(),
            is_outdated: true,
            viewer_can_reply: true,
            diff_side: "RIGHT".into(),
            original_line: Some(5),
            original_start_line: Some(3),
            comments: ThreadComments {
                total_count: 2,
                page_info: ThreadPageInfo {
                    has_next_page: true,
                    end_cursor: Some("next".into()),
                },
                nodes: vec![ThreadComment {
                    id: "COMMENT_1".into(),
                    database_id: 42,
                    body: "draft\r\n\n".into(),
                    viewer_did_author: true,
                    url: "https://github.com/owner/repo/pull/7#discussion_r42".into(),
                    created_at: Some("2026-09-08T10:00:00Z".into()),
                    updated_at: Some("2026-09-08T11:00:00Z".into()),
                    original_commit: Some(ThreadCommit {
                        oid: "a".repeat(40),
                    }),
                    original_line: Some(5),
                    original_start_line: Some(3),
                    diff_hunk: Some("@@ -3 +3 @@\n+source".into()),
                    pull_request_review: Some(ThreadReview {
                        id: Some("REVIEW_1".into()),
                        state: Some("PENDING".into()),
                    }),
                    ..Default::default()
                }],
            },
            ..Default::default()
        }
    }

    #[test]
    fn thread_rejects_hidden_truncation_and_nonimmutable_source_identity() {
        let mut truncated = record();
        truncated.comments.page_info.has_next_page = false;
        assert!(
            decode(&truncated)
                .unwrap_err()
                .to_string()
                .contains("incomplete")
        );
        let mut invalid = record();
        invalid.comments.nodes[0]
            .original_commit
            .as_mut()
            .unwrap()
            .oid = "main".into();
        assert!(
            decode(&invalid)
                .unwrap_err()
                .to_string()
                .contains("immutable")
        );
    }
}
