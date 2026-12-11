use std::{future::Future, pin::Pin};

use anyhow::Result;
use serde_json::{Value, json};

use super::{ApiRequest, GithubClient, remote_result, request_not_sent};
use crate::remote::{GithubRemote, RemoteFailure, RemoteFailureKind};
use crate::review_mutation::{
    GithubReviewWriteRemote, PendingReviewMember, ReviewMutation, ReviewMutationOutcome,
    ReviewMutationRequest, ReviewSubmissionComment, ReviewSubmissionReply,
};

struct ReviewReplyTarget<'capture> {
    thread: String,
    root_comment_id: u64,
    body: &'capture str,
}

impl GithubReviewWriteRemote for GithubClient {
    fn plan_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<Vec<ReviewMutation>, RemoteFailure>> + Send + '_>> {
        Box::pin(self.plan_review_write_at(request))
    }
    fn read_review_write_result(
        &self,
        request: ReviewMutationRequest,
        remote_id: u64,
    ) -> Pin<Box<dyn Future<Output = Result<Value, RemoteFailure>> + Send + '_>> {
        Box::pin(self.read_review_write_result_at(request, remote_id))
    }
    fn validate_review_write(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteFailure>> + Send + '_>> {
        Box::pin(self.validate_review_write_at(request))
    }
    fn mutate_review(
        &self,
        request: ReviewMutationRequest,
    ) -> Pin<Box<dyn Future<Output = ReviewMutationOutcome> + Send + '_>> {
        Box::pin(self.mutate_review_at(request))
    }
}

impl GithubClient {
    async fn plan_review_write_at(
        &self,
        request: ReviewMutationRequest,
    ) -> Result<Vec<ReviewMutation>, RemoteFailure> {
        use crate::pull_request::{
            DesiredPullRequestState, PullRequestLifecycle, PullRequestTarget,
        };
        use crate::review_mutation::PullRequestAction;
        if let ReviewMutation::IssueEdit {
            title,
            body,
            add_assignees,
            remove_assignees,
        } = &request.mutation
        {
            let mut plan = Vec::new();
            if title.is_some() || body.is_some() {
                plan.push(ReviewMutation::IssueEdit {
                    title: title.clone(),
                    body: body.clone(),
                    add_assignees: Vec::new(),
                    remove_assignees: Vec::new(),
                });
            }
            if !remove_assignees.is_empty() {
                plan.push(ReviewMutation::IssueAssigneeRemove {
                    assignee: remove_assignees.clone(),
                });
            }
            if !add_assignees.is_empty() {
                plan.push(ReviewMutation::IssueAssigneeAdd {
                    assignee: add_assignees.clone(),
                });
            }
            return Ok(plan);
        }
        if let ReviewMutation::MilestoneCreateAndAssign { title } = &request.mutation {
            return Ok(vec![
                ReviewMutation::MilestoneCreate {
                    title: title.clone(),
                },
                ReviewMutation::MilestoneAssignCreated,
            ]);
        }
        if let ReviewMutation::ReviewerChange { add, remove } = &request.mutation {
            let mut plan = Vec::new();
            if !remove.reviewer.is_empty() || !remove.team.is_empty() {
                plan.push(ReviewMutation::ReviewerRemove {
                    reviewer: remove.reviewer.clone(),
                    team: remove.team.clone(),
                });
            }
            if !add.reviewer.is_empty() || !add.team.is_empty() {
                plan.push(ReviewMutation::ReviewerAdd {
                    reviewer: add.reviewer.clone(),
                    team: add.team.clone(),
                });
            }
            return Ok(plan);
        }
        let ReviewMutation::PullRequestTransition { node_id, desired } = &request.mutation else {
            return Ok(vec![request.mutation]);
        };
        let observed = self
            .read_pr(
                PullRequestTarget {
                    repository: request.resource.repository.clone(),
                    number: request.resource.number,
                    node_id: node_id.clone(),
                },
                false,
            )
            .await?;
        if observed.state == PullRequestLifecycle::Merged {
            return Err(invalid("merged pull request cannot change lifecycle"));
        }
        let mut plan = Vec::new();
        if *desired == DesiredPullRequestState::Closed {
            if observed.state != PullRequestLifecycle::Closed {
                plan.push(PullRequestAction::Close);
            }
        } else {
            if observed.state == PullRequestLifecycle::Closed {
                plan.push(PullRequestAction::Reopen);
            }
            if *desired == DesiredPullRequestState::Draft && !observed.is_draft {
                plan.push(PullRequestAction::Draft);
            }
            if *desired == DesiredPullRequestState::Open && observed.is_draft {
                plan.push(PullRequestAction::Ready);
            }
        }
        if plan.is_empty() {
            return Ok(vec![ReviewMutation::PullRequestObserve {
                node_id: node_id.clone(),
            }]);
        }
        Ok(plan
            .into_iter()
            .map(|action| ReviewMutation::PullRequestStep {
                node_id: node_id.clone(),
                action,
            })
            .collect())
    }

    async fn read_review_write_result_at(
        &self,
        request: ReviewMutationRequest,
        remote_id: u64,
    ) -> Result<Value, RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()))?;
        if matches!(request.mutation, ReviewMutation::PullRequestCreate { .. }) {
            let endpoint = format!(
                "repos/{}/pulls/{remote_id}",
                request.resource.repository.repository_name()
            );
            let value = remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
            if value.get("number").and_then(Value::as_u64) != Some(remote_id) {
                return Err(invalid("selected PR creation identity changed"));
            }
            return validate_confirmation(value, &request);
        }
        if let ReviewMutation::PullRequestEdit { node_id, .. }
        | ReviewMutation::PullRequestTransition { node_id, .. } = &request.mutation
        {
            if remote_id != request.resource.number {
                return Err(invalid("selected PR recovery identity changed"));
            }
            let target = crate::pull_request::PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: remote_id,
                node_id: node_id.clone(),
            };
            let observed = self.read_pr(target, true).await?;
            return validate_confirmation(
                serde_json::to_value(observed).expect("serialize PR observation"),
                &request,
            );
        }
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        if matches!(
            request.mutation,
            ReviewMutation::IssueEdit { .. }
                | ReviewMutation::IssueAssigneeAdd { .. }
                | ReviewMutation::IssueAssigneeRemove { .. }
        ) {
            if remote_id != number {
                return Err(invalid("selected issue recovery identity changed"));
            }
            let value = remote_result(
                self.review_json_at(&request, format!("{prefix}/issues/{number}"), "GET", None)
                    .await,
            )?;
            if request.parent_node_id.as_ref().is_some_and(|identity| {
                value.get("node_id").and_then(Value::as_str) != Some(identity)
            }) {
                return Err(invalid("selected issue recovery node changed"));
            }
            return validate_confirmation(value, &request);
        }
        let (endpoint, parent_field, parent_kind) = match request.mutation {
            ReviewMutation::ConversationCreate { .. } | ReviewMutation::ConversationEdit { .. } => {
                (
                    format!("{prefix}/issues/comments/{remote_id}"),
                    "issue_url",
                    "issues",
                )
            }
            ReviewMutation::InlineCreate { .. }
            | ReviewMutation::InlineEdit { .. }
            | ReviewMutation::ReplyCreate { .. } => (
                format!("{prefix}/pulls/comments/{remote_id}"),
                "pull_request_url",
                "pulls",
            ),
            ReviewMutation::ReviewSubmit { .. } | ReviewMutation::PendingReviewCreate { .. } => (
                format!("{prefix}/pulls/{number}/reviews/{remote_id}"),
                "pull_request_url",
                "pulls",
            ),
            _ => {
                return Err(invalid(
                    "this operation requires explicit unknown closure or operation-specific reconciliation",
                ));
            }
        };
        let value = remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
        if value.get("id").and_then(Value::as_u64) != Some(remote_id)
            || value
                .get(parent_field)
                .and_then(Value::as_str)
                .is_none_or(|url| !url.ends_with(&format!("/{prefix}/{parent_kind}/{number}")))
            || value.pointer("/user/node_id").and_then(Value::as_str)
                != Some(request.actor_node_id.as_str())
        {
            return Err(invalid(
                "selected recovery result has a different identity, parent, or actor",
            ));
        }
        let value = validate_confirmation(value, &request)?;
        self.validate_submitted_members_at(&request, &value).await?;
        Ok(value)
    }

    async fn validate_submitted_members_at(
        &self,
        request: &ReviewMutationRequest,
        value: &Value,
    ) -> Result<(), RemoteFailure> {
        if let ReviewMutation::ReviewSubmit {
            pending_comment: Some(captured),
            comment,
            reply,
            pending_review_id,
            ..
        } = &request.mutation
        {
            // A single review POST creates every comment or fails as a whole, so its 2xx response
            // is proof enough; only a pending review built in steps needs its members re-read.
            if pending_review_id.is_none() && reply.is_empty() {
                return Ok(());
            }
            let review = value
                .get("id")
                .and_then(Value::as_u64)
                .ok_or_else(|| invalid("submitted review omitted identity"))?;
            let observed = self
                .pending_members_at(
                    &request.resource.repository,
                    request.resource.number,
                    review,
                )
                .await?;
            if pending_review_id.is_some() && &observed != captured {
                return Err(invalid(
                    "submitted review membership or text differs from capture",
                ));
            }
            if pending_review_id.is_none() {
                let targets = self.review_reply_targets(request, reply, false).await?;
                validate_review_members(&observed, comment, &targets)?;
            }
        }
        Ok(())
    }

    /// Resolve captured comments to the exact existing threads before writing the pending review.
    async fn review_reply_targets<'capture>(
        &self,
        request: &ReviewMutationRequest,
        replies: &'capture [ReviewSubmissionReply],
        writing: bool,
    ) -> Result<Vec<ReviewReplyTarget<'capture>>, RemoteFailure> {
        use crate::review_api::{GithubReviewRemote, ReviewReadRequest, ReviewSection};

        if replies.is_empty() {
            return Ok(Vec::new());
        }
        let repository = &request.resource.repository;
        let number = request.resource.number;
        let prefix = format!("repos/{}", repository.repository_name());
        let mut roots = Vec::with_capacity(replies.len());
        for reply in replies {
            let parent = remote_result(self.review_json_at(
                request, format!("{prefix}/pulls/comments/{}", reply.parent_comment_id), "GET", None,
            ).await)?;
            if parent.get("id").and_then(Value::as_u64) != Some(reply.parent_comment_id)
                || parent.get("pull_request_url").and_then(Value::as_str)
                    .is_none_or(|url| !url.ends_with(&format!("/{prefix}/pulls/{number}")))
            {
                return Err(invalid("captured review reply belongs to a different pull request"));
            }
            roots.push(parent.get("in_reply_to_id").and_then(Value::as_u64).unwrap_or(reply.parent_comment_id));
        }
        let mut needed: std::collections::BTreeSet<_> = roots.iter().copied().collect();
        let mut threads = std::collections::BTreeMap::new();
        let mut seen = std::collections::BTreeSet::new();
        let mut cursor = None;
        while !needed.is_empty() {
            let page = self.read_review(ReviewReadRequest {
                repository: repository.clone(), number, view: ReviewSection::Threads, cursor,
            }).await?;
            for thread in page.records {
                let Some(root) = thread.pointer("/comments/nodes/0/databaseId").and_then(Value::as_u64) else { continue };
                if needed.remove(&root) {
                    if writing && thread.get("viewerCanReply").and_then(Value::as_bool) != Some(true) {
                        return Err(invalid("GitHub no longer allows replies to a captured thread"));
                    }
                    let id = thread.get("id").and_then(Value::as_str).filter(|id| !id.is_empty())
                        .ok_or_else(|| invalid("GitHub reply thread omitted its identity"))?;
                    threads.insert(root, id.to_owned());
                }
            }
            if needed.is_empty() {
                break;
            }
            let next = page.next_cursor.ok_or_else(|| invalid("captured GitHub review thread is unavailable"))?;
            if !seen.insert(next.clone()) {
                return Err(invalid("GitHub review thread cursor did not advance"));
            }
            cursor = Some(next);
        }
        Ok(replies.iter().zip(roots).map(|(reply, root)| ReviewReplyTarget {
            thread: threads[&root].clone(), root_comment_id: root, body: &reply.body,
        }).collect())
    }

    /// Add existing-thread replies to a private pending review before publishing the captured batch.
    async fn submit_review_with_replies(
        &self,
        request: &ReviewMutationRequest,
        commit: &str,
        summary: &str,
        event: crate::review_mutation::ReviewEvent,
        comments: &[ReviewSubmissionComment],
        replies: &[ReviewSubmissionReply],
    ) -> ReviewMutationOutcome {
        use ReviewMutationOutcome::{Confirmed, OutcomeUnknown, Rejected};
        let targets = match self.review_reply_targets(request, replies, true).await {
            Ok(targets) => targets,
            Err(failure) => return Rejected(failure),
        };
        let repository = &request.resource.repository;
        let number = request.resource.number;
        let review_path = format!("repos/{}/pulls/{number}/reviews", repository.repository_name());
        let marker = review_capture_marker(request);
        let pending = match self.matching_pending_review(request, &marker).await {
            Ok(Some(pending)) => pending,
            Ok(None) => {
                let mut payload = json!({"commit_id": commit, "body": marker});
                if !comments.is_empty() {
                    payload["comments"] = json!(comments);
                }
                let result = self.review_json_at(request, review_path.clone(), "POST", Some(payload)).await;
                let not_sent = result.as_ref().err().is_some_and(request_not_sent);
                match remote_result(result) {
                    Ok(pending) => pending,
                    Err(failure) if not_sent => return Rejected(failure),
                    Err(failure) => return OutcomeUnknown(failure),
                }
            }
            Err(failure) => return Rejected(failure),
        };
        let (Some(id), Some(node)) = (
            pending.get("id").and_then(Value::as_u64).filter(|id| *id > 0),
            pending.get("node_id").and_then(Value::as_str).filter(|node| !node.is_empty()),
        ) else {
            return OutcomeUnknown(invalid("pending review creation omitted its identity"));
        };
        let submitted = async {
            validate_pending_review(&pending, request, id, node, commit, &marker)?;
            let members = self.pending_members_at(repository, number, id).await?;
            let existing = members.len().checked_sub(comments.len()).filter(|count| *count <= targets.len())
                .ok_or_else(|| invalid("pending GitHub review membership differs from the captured prefix"))?;
            validate_review_members(&members, comments, &targets[..existing])?;
            for (index, target) in targets.iter().enumerate().skip(existing) {
                let value = remote_result(self.review_json_at(request, "graphql".into(), "POST", Some(json!({
                    "query": "mutation($input:AddPullRequestReviewThreadReplyInput!){addPullRequestReviewThreadReply(input:$input){comment{databaseId body viewerDidAuthor pullRequestReview{id} replyTo{databaseId}}}}",
                    "variables": {"input": {
                        "pullRequestReviewId": node, "pullRequestReviewThreadId": target.thread, "body": target.body,
                        "clientMutationId": format!("{}:{index}", request.operation_id),
                    }},
                }))).await)?;
                let confirmed = value.pointer("/data/addPullRequestReviewThreadReply/comment")
                    .ok_or_else(|| invalid("GitHub did not confirm the pending review reply"))?;
                if confirmed.get("body").and_then(Value::as_str) != Some(target.body)
                    || confirmed.pointer("/pullRequestReview/id").and_then(Value::as_str) != Some(node)
                    || confirmed.pointer("/replyTo/databaseId").and_then(Value::as_u64) != Some(target.root_comment_id)
                    || confirmed.get("viewerDidAuthor").and_then(Value::as_bool) != Some(true)
                {
                    return Err(invalid("GitHub pending reply differs from the captured reply"));
                }
            }
            let observed = remote_result(self.review_json_at(
                request, format!("{review_path}/{id}"), "GET", None,
            ).await)?;
            validate_pending_review(&observed, request, id, node, commit, &marker)?;
            let members = self.pending_members_at(repository, number, id).await?;
            validate_review_members(&members, comments, &targets)?;
            self.validate_review_write_at(request.clone()).await?;
            let actor = self.read_actor(repository.clone()).await?;
            if actor.node_id != request.actor_node_id {
                return Err(invalid("authenticated actor changed before publishing the pending review"));
            }
            let value = remote_result(self.review_json_at(
                request, format!("{review_path}/{id}/events"), "POST", Some(json!({"body":summary,"event":event})),
            ).await)?;
            if value.get("id").and_then(Value::as_u64) != Some(id)
                || value.get("commit_id").and_then(Value::as_str) != Some(commit)
                || value.pointer("/user/node_id").and_then(Value::as_str) != Some(&request.actor_node_id)
            {
                return Err(invalid("submitted pending review differs from the captured review"));
            }
            let value = validate_confirmation(value, request)?;
            let members = self.pending_members_at(repository, number, id).await?;
            validate_review_members(&members, comments, &targets)?;
            Ok(value)
        }.await;
        match submitted {
            Ok(value) => Confirmed(value),
            Err(mut failure) => {
                failure.message = format!("GitHub review {id}: {}", failure.message);
                OutcomeUnknown(failure)
            }
        }
    }

    /// Find an unfinished attempt of the same immutable capture without adopting someone else's draft.
    async fn matching_pending_review(
        &self,
        request: &ReviewMutationRequest,
        marker: &str,
    ) -> Result<Option<Value>, RemoteFailure> {
        use crate::review_api::{GithubReviewRemote, ReviewReadRequest, ReviewSection};

        let mut cursor = None;
        let mut seen = std::collections::BTreeSet::new();
        loop {
            let page = self.read_review(ReviewReadRequest {
                repository: request.resource.repository.clone(), number: request.resource.number,
                view: ReviewSection::Reviews, cursor,
            }).await?;
            for review in page.records {
                if review.get("state").and_then(Value::as_str) == Some("PENDING")
                    && review.pointer("/user/node_id").and_then(Value::as_str) == Some(&request.actor_node_id)
                {
                    if review.get("body").and_then(Value::as_str) != Some(marker) {
                        return Err(invalid("GitHub already has a different pending review for this account"));
                    }
                    return Ok(Some(review));
                }
            }
            let Some(next) = page.next_cursor else { return Ok(None) };
            if !seen.insert(next.clone()) {
                return Err(invalid("GitHub review cursor did not advance"));
            }
            cursor = Some(next);
        }
    }

    async fn review_json_at(
        &self,
        request: &ReviewMutationRequest,
        endpoint: String,
        method: &'static str,
        body: Option<Value>,
    ) -> Result<Result<Value, RemoteFailure>> {
        let method = reqwest::Method::from_bytes(method.as_bytes())?;
        let hostname = request.resource.repository.hostname();
        let api_request = match (endpoint.as_str(), &body) {
            ("graphql", Some(payload)) => ApiRequest::graphql(hostname, payload),
            (_, Some(body)) => ApiRequest::get(hostname, endpoint)
                .with_method(method)
                .with_json(body),
            (_, None) => ApiRequest::get(hostname, endpoint).with_method(method),
        };
        self.send(api_request, |response| {
            let body = response.into_success()?;
            if body.is_empty() {
                return Ok(Value::Null);
            }
            let value: Value =
                serde_json::from_slice(&body).map_err(|error| invalid(error.to_string()))?;
            Ok(value)
        })
        .await
    }

    async fn validate_review_write_at(
        &self,
        request: ReviewMutationRequest,
    ) -> Result<(), RemoteFailure> {
        request
            .validate()
            .map_err(|error| invalid(error.to_string()))?;
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        if let ReviewMutation::PullRequestCreate {
            repository_node_id,
            base,
            head,
            head_commit,
            ..
        } = &request.mutation
        {
            let repository = remote_result(
                self.review_json_at(&request, prefix.clone(), "GET", None)
                    .await,
            )?;
            if repository.get("node_id").and_then(Value::as_str) != Some(repository_node_id) {
                return Err(invalid("creation repository identity changed"));
            }
            for (branch, expected) in [(base, None), (head, Some(head_commit))] {
                let endpoint = format!("{prefix}/git/ref/heads/{}", encode_component(branch));
                let observed =
                    remote_result(self.review_json_at(&request, endpoint, "GET", None).await)?;
                if observed.get("ref").and_then(Value::as_str)
                    != Some(format!("refs/heads/{branch}").as_str())
                    || observed.pointer("/object/type").and_then(Value::as_str) != Some("commit")
                    || expected.is_some_and(|expected| {
                        observed.pointer("/object/sha").and_then(Value::as_str) != Some(expected)
                    })
                {
                    return Err(invalid(
                        "creation branch or head commit changed after capture",
                    ));
                }
            }
            return Ok(());
        }
        if matches!(
            request.mutation,
            ReviewMutation::NotificationRead | ReviewMutation::NotificationDone
        ) {
            let thread = remote_result(
                self.review_json_at(
                    &request,
                    format!("notifications/threads/{number}"),
                    "GET",
                    None,
                )
                .await,
            )?;
            if thread
                .pointer("/repository/full_name")
                .and_then(Value::as_str)
                .is_none_or(|name| {
                    !name.eq_ignore_ascii_case(&request.resource.repository.repository_name())
                })
            {
                return Err(invalid("notification belongs to another repository"));
            }
            return Ok(());
        }
        let issue = matches!(
            request.mutation,
            ReviewMutation::IssueEdit { .. }
                | ReviewMutation::IssueAssigneeAdd { .. }
                | ReviewMutation::IssueAssigneeRemove { .. }
        );
        let parent = remote_result(
            self.review_json_at(
                &request,
                format!(
                    "{prefix}/{}/{number}",
                    if issue { "issues" } else { "pulls" }
                ),
                "GET",
                None,
            )
            .await,
        )?;
        if parent.get("number").and_then(Value::as_u64) != Some(number) {
            return Err(invalid("remote parent identity changed"));
        }
        let expected_node = match &request.mutation {
            ReviewMutation::PullRequestEdit { node_id, .. }
            | ReviewMutation::PullRequestTransition { node_id, .. }
            | ReviewMutation::PullRequestStep { node_id, .. }
            | ReviewMutation::PullRequestObserve { node_id } => Some(node_id),
            _ => request.parent_node_id.as_ref(),
        };
        if expected_node
            .is_some_and(|node_id| parent.get("node_id").and_then(Value::as_str) != Some(node_id))
        {
            return Err(invalid("pull request node identity changed"));
        }
        let commit = match &request.mutation {
            ReviewMutation::InlineCreate { commit_id, .. }
            | ReviewMutation::PendingReviewCreate { commit_id }
            | ReviewMutation::PendingReviewComment { commit_id, .. } => Some(commit_id),
            ReviewMutation::ReviewSubmit {
                commit_id: Some(commit_id),
                ..
            } => Some(commit_id),
            _ => None,
        };
        if commit.is_some_and(|commit| {
            parent.pointer("/head/sha").and_then(Value::as_str) != Some(commit.as_str())
        }) {
            return Err(invalid("pull request head changed after capture"));
        }
        let comment = match request.mutation {
            ReviewMutation::ConversationEdit { comment_id, .. }
            | ReviewMutation::ConversationDelete { comment_id } => Some((comment_id, true, true)),
            ReviewMutation::InlineEdit { comment_id, .. }
            | ReviewMutation::InlineDelete { comment_id } => Some((comment_id, false, true)),
            ReviewMutation::ReplyCreate {
                parent_comment_id, ..
            } => Some((parent_comment_id, false, false)),
            _ => None,
        };
        if let Some((id, conversation, owned)) = comment {
            let observed = remote_result(
                self.review_json_at(
                    &request,
                    format!(
                        "{prefix}/{}/comments/{id}",
                        if conversation { "issues" } else { "pulls" }
                    ),
                    "GET",
                    None,
                )
                .await,
            )?;
            let parent_field = if conversation {
                "issue_url"
            } else {
                "pull_request_url"
            };
            let parent_kind = if conversation { "issues" } else { "pulls" };
            let expected_suffix = format!("/{prefix}/{parent_kind}/{number}");
            if observed.get("id").and_then(Value::as_u64) != Some(id)
                || observed
                    .get(parent_field)
                    .and_then(Value::as_str)
                    .is_none_or(|url| !url.ends_with(&expected_suffix))
            {
                return Err(invalid("comment identity or parent changed"));
            }
            if owned
                && observed.pointer("/user/node_id").and_then(Value::as_str)
                    != Some(request.actor_node_id.as_str())
            {
                return Err(invalid("comment is not authored by the captured actor"));
            }
        }
        if let ReviewMutation::ReviewSubmit {
            pending_review_id: Some(id),
            ..
        } = request.mutation
        {
            let observed = remote_result(
                self.review_json_at(
                    &request,
                    format!("{prefix}/pulls/{number}/reviews/{id}"),
                    "GET",
                    None,
                )
                .await,
            )?;
            if observed.get("id").and_then(Value::as_u64) != Some(id)
                || observed.get("state").and_then(Value::as_str) != Some("PENDING")
                || observed.pointer("/user/node_id").and_then(Value::as_str)
                    != Some(request.actor_node_id.as_str())
            {
                return Err(invalid("pending review identity, state, or actor changed"));
            }
            if let ReviewMutation::ReviewSubmit {
                pending_comment: Some(ref captured),
                ..
            } = request.mutation
            {
                let observed = self
                    .pending_members_at(&request.resource.repository, number, id)
                    .await?;
                if &observed != captured {
                    return Err(invalid(
                        "pending review membership or text changed after capture",
                    ));
                }
            }
        }
        if let ReviewMutation::PendingReviewComment {
            ref review_node_id, ..
        } = request.mutation
        {
            let body = json!({"query":"query($id:ID!){node(id:$id){... on PullRequestReview{id state author{... on User{id}} pullRequest{number repository{nameWithOwner}}}}}","variables":{"id":review_node_id}});
            let observed = remote_result(
                self.review_json_at(&request, "graphql".into(), "POST", Some(body))
                    .await,
            )?;
            let review = observed
                .pointer("/data/node")
                .ok_or_else(|| invalid("pending review is missing"))?;
            if review.get("id").and_then(Value::as_str) != Some(review_node_id)
                || review.get("state").and_then(Value::as_str) != Some("PENDING")
                || review.pointer("/author/id").and_then(Value::as_str)
                    != Some(&request.actor_node_id)
                || review
                    .pointer("/pullRequest/number")
                    .and_then(Value::as_u64)
                    != Some(number)
                || review
                    .pointer("/pullRequest/repository/nameWithOwner")
                    .and_then(Value::as_str)
                    .is_none_or(|name| {
                        !name.eq_ignore_ascii_case(&request.resource.repository.repository_name())
                    })
            {
                return Err(invalid(
                    "pending review identity, parent, state, or actor changed",
                ));
            }
        }
        Ok(())
    }

    async fn mutate_review_at(&self, request: ReviewMutationRequest) -> ReviewMutationOutcome {
        use crate::pull_request::{
            PullRequestEdit, PullRequestMutation, PullRequestMutationOutcome, PullRequestTarget,
        };
        use crate::review_mutation::PullRequestAction;
        if let ReviewMutation::ReviewSubmit { commit_id: Some(commit), body, event, comment, reply, .. } = &request.mutation
            && !reply.is_empty()
        {
            return self.submit_review_with_replies(&request, commit, body, *event, comment, reply).await;
        }
        let native_pr = match &request.mutation {
            ReviewMutation::PullRequestEdit {
                node_id,
                title,
                body,
            } => Some((
                node_id,
                PullRequestMutation::Edit(Box::new(PullRequestEdit {
                    title: title.clone(),
                    body: body.clone(),
                })),
            )),
            ReviewMutation::PullRequestStep { node_id, action } => Some((
                node_id,
                match action {
                    PullRequestAction::Close => PullRequestMutation::Close,
                    PullRequestAction::Reopen => PullRequestMutation::Reopen,
                    PullRequestAction::Draft => PullRequestMutation::Draft,
                    PullRequestAction::Ready => PullRequestMutation::Ready,
                },
            )),
            _ => None,
        };
        if let Some((node_id, mutation)) = native_pr {
            let target = PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: request.resource.number,
                node_id: node_id.clone(),
            };
            return match self.mutate_pr(target, mutation).await {
                PullRequestMutationOutcome::Confirmed(state) => match validate_confirmation(
                    serde_json::to_value(state).expect("serialize PR state"),
                    &request,
                ) {
                    Ok(result) => ReviewMutationOutcome::Confirmed(result),
                    Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
                },
                PullRequestMutationOutcome::Rejected(failure) => {
                    ReviewMutationOutcome::Rejected(failure)
                }
                PullRequestMutationOutcome::Uncertain(failure) => {
                    ReviewMutationOutcome::OutcomeUnknown(failure)
                }
            };
        }
        if let ReviewMutation::PullRequestObserve { node_id } = &request.mutation {
            let target = PullRequestTarget {
                repository: request.resource.repository.clone(),
                number: request.resource.number,
                node_id: node_id.clone(),
            };
            return match self.read_pr(target, false).await {
                Ok(result) => ReviewMutationOutcome::Confirmed(
                    serde_json::to_value(result).expect("serialize PR state"),
                ),
                Err(failure) => ReviewMutationOutcome::Rejected(failure),
            };
        }
        let prefix = format!("repos/{}", request.resource.repository.repository_name());
        let number = request.resource.number;
        let pull = format!("{prefix}/pulls/{number}");
        let (endpoint, method, body) = match &request.mutation {
            ReviewMutation::PullRequestCreate {
                title,
                body,
                base,
                head,
                draft,
                ..
            } => (
                format!("{prefix}/pulls"),
                "POST",
                json!({"title":title,"body":body,"base":base,"head":head,"draft":draft}),
            ),
            ReviewMutation::PullRequestTransition { .. }
            | ReviewMutation::ReviewerChange { .. }
            | ReviewMutation::MilestoneCreateAndAssign { .. }
            | ReviewMutation::MilestoneAssignCreated
            | ReviewMutation::PullRequestStep { .. }
            | ReviewMutation::PullRequestEdit { .. }
            | ReviewMutation::PullRequestObserve { .. } => {
                return ReviewMutationOutcome::Rejected(invalid(
                    "PR mutation requires its validated native plan",
                ));
            }
            ReviewMutation::ConversationCreate { body } => (
                format!("{prefix}/issues/{number}/comments"),
                "POST",
                json!({"body":body}),
            ),
            ReviewMutation::InlineCreate {
                body,
                path,
                line,
                side,
                commit_id,
                start_line,
                start_side,
            } => {
                let mut payload =
                    json!({"body":body,"path":path,"line":line,"side":side,"commit_id":commit_id});
                if let Some(start_line) = start_line {
                    payload["start_line"] = json!(start_line);
                }
                if let Some(start_side) = start_side {
                    payload["start_side"] = json!(start_side);
                }
                (format!("{pull}/comments"), "POST", payload)
            }
            ReviewMutation::ReplyCreate {
                body,
                parent_comment_id,
            } => (
                format!("{pull}/comments/{parent_comment_id}/replies"),
                "POST",
                json!({"body":body}),
            ),
            ReviewMutation::PendingReviewCreate { commit_id } => (
                format!("{pull}/reviews"),
                "POST",
                json!({"commit_id":commit_id}),
            ),
            ReviewMutation::PendingReviewComment {
                body,
                review_node_id,
                path,
                position,
                commit_id,
            } => (
                "graphql".into(),
                "POST",
                json!({"query":"mutation($input:AddPullRequestReviewCommentInput!){addPullRequestReviewComment(input:$input){comment{id databaseId body viewerDidAuthor path position author{login} pullRequestReview{id}}}}","variables":{"input":{"pullRequestReviewId":review_node_id,"body":body,"path":path,"position":position,"commitOID":commit_id}}}),
            ),
            ReviewMutation::ReviewSubmit {
                body,
                event,
                pending_review_id,
                commit_id,
                comment,
                ..
            } => {
                let mut payload = json!({"body":body,"event":event});
                if !comment.is_empty() {
                    payload["comments"] = json!(comment);
                }
                if pending_review_id.is_none()
                    && let Some(commit_id) = commit_id
                {
                    payload["commit_id"] = json!(commit_id);
                }
                (
                    pending_review_id.map_or_else(
                        || format!("{pull}/reviews"),
                        |id| format!("{pull}/reviews/{id}/events"),
                    ),
                    "POST",
                    payload,
                )
            }
            ReviewMutation::ConversationEdit { comment_id, body } => (
                format!("{prefix}/issues/comments/{comment_id}"),
                "PATCH",
                json!({"body":body}),
            ),
            ReviewMutation::InlineEdit { comment_id, body } => (
                format!("{prefix}/pulls/comments/{comment_id}"),
                "PATCH",
                json!({"body":body}),
            ),
            ReviewMutation::ConversationDelete { comment_id } => (
                format!("{prefix}/issues/comments/{comment_id}"),
                "DELETE",
                Value::Null,
            ),
            ReviewMutation::InlineDelete { comment_id } => (
                format!("{prefix}/pulls/comments/{comment_id}"),
                "DELETE",
                Value::Null,
            ),
            ReviewMutation::ReviewerAdd { reviewer, team } => (
                format!("{pull}/requested_reviewers"),
                "POST",
                json!({"reviewers":reviewer,"team_reviewers":team}),
            ),
            ReviewMutation::ReviewerRemove { reviewer, team } => (
                format!("{pull}/requested_reviewers"),
                "DELETE",
                json!({"reviewers":reviewer,"team_reviewers":team}),
            ),
            ReviewMutation::MilestoneAssign { milestone_number } => (
                format!("{prefix}/issues/{number}"),
                "PATCH",
                json!({"milestone":milestone_number}),
            ),
            ReviewMutation::MilestoneCreate { title } => (
                format!("{prefix}/milestones"),
                "POST",
                json!({"title":title}),
            ),
            ReviewMutation::IssueEdit { title, body, .. } => {
                let mut fields = serde_json::Map::new();
                if let Some(title) = title {
                    fields.insert("title".into(), json!(title));
                }
                if let Some(body) = body {
                    fields.insert("body".into(), json!(body));
                }
                (
                    format!("{prefix}/issues/{number}"),
                    "PATCH",
                    Value::Object(fields),
                )
            }
            ReviewMutation::IssueAssigneeAdd { assignee } => (
                format!("{prefix}/issues/{number}/assignees"),
                "POST",
                json!({"assignees":assignee}),
            ),
            ReviewMutation::IssueAssigneeRemove { assignee } => (
                format!("{prefix}/issues/{number}/assignees"),
                "DELETE",
                json!({"assignees":assignee}),
            ),
            ReviewMutation::NotificationRead => (
                format!("notifications/threads/{number}"),
                "PATCH",
                Value::Null,
            ),
            ReviewMutation::NotificationDone => (
                format!("notifications/threads/{number}"),
                "DELETE",
                Value::Null,
            ),
        };
        let response = self
            .review_json_at(
                &request,
                endpoint,
                method,
                (!body.is_null()).then_some(body),
            )
            .await;
        let not_started = response.as_ref().err().is_some_and(request_not_sent);
        let response = match remote_result(response) {
            Ok(_)
                if matches!(
                    request.mutation,
                    ReviewMutation::ReviewerAdd { .. } | ReviewMutation::ReviewerRemove { .. }
                ) =>
            {
                remote_result(
                    self.review_json_at(
                        &request,
                        format!("{pull}/requested_reviewers"),
                        "GET",
                        None,
                    )
                    .await,
                )
            }
            result => result,
        };
        match response {
            Ok(value) => match validate_confirmation(value, &request) {
                Ok(value) => match self.validate_submitted_members_at(&request, &value).await {
                    Ok(()) => ReviewMutationOutcome::Confirmed(value),
                    Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
                },
                Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
            },
            Err(failure) if not_started => ReviewMutationOutcome::Rejected(failure),
            Err(failure) => ReviewMutationOutcome::OutcomeUnknown(failure),
        }
    }
}

fn validate_pending_review(
    review: &Value,
    request: &ReviewMutationRequest,
    id: u64,
    node: &str,
    commit: &str,
    marker: &str,
) -> Result<(), RemoteFailure> {
    if review.get("state").and_then(Value::as_str) != Some("PENDING")
        || review.get("id").and_then(Value::as_u64) != Some(id)
        || review.get("node_id").and_then(Value::as_str) != Some(node)
        || review.get("commit_id").and_then(Value::as_str) != Some(commit)
        || review.get("body").and_then(Value::as_str) != Some(marker)
        || review.pointer("/user/node_id").and_then(Value::as_str) != Some(&request.actor_node_id)
    {
        return Err(invalid("pending review identity, actor, or state differs from the captured review"));
    }
    Ok(())
}

fn review_capture_marker(request: &ReviewMutationRequest) -> String {
    use sha2::{Digest, Sha256};
    // A new explicit submit may resume the same private draft after the previous outcome was closed.
    let capture = serde_json::to_vec(&(
        &request.resource, &request.parent_node_id, &request.actor_node_id, &request.mutation,
    )).expect("serialize the immutable GitHub review capture");
    format!("<!-- Forge pending review {:x} -->", Sha256::digest(capture))
}

fn validate_review_members(
    observed: &[PendingReviewMember],
    comments: &[ReviewSubmissionComment],
    replies: &[ReviewReplyTarget<'_>],
) -> Result<(), RemoteFailure> {
    use crate::review_mutation::DiffSide;
    if observed.len() != comments.len() + replies.len() {
        return Err(invalid("GitHub review membership differs from capture"));
    }
    let mut inline = observed.iter().filter(|item| item.in_reply_to.is_none());
    for captured in comments {
        let matched = inline.next().is_some_and(|item| {
            item.body == captured.body && item.path == captured.path && item.line == Some(captured.line)
                && item.side.as_deref() == Some(match captured.side {
                    DiffSide::Left => "LEFT",
                    DiffSide::Right => "RIGHT",
                })
        });
        if !matched {
            return Err(invalid("GitHub review inline comments differ from capture"));
        }
    }
    if inline.next().is_some() {
        return Err(invalid("GitHub review has an uncaptured inline comment"));
    }
    let mut actual: Vec<_> = observed.iter().filter_map(|item| {
        item.in_reply_to.map(|parent| (parent, item.body.as_str()))
    }).collect();
    let mut expected: Vec<_> = replies.iter().map(|item| (item.root_comment_id, item.body)).collect();
    actual.sort_unstable();
    expected.sort_unstable();
    if actual != expected {
        return Err(invalid("GitHub review replies differ from capture"));
    }
    Ok(())
}

fn validate_confirmation(
    value: Value,
    request: &ReviewMutationRequest,
) -> Result<Value, RemoteFailure> {
    if let ReviewMutation::PullRequestCreate {
        repository_node_id,
        title,
        body,
        base,
        head,
        head_commit,
        draft,
    } = &request.mutation
    {
        if value
            .get("number")
            .and_then(Value::as_u64)
            .is_none_or(|number| number == 0 || number > i32::MAX as u64)
            || value
                .get("node_id")
                .and_then(Value::as_str)
                .is_none_or(str::is_empty)
            || value.get("title").and_then(Value::as_str) != Some(title)
            || match value.get("body") {
                Some(Value::Null) => !body.is_empty(),
                Some(Value::String(observed)) => observed != body,
                _ => true,
            }
            || value.get("draft").and_then(Value::as_bool) != Some(*draft)
            || value.pointer("/base/ref").and_then(Value::as_str) != Some(base)
            || value.pointer("/head/ref").and_then(Value::as_str) != Some(head)
            || value.pointer("/head/sha").and_then(Value::as_str) != Some(head_commit)
            || value.pointer("/base/repo/node_id").and_then(Value::as_str)
                != Some(repository_node_id)
            || value.pointer("/user/node_id").and_then(Value::as_str)
                != Some(&request.actor_node_id)
        {
            return Err(invalid(
                "PR creation confirmation changed captured identity or text",
            ));
        }
        return Ok(value);
    }
    let expected_body = match &request.mutation {
        ReviewMutation::ConversationCreate { body }
        | ReviewMutation::InlineCreate { body, .. }
        | ReviewMutation::ReplyCreate { body, .. }
        | ReviewMutation::ConversationEdit { body, .. }
        | ReviewMutation::InlineEdit { body, .. }
        | ReviewMutation::ReviewSubmit { body, .. } => Some(body),
        _ => None,
    };
    if let Some(body) = expected_body
        && (value.get("body").and_then(Value::as_str) != Some(body)
            || value.pointer("/user/node_id").and_then(Value::as_str)
                != Some(&request.actor_node_id)
            || value
                .get("id")
                .and_then(Value::as_u64)
                .is_none_or(|id| id == 0))
    {
        return Err(invalid(
            "remote write confirmation does not match captured body and actor",
        ));
    }
    if let ReviewMutation::PendingReviewComment {
        body,
        review_node_id,
        ..
    } = &request.mutation
    {
        let comment = value
            .pointer("/data/addPullRequestReviewComment/comment")
            .ok_or_else(|| invalid("pending comment response is missing"))?;
        if comment.get("body").and_then(Value::as_str) != Some(body)
            || comment.get("viewerDidAuthor").and_then(Value::as_bool) != Some(true)
            || comment
                .pointer("/pullRequestReview/id")
                .and_then(Value::as_str)
                != Some(review_node_id)
        {
            return Err(invalid(
                "pending comment confirmation changed capture identity",
            ));
        }
    }
    let matches = match &request.mutation {
        ReviewMutation::PullRequestTransition { desired, .. } => match desired {
            crate::pull_request::DesiredPullRequestState::Closed => {
                value.get("state").and_then(Value::as_str) == Some("CLOSED")
            }
            crate::pull_request::DesiredPullRequestState::Open => {
                value.get("state").and_then(Value::as_str) == Some("OPEN")
                    && value.get("isDraft").and_then(Value::as_bool) == Some(false)
            }
            crate::pull_request::DesiredPullRequestState::Draft => {
                value.get("state").and_then(Value::as_str) == Some("OPEN")
                    && value.get("isDraft").and_then(Value::as_bool) == Some(true)
            }
        },
        ReviewMutation::PullRequestEdit { title, body, .. } => {
            title
                .as_ref()
                .is_none_or(|title| value.get("title").and_then(Value::as_str) == Some(title))
                && body
                    .as_ref()
                    .is_none_or(|body| value.get("body").and_then(Value::as_str) == Some(body))
        }
        ReviewMutation::PullRequestStep { action, .. } => match action {
            crate::review_mutation::PullRequestAction::Close => {
                value.get("state").and_then(Value::as_str) == Some("CLOSED")
            }
            crate::review_mutation::PullRequestAction::Reopen => {
                value.get("state").and_then(Value::as_str) == Some("OPEN")
            }
            crate::review_mutation::PullRequestAction::Draft => {
                value.get("state").and_then(Value::as_str) == Some("OPEN")
                    && value.get("isDraft").and_then(Value::as_bool) == Some(true)
            }
            crate::review_mutation::PullRequestAction::Ready => {
                value.get("state").and_then(Value::as_str) == Some("OPEN")
                    && value.get("isDraft").and_then(Value::as_bool) == Some(false)
            }
        },
        ReviewMutation::ReviewerAdd { reviewer, team }
        | ReviewMutation::ReviewerRemove { reviewer, team } => {
            let expected_present = matches!(request.mutation, ReviewMutation::ReviewerAdd { .. });
            let users = value.get("users").and_then(Value::as_array);
            let teams = value.get("teams").and_then(Value::as_array);
            users.zip(teams).is_some_and(|(users, teams)| {
                reviewer.iter().all(|name| {
                    users.iter().any(|user| {
                        user.get("login")
                            .and_then(Value::as_str)
                            .is_some_and(|login| login.eq_ignore_ascii_case(name))
                    }) == expected_present
                }) && team.iter().all(|name| {
                    teams.iter().any(|team| {
                        team.get("slug")
                            .and_then(Value::as_str)
                            .is_some_and(|slug| slug.eq_ignore_ascii_case(name))
                    }) == expected_present
                })
            })
        }
        ReviewMutation::InlineCreate {
            path,
            line,
            commit_id,
            side,
            start_line,
            start_side,
            ..
        } => {
            value.get("path").and_then(Value::as_str) == Some(path)
                && value.get("line").and_then(Value::as_u64) == Some(u64::from(*line))
                && value.get("commit_id").and_then(Value::as_str) == Some(commit_id)
                && value.get("side") == Some(&json!(side))
                && start_line.is_none_or(|line| {
                    value.get("start_line").and_then(Value::as_u64) == Some(u64::from(line))
                })
                && start_side
                    .as_ref()
                    .is_none_or(|side| value.get("start_side") == Some(&json!(side)))
        }
        ReviewMutation::ReplyCreate {
            parent_comment_id, ..
        } => value.get("in_reply_to_id").and_then(Value::as_u64) == Some(*parent_comment_id),
        ReviewMutation::ConversationEdit { comment_id, .. }
        | ReviewMutation::InlineEdit { comment_id, .. } => {
            value.get("id").and_then(Value::as_u64) == Some(*comment_id)
        }
        ReviewMutation::PendingReviewCreate { commit_id } => {
            value.get("state").and_then(Value::as_str) == Some("PENDING")
                && value.get("commit_id").and_then(Value::as_str) == Some(commit_id)
                && value.pointer("/user/node_id").and_then(Value::as_str)
                    == Some(&request.actor_node_id)
                && value
                    .get("id")
                    .and_then(Value::as_u64)
                    .is_some_and(|id| id > 0)
        }
        ReviewMutation::ReviewSubmit {
            event,
            pending_review_id,
            ..
        } => {
            let expected = match event {
                crate::review_mutation::ReviewEvent::Approve => "APPROVED",
                crate::review_mutation::ReviewEvent::RequestChanges => "CHANGES_REQUESTED",
                crate::review_mutation::ReviewEvent::Comment => "COMMENTED",
            };
            value.get("state").and_then(Value::as_str) == Some(expected)
                && pending_review_id
                    .is_none_or(|id| value.get("id").and_then(Value::as_u64) == Some(id))
        }
        ReviewMutation::MilestoneAssign { milestone_number } => {
            value.get("number").and_then(Value::as_u64) == Some(request.resource.number)
                && value.pointer("/milestone/number").and_then(Value::as_u64) == *milestone_number
        }
        ReviewMutation::MilestoneCreate { title } => {
            value.get("title").and_then(Value::as_str) == Some(title)
                && value
                    .get("number")
                    .and_then(Value::as_u64)
                    .is_some_and(|number| number > 0)
        }
        ReviewMutation::IssueEdit {
            title,
            body,
            add_assignees,
            remove_assignees,
        } => {
            value.get("number").and_then(Value::as_u64) == Some(request.resource.number)
                && title
                    .as_ref()
                    .is_none_or(|title| value.get("title").and_then(Value::as_str) == Some(title))
                && body
                    .as_ref()
                    .is_none_or(|body| value.get("body").and_then(Value::as_str) == Some(body))
                && confirm_assignees(&value, add_assignees, remove_assignees)
        }
        ReviewMutation::IssueAssigneeAdd { assignee } => {
            value.get("number").and_then(Value::as_u64) == Some(request.resource.number)
                && confirm_assignees(&value, assignee, &[])
        }
        ReviewMutation::IssueAssigneeRemove { assignee } => {
            value.get("number").and_then(Value::as_u64) == Some(request.resource.number)
                && confirm_assignees(&value, &[], assignee)
        }
        _ => true,
    };
    if !matches {
        return Err(invalid(
            "remote response does not confirm the captured mutation target",
        ));
    }
    Ok(value)
}

fn confirm_assignees(value: &Value, added: &[String], removed: &[String]) -> bool {
    if added.is_empty() && removed.is_empty() {
        return true;
    }
    let Some(assignee) = value.get("assignees").and_then(Value::as_array) else {
        return false;
    };
    let mut login = std::collections::HashSet::new();
    for entry in assignee {
        let Some(name) = entry.get("login").and_then(Value::as_str) else {
            return false;
        };
        login.insert(name.to_ascii_lowercase());
    }
    added
        .iter()
        .all(|name| login.contains(&name.to_ascii_lowercase()))
        && removed
            .iter()
            .all(|name| !login.contains(&name.to_ascii_lowercase()))
}

fn encode_component(value: &str) -> String {
    let mut encoded = String::with_capacity(value.len());
    for byte in value.bytes() {
        if byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.' | b'~') {
            encoded.push(char::from(byte));
        } else {
            use std::fmt::Write;
            write!(encoded, "%{byte:02X}").expect("string write");
        }
    }
    encoded
}

fn invalid(message: impl Into<String>) -> RemoteFailure {
    RemoteFailure {
        kind: RemoteFailureKind::InvalidResponse,
        message: message.into(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::review_mutation::DiffSide;

    #[test]
    fn draft_creation_confirmation_accepts_null_only_for_a_blank_body() {
        let head_commit = "a".repeat(40);
        let mut request = ReviewMutationRequest {
            parent_node_id: None,
            resource: crate::recovery::RecoveryResource {
                repository: crate::model::GithubRepositoryId::new("github.com", "owner", "repo")
                    .unwrap(),
                kind: crate::recovery::RecoveryResourceKind::Repository,
                number: 0,
            },
            operation_id: "create".into(),
            actor_node_id: "actor".into(),
            edit_sequence: Some(1),
            draft_target: Some("pr:create".into()),
            mutation: ReviewMutation::PullRequestCreate {
                repository_node_id: "repo".into(),
                title: "First commit".into(),
                body: String::new(),
                base: "main".into(),
                head: "feature".into(),
                head_commit: head_commit.clone(),
                draft: true,
            },
        };
        let mut receipt = json!({
            "number": 7, "node_id": "pr", "title": "First commit", "body": null,
            "draft": true, "base": {"ref": "main", "repo": {"node_id": "repo"}},
            "head": {"ref": "feature", "sha": head_commit}, "user": {"node_id": "actor"}
        });
        assert!(validate_confirmation(receipt.clone(), &request).is_ok());
        receipt["body"] = json!("");
        assert!(validate_confirmation(receipt.clone(), &request).is_ok());
        let ReviewMutation::PullRequestCreate { body, .. } = &mut request.mutation else {
            unreachable!()
        };
        *body = "Template\n".into();
        receipt["body"] = Value::Null;
        assert!(validate_confirmation(receipt.clone(), &request).is_err());
        receipt["body"] = json!("Template");
        assert!(validate_confirmation(receipt.clone(), &request).is_err());
        receipt["body"] = json!("Template\n");
        assert!(validate_confirmation(receipt, &request).is_ok());
    }

    #[test]
    fn pending_review_marker_binds_the_immutable_capture_across_explicit_attempts() {
        let mut request = ReviewMutationRequest {
            parent_node_id: Some("pr".into()),
            resource: crate::recovery::RecoveryResource {
                repository: crate::model::GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
                kind: crate::recovery::RecoveryResourceKind::PullRequest,
                number: 7,
            },
            operation_id: "first-attempt".into(),
            actor_node_id: "actor".into(),
            edit_sequence: Some(1),
            draft_target: Some("review:submission".into()),
            mutation: ReviewMutation::ReviewSubmit {
                body: "summary".into(),
                event: crate::review_mutation::ReviewEvent::Comment,
                pending_review_id: None,
                commit_id: Some("a".repeat(40)),
                pending_comment: Some(vec![]),
                comment: vec![],
                reply: vec![ReviewSubmissionReply { parent_comment_id: 17, body: "reply".into() }],
            },
        };
        let marker = review_capture_marker(&request);
        request.operation_id = "later-attempt".into();
        request.edit_sequence = Some(5);
        assert_eq!(review_capture_marker(&request), marker);
        let ReviewMutation::ReviewSubmit { reply, .. } = &mut request.mutation else { unreachable!() };
        reply[0].body = "edited reply".into();
        assert_ne!(review_capture_marker(&request), marker);
    }

    #[test]
    fn review_membership_checks_reply_parent_and_exact_body_before_submission() {
        let comments = [ReviewSubmissionComment {
            body: "finding".into(),
            path: "file.rs".into(),
            line: 6,
            side: DiffSide::Right,
            start_line: None,
            start_side: None,
        }];
        let replies = [ReviewReplyTarget {
            thread: "thread".into(),
            root_comment_id: 17,
            body: "exact reply",
        }];
        let inline = PendingReviewMember {
            id: 21,
            node_id: "inline".into(),
            body: "finding".into(),
            path: "file.rs".into(),
            commit_id: "a".repeat(40),
            position: None,
            line: Some(6),
            side: Some("RIGHT".into()),
            in_reply_to: None,
        };
        let reply = PendingReviewMember {
            id: 22,
            node_id: "reply".into(),
            body: "exact reply".into(),
            in_reply_to: Some(17),
            ..inline.clone()
        };
        let mut observed = [inline, reply];
        assert!(validate_review_members(&observed, &comments, &replies).is_ok());
        assert!(validate_review_members(&observed[..1], &comments, &replies).is_err());
        observed[1].in_reply_to = Some(18);
        assert!(validate_review_members(&observed, &comments, &replies).is_err());
        observed[1].in_reply_to = Some(17);
        observed[1].body = "other reply".into();
        assert!(validate_review_members(&observed, &comments, &replies).is_err());
    }
}
