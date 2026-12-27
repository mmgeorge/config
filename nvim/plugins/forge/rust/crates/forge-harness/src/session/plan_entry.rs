//! Carry pending feedback into plan prompts and across submitted revisions.

use super::*;

/// Get the plan the current task drafts or implements.
fn current_plan_record(session: &Session) -> Result<Option<PlanRecord>> {
    Ok(session.view.session_cache.runtime()?.active_plan().cloned())
}

/// Point the plan at the submission or amendment that replaces its reviewed document.
///
/// Feedback a prompt carried retires with the replaced document. Unsent comments move to the
/// new revision and unsent edits stay pending. Get the approval an automatic task can record,
/// or none while any feedback has yet to reach the planner.
pub(super) fn replace_reviewed_revision(
    session: &Session,
    plan: &mut PlanRecord,
    submitted: &mut crate::plan::PlanRevisionWrite,
    revision: u32,
    scope: &crate::session::provider::InvocationScope,
) -> Result<Option<crate::task::SubmittedApproval>> {
    // The history names the replaced revision, so read it before the record moves on.
    let sent = session.view.plan_file.review_comment_history(plan)?;
    let comments = session
        .view
        .plan_file
        .review_comment_snapshot(&session.info.id, &plan.id)?;
    let has_unsent_comment = comments.has_unsent_comment(&sent);
    let unplaced = comments.carry_unsent(&sent, submitted, |body, attachments| {
        crate::session::review_feedback::prepare_body(
            session.info.workspace.as_ref(),
            body,
            attachments,
        )
    })?;
    let feedback_sent = plan.replace_submission(
        revision,
        submitted.document.version,
        submitted.digest.clone(),
        sent,
        unplaced,
        has_unsent_comment,
    );
    Ok(feedback_sent.then(|| crate::task::SubmittedApproval {
        scope: scope.clone(),
        digest: submitted.digest.clone(),
    }))
}

/// Prepare the planner's input for one provider turn while a plan awaits review or revision.
///
/// A message during review is a plan discussion. It keeps the user's words unmodified and
/// carries the review comments and edits pending on the plan in the form a revision request
/// uses, so a revision the discussion leads to keeps the edits and answers the comments.
/// A revision request carries them itself. Either way the prompt delivered them, which this
/// records, so a later model revision retires them instead of replaying them at acceptance.
pub(super) fn plan_turn_input(
    session: &Session,
    input: ProviderInput,
    mode: PromptMode,
) -> Result<ProviderInput> {
    if mode == PromptMode::PlanDiscussion {
        let review = pending_plan_review(session)?;
        return Ok(input.plan_discussion(review));
    }
    if PlanPrompt::is_revision_request(input.turn())
        && let Some(plan) = current_plan_record(session)?
    {
        session.view.plan_file.record_sent_review(&plan)?;
    }
    Ok(input)
}

/// Collect the review comments and edits pending on the plan under review, and record that
/// the prompt about to carry them delivered them.
fn pending_plan_review(session: &Session) -> Result<Option<forge_provider_api::forge::PendingPlanReview>> {
    let Some(plan) = current_plan_record(session)? else {
        return Ok(None);
    };
    let Some(digest) = plan.review_digest.as_deref() else {
        return Ok(None);
    };
    let reviewed = session
        .view
        .plans()
        .capture_plan_review(&plan.id, digest)
        .context("read the review pending on the discussed plan")?;
    let saved = crate::plan::saved_review_comments(&reviewed)?;
    let annotation = crate::session::review_feedback::prepare_annotations(
        session.info.workspace.as_ref(),
        &reviewed.rendered,
        saved,
    )?;
    let comments = if annotation.is_empty() {
        String::new()
    } else {
        forge_plan_review::feedback::render(&reviewed.document, &annotation)?
    };
    let comments =
        crate::plan::with_unplaced_comments(comments, &plan.unplaced_review_comments);
    let review = forge_provider_api::forge::PendingPlanReview::new(
        forge_provider_api::forge::ReviewFeedback::new(None, comments),
        plan.manual_changes.clone(),
    );
    if review.is_some() {
        session.view.plan_file.record_sent_review(&plan)?;
    }
    Ok(review)
}
