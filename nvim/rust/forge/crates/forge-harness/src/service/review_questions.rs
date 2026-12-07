use super::*;
use crate::broker::publication::SessionUpdate;
use crate::broker::review_question::{
    CommentAnswerActivity, ReviewAnswerModel, ReviewAnswerProgress,
};
use crate::exchange::ExchangeState;
use crate::plan::review_answer::ReviewAnswerScope;
use crate::session::state_machine::SessionPhase;
use crate::timeline::stream::{EntryDetail, TimelineOperation, TimelinePatch};

#[derive(Default)]
struct ReviewAnswerActivity {
    exchange: Option<CommentAnswerActivity>,
    reasoning_summary: Option<String>,
}

impl ReviewAnswerActivity {
    fn observe(&mut self, patch: &TimelinePatch) -> bool {
        let mut exchange = None;
        let mut reasoning_summary = None;
        for operation in &patch.operation {
            let (TimelineOperation::Insert { entry, .. }
            | TimelineOperation::Replace { entry, .. }
            | TimelineOperation::ClockPaused { entry, .. }
            | TimelineOperation::AgentWait { entry, .. }
            | TimelineOperation::ToolLifecycle { entry, .. }) = operation
            else {
                continue;
            };
            match &entry.detail {
                EntryDetail::Exchange {
                    state, activity, ..
                } if matches!(state, ExchangeState::Running | ExchangeState::Finalizing) => {
                    exchange = Some(activity);
                }
                EntryDetail::Status {
                    status,
                    status_thoughts: true,
                    ..
                } => {
                    if let SessionPhase::Working {
                        reasoning_summary: Some(summary),
                        ..
                    } = status.as_ref()
                    {
                        reasoning_summary = Some(Some(summary.as_str()));
                    }
                }
                EntryDetail::Status {
                    status_thoughts: false,
                    ..
                } => reasoning_summary = Some(None),
                _ => {}
            }
        }
        let mut changed = false;
        if let Some(exchange) = exchange
            && self.exchange.as_ref() != Some(exchange)
        {
            self.exchange = Some(exchange.clone());
            changed = true;
        }
        if let Some(reasoning_summary) = reasoning_summary
            && self.reasoning_summary.as_deref() != reasoning_summary
        {
            self.reasoning_summary = reasoning_summary.map(str::to_owned);
            changed = true;
        }
        changed
    }
}
pub(super) async fn answer(
    registry: Arc<SessionControllerRegistry>,
    source: Arc<SessionController>,
    request: Request,
    message_sink: &MessageSender,
) -> Result<()> {
    let (document, questions, selection) = source
        .broker
        .lock()
        .await
        .prepare_review_questions(&request.params)?;
    let mut pending = tokio::task::JoinSet::new();
    let request_id = request.id;
    let mut chains = HashMap::<_, Vec<_>>::new();
    for question in questions {
        chains
            .entry(question.answer_session)
            .or_default()
            .push(question);
    }
    for (answer_session, questions) in chains {
        let registry = Arc::clone(&registry);
        let source = Arc::clone(&source);
        let document = document.clone();
        let selection = selection.clone();
        let message_sink = message_sink.clone();
        let lane = source
            .review_answer_lane
            .lock()
            .await
            .entry(answer_session)
            .or_default()
            .clone();
        pending.spawn(async move {
            let _turn = lane.lock().await;
            let child = review_standby::claim(
                &registry,
                &source,
                answer_session,
                &selection,
                &message_sink,
            )
            .await?;
            for question in questions {
                if !source.plan_review.question_pending(&document, &question)? {
                    continue;
                }
                let scope = ReviewAnswerScope::new(
                    Arc::clone(&source.plan_review),
                    document.clone(),
                    question,
                );
                answer_question(&child, scope, &selection, &message_sink, request_id).await?;
            }
            Ok::<(), anyhow::Error>(())
        });
    }
    let mut failures = Vec::new();
    while let Some(result) = pending.join_next().await {
        match result {
            Ok(Ok(())) => {}
            Ok(Err(error)) => failures.push(format!("{error:#}")),
            Err(error) => failures.push(format!("review answer task failed: {error}")),
        }
    }
    ensure!(failures.is_empty(), "{}", failures.join("\n"));
    message_sink
        .send_response(Response::success(
            request.id,
            json!({"annotation":source.plan_review.annotations(&document)?}),
        )?)
        .await?;
    Ok(())
}

/// Resume the chain's durable provider binding, or fork the source for its first Ask.
pub(super) async fn open_answer_session(
    registry: &Arc<SessionControllerRegistry>,
    source: &str,
    answer_session: uuid::Uuid,
    message_sink: &MessageSender,
) -> Result<Arc<SessionController>> {
    let id = answer_session.to_string();
    let saved = crate::storage::HistoryReader::current(std::path::Path::new(
        &registry.initialize.data_root,
    ))?
    .load_session(&id)?;
    if let Some(saved) = saved {
        ensure!(
            saved.purpose == crate::session::SessionPurpose::PlanReviewAnswer,
            "review answer session has the wrong purpose"
        );
        let child = registry.resolve_reopening(&id).await?;
        registry
            .await_provider_fork(&id, &child, message_sink)
            .await?;
        return Ok(child);
    }
    let (child, gate) = start_session_fork(
        registry.clone(),
        source.to_owned(),
        json!({"name":"Plan Review answer"}),
        None,
        crate::broker::ForkTarget::PlanReviewAnswer(answer_session),
        message_sink,
    )
    .await?;
    gate.wait().await?;
    Ok(child)
}

async fn answer_question(
    child: &SessionController,
    scope: Arc<ReviewAnswerScope>,
    selection: &ReviewAnswerModel,
    message_sink: &MessageSender,
    request_id: u64,
) -> Result<()> {
    let (sink, updates) = crate::broker::publication::channel();
    let generation = child.provider_lane.read().await;
    let catalog_result = match selection {
        ReviewAnswerModel::Override(_) => {
            let job = child.broker.lock().await.prepare_configuration_catalog()?;
            Some(job.run().await?)
        }
        ReviewAnswerModel::Inherited { .. } => None,
    };
    drop(generation);
    let result = observe_answer(
        child.exchange_owner.review_question(
            scope,
            selection.clone(),
            catalog_result,
            sink,
            message_sink.clone(),
        ),
        updates,
        message_sink.clone(),
        request_id,
    )
    .await?;
    if let Some(error) = result.response.error() {
        anyhow::bail!(
            "review question dispatch failed ({}): {}",
            error.code,
            error.message
        );
    }
    Ok(())
}

/// Forward review progress and drain accepted updates when the answer settles.
async fn observe_answer(
    answer: impl std::future::Future<Output = Result<crate::broker::DispatchResult>>,
    mut updates: crate::broker::publication::SessionUpdateStream,
    sink: MessageSender,
    request_id: u64,
) -> Result<crate::broker::DispatchResult> {
    let (finished, mut completion) = tokio::sync::oneshot::channel();
    let forwarder = tokio::spawn(async move {
        let mut model: Option<ReviewAnswerProgress> = None;
        let mut activity = ReviewAnswerActivity::default();
        let mut publish = |update| -> Result<()> {
            if let SessionUpdate::ReviewAnswerStarted { progress } = update {
                progress.publish(&sink, request_id, None, None)?;
                model = Some(progress);
            } else if let Some(model) = &model
                && let SessionUpdate::DocumentChanged { patch } = update
            {
                if activity.observe(&patch) {
                    model.publish(
                        &sink,
                        request_id,
                        activity.exchange.as_ref(),
                        activity.reasoning_summary.as_deref(),
                    )?;
                }
            }
            Ok(())
        };
        loop {
            tokio::select! {
                _ = &mut completion => {
                    updates.close();
                    break;
                }
                update = updates.recv() => {
                    let Some(update) = update? else { return Ok(()); };
                    publish(update)?;
                }
            }
        }
        while let Some(update) = updates.recv().await? {
            publish(update)?;
        }
        Ok(())
    });
    let result = answer.await;
    let _ = finished.send(());
    let forwarded = forwarder
        .await
        .context("review publication worker failed")
        .and_then(|result| result);
    match (result, forwarded) {
        (Ok(result), Ok(())) => Ok(result),
        (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
        (Err(error), Err(publication)) => {
            Err(error.context(format!("review publication also failed: {publication:#}")))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::state_machine::WorkflowActivity;
    use crate::timeline::TimelineEntry;

    #[test]
    fn review_progress_suppresses_a_summary_restored_in_the_same_patch() {
        let mut activity = ReviewAnswerActivity {
            exchange: None,
            reasoning_summary: Some("original".into()),
        };
        let status = |summary: &str, status_thoughts| {
            let entry = TimelineEntry::Status {
                id: "session:status".into(),
                created_at_ms: 0,
                status: SessionPhase::Working {
                    duration_ms: 0,
                    started_at_ms: None,
                    activity: WorkflowActivity::Working,
                    reasoning_summary: Some(summary.into()),
                    running_tool: None,
                    execution: None,
                },
                status_thoughts,
                agents: Vec::new(),
                checks: None,
            };
            TimelineOperation::Replace {
                index: 0,
                entry: (&entry).into(),
            }
        };
        let patch = |operation| TimelinePatch {
            session_id: "session".into(),
            base_revision: 1,
            revision: 2,
            operation,
        };
        assert!(!activity.observe(&patch(vec![
            status("intermediate", false),
            status("original", true),
        ])));
        assert!(activity.observe(&patch(vec![status("hidden", false)])));
        assert_eq!(activity.reasoning_summary, None);
    }
}
