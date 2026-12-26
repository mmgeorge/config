//! Apply provider tool updates and acknowledge them after the editor receives the changes.
use super::exchange::jobs::ExchangeJob;
use super::*;
use crate::session::provider::CallbackReply;

#[derive(Debug, thiserror::Error)]
enum ToolRejectedError {
    #[error("another tool request is already in progress")]
    Busy,
    #[error("tool request has no current task")]
    TaskMissing,
    #[error("tool request has no task permit")]
    PermitMissing,
    #[error("tool request has no active plan")]
    PlanMissing,
    #[error("unsupported tool request")]
    Unsupported,
    #[error("file callback must contain one file change")]
    MultipleMutations,
}

impl From<ToolRejectedError> for crate::error::HarnessError {
    fn from(error: ToolRejectedError) -> Self {
        Self::Rejected(error.to_string())
    }
}

fn callback_error(error: &crate::error::HarnessError) -> ProviderError {
    use forge_provider_api::error::{ProviderErrorKind, ProviderOperation, ProviderOperationError};
    if matches!(error.kind(), crate::error::HarnessError::Rejected(_)) {
        ProviderError::from(ProviderOperationError::new(
            ProviderOperation::TurnStart,
            ProviderErrorKind::Rejected,
        ))
    } else if matches!(error.kind(), crate::error::HarnessError::Sqlite(_)) {
        ProviderError::from(
            ProviderOperationError::new(ProviderOperation::TurnStart, ProviderErrorKind::Runtime)
                .at_phase(
                    forge_provider_api::ProviderPhase::Persistence,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
        )
    } else {
        crate::session::provider::lifecycle_error::classify_source(
            ProviderOperation::TurnStart,
            error,
        )
    }
}

/// The tools one turn can call. Dropping them closes the provider's access.
pub(in crate::session) struct TurnTools {
    requests: tokio::sync::mpsc::Receiver<crate::session::provider::CallbackRequest>,
    /// The one change the session is applying for a tool.
    callback: Option<PendingCallback>,
    pub(in crate::session) permit: Option<crate::session::tasks::TaskCallbackPermit>,
    admission: Arc<crate::session::provider::tool_admission::ToolAdmission>,
    _checks: crate::session::checks::CheckToolLease,
    _repository: crate::session::tools::repository::RepositoryToolLease,
    _inspection: crate::session::tools::session::InspectionLease,
    _lsp: crate::session::tools::lsp::LspLease,
}

impl TurnTools {
    pub(in crate::session) fn new(
        requests: tokio::sync::mpsc::Receiver<crate::session::provider::CallbackRequest>,
        permit: Option<crate::session::tasks::TaskCallbackPermit>,
        admission: Arc<crate::session::provider::tool_admission::ToolAdmission>,
        checks: crate::session::checks::CheckToolLease,
        repository: crate::session::tools::repository::RepositoryToolLease,
        inspection: crate::session::tools::session::InspectionLease,
        lsp: crate::session::tools::lsp::LspLease,
    ) -> Self {
        Self {
            requests,
            callback: None,
            permit,
            admission,
            _checks: checks,
            _repository: repository,
            _inspection: inspection,
            _lsp: lsp,
        }
    }

    /// Wait for a tool request while no other request is being applied.
    pub(in crate::session) async fn next(
        &mut self,
    ) -> Box<crate::session::provider::CallbackRequest> {
        if self.callback.is_none()
            && let Some(request) = self.requests.recv().await
        {
            return Box::new(request);
        }
        std::future::pending().await
    }

    pub(in crate::session) fn is_busy(&self) -> bool {
        self.callback.is_some()
    }

    /// Answer the callbacks still waiting before their native invocation ends.
    pub(in crate::session) fn reject_callbacks(&mut self) {
        if let Some(callback) = self.callback.as_mut() {
            callback.reply();
        }
        self.requests.close();
        while let Ok(request) = self.requests.try_recv() {
            request.reject(ProviderError::Cancelled);
        }
    }

    /// Refuse tool calls after the turn's acknowledgment, and let its checks keep running.
    pub(in crate::session) fn finish(&self) -> Result<()> {
        self.admission.finish_call()?;
        Ok(())
    }
}

pub(crate) struct PendingCallback {
    batch: crate::session::provider::TurnUpdate,
    reply: Option<tokio::sync::oneshot::Sender<Result<CallbackReply, ProviderError>>>,
    applied: Option<CallbackReply>,
    permit: Option<crate::task::TaskPermit>,
    id: crate::session::provider::threads::TurnMutationId,
}

impl PendingCallback {
    /// Only definite validation failures can release a submission for another attempt.
    fn submission_failed(
        pending: &mut Option<Self>,
        error: crate::HarnessError,
    ) -> Result<ExchangeAction> {
        let reason = match error.kind() {
            crate::HarnessError::ResolutionTimeoutError(timeout) => timeout.to_string(),
            crate::HarnessError::PlanChecksChanged => error.to_string(),
            _ => return Err(error),
        };
        let live = pending
            .take()
            .context("rejected plan submission has no pending callback")?;
        live.batch.reject();
        if let Some(reply) = live.reply {
            let _ = reply.send(Ok(CallbackReply::PlanRejected(reason)));
        }
        Ok(ExchangeAction::Wait)
    }

    /// An applied change stays valid if the editor disconnects before acknowledgement.
    pub(super) fn reply(&mut self) {
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(
                self.applied
                    .take()
                    .ok_or(ProviderError::MutationUnconfirmed),
            );
        }
    }
}

impl Session {
    pub(super) fn apply_callback(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
        request: crate::session::provider::CallbackRequest,
    ) -> Result<ExchangeAction> {
        if running.turn.answered()
            || *running.turn.scope() != request.scope
            || running.turn.stopping()
        {
            request.reject(ProviderError::Cancelled);
            return Ok(ExchangeAction::Wait);
        }
        if !request.batch.report().host_file_changes.is_empty() {
            let applied = (|| -> Result<_> {
                crate::error::ensure!(running.tools.callback.is_none(), ToolRejectedError::Busy);
                crate::error::ensure!(
                    request.batch.report().host_file_changes.len() == 1,
                    ToolRejectedError::MultipleMutations
                );
                let change = &request.batch.report().host_file_changes[0];
                crate::error::ensure!(
                    change.scope == request.scope && change.call_id == request.call_id,
                    "file change belongs to a different tool call"
                );
                let id = crate::session::provider::threads::TurnMutationId {
                    batch_revision: request.batch.revision,
                    kind: crate::session::provider::threads::TurnMutationKind::FileChange,
                    ordinal: 0,
                };
                let guard = Self::reserve_host_file_change(
                    active.record(),
                    change,
                    id,
                    running.turn.settlement(),
                )?;
                let changed = {
                    let mut timeline = SessionTimeline::lock(&self.view.timeline)?;
                    active.update(&mut timeline, |exchange| {
                        Ok(exchange.record_host_file_change(change)?)
                    })?
                };
                self.commit_host_file_change(change, guard, changed)?;
                let patch = self.refresh_live_exchange(active)?;
                Ok((id, patch))
            })();
            let (id, patch) = match applied {
                Ok(value) => value,
                Err(error) => {
                    let _ = request.reply.send(Err(callback_error(&error)));
                    return Err(error);
                }
            };
            running.tools.callback = Some(PendingCallback {
                batch: request.batch.accept(),
                reply: Some(request.reply),
                applied: Some(CallbackReply::Applied),
                permit: None,
                id,
            });
            let pending_updates =
                self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
            return Ok(ExchangeAction::Run(ExchangeJob::SendMutation {
                cell: running.turn.settlement().clone(),
                id,
                updates: pending_updates,
            }));
        }
        if request.batch.report().goal_request.is_some() {
            if let Err(error) = self.validate_goal_request(running, &request) {
                request.reject(callback_error(&error));
                return Ok(ExchangeAction::Wait);
            }
            request.batch.accept();
            let _ = request.reply.send(Ok(CallbackReply::Applied));
            return Ok(ExchangeAction::Wait);
        }
        let prepared = (|| -> Result<_> {
            crate::error::ensure!(running.tools.callback.is_none(), ToolRejectedError::Busy);
            let task = self
                .tasks
                .current()?
                .ok_or(ToolRejectedError::TaskMissing)?;
            running
                .plan
                .task
                .as_ref()
                .ok_or(ToolRejectedError::PermitMissing)?
                .permit
                .validate_turn(Some(&task))?;
            let report = request.batch.report();
            let plan_id = task.plan_id().ok_or(ToolRejectedError::PlanMissing)?;
            let plan = self
                .store
                .load_plan(plan_id)?
                .ok_or(ToolRejectedError::PlanMissing)?;
            let submit = report
                .plan_submit
                .clone()
                .ok_or(ToolRejectedError::Unsupported)?;
            let id = crate::session::provider::threads::TurnMutationId {
                batch_revision: request.batch.revision,
                kind: crate::session::provider::threads::TurnMutationKind::PlanSubmit,
                ordinal: 0,
            };
            let job = ExchangeJob::LivePlanSubmission(Box::new(
                exchange::plan_submission::PlanSubmissionJob {
                    store: self.view.plan_file.clone(),
                    session_id: self.info.id.clone(),
                    plan,
                    request: submit,
                    id,
                    cell: running.turn.settlement().clone(),
                },
            ));
            Ok((job, task.permit(), id))
        })();
        match prepared {
            Ok((job, permit, id)) => {
                running.tools.callback = Some(PendingCallback {
                    batch: request.batch.accept(),
                    reply: Some(request.reply),
                    applied: None,
                    permit: Some(permit),
                    id,
                });
                Ok(ExchangeAction::Run(job))
            }
            Err(error) => {
                request.reject(callback_error(&error));
                Err(error)
            }
        }
    }
    /// Validate a goal request and refuse later task changes from this turn.
    fn validate_goal_request(
        &self,
        running: &RunningTurn,
        request: &crate::session::provider::CallbackRequest,
    ) -> Result<()> {
        let goal_request = request
            .batch
            .report()
            .goal_request
            .as_ref()
            .context("the goal request is missing")?;
        let task = self
            .tasks
            .current()?
            .context("live goal task disappeared")?;
        running
            .plan
            .task
            .as_ref()
            .context("goal request has no task")?
            .permit
            .validate_turn(Some(&task))?;
        let completing = goal_request.termination == crate::task::GoalTermination::Complete;
        goal_request
            .permit
            .validate_goal_callback(&task, completing)?;
        crate::error::ensure!(
            !self.view.questions.snapshot().required_pending(),
            "answer all required questions before closing the goal"
        );
        crate::error::ensure!(
            !goal_request.message.trim().is_empty(),
            "closing a goal requires a summary or blocking reason"
        );
        let callback_permit = running
            .tools
            .permit
            .as_ref()
            .context("the goal callback permit is missing")?;
        // The exchange close applies the request once the provider finishes the turn.
        callback_permit.seal_mutations(|| Ok(()))
    }

    pub(super) fn complete_live_plan_submission(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
        result: Result<Box<exchange::plan_submission::PlanSubmissionWrite>>,
    ) -> Result<ExchangeAction> {
        let write = match result {
            Ok(write) => write,
            Err(error) => {
                return PendingCallback::submission_failed(&mut running.tools.callback, error);
            }
        };
        let live = running
            .tools
            .callback
            .as_mut()
            .context("plan submission has no pending callback")?;
        let permit = live
            .permit
            .as_ref()
            .context("live plan submission has no task permit")?;
        let selected = running
            .plan
            .task
            .as_mut()
            .context("plan submission has no task")?;
        let previous = Arc::clone(active.shared_mut());
        let event = self.commit_plan_submission(
            active.record_mut(),
            running.turn.scope(),
            permit,
            selected.entry_id.as_ref(),
            write,
        )?;
        live.applied = Some(CallbackReply::Applied);
        let task = self
            .tasks
            .current()?
            .context("live plan task disappeared")?;
        permit.validate_turn(Some(&task))?;
        live.permit = None;
        if let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow
            && task.submitted_approval.as_ref().is_some_and(|approval| {
                approval.scope == *running.turn.scope()
                    && plan.artifact.review_digest.as_deref() == Some(approval.digest.as_str())
            })
        {
            live.applied = Some(CallbackReply::PlanApproved(plan.artifact.model_revision));
        }
        selected.permit = task.permit();
        // The next tool request must validate against the submitted revision. If a user
        // already changed the task, the old permit will reject the next request.
        if let Some(callback_permit) = &running.tools.permit {
            let _ = callback_permit.advance(task.permit());
        }
        let patch = self.update_plan_rows(&previous, active)?;
        let pending_updates = self.pending_updates_with_events(
            vec![SessionUpdate::DocumentChanged(patch)],
            vec![event],
        )?;
        Ok(ExchangeAction::Run(ExchangeJob::SendMutation {
            cell: running.turn.settlement().clone(),
            id: live.id,
            updates: pending_updates,
        }))
    }

    pub(super) fn finish_callback(
        &mut self,
        running: &mut RunningTurn,
        result: Result<()>,
    ) -> Result<ExchangeAction> {
        let mut live = running
            .tools
            .callback
            .take()
            .context("tool update has no pending callback")?;
        live.reply();
        result.map(|()| ExchangeAction::Wait)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::{PlanFileStore, WorkspaceDesign};
    use crate::session::provider::TurnUpdate;
    use crate::session::provider::threads::{TurnMutationId, TurnMutationKind};

    // Provider calls cannot pause between sealing the draft and the session state's second check.
    #[tokio::test]
    async fn changed_checks_reject_only_the_pending_submission() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let root = workspace.path();
        crate::session::checks::configure_fixture(root);
        let files = PlanFileStore::new(root.join("storage"), root)?;
        let plan = files
            .prepare_entry("session", "Draft".into(), None, 1)?
            .record;
        let directory = files.authoring_directory("session", &plan.id);
        std::fs::write(
            directory.join("docs/overview.md"),
            "# Draft\nKeep this draft.\n",
        )?;
        let original = files.read_working_document("session", &plan.id)?;
        let mut draft = files.authoring_import("session", &original)?;
        let design = draft.design.clone();
        let prepare = |draft: crate::plan::PlanDocument| {
            files.prepare_submission("session", 1, original.clone(), draft)
        };
        draft.design = design.validated(root).await?.into_design();
        let helpers = root.join(".forge/checks");
        std::fs::create_dir_all(&helpers)?;
        std::fs::write(helpers.join("check.nu"), "# changed helper")?;
        let error = prepare(draft.clone())
            .err()
            .context("accepted stale checks")?;
        let (reply, response) = tokio::sync::oneshot::channel();
        let batch = TurnUpdate::new(
            1,
            TurnReport {
                plan_submit: Some(crate::session::provider::PlanSubmitRequest {
                    expected_version: original.version,
                    document: Box::new(draft.clone()),
                    reason: None,
                    resolution_remaining: None,
                }),
                ..Default::default()
            },
        );
        let mut pending = Some(PendingCallback {
            batch: batch.clone(),
            reply: Some(reply),
            applied: None,
            permit: None,
            id: TurnMutationId {
                batch_revision: 1,
                kind: TurnMutationKind::PlanSubmit,
                ordinal: 0,
            },
        });
        assert!(matches!(
            PendingCallback::submission_failed(&mut pending, error)?,
            ExchangeAction::Wait
        ));
        assert!(
            matches!(response.await??, CallbackReply::PlanRejected(reason) if reason.contains("checks changed"))
        );
        assert!(pending.is_none());
        assert!(TurnUpdate::merge_reports(&[batch]).is_none());
        draft.design = design.validated(root).await?.into_design();
        files.save_submission(prepare(draft)?)?;
        Ok(())
    }
}
