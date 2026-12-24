//! Apply provider tool updates and acknowledge them after the editor receives the changes.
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
    use forge_provider_api::error::{ProviderOperationError, ProviderErrorKind, ProviderOperation};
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

pub(crate) struct PendingCallback {
    batch: crate::session::provider::TurnUpdate,
    reply: Option<tokio::sync::oneshot::Sender<Result<CallbackReply, ProviderError>>>,
    applied: Option<CallbackReply>,
    permit: Option<crate::session::tasks::TaskPermit>,
    id: crate::session::provider::threads::TurnMutationId,
}

impl PendingCallback {
    /// Only definite validation failures can release a submission for another attempt.
    fn submission_failed(
        pending: &mut Option<Self>,
        error: crate::HarnessError,
    ) -> Result<ForegroundAction> {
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
            let _ = reply.send(Ok(CallbackReply::PlanRejected(
                reason,
            )));
        }
        Ok(ForegroundAction::Wait)
    }

    /// An applied change stays valid if the editor disconnects before acknowledgement.
    pub(super) fn reply(&mut self) {
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(self.applied.take().ok_or(ProviderError::MutationUnconfirmed));
        }
    }
}

impl Session {
    pub(super) fn apply_callback(
        &mut self,
        foreground: &mut ForegroundTurn,
        request: crate::session::provider::CallbackRequest,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active { phase: TurnPhase::Running, transaction, .. } = foreground else {
            request.reject(ProviderError::Cancelled);
            return Ok(ForegroundAction::Wait);
        };
        if transaction.context.scope != request.scope || transaction.collection.is_some() {
            request.reject(ProviderError::Cancelled);
            return Ok(ForegroundAction::Wait);
        }
        if !request.batch.report().host_file_changes.is_empty() {
            let applied = (|| -> Result<_> {
                crate::error::ensure!(transaction.callback.is_none(), ToolRejectedError::Busy);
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
                let active = &mut transaction.context.exchange;
                let guard = Self::reserve_host_file_change(
                    active.record(), change, id, &transaction.settlement,
                )?;
                let changed = {
                    let mut timeline = SessionTimeline::lock(&self.observer.timeline)?;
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
            transaction.callback = Some(PendingCallback {
                batch: request.batch,
                reply: Some(request.reply),
                applied: Some(CallbackReply::Applied),
                permit: None,
                id,
            });
            let pending_updates =
                self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
            return Ok(ForegroundAction::Run(
                ForegroundJob::Publish(
                    TurnPublication::Mutation { cell: transaction.settlement.clone(), id },
                    pending_updates,
                ),
            ));
        }
        if request.batch.report().goal_control.is_some() {
            if let Err(error) = self.record_goal_request(transaction, &request) {
                request.reject(callback_error(&error));
                return Ok(ForegroundAction::Wait);
            }
            let _ = request
                .reply
                .send(Ok(CallbackReply::Applied));
            return Ok(ForegroundAction::Wait);
        }
        let prepared = (|| -> Result<_> {
            crate::error::ensure!(transaction.callback.is_none(), ToolRejectedError::Busy);
            let task = self
                .tasks
                .current()?
                .ok_or(ToolRejectedError::TaskMissing)?;
            transaction.context.task.as_ref()
                .ok_or(ToolRejectedError::PermitMissing)?
                .permit.validate_turn(Some(&task))?;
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
            let permit = task.permit();
            let job = ForegroundJob::LivePlanSubmission(Box::new(
                turn::plan_submission::PlanSubmissionJob {
                    store: self.observer.plan_file.clone(),
                    session_id: self.info.id.clone(),
                    workspace: PathBuf::from(&self.info.workspace),
                    plan,
                    request: submit,
                    id,
                    cell: transaction.settlement.clone(),
                    tasks: self.tasks.clone(),
                    permit: permit.clone(),
                },
            ));
            Ok((job, permit, id))
        })();
        match prepared {
            Ok((job, permit, id)) => {
                transaction.callback = Some(PendingCallback {
                    batch: request.batch,
                    reply: Some(request.reply),
                    applied: None,
                    permit: Some(permit),
                    id,
                });
                Ok(ForegroundAction::Run(job))
            }
            Err(error) => {
                request.reject(callback_error(&error));
                Err(error)
            }
        }
    }
    /// Validate a retained goal request before acknowledging its callback.
    fn record_goal_request(
        &mut self,
        transaction: &mut RunningTurn,
        request: &crate::session::provider::CallbackRequest,
    ) -> Result<()> {
        let control = request
            .batch
            .report()
            .goal_control
            .as_ref()
            .context("live goal control is missing")?;
        let task = self
            .tasks
            .current()?
            .context("live goal task disappeared")?;
        transaction.context.task.as_ref()
            .context("goal request has no task")?
            .permit.validate_turn(Some(&task))?;
        let completing = control.termination == crate::session::goals::GoalTermination::Complete;
        control.permit.validate_goal_callback(&task, completing)?;
        crate::error::ensure!(
            !self.observer.questions.snapshot().required_pending(),
            "required questions must be resolved before goal control"
        );
        crate::error::ensure!(
            !control.message.trim().is_empty(),
            "closing a goal requires a summary or blocking reason"
        );
        let callback_permit = transaction
            .callback_permit
            .as_ref()
            .context("goal authority is missing")?;
        callback_permit.seal_mutations(|| {
            self.store.record_task_terminal_request(
                &self.info.id,
                &control.request_id,
                Some(control.permit.task_id()),
                &(request.scope.clone(), control),
                None,
            )
        })?;
        // Keep the request pending. Only the final provider result may
        // consume GoalEvidence and change the task's terminal state.
        Ok(())
    }

    pub(super) fn complete_live_plan_submission(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<turn::plan_submission::PlanSubmissionResult>,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active { transaction, .. } = foreground
        else {
            crate::error::bail!("plan submission lost its active turn");
        };
        let result = match result {
            Ok(result) => result,
            Err(error) => {
                return PendingCallback::submission_failed(&mut transaction.callback, error);
            }
        };
        let live = transaction
            .callback
            .as_mut()
            .context("plan submission has no pending callback")?;
        let permit = live
            .permit
            .as_ref()
            .context("live plan submission has no task permit")?;
        let selected = transaction.context.task.as_mut().context("plan submission has no task")?;
        let replay = matches!(result, turn::plan_submission::PlanSubmissionResult::Applied(_));
        let previous = Arc::clone(transaction.context.exchange.shared_mut());
        let events = self.commit_plan_submission(
            transaction.context.exchange.record_mut(),
            &transaction.context.scope,
            permit,
            selected.entry_id.as_ref(),
            result,
        )?;
        live.applied = Some(CallbackReply::Applied);
        let task = self
            .tasks
            .current()?
            .context("live plan task disappeared")?;
        permit.validate_turn(Some(&task))?;
        live.permit = None;
        if let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &task.workflow
            && task.submitted_approval.as_ref().is_some_and(|approval| {
                approval.scope == transaction.context.scope
                    && plan.artifact.review_digest.as_deref() == Some(approval.digest.as_str())
            })
        {
            live.applied = Some(CallbackReply::PlanApproved(plan.artifact.model_revision));
        }
        selected.permit = task.permit();
        // The next tool request must validate against the submitted revision. If a user
        // already changed the task, the old permit will reject the next request.
        if let Some(callback_permit) = &transaction.callback_permit {
            let _ = callback_permit.advance(task.permit());
        }
        let patch = if replay {
            self.reconcile_timeline()?
        } else {
            self.update_plan_rows(&previous, &mut transaction.context.exchange)?
        };
        let pending_updates = self.pending_updates_with_events(
            vec![SessionUpdate::DocumentChanged(patch)],
            events,
        )?;
        Ok(ForegroundAction::Run(
            ForegroundJob::Publish(
                TurnPublication::Mutation { cell: transaction.settlement.clone(), id: live.id },
                pending_updates,
            ),
        ))
    }

    pub(super) fn finish_callback(
        &mut self,
        foreground: &mut ForegroundTurn,
        result: Result<()>,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Active { transaction, .. } = foreground
        else {
            crate::error::bail!("tool update lost its active turn");
        };
        let mut live = transaction
            .callback
            .take()
            .context("tool update has no pending callback")?;
        live.reply();
        result.map(|()| ForegroundAction::Wait)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::planning::{PlanFileStore, PlanSubmissionSource, WorkspaceDesign};
    use crate::session::provider::threads::{TurnMutationId, TurnMutationKind};
    use crate::session::provider::TurnUpdate;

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
        let design = draft.design.take().context("missing design")?;
        let prepare = |snapshot| {
            files.prepare_submission(
                "session",
                &plan.id,
                1,
                original.version,
                &original,
                PlanSubmissionSource::AuthoringSnapshot(snapshot),
            )
        };
        draft.design = Some(design.validated(root, &draft.title).await?.into_design());
        let snapshot = files.authoring_snapshot_save("session", &draft)?;
        let helpers = root.join(".forge/checks");
        std::fs::create_dir_all(&helpers)?;
        std::fs::write(helpers.join("check.nu"), "# changed helper")?;
        let error = prepare(snapshot.clone())
            .err()
            .context("accepted stale checks")?;
        let (reply, response) = tokio::sync::oneshot::channel();
        let batch = TurnUpdate::new(
            1,
            TurnReport {
                plan_submit: Some(crate::session::provider::PlanSubmitRequest {
                    plan_id: plan.id.clone(),
                    expected_version: original.version,
                    authoring_snapshot: Some(snapshot),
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
            ForegroundAction::Wait
        ));
        assert!(
            matches!(response.await??, CallbackReply::PlanRejected(reason) if reason.contains("checks changed"))
        );
        assert!(pending.is_none());
        assert!(TurnUpdate::merge_reports(&[batch]).is_none());
        draft.design = Some(design.validated(root, &draft.title).await?.into_design());
        let retry = prepare(files.authoring_snapshot_save("session", &draft)?)?;
        files.save_submission(retry)?;
        Ok(())
    }
}
