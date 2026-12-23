//! Commit callback effects while their native invocation is still running.
use super::*;

#[derive(Debug, thiserror::Error)]
enum LiveHostRejection {
    #[error("live host effect already owns the invocation")]
    Busy,
    #[error("live effect has no current task")]
    TaskMissing,
    #[error("live effect has no dispatched task authority")]
    AuthorityMissing,
    #[error("live effect has no active plan")]
    PlanMissing,
    #[error("unsupported live host effect")]
    Unsupported,
    #[error("live callback must retain one ordered plan mutation")]
    MultipleMutations,
}

impl From<LiveHostRejection> for crate::error::HarnessError {
    fn from(error: LiveHostRejection) -> Self {
        Self::Rejected(error.to_string())
    }
}

fn live_host_failure(error: &crate::error::HarnessError) -> ProviderError {
    use forge_provider_api::error::{ProviderFailure, ProviderFailureKind, ProviderOperation};
    if matches!(error.kind(), crate::error::HarnessError::Rejected(_)) {
        ProviderError::from(ProviderFailure::new(
            ProviderOperation::TurnStart,
            ProviderFailureKind::Rejected,
        ))
    } else if matches!(error.kind(), crate::error::HarnessError::Sqlite(_)) {
        ProviderError::from(
            ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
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

pub(crate) struct LiveHostState {
    scope: crate::session::provider::InvocationScope,
    batch: crate::session::provider::HostEffectBatch,
    reply: Option<
        tokio::sync::oneshot::Sender<
            Result<crate::session::provider::LiveHostCommit, ProviderError>,
        >,
    >,
    committed: bool,
    approved_revision: Option<u32>,
    plan: Option<PlanRecord>,
    permit: Option<crate::session::tasks::TaskPermit>,
    entry: Option<crate::session::tasks::TaskInputId>,
    id: crate::session::provider::session_execution::HostEffectId,
}

impl LiveHostState {
    /// Only definite validation failures can release a submission for another attempt.
    fn submission_failed(
        owner: &mut Option<Self>,
        error: crate::HarnessError,
    ) -> Result<ForegroundAction> {
        let reason = match error.kind() {
            crate::HarnessError::ResolutionTimeout(timeout) => timeout.to_string(),
            crate::HarnessError::PlanChecksChanged => error.to_string(),
            _ => return Err(error),
        };
        let live = owner
            .take()
            .context("rejected plan submission has no owner")?;
        live.batch.reject();
        if let Some(reply) = live.reply {
            let _ = reply.send(Ok(crate::session::provider::LiveHostCommit::PlanRejected(
                reason,
            )));
        }
        Ok(ForegroundAction::Wait)
    }

    /// Resolve the current callback from its committed evidence when the foreground fails.
    pub(super) fn fail_observer(&mut self) {
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(if self.committed {
                Ok(self.commit_result())
            } else {
                Err(ProviderError::MutationUnconfirmed)
            });
        }
    }

    /// Get the reply for the committed callback.
    fn commit_result(&self) -> crate::session::provider::LiveHostCommit {
        self.approved_revision.map_or(
            crate::session::provider::LiveHostCommit::Committed,
            crate::session::provider::LiveHostCommit::PlanApproved,
        )
    }
}

impl SessionState {
    pub(super) fn begin_live_host_effect(
        &mut self,
        dispatch: &mut TurnTransaction,
        request: crate::session::provider::LiveHostEffect,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Running { transaction, .. } = dispatch else {
            request.reject(ProviderError::Cancelled);
            return Ok(ForegroundAction::Wait);
        };
        if transaction.state.scope != request.scope || transaction.collection.is_some() {
            request.reject(ProviderError::Cancelled);
            return Ok(ForegroundAction::Wait);
        }
        if !request.batch.completion.host_file_changes.is_empty() {
            let committed = (|| -> Result<_> {
                crate::error::ensure!(transaction.live_host.is_none(), LiveHostRejection::Busy);
                crate::error::ensure!(
                    request.batch.completion.host_file_changes.len() == 1,
                    LiveHostRejection::MultipleMutations
                );
                let change = &request.batch.completion.host_file_changes[0];
                crate::error::ensure!(
                    change.scope == request.scope && change.call_id == request.call_id,
                    "live file effect crosses original callback ownership"
                );
                let id = crate::session::provider::session_execution::HostEffectId {
                    batch_revision: request.batch.revision,
                    kind: crate::session::provider::session_execution::HostEffectKind::FileChange,
                    ordinal: 0,
                };
                transaction.state.interaction.commit_live_file_change(
                    self,
                    change,
                    id,
                    &transaction.settlement,
                )?;
                let patch = self.reconcile_timeline()?;
                Ok((id, patch))
            })();
            let (id, patch) = match committed {
                Ok(value) => value,
                Err(error) => {
                    let _ = request.reply.send(Err(live_host_failure(&error)));
                    return Err(error);
                }
            };
            transaction.live_host = Some(LiveHostState {
                scope: request.scope,
                batch: request.batch,
                reply: Some(request.reply),
                committed: true,
                approved_revision: None,
                plan: None,
                permit: None,
                entry: None,
                id,
            });
            let delivery = self
                .prepare_provider_delivery(AppliedProviderEvent::Timeline(patch.into_change()))?;
            return Ok(ForegroundAction::Effect(
                ForegroundJob::PlanTerminalPublication {
                    delivery,
                    cell: transaction.settlement.clone(),
                    id,
                },
            ));
        }
        if request.batch.completion.goal_control.is_some() {
            if let Err(error) = self.validate_live_goal_request(transaction, &request) {
                request.reject(live_host_failure(&error));
                return Ok(ForegroundAction::Wait);
            }
            let _ = request
                .reply
                .send(Ok(crate::session::provider::LiveHostCommit::Committed));
            return Ok(ForegroundAction::Wait);
        }
        let prepared = (|| -> Result<_> {
            crate::error::ensure!(transaction.live_host.is_none(), LiveHostRejection::Busy);
            let task = self
                .task_controller
                .current()?
                .ok_or(LiveHostRejection::TaskMissing)?;
            transaction
                .dispatched_task_permit
                .as_ref()
                .ok_or(LiveHostRejection::AuthorityMissing)?
                .validate_observation(Some(&task))?;
            let completion = &request.batch.completion;
            let plan_id = self
                .current_plan_id()?
                .ok_or(LiveHostRejection::PlanMissing)?;
            let plan = self
                .store
                .load_plan(&plan_id)?
                .ok_or(LiveHostRejection::PlanMissing)?;
            let kind = if completion.plan_submit.is_some() {
                crate::session::provider::session_execution::HostEffectKind::PlanSubmit
            } else if !completion.plan_edit.is_empty() {
                crate::session::provider::session_execution::HostEffectKind::PlanEdit
            } else if !completion.design_patch.is_empty() {
                crate::session::provider::session_execution::HostEffectKind::DesignPatch
            } else {
                return Err(LiveHostRejection::Unsupported.into());
            };
            let id = crate::session::provider::session_execution::HostEffectId {
                batch_revision: request.batch.revision,
                kind,
                ordinal: 0,
            };
            let permit = task.permit();
            let job = if let Some(submit) = completion.plan_submit.clone() {
                ForegroundJob::LivePlanSubmission(Box::new(
                    execution::plan_effect::PlanSubmissionJob {
                        store: self.plan_file.clone(),
                        session_id: self.session.id.clone(),
                        workspace: PathBuf::from(&self.session.workspace),
                        plan: plan.clone(),
                        request: submit,
                        id,
                        cell: transaction.settlement.clone(),
                        task_controller: self.task_controller.clone(),
                        permit: permit.clone(),
                    },
                ))
            } else {
                crate::error::ensure!(
                    completion.plan_edit.len() + completion.design_patch.len() == 1,
                    LiveHostRejection::MultipleMutations
                );
                let mutation = if let Some(edit) = completion.plan_edit.first() {
                    execution::plan_effect::PlanMutation::Edit(Box::new(edit.clone()))
                } else {
                    execution::plan_effect::PlanMutation::Design(completion.design_patch[0].clone())
                };
                ForegroundJob::LivePlanMutation(Box::new(execution::plan_effect::PlanMutationJob {
                    store: self.plan_file.clone(),
                    session_id: self.session.id.clone(),
                    workspace: PathBuf::from(&self.session.workspace),
                    plan: plan.clone(),
                    mutation,
                    id,
                    cell: transaction.settlement.clone(),
                    task_controller: self.task_controller.clone(),
                    permit: permit.clone(),
                    now_ms: self.clock.now_ms(),
                }))
            };
            Ok((job, plan, permit, id))
        })();
        match prepared {
            Ok((job, plan, permit, id)) => {
                transaction.live_host = Some(LiveHostState {
                    scope: request.scope,
                    batch: request.batch,
                    reply: Some(request.reply),
                    committed: false,
                    approved_revision: None,
                    plan: Some(plan),
                    permit: Some(permit),
                    entry: transaction.dispatched_entry_id.clone(),
                    id,
                });
                Ok(ForegroundAction::Effect(job))
            }
            Err(error) => {
                request.reject(live_host_failure(&error));
                Err(error)
            }
        }
    }

    pub(super) fn complete_live_plan_submission(
        &mut self,
        dispatch: &mut TurnTransaction,
        result: Result<execution::plan_effect::PlanSubmissionResult>,
    ) -> Result<ForegroundAction> {
        let (TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. }) = dispatch
        else {
            crate::error::bail!("live host effect lost its foreground");
        };
        let result = match result {
            Ok(result) => result,
            Err(error) => {
                return LiveHostState::submission_failed(&mut transaction.live_host, error);
            }
        };
        let live = transaction
            .live_host
            .as_mut()
            .context("live plan effect has no owner")?;
        let permit = live
            .permit
            .clone()
            .context("live plan submission has no task authority")?;
        let submission = transaction.state.interaction.commit_plan_submission(
            self,
            &live.scope,
            live.plan
                .as_mut()
                .context("live plan submission has no plan")?,
            &permit,
            live.entry.as_ref(),
            result,
        )?;
        live.committed = true;
        live.permit = None;
        let task = self
            .task_controller
            .current()?
            .context("live plan task disappeared")?;
        permit.validate_observation(Some(&task))?;
        if let crate::session::tasks::WorkflowSnapshot::Plan { plan } = &task.workflow
            && task.submitted_approval.as_ref().is_some_and(|approval| {
                approval.scope == live.scope
                    && plan.artifact.review_digest.as_deref() == Some(approval.digest.as_str())
            })
        {
            live.approved_revision = Some(plan.artifact.model_revision);
        }
        transaction.dispatched_task_permit = Some(task.permit());
        // Adopt the committed revision before this step ends, so a later owner step that seals
        // this invocation, such as an acceptance of the revision just submitted, validates against
        // the revision the invocation now owns. A user revocation that rejects the adoption keeps
        // later callbacks stale; it cannot change the result committed here.
        if let Some(authority) = &transaction.task_authority {
            let _ = authority.advance(task.permit());
        }
        let interaction = transaction.state.interaction.record();
        let patch = if let Some(projection) = submission.projection {
            let status = self.live_interaction_status(Some(interaction))?;
            self.presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .publish_plan_submission(
                    interaction,
                    projection.source_start,
                    projection.lifecycle,
                    &status,
                    self.observer.status_thoughts.load(Ordering::Relaxed),
                )?
        } else {
            None
        };
        let patch = match patch {
            Some(patch) => patch,
            None => self.reconcile_timeline()?,
        };
        let mut delivery =
            self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch.into_change()))?;
        delivery.events = submission.events;
        Ok(ForegroundAction::Effect(
            ForegroundJob::PlanTerminalPublication {
                delivery,
                cell: transaction.settlement.clone(),
                id: live.id,
            },
        ))
    }

    pub(super) fn complete_live_plan_mutation(
        &mut self,
        dispatch: &mut TurnTransaction,
        result: Result<execution::plan_effect::PlanMutationResult>,
    ) -> Result<ForegroundAction> {
        let (TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. }) = dispatch
        else {
            crate::error::bail!("live mutation lost its foreground");
        };
        let live = transaction
            .live_host
            .as_mut()
            .context("live mutation has no owner")?;
        let permit = live
            .permit
            .clone()
            .context("live plan mutation has no task authority")?;
        self.commit_plan_mutation(
            live.plan
                .as_mut()
                .context("live plan mutation has no plan")?,
            &permit,
            live.entry.as_ref(),
            result?,
        )?;
        live.committed = true;
        live.permit = None;
        let task = self
            .task_controller
            .current()?
            .context("live planning task disappeared")?;
        permit.validate_observation(Some(&task))?;
        transaction.dispatched_task_permit = Some(task.permit());
        // Adopt the committed revision before this step ends, so a later owner step that seals
        // this invocation, such as an acceptance of the revision just submitted, validates against
        // the revision the invocation now owns. A user revocation that rejects the adoption keeps
        // later callbacks stale; it cannot change the result committed here.
        if let Some(authority) = &transaction.task_authority {
            let _ = authority.advance(task.permit());
        }
        let mut live = transaction
            .live_host
            .take()
            .expect("committed live mutation retains its reply");
        if let Some(reply) = live.reply.take() {
            let _ = reply.send(Ok(live.commit_result()));
        }
        Ok(ForegroundAction::Wait)
    }

    pub(super) fn complete_live_host_publication(
        &mut self,
        dispatch: &mut TurnTransaction,
        result: Result<Vec<SessionEvent>>,
    ) -> Result<ForegroundAction> {
        let (TurnTransaction::Running { transaction, .. }
        | TurnTransaction::Finalizing { transaction, .. }) = dispatch
        else {
            crate::error::bail!("live host publication lost its foreground");
        };
        let mut live = transaction
            .live_host
            .take()
            .context("live host publication has no owner")?;
        match result {
            Ok(_) => {
                if let Some(reply) = live.reply.take() {
                    let _ = reply.send(Ok(live.commit_result()));
                }
                Ok(ForegroundAction::Wait)
            }
            Err(error) => {
                if let Some(reply) = live.reply.take() {
                    let _ = reply.send(if live.committed {
                        Ok(live.commit_result())
                    } else {
                        Err(ProviderError::MutationUnconfirmed)
                    });
                }
                Err(error)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::planning::{PlanFileStore, PlanSubmissionSource, WorkspaceDesign};
    use crate::session::provider::session_execution::{HostEffectId, HostEffectKind};
    use crate::session::provider::{HostEffectBatch, InvocationScope, LiveHostCommit, ThreadOwner};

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
        let batch = HostEffectBatch::new(
            1,
            ProviderCompletion {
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
        let mut owner = Some(LiveHostState {
            scope: InvocationScope::new(ThreadOwner::root("session"), "turn"),
            batch: batch.clone(),
            reply: Some(reply),
            committed: false,
            approved_revision: None,
            plan: Some(plan.clone()),
            permit: None,
            entry: None,
            id: HostEffectId {
                batch_revision: 1,
                kind: HostEffectKind::PlanSubmit,
                ordinal: 0,
            },
        });
        assert!(matches!(
            LiveHostState::submission_failed(&mut owner, error)?,
            ForegroundAction::Wait
        ));
        assert!(
            matches!(response.await??, LiveHostCommit::PlanRejected(reason) if reason.contains("checks changed"))
        );
        assert!(owner.is_none());
        assert!(HostEffectBatch::active_completion(&[batch]).is_none());
        draft.design = Some(design.validated(root, &draft.title).await?.into_design());
        let retry = prepare(files.authoring_snapshot_save("session", &draft)?)?;
        files.commit_prepared_submission(retry)?;
        Ok(())
    }
}
