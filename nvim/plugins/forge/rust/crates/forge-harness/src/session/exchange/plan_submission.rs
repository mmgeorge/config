use super::*;
use crate::session::provider::threads::{
    MutationAdmission, SettlementCell, TurnMutationGuard, TurnMutationId,
};

/// Render a submitted plan and its files without holding session or task locks.
pub(crate) struct PlanSubmissionJob {
    pub(crate) store: Arc<crate::plan::PlanFileStore>,
    pub(crate) session_id: String,
    pub(crate) plan: PlanRecord,
    pub(crate) request: crate::session::provider::PlanSubmitRequest,
    pub(crate) id: TurnMutationId,
    pub(crate) cell: Arc<SettlementCell>,
}

/// Hold one submitted revision and its receipt until the task commit writes them.
pub(crate) struct PlanSubmissionWrite {
    plan: PlanRecord,
    submitted: crate::plan::PlanRevisionWrite,
    diff_text: String,
    declaration: crate::session::DeclarationRevision,
    guard: TurnMutationGuard,
}

impl PlanSubmissionJob {
    /// Check that the validated draft is still current and prepare its revision.
    pub(crate) async fn run(self) -> Result<Box<PlanSubmissionWrite>> {
        crate::error::ensure!(
            self.request.document.plan_id == self.plan.id,
            "submitted plan id does not match active plan"
        );
        let deadline = crate::plan::resolution_deadline::ResolutionDeadline::new(
            self.request
                .resolution_remaining
                .unwrap_or(crate::plan::resolution_deadline::LIMIT),
        );
        let cache = self.store.analysis.clone();
        Box::pin(cache.scope(self.prepare_revision(deadline))).await
    }

    async fn prepare_revision(
        self,
        deadline: crate::plan::resolution_deadline::ResolutionDeadline,
    ) -> Result<Box<PlanSubmissionWrite>> {
        let Self {
            store,
            session_id,
            plan,
            request,
            id,
            cell,
        } = self;
        let original = store.read_working_document(&session_id, &plan.id)?;
        crate::error::ensure!(
            original.version == request.expected_version,
            "plan version changed before submission validation"
        );
        let digest = forge_plan::digest_serialized(&original)?;
        let guard = match cell.reserve_plan_mutation(id, &plan.id, original.version, &digest)? {
            MutationAdmission::Applied => {
                crate::error::bail!("plan submission was already applied");
            }
            MutationAdmission::Apply(guard) => guard,
        };
        let previous = if plan.model_revision == 0 {
            None
        } else {
            Some(store.read_submitted_document(&session_id, &plan.id, plan.model_revision)?)
        };
        let revision = plan
            .model_revision
            .checked_add(1)
            .context("plan revision exhausted")?;
        let submitted = deadline
            .process(move || {
                let prepared =
                    store.prepare_submission(&session_id, revision, original, *request.document)?;
                store.save_submission(prepared)
            })
            .await?;
        let delta = crate::plan::revision::DeclarationDelta::between(
            previous.as_ref(),
            &submitted.document.design,
        )?;
        let declaration = crate::session::DeclarationRevision {
            reason: request.reason,
            plan_id: plan.id.clone(),
            revision,
            document_diff: delta.document,
            baseline_paths: delta.baseline_paths,
        };
        Ok(Box::new(PlanSubmissionWrite {
            plan,
            submitted,
            diff_text: delta.files,
            declaration,
            guard,
        }))
    }
}

impl Session {
    /// Save the revision and get the event that shows its review.
    pub(crate) fn commit_plan_submission(
        &mut self,
        interaction: &mut Exchange,
        scope: &crate::session::provider::InvocationScope,
        permit: &crate::task::TaskPermit,
        entry_id: Option<&crate::task::TaskInputId>,
        write: Box<PlanSubmissionWrite>,
    ) -> Result<EditorUpdate> {
        let task = self.tasks.current()?.context("planning task disappeared")?;
        permit.validate(Some(&task))?;
        let PlanSubmissionWrite {
            mut plan,
            mut submitted,
            diff_text,
            declaration,
            mut guard,
        } = *write;
        let previous_revision = plan.model_revision;
        crate::error::ensure!(
            task.entry.as_ref().map(|entry| &entry.id) == entry_id,
            "planning task entry changed"
        );
        let lifecycle_kind = if previous_revision == 0 {
            PlanLifecycleKind::Created
        } else {
            PlanLifecycleKind::RevisionCreated
        };
        plan.review = None;
        plan.title.clone_from(&submitted.document.title);
        let approval =
            self.replace_reviewed_revision(&mut plan, &mut submitted, declaration.revision, scope)?;
        PlanStateMachine::apply(&mut plan, PlanEvent::PlanSubmitted, self.clock.now_ms())?;
        let now_ms = self.clock.now_ms();
        let source_start = interaction.source_node_count();
        let resolution = if lifecycle_kind == PlanLifecycleKind::RevisionCreated {
            self.view
                .session_cache
                .runtime()?
                .revision_request
                .as_deref()
                .filter(|item| {
                    item.plan_id == plan.id
                        && item.model_revision == previous_revision
                        && item.user_revision == plan.user_revision
                })
                .filter(|item| !item.annotation.is_empty())
                .map(|lifecycle| crate::session::PlanCommentResolution {
                    id: format!(
                        "{}:resolved-comments:{}",
                        interaction.id, plan.user_revision
                    ),
                    annotation: lifecycle.annotation.clone(),
                    created_at_ms: now_ms,
                })
        } else {
            None
        };
        let nodes = crate::session::PlanSubmissionNodes {
            resolution,
            artifact: crate::session::ArtifactChange {
                id: format!("{}:artifact:{}", interaction.id, plan.model_revision),
                path: plan.working_path.clone(),
                revision_request: false,
                diff_text,
                declaration,
                created_at_ms: now_ms,
            },
        };
        let lifecycle = PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor: Some(crate::plan::ExchangeAnchor {
                exchange_id: interaction.id.clone(),
                node_count: source_start + usize::from(nodes.resolution.is_some()) + 1,
            }),
            id: Uuid::new_v4().to_string(),
            session_id: self.info.id.clone(),
            plan_id: plan.id.clone(),
            kind: lifecycle_kind,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: None,
            annotation: Vec::new(),
            created_at_ms: now_ms,
        };
        let history = {
            crate::error::ensure!(
                scope.exchange_id.as_str() == interaction.id,
                "plan submission belongs to another exchange"
            );
            crate::history::TaskRecords {
                plan_files: Some(submitted.files),
                plan_submission: Some(crate::history::PlanSubmissionHistory {
                    turn_id: scope.turn_id.as_str(),
                    lifecycle: &lifecycle,
                    nodes: &nodes,
                }),
                ..Default::default()
            }
        };
        guard.begin_mutation();
        if let Err(error) = self.tasks.apply_with_records(
            &mut self.store,
            permit,
            crate::task::TaskEvent::PlanSubmitted {
                artifact: Box::new(plan.clone()),
                approval: approval.filter(|_| task.auto_accept_plan),
            },
            history,
            now_ms,
        ) {
            // A stale task or document refuses the commit before any file or row changes.
            return Err(match error.kind() {
                crate::HarnessError::WorkingDocumentChangedError(_)
                | crate::HarnessError::StaleTaskError(_) => {
                    error.after_cleanup(guard.cancel_definite())
                }
                _ => error,
            });
        }
        nodes.append_to(|node| interaction.append_content_node(node));
        let event = self.state_changed()?;
        let (_, row) = crate::session::timeline::planning::lifecycle_event(lifecycle, &plan.title)
            .expect("the submission was anchored to the active exchange");
        guard.record_plan((plan.id, submitted.document.version, submitted.digest))?;
        interaction.append_plan_event(Arc::new(row));
        Ok(event)
    }
}

impl Session {
    /// Capture a plan tool request as owned work that can run without the session state lock.
    pub(super) fn start_plan_tool(
        &self,
        active: &ActiveExchange,
        running: &RunningTurn,
        request: crate::session::plan_execution::PlanToolRequest,
    ) -> ExchangeAction {
        let crate::session::plan_execution::PlanToolRequest {
            task_permit,
            scope,
            operation,
            response,
        } = request;
        let job = (|| {
            crate::error::ensure!(
                scope.thread_id == running.turn.scope().thread_id
                    && scope.exchange_id == running.turn.scope().exchange_id,
                "plan tool request belongs to another request"
            );
            self.plan_tool_job(&task_permit, operation, active.record(), &scope)
        })();
        match job {
            Ok(job) => ExchangeAction::Run(ExchangeJob::PlanTool {
                job: Box::new(job),
                response,
            }),
            Err(error) => {
                let _ = response.send(Err(error));
                ExchangeAction::Wait
            }
        }
    }

    /// Hold a finish request for exchange close or show the reviewed amendment.
    pub(super) fn finish_plan_tool(
        &mut self,
        active: &mut ActiveExchange,
        running: &mut RunningTurn,
        response: tokio::sync::oneshot::Sender<Result<PlanToolReply>>,
        result: Result<plan_execution::PlanToolEvidence>,
    ) -> Result<ExchangeAction> {
        let previous = Arc::clone(active.shared_mut());
        let stage = result.and_then(|evidence| self.apply_plan_tool(evidence, active.record_mut()));
        match stage {
            Ok(plan_execution::PlanToolStage::FinishRequested(pending)) => {
                let result = (|| -> Result<PlanToolReply> {
                    crate::error::ensure!(
                        running.plan.pending_phase.is_none(),
                        "a phase request is already pending"
                    );
                    let acknowledgement = pending.acknowledgement();
                    let callback_permit = running
                        .tools
                        .permit
                        .clone()
                        .context("phase invocation authority is missing")?;
                    callback_permit.seal_mutations(|| {
                        running.plan.pending_phase = Some(pending);
                        Ok(())
                    })?;
                    Ok(acknowledgement)
                })();
                let _ = response.send(result);
                Ok(ExchangeAction::Wait)
            }
            Ok(plan_execution::PlanToolStage::Amendment(reply)) => {
                if let Some(task) = self.tasks.current()?
                    && let Some(callback_permit) = &running.tools.permit
                {
                    callback_permit.advance(task.permit())?;
                }
                let _ = response.send(Ok(reply));
                let patch = self.update_plan_rows(&previous, active)?;
                let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
                Ok(ExchangeAction::Run(ExchangeJob::Stream(updates)))
            }
            Err(error) => {
                let _ = response.send(Err(error));
                Ok(ExchangeAction::Wait)
            }
        }
    }
}
