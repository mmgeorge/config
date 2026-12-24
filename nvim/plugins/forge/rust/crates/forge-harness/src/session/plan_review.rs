//! Apply review decisions and start execution from the approved plan.

use super::*;
use crate::session::planning::{PlanDocument, WorkspaceDesign, check_edits, removed_test_edits};
use crate::session::tasks::command::PlanReviewRequest;
use forge_provider_api::forge::PlanEdit;

/// Describe review edits one per line for plan lifecycle records.
fn edit_summary(edits: &[PlanEdit]) -> String {
    edits
        .iter()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join("\n")
}

fn prepare_overall_comment(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &Path,
    session: &crate::session::SessionInfo,
    comment: Option<&str>,
    attachments: Vec<crate::attachment::AttachmentSelection>,
) -> Result<Option<String>> {
    if comment.is_none() && attachments.is_empty() {
        return Ok(None);
    }
    crate::session::planning::prepare_review_body(
        providers,
        data_root,
        session,
        comment.unwrap_or_default(),
        attachments,
    )
    .map(Some)
}

/// Retain normalized execution configuration while approval decisions and owned collection settle.
pub(crate) struct ValidatedPlanExecution {
    request: crate::session::tasks::command::ExecuteSelection,
    approval_modes: Vec<ApprovalMode>,
}

impl ValidatedPlanExecution {
    /// Get the captured request; absent approval mode still requires an explicit review decision.
    pub(crate) fn request(&self) -> &crate::session::tasks::command::ExecuteSelection {
        &self.request
    }
}

/// Separate a frozen executable request from a durable request for reviewer input.
pub(crate) enum PlanExecutionDecision {
    Ready(Box<ValidatedPlanExecution>),
    AwaitingInput {
        change: Box<crate::session::tasks::ReviewedPlan>,
        question_set: crate::session::command::PlanQuestionSetSelection,
    },
}

/// Select how to settle a captured plan review.
pub(super) enum ReviewDecision {
    /// Return the plan for changes with reviewer feedback.
    Revise(PlanReviewRequest),
    /// Reject the proposed revision or cancel the draft.
    Cancel(PlanReviewRequest),
}

/// Keep read-only semantic validation separate from artifact preparation and task mutation.
struct ExecutionCapture {
    session: crate::session::SessionInfo,
    plan: PlanRecord,
    reviewed: crate::session::planning::review_source::PlanReviewSource,
    approval_mode: ApprovalMode,
    approval_modes: Vec<ApprovalMode>,
    feedback: Option<ExecutionFeedback>,
}

struct ExecutionFeedback {
    annotations: Vec<crate::session::planning::PlanAnnotationInput>,
    comment: Option<String>,
    attachments: Vec<crate::attachment::AttachmentSelection>,
}

impl SessionObserver {
    /// Apply one captured plan-document edit and return guarded finite domain records.
    ///
    pub(crate) async fn prepare_plan_edit(
        &self,
        edit: &crate::session::command::PlanEdit,
        current: Option<&crate::session::tasks::Task>,
        now_ms: i64,
    ) -> std::result::Result<
        crate::session::tasks::ReviewedPlan,
        crate::session::command::TaskCommandError,
    > {
        use crate::session::command::{PlanEditChange, PlanEntitySelection, TaskCommandError};
        edit.validate_target(current)?;
        let store = crate::history::ReadStore::current(&self.data_root)
            .map_err(|_| TaskCommandError::StateUnavailable)?;
        let mut plan = store
            .load_plan(edit.source().id().as_str())
            .map_err(|_| TaskCommandError::StateUnavailable)?
            .ok_or(TaskCommandError::PlanMissing)?;
        edit.source().validate(&plan)?;
        if plan.session_id != self.session_id {
            return Err(TaskCommandError::PlanChanged);
        }
        let digest = plan
            .review_digest
            .clone()
            .ok_or(TaskCommandError::PlanChanged)?;
        let document = self
            .plan_file
            .read_working_document(&self.session_id, &plan.id)
            .map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        let current_digest = forge_plan::digest_serialized(&document)
            .map_err(|error| TaskCommandError::rejected_with_cause(&error.into()))?;
        if document.version != plan.document_version || current_digest != digest {
            return Err(TaskCommandError::PlanChanged);
        }
        let changed: Result<_> = async {
            match &edit.request().change {
                PlanEditChange::RenameEntity {
                    target: PlanEntitySelection::Symbol(symbol),
                    name,
                } => {
                    let (previous, document, _, checksum) = self
                        .plan_file
                        .rename_symbol_from_document(&self.session_id, &document, symbol, name)?;
                    Ok((
                        document,
                        checksum,
                        vec![PlanEdit::Rename {
                            from: previous.to_string(),
                            to: name.clone(),
                        }],
                    ))
                }
                PlanEditChange::RenameEntity {
                    target: PlanEntitySelection::AddedEntity(entity),
                    name,
                } => {
                    let (document, _, checksum) =
                        self.plan_file.rename_added_entity_from_document(
                            &self.session_id,
                            &document,
                            entity,
                            name,
                        )?;
                    Ok((
                        document,
                        checksum,
                        vec![PlanEdit::Rename {
                            from: entity.to_string(),
                            to: name.clone(),
                        }],
                    ))
                }
                PlanEditChange::DeleteTests { tests } => {
                    let (document, _, checksum) = self
                        .plan_file
                        .remove_tests(
                            &self.session_id,
                            &plan.id,
                            plan.document_version,
                            &digest,
                            tests,
                        )
                        .await?;
                    Ok((document, checksum, removed_test_edits(tests)))
                }
                PlanEditChange::UpdateChecks {
                    invocations,
                    enabled,
                    test_scopes,
                    tests,
                } => {
                    let (document, _, checksum) = self
                        .plan_file
                        .update_checks(
                            &self.session_id,
                            &plan.id,
                            plan.document_version,
                            &digest,
                            crate::session::planning::PlanCheckSelection {
                                invocations: invocations.as_deref(),
                                enabled,
                                test_scopes,
                                removed_tests: tests,
                            },
                        )
                        .await?;
                    let mut edits = check_edits(enabled);
                    if let Some(requests) = invocations {
                        edits.push(PlanEdit::SetCheckInvocations {
                            invocations: requests.clone(),
                        });
                    }
                    edits.extend(crate::session::planning::test_scope_edits(test_scopes));
                    edits.extend(removed_test_edits(tests));
                    Ok((document, checksum, edits))
                }
            }
        }
        .await;
        let (document, checksum, edits) =
            changed.map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        plan.document_version = document.version;
        plan.title = document.title;
        plan.review_digest = Some(checksum);
        plan.review = None;
        crate::session::planning::record_manual_changes(&mut plan.manual_changes, edits);
        plan.updated_at_ms = now_ms;
        self.plan_file
            .seal_plan_artifacts(&plan)
            .map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        let mut records = crate::history::TaskRecords::default();
        records.plan.push(plan.clone());
        let change = if let Some(task) = current.filter(|task| {
            matches!(&task.workflow,
            crate::session::tasks::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id)
        }) {
            let mut draft = task.draft();
            if let crate::session::tasks::WorkflowSnapshot::Plan { plan: active } = &mut draft.workflow {
                active.artifact = plan;
            }
            crate::session::tasks::ReviewTask::Revise(
                crate::session::tasks::Task::try_from(draft)
                    .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
            )
        } else {
            crate::session::tasks::ReviewTask::KeepCurrent
        };
        Ok(crate::session::tasks::ReviewedPlan { task: change, records })
    }

    /// Reconcile retained plan artifacts against the domain record committed by the owner.
    pub(crate) fn reconcile_plan_artifacts(&self, plan: &PlanRecord) -> Result<()> {
        self.plan_file.reconcile_plan_artifacts(plan)
    }

    pub(super) fn prepare_review_change(
        &self,
        decision: ReviewDecision,
        current: Option<&crate::session::tasks::Task>,
        now_ms: i64,
    ) -> Result<crate::session::tasks::ReviewedPlan> {
        use crate::session::tasks::{Task, ReviewTask, WorkflowSnapshot};
        let review = match &decision {
            ReviewDecision::Revise(review) | ReviewDecision::Cancel(review) => review,
        };
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let plan_id = review
            .plan_id
            .as_deref()
            .or_else(|| current.and_then(|task| task.plan_id()))
            .context("plan_id is required")?;
        let mut plan = store
            .load_plan(plan_id)?
            .context("plan record is missing")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        if let Some(digest) = &review.digest {
            crate::error::ensure!(
                plan.review_digest.as_ref() == Some(digest),
                "plan changed after the review action began"
            );
        }

        let mut records = crate::history::TaskRecords::default();
        records.plan_guard = Some(crate::history::PlanArtifactGuard {
            id: plan.id.clone(),
            document_version: plan.document_version,
            review_digest: plan.review_digest.clone(),
        });
        let anchor = store
            .latest_exchange(&self.session_id)?
            .as_ref()
            .map(crate::session::planning::ExchangeAnchor::capture);
        let implementation = current.filter(|task| {
            matches!(&task.workflow, WorkflowSnapshot::Implement { execution }
                if execution.record.plan_id == plan.id
                    && execution.record.pending_revision_reason.is_some())
        });
        let proposed = if matches!(decision, ReviewDecision::Cancel(_)) {
            if let Some(implementation) = implementation {
                let mut task = implementation.draft();
                let WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
                    unreachable!()
                };
                let prior = plan.clone();
                let digest = plan
                    .review_digest
                    .as_deref()
                    .context("review digest is missing")?;
                let source = self.capture_plan_review(&plan.id, digest)?;
                if let Some(expected) = &review.saved_source_digest {
                    crate::error::ensure!(
                        expected == &source.saved_digest,
                        "saved plan source changed before rejection"
                    );
                }
                let accepted = self.plan_file.read_submitted_document(
                    &self.session_id,
                    &plan.id,
                    execution.record.revision,
                )?;
                plan.state = PlanState::Accepted;
                plan.document_version = accepted.version;
                plan.title = accepted.title;
                plan.review_digest = plan.accepted_digest.clone();
                plan.review = None;
                self.plan_file.restore_revision_guarded(
                    &prior,
                    &plan,
                    execution.record.revision,
                    &source,
                )?;
                execution.record.revision_history.push(
                    forge_plan::ExecutionRevision {
                        revision: plan.model_revision,
                        reason: execution.record.pending_revision_reason.take().unwrap(),
                        approval: "rejected".into(),
                        recorded_at_ms: now_ms,
                    },
                );
                execution.record.findings.push(
                    "The user rejected the proposed revision. Match the current accepted design."
                        .into(),
                );
                self.finish_review_execution(
                    &mut task,
                    PlanPrompt::execution(PlanExecutionPromptKind::Continue),
                    anchor.clone(),
                    "Plan revision rejected",
                    now_ms,
                )?;
                task
            } else {
                PlanStateMachine::apply(&mut plan, PlanEvent::Cancelled, now_ms)?;
                plan.review = None;
                records.lifecycle.push(self.review_lifecycle(
                    &plan,
                    anchor.clone(),
                    PlanLifecycleKind::Cancelled,
                    None,
                    Vec::new(),
                    now_ms,
                ));
                self.plan_file.seal_plan_artifacts(&plan)?;
                records.plan.push(plan.clone());
                let clearing = current.is_some_and(|task| {
                    matches!(&task.workflow, WorkflowSnapshot::Plan { plan: active }
                        if active.artifact.id == plan.id)
                });
                if clearing
                    && let Some(mut exchange) = store.latest_exchange(&self.session_id)?
                    && exchange.is_waiting()
                {
                    exchange.finish(crate::session::ExchangeOutcome::Cancelled, now_ms)?;
                    records.exchange = Some(Box::new(exchange));
                }
                let change = if clearing {
                    ReviewTask::CancelPlan
                } else {
                    ReviewTask::KeepCurrent
                };
                return Ok(crate::session::tasks::ReviewedPlan { task: change, records });
            }
        } else {
            crate::error::ensure!(
                matches!(plan.state, PlanState::AwaitingReview | PlanState::Accepted),
                "plan does not await review"
            );
            let digest = plan
                .review_digest
                .as_ref()
                .context("submitted plan digest is missing")?;
            let reviewed = self.capture_plan_review(&plan.id, digest)?;
            if let Some(expected) = &review.saved_source_digest {
                crate::error::ensure!(
                    expected == &reviewed.saved_digest,
                    "saved plan source changed after the review action"
                );
            }
            let session = store
                .load_session(&self.session_id)?
                .context("session is missing")?;
            let stale_paths = if let Some(design) = &reviewed.document.design {
                Self::design_baseline_drift(&store, &session, &plan.id, design)?.paths()
            } else {
                Vec::new()
            };
            let annotation = crate::session::planning::prepare_review_annotations(
                self.providers,
                &self.data_root,
                &session,
                &reviewed.rendered,
                review.annotations.clone(),
            )?;
            let comment = prepare_overall_comment(
                self.providers,
                &self.data_root,
                &session,
                review.comment.as_deref(),
                review.attachments.clone(),
            )?;
            let mut feedback = forge_plan_review::feedback::render(&reviewed.document, &annotation)?;
            self.stage_manual_review_revision(
                &store,
                &mut plan,
                &reviewed,
                anchor.clone(),
                &mut records,
                now_ms,
            )?;
            plan.user_revision += 1;
            if !stale_paths.is_empty() {
                if !feedback.trim().is_empty() {
                    feedback.push_str("\n\n");
                }
                feedback.push_str(
                    "Workspace changes since submission affect these plan paths. \
                     Review them, reconcile affected proposals, and resubmit the plan.\n",
                );
                for path in stale_paths {
                    feedback.push_str("- ");
                    feedback.push_str(&path);
                    feedback.push('\n');
                }
            }
            let instruction = PlanPrompt::revision(
                feedback.clone(),
                comment.as_deref(),
                plan.manual_changes.clone(),
                &plan.unplaced_review_comments,
            );
            plan.review = None;
            let mut revised = if let Some(implementation) = implementation {
                let mut revised = implementation.draft();
                let WorkflowSnapshot::Implement { execution } = &mut revised.workflow
                else {
                    unreachable!()
                };
                execution.record.findings.push(format!(
                    "Revise the pending design using this review feedback: {}\n{feedback}",
                    comment.as_deref().unwrap_or_default()
                ));
                execution.record.pending_revision_reason = None;
                if execution.record.resume_after_review {
                    execution.record.state = PlanExecutionState::Active;
                }
                execution.record.resume_after_review = false;
                execution.record.generation += 1;
                plan.state = PlanState::Revising;
                revised
            } else {
                PlanStateMachine::apply(&mut plan, PlanEvent::ChangesRequested, now_ms)?;
                // A review decision starts a fresh revision budget.
                plan.generation.reset();
                match current.filter(|task| {
                    matches!(&task.workflow, WorkflowSnapshot::Plan { plan: active }
                        if active.artifact.id == plan.id)
                }) {
                    Some(task) => {
                        let mut revised = task.draft();
                        let WorkflowSnapshot::Plan { plan: active } = &mut revised.workflow else {
                            unreachable!("selected planning task")
                        };
                        active.artifact = plan.clone();
                        active.paused = false;
                        revised
                    }
                    None => crate::session::tasks::TaskSnapshot::plan(plan.clone(), now_ms),
                }
            };
            revised.request_resume_entry(instruction, now_ms)?;
            records.lifecycle.push(self.review_lifecycle(
                &plan,
                None,
                PlanLifecycleKind::ChangesRequested,
                review.comment.clone(),
                annotation,
                now_ms,
            ));
            revised
        };
        self.plan_file.seal_plan_artifacts(&plan)?;
        records.plan.push(plan);
        let change = ReviewTask::from_plan(current, Task::try_from(proposed)?);
        Ok(crate::session::tasks::ReviewedPlan { task: change, records })
    }

    /// Stage a changed revision, or return the retained document when review edits leave its work equivalent.
    fn stage_review_revision(
        &self,
        store: &crate::history::ReadStore,
        plan: &mut PlanRecord,
        reviewed: &crate::session::planning::review_source::PlanReviewSource,
        anchor: Option<crate::session::planning::ExchangeAnchor>,
        now_ms: i64,
    ) -> Result<(Option<PlanLifecycleRecord>, Option<PlanDocument>)> {
        if plan.submitted_version == Some(reviewed.document.version) {
            return Ok((None, None));
        }
        if plan.model_revision != 0 {
            let submitted = self.plan_file.read_submitted_document(
                &self.session_id,
                &plan.id,
                plan.model_revision,
            )?;
            // Reverting a review edit can leave the work unchanged at a later document version.
            if submitted.plans_same_work(&reviewed.document)? {
                return Ok((None, Some(submitted)));
            }
        }
        crate::error::ensure!(
            plan.document_version == reviewed.document.version,
            "plan version changed before review decision"
        );
        plan.model_revision = plan
            .model_revision
            .checked_add(1)
            .context("plan revision exhausted")?;
        let prior = store
            .load_plan(&plan.id)?
            .context("plan record is missing before artifact preparation")?;
        self.plan_file
            .submit_reviewed_revision_guarded(&prior, plan.model_revision, reviewed)?;
        plan.submitted_version = Some(reviewed.document.version);
        let created = self.review_lifecycle(
            plan,
            anchor,
            PlanLifecycleKind::RevisionCreated,
            Some(edit_summary(&plan.manual_changes)),
            Vec::new(),
            now_ms,
        );
        Ok((Some(created), None))
    }

    fn stage_manual_review_revision(
        &self,
        store: &crate::history::ReadStore,
        plan: &mut PlanRecord,
        reviewed: &crate::session::planning::review_source::PlanReviewSource,
        anchor: Option<crate::session::planning::ExchangeAnchor>,
        records: &mut crate::history::TaskRecords,
        now_ms: i64,
    ) -> Result<Option<PlanDocument>> {
        let (created, retained) = self.stage_review_revision(store, plan, reviewed, anchor, now_ms)?;
        if let Some(created) = created {
            plan.updated_at_ms = now_ms;
            records.lifecycle.push(created);
        }
        Ok(retained)
    }

    /// Bind execution to the retained submission when a review edit leaves the work unchanged.
    fn execution_digest(
        &self,
        plan: &PlanRecord,
        review_digest: String,
        retained: Option<PlanDocument>,
    ) -> Result<String> {
        if plan.submitted_version == Some(plan.document_version) {
            return Ok(review_digest);
        }
        let submitted = match retained {
            Some(submitted) => submitted,
            None => self.plan_file.read_submitted_document(
                &self.session_id,
                &plan.id,
                plan.model_revision,
            )?,
        };
        Ok(forge_plan::digest_serialized(&submitted)?)
    }

    fn review_lifecycle(
        &self,
        plan: &PlanRecord,
        anchor: Option<crate::session::planning::ExchangeAnchor>,
        kind: PlanLifecycleKind,
        comment: Option<String>,
        annotation: Vec<crate::session::planning::PlanAnnotation>,
        now_ms: i64,
    ) -> PlanLifecycleRecord {
        PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor,
            id: Uuid::new_v4().to_string(),
            session_id: self.session_id.clone(),
            plan_id: plan.id.clone(),
            kind,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: comment,
            annotation,
            question: None,
            answer: None,
            created_at_ms: now_ms,
        }
    }

    fn finish_review_execution(
        &self,
        task: &mut crate::session::tasks::TaskSnapshot,
        instruction: forge_provider_api::forge::TurnInput,
        anchor: Option<crate::session::planning::ExchangeAnchor>,
        title: &str,
        now_ms: i64,
    ) -> Result<()> {
        let crate::session::tasks::WorkflowSnapshot::Implement { execution } = &mut task.workflow
        else {
            crate::error::bail!("review no longer owns an execution task")
        };
        let resume = execution.record.resume_after_review;
        execution.record.resume_after_review = false;
        if resume {
            execution.record.state = PlanExecutionState::Active;
        }
        execution.record.generation += 1;
        if let Some(anchor) = anchor {
            execution.record.append_lifecycle(
                anchor,
                now_ms,
                PlanExecutionLifecycleEvent::Review {
                    title: title.into(),
                    revision: execution.record.revision,
                    state: execution.record.state,
                },
            );
        }
        if resume {
            task.request_resume_entry(instruction, now_ms)?;
        }
        Ok(())
    }

    /// Inspect a specific working review against the sources its design applies to.
    pub(crate) fn plan_review_stale_paths(
        &self,
        plan_id: &str,
        digest: &str,
    ) -> Result<Vec<String>> {
        let reviewed = self.capture_plan_review(plan_id, digest)?;
        let design = reviewed
            .document
            .design
            .as_ref()
            .context("execution requires a semantic plan")?;
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let session = store
            .load_session(&self.session_id)?
            .context("session is missing")?;
        Ok(Self::design_baseline_drift(&store, &session, plan_id, design)?.paths())
    }

    /// Compare the reviewed design's baselines with the sources the plan applies to.
    ///
    /// A plan reviewed before execution applies to the live workspace. A revision submitted
    /// during Execute applies to the sources the execution started from, because Implement has
    /// already edited the workspace; its baselines are checked against the execution checkpoint.
    fn design_baseline_drift(
        store: &crate::history::HistoryStore,
        session: &crate::session::SessionInfo,
        plan_id: &str,
        design: &crate::session::planning::DeclarationDesign,
    ) -> Result<crate::session::planning::PlanSourceDrift> {
        let checkpoint = session
            .active_task
            .as_ref()
            .and_then(|task| match &task.workflow {
                crate::session::tasks::WorkflowSnapshot::Implement { execution }
                    if execution.record.plan_id == plan_id
                        && execution.record.pending_revision_reason.is_some() =>
                {
                    execution.record.baseline_checkpoint.clone()
                }
                _ => None,
            });
        let Some(checkpoint) = checkpoint else {
            return design.workspace_drift(Path::new(&session.workspace));
        };
        let checkpoint = store
            .load_checkpoint(&checkpoint)?
            .context("the execution checkpoint is missing")?;
        design.baseline_drift("execution checkpoint", |path| {
            Ok(checkpoint.read(&store.objects, path)?)
        })
    }

    /// Validate immutable execution input and freeze its normalized configuration without writing artifacts.
    pub(crate) fn validate_plan_execution(
        &self,
        selection: &crate::session::command::PlanExecutionSelection,
    ) -> std::result::Result<ValidatedPlanExecution, crate::session::command::TaskCommandError>
    {
        let request = selection.normalized_request();
        let captured = self.capture_execution(&request).map_err(|error| {
            crate::session::command::TaskCommandError::rejected_with_cause(&error)
        })?;
        selection.source().validate(&captured.plan)?;
        let store = crate::history::ReadStore::current(&self.data_root)
            .map_err(|_| crate::session::command::TaskCommandError::StateUnavailable)?;
        crate::session::command::PlanSourceGuard::Working(selection.source().clone())
            .validate_storage(&store, &self.session_id)?;
        let mut request = request;
        request.saved_source_digest = Some(captured.reviewed.saved_digest.clone());
        request.plan_executor = Some(captured.session.plan_executor.clone());
        Ok(ValidatedPlanExecution {
            request,
            approval_modes: captured.approval_modes,
        })
    }

    /// Resolve whether a plan can run now or needs its review recorded first.
    pub(crate) fn resolve_plan_execution(
        &self,
        selection: &crate::session::command::PlanExecutionSelection,
        now_ms: i64,
    ) -> std::result::Result<PlanExecutionDecision, crate::session::command::TaskCommandError>
    {
        use crate::session::command::TaskCommandError;
        let mut validated = self.validate_plan_execution(selection)?;
        let store = crate::history::ReadStore::current(&self.data_root)
            .map_err(|_| TaskCommandError::StateUnavailable)?;
        let mut plan = store
            .load_plan(selection.source().id().as_str())
            .map_err(|_| TaskCommandError::StateUnavailable)?
            .ok_or(TaskCommandError::PlanChanged)?;
        let runtime = self
            .session_cache
            .runtime()
            .map_err(|_| TaskCommandError::StateUnavailable)?;
        let current = runtime.active_task.as_ref();
        selection.validate_target(current)?;
        let matching_review = plan.review.as_ref().filter(|review| {
            Some(&review.review_digest) == validated.request.digest.as_ref()
                && review.saved_source_digest == validated.request.saved_source_digest
                && review.approval_mode_list == validated.approval_modes
        });
        if let Some(review) = matching_review {
            if let Some(frozen) = &review.execution_request {
                validated.request.plan_executor = frozen.plan_executor.clone();
                validated.request.plan_compact = frozen.plan_compact;
            }
            if validated.request.comment.is_none() {
                validated.request.comment = review.overall_comment.clone();
                if let Some(frozen) = &review.execution_request {
                    validated
                        .request
                        .attachments
                        .clone_from(&frozen.attachments);
                }
            }
            if validated.request.annotations.is_empty() {
                validated.request.annotations = review.annotations.clone();
            }
            if validated.request.approval_mode.is_none()
                && !review.elicitation.has_pending_decisions()
            {
                validated.request.approval_mode = Some(
                    review
                        .approval_mode()
                        .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
                );
            }
        }
        // A revision accepted during execution keeps the execution choices the user made
        // when the plan first entered execution; only entering execution asks for them. The
        // task holds them for the whole execution, across pauses and resumed entries.
        if validated.request.approval_mode.is_none()
            && let Some(recorded) = current.and_then(|task| match &task.workflow {
                crate::session::tasks::WorkflowSnapshot::Implement { execution }
                    if execution.record.plan_id == plan.id
                        && execution.record.pending_revision_reason.is_some() =>
                {
                    task.plan_execution.as_ref().map(|choice| &choice.execution)
                }
                _ => None,
            })
        {
            validated.request.approval_mode = Some(recorded.approval_mode);
            validated.request.plan_executor = Some(recorded.executor.clone());
        }
        // An explicit pause holds through a review decision: the decision is recorded, and
        // `/task resume` carries it out.
        let paused = current.is_some_and(|task| {
            matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id && active.paused)
        });
        if validated.request.approval_mode.is_some() && !paused {
            return Ok(PlanExecutionDecision::Ready(Box::new(validated)));
        }
        let mut review = match matching_review {
            Some(review) => review.clone(),
            None => PlanReview::new(
                validated
                    .request
                    .digest
                    .clone()
                    .ok_or(TaskCommandError::PlanChanged)?,
                &validated.approval_modes,
            )
            .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
        };
        review.saved_source_digest = validated.request.saved_source_digest.clone();
        review.overall_comment = validated.request.comment.clone();
        review.annotations = validated.request.annotations.clone();
        review.execution_request = Some(validated.request);
        let question_set =
            crate::session::command::PlanQuestionSetSelection::capture(&review.elicitation)?;
        plan.review = Some(review);
        plan.updated_at_ms = now_ms;
        let mut records = crate::history::TaskRecords::default();
        records.plan_guard = Some(crate::history::PlanArtifactGuard {
            id: plan.id.clone(),
            document_version: plan.document_version,
            review_digest: plan.review_digest.clone(),
        });
        records.plan.push(plan.clone());
        let change = match current {
            Some(task) if matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id) =>
            {
                let mut draft = task.draft();
                if let crate::session::tasks::WorkflowSnapshot::Plan { plan: active } =
                    &mut draft.workflow
                {
                    active.artifact = plan;
                }
                crate::session::tasks::ReviewTask::Revise(
                    crate::session::tasks::Task::try_from(draft)
                        .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
                )
            }
            None | Some(_) => crate::session::tasks::ReviewTask::KeepCurrent,
        };
        Ok(PlanExecutionDecision::AwaitingInput {
            change: Box::new(crate::session::tasks::ReviewedPlan { task: change, records }),
            question_set,
        })
    }

    /// Read execution prerequisites without preparing revisions, changing tasks, or sending provider input.
    fn capture_execution(
        &self,
        selection: &crate::session::tasks::command::ExecuteSelection,
    ) -> Result<ExecutionCapture> {
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let mut session = store
            .load_session(&self.session_id)?
            .context("session is missing")?;
        session.active_task.clone_from(&self.session_cache.runtime()?.active_task);
        if let Some(executor) = &selection.plan_executor {
            session.plan_executor = executor.clone();
        }
        let selected = selection.plan_id.as_deref().unwrap_or("last");
        let plan = if selected == "last" {
            store
                .list_plan(&session.id)?
                .into_iter()
                .rev()
                .find(|plan| plan.model_revision > 0)
        } else {
            store.load_plan(selected)?
        }
        .context("plan is missing")?;
        crate::error::ensure!(
            plan.session_id == session.id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            matches!(plan.state, PlanState::AwaitingReview | PlanState::Accepted),
            "plan does not await review"
        );
        let digest = plan
            .review_digest
            .clone()
            .context("submitted plan digest is missing")?;
        if let Some(expected) = selection.digest.as_deref() {
            crate::error::ensure!(
                expected == digest,
                "plan changed after the accept action began"
            );
        }
        let reviewed = self.capture_plan_review(&plan.id, &digest)?;
        if let Some(expected) = selection.saved_source_digest.as_deref() {
            crate::error::ensure!(
                expected == reviewed.saved_digest,
                "saved plan source changed during acceptance"
            );
        }
        let design = reviewed
            .document
            .design
            .as_ref()
            .context("execution requires a semantic plan")?;
        let drift = Self::design_baseline_drift(&store, &session, &plan.id, design)?;
        let stale_paths = drift.paths();
        drift.require_fresh().map_err(|error| {
            crate::session::command::TaskCommandError::stale_plan(stale_paths, error.to_string())
        })?;
        // Review shows project defaults. Task preferences apply when the plan starts.
        let checks =
            crate::session::checks::load_effective(Path::new(&session.workspace), &self.data_root)?;
        crate::error::ensure!(
            design.check_configuration.as_ref() == Some(&checks),
            "Configured checks changed. Reopen /plan to review them before acceptance."
        );
        let approval_mode = selection.approval_mode.unwrap_or(session.approval_mode);
        let metadata = self
            .metadata
            .read()
            .map_err(|_| crate::HarnessError::Poisoned("observation metadata lock poisoned"))?;
        crate::error::ensure!(
            !metadata.capability.approval_mode_list.is_empty(),
            "execution has no available approval mode"
        );
        if let Some(mode) = selection.approval_mode {
            crate::error::ensure!(
                metadata.capability.approval_mode_list.contains(&mode),
                "requested execution approval mode is unavailable"
            );
        }
        if session.plan_executor.enabled {
            crate::error::ensure!(
                session.plan_executor.model.is_some() && session.plan_executor.effort.is_some(),
                "plan executor model and thinking must be configured"
            );
        }
        let approval_modes = metadata.capability.approval_mode_list.clone();
        drop(metadata);
        // Capture review feedback before any collection or artifact writes.
        let feedback = if !selection.annotations.is_empty() {
            Some(ExecutionFeedback {
                annotations: selection.annotations.clone(),
                comment: selection.comment.clone(),
                attachments: selection.attachments.clone(),
            })
        } else if let Some(acceptance) = plan
            .review
            .as_ref()
            .filter(|acceptance| !acceptance.annotations.is_empty())
        {
            crate::error::ensure!(
                acceptance.review_digest == digest
                    && acceptance.saved_source_digest.as_deref()
                        == Some(reviewed.saved_digest.as_str()),
                "accepted feedback no longer matches the reviewed plan"
            );
            Some(ExecutionFeedback {
                annotations: acceptance.annotations.clone(),
                comment: acceptance.overall_comment.clone(),
                attachments: acceptance
                    .execution_request
                    .as_ref()
                    .map(|request| request.attachments.clone())
                    .unwrap_or_default(),
            })
        } else {
            // Comments saved in the review reach acceptance through no request field: the
            // editor saves them beside the working document before it submits the decision.
            let saved = self.plan_file.saved_review_comments(&reviewed)?;
            (!saved.is_empty()).then(|| ExecutionFeedback {
                annotations: saved,
                comment: selection.comment.clone(),
                attachments: selection.attachments.clone(),
            })
        };
        if let Some(feedback) = &feedback {
            crate::session::planning::resolve_annotations(
                &reviewed.rendered,
                feedback.annotations.clone(),
            )?;
        }
        Ok(ExecutionCapture {
            session,
            plan,
            reviewed,
            approval_mode,
            approval_modes,
            feedback,
        })
    }

    pub(crate) fn prepare_execution(
        &self,
        selection: &crate::session::tasks::command::ExecuteSelection,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<(
        crate::session::tasks::Task,
        crate::history::TaskRecords<'static>,
    )> {
        let ExecutionCapture {
            session,
            mut plan,
            reviewed,
            approval_mode,
            approval_modes,
            feedback,
        } = self.capture_execution(selection)?;
        crate::error::ensure!(
            approval_modes.contains(&approval_mode),
            "execution requires an available approval decision"
        );
        crate::error::ensure!(
            !session
                .active_task
                .as_ref()
                .is_some_and(|task| matches!(&task.workflow,
                crate::session::tasks::WorkflowSnapshot::Plan { plan: active }
                    if active.artifact.id == plan.id && active.paused)),
            "the plan task is paused; run /task resume to carry out the recorded acceptance"
        );
        let store = crate::history::ReadStore::current(&self.data_root)?;
        let digest = plan
            .review_digest
            .clone()
            .context("submitted plan digest is missing")?;
        let prepared_comment = prepare_overall_comment(
            self.providers,
            &self.data_root,
            &session,
            feedback
                .as_ref()
                .map_or(selection.comment.as_deref(), |feedback| {
                    feedback.comment.as_deref()
                }),
            feedback.as_ref().map_or_else(
                || selection.attachments.clone(),
                |feedback| feedback.attachments.clone(),
            ),
        )?;
        // Preserve the execution identity when a manual approval resumes implementation.
        if feedback.is_none()
            && let Some(current) = session.active_task.as_ref()
            && matches!(&current.workflow, crate::session::tasks::WorkflowSnapshot::Implement { execution }
                if execution.record.plan_id == plan.id && execution.record.pending_revision_reason.is_some())
        {
            let mut records = crate::history::TaskRecords::default();
            records.plan_guard = Some(crate::history::PlanArtifactGuard {
                id: plan.id.clone(),
                document_version: plan.document_version,
                review_digest: plan.review_digest.clone(),
            });
            let anchor = store
                .latest_exchange(&session.id)?
                .as_ref()
                .map(crate::session::planning::ExchangeAnchor::capture);
            let retained = self.stage_manual_review_revision(
                &store,
                &mut plan,
                &reviewed,
                anchor.clone(),
                &mut records,
                now_ms,
            )?;
            let mut task = current.draft();
            let digest = self.execution_digest(&plan, digest, retained)?;
            let manual_verification = reviewed
                .document
                .design
                .as_ref()
                .context("accepted execution design is missing")?
                .document
                .manual_checks
                .clone();
            task.accept_execution_revision(
                &mut plan,
                digest,
                manual_verification,
                crate::session::tasks::ExecutionRevisionApproval::Manual {
                    comment: prepared_comment.clone(),
                },
                anchor.clone(),
                now_ms,
            )?;
            records.lifecycle.push(self.review_lifecycle(
                &plan,
                anchor,
                PlanLifecycleKind::Accepted,
                prepared_comment,
                Vec::new(),
                now_ms,
            ));
            self.plan_file.seal_plan_artifacts(&plan)?;
            records.plan.push(plan);
            return Ok((crate::session::tasks::Task::try_from(task)?, records));
        }
        // Prepare captured feedback before admitting implementation work.
        if let Some(ExecutionFeedback {
            annotations,
            comment,
            attachments,
        }) = feedback
        {
            let prepared = self.prepare_review_change(
                ReviewDecision::Revise(PlanReviewRequest {
                    plan_id: Some(plan.id.clone()),
                    digest: Some(digest),
                    saved_source_digest: Some(reviewed.saved_digest.clone()),
                    comment: comment.clone(),
                    attachments,
                    annotations,
                    ..Default::default()
                }),
                session.active_task.as_ref(),
                now_ms,
            )?;
            let mut task = match prepared.task {
                crate::session::tasks::ReviewTask::Revise(task)
                | crate::session::tasks::ReviewTask::Start(task) => task.draft(),
                _ => crate::error::bail!("accepted feedback did not produce a revision task"),
            };
            task.plan_execution = Some(crate::session::tasks::PlanExecutionChoice {
                execution: crate::session::tasks::ExecutionEntry {
                    approval_mode,
                    executor: session.plan_executor,
                },
                comment: prepared_comment,
            });
            return Ok((
                crate::session::tasks::Task::try_from(task)?,
                prepared.records,
            ));
        }
        let anchor = store
            .latest_exchange(&session.id)?
            .as_ref()
            .map(crate::session::planning::ExchangeAnchor::capture);
        let mut records = crate::history::TaskRecords::default();
        records.plan_guard = Some(crate::history::PlanArtifactGuard {
            id: plan.id.clone(),
            document_version: plan.document_version,
            review_digest: plan.review_digest.clone(),
        });
        let (created, retained) =
            self.stage_review_revision(&store, &mut plan, &reviewed, anchor.clone(), now_ms)?;
        plan.user_revision += 1;
        if let Some(mut created) = created {
            created.user_revision = plan.user_revision;
            records.lifecycle.push(created);
        }
        plan.accepted_digest = Some(self.execution_digest(&plan, digest, retained)?);
        plan.accepted_revision = Some(plan.model_revision);
        plan.review = None;
        if plan.state != PlanState::Accepted {
            PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, now_ms)?;
        }
        let comment = prepared_comment
            .as_deref()
            .map(str::trim)
            .filter(|comment| !comment.is_empty())
            .map(str::to_owned);
        records.lifecycle.push(self.review_lifecycle(
            &plan,
            anchor,
            PlanLifecycleKind::Accepted,
            comment.clone(),
            Vec::new(),
            now_ms,
        ));
        let execution_choice = crate::session::tasks::ExecutionEntry {
            approval_mode,
            executor: session.plan_executor.clone(),
        };
        let task = Self::implementation_task_prepare(
            &session,
            &plan,
            &reviewed.document,
            execution_choice,
            comment,
            goal_max_turns,
            now_ms,
        )?;
        self.plan_file.seal_plan_artifacts(&plan)?;
        records.plan.push(plan);
        Ok((task, records))
    }

    /// Prepare the next task from an accepted plan without reading session history.
    fn implementation_task_prepare(
        session: &crate::session::SessionInfo,
        plan: &PlanRecord,
        document: &crate::session::planning::PlanDocument,
        execution_choice: crate::session::tasks::ExecutionEntry,
        comment: Option<String>,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<crate::session::tasks::Task> {
        let execution = PlanExecutionRecord {
            id: Uuid::new_v4().to_string(),
            session_id: session.id.clone(),
            plan_id: plan.id.clone(),
            baseline_checkpoint: None,
            state: PlanExecutionState::Active,
            implementation_report: None,
            original_revision: plan.model_revision,
            revision: plan.model_revision,
            generation: 0,
            manual_verification: document
                .design
                .as_ref()
                .context("accepted execution design is missing")?
                .document
                .manual_checks
                .clone(),
            planning_provider_session_id: session.provider_session_id.clone(),
            execution_provider_session_id: session.provider_session_id.clone(),
            lifecycle: Vec::new(),
            findings: Vec::new(),
            progress: Default::default(),
            revision_history: Vec::new(),
            approval_comments: comment.into_iter().collect(),
            pending_revision_reason: None,
            resume_after_review: false,
            scanned_sources: Default::default(),
            workspace_checkpoint: None,
            scanned_draft_version: document.version,
            created_at_ms: now_ms,
            completed_at_ms: None,
        };
        // Accepting the plan is the review decision that reports the user's edits.
        let instruction = PlanPrompt::accepted(plan.model_revision, plan.manual_changes.clone());
        let mut task = crate::session::tasks::TaskSnapshot::execute(
            plan.title.clone(),
            execution,
            crate::session::continuation::ContinuationBudget::new(goal_max_turns, 5),
            now_ms,
        );
        let planning_task = session.active_task.as_ref().filter(|task| {
            matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id)
        });
        if let Some(planning_task) = planning_task {
            task.id = planning_task.id.clone();
            task.created_at_ms = planning_task.created_at_ms;
            task.last_recorded_turn = planning_task.last_recorded_turn.clone();
            if let crate::session::tasks::WorkflowSnapshot::Plan { plan: active } =
                &planning_task.workflow
                && let crate::session::tasks::WorkflowSnapshot::Implement { execution } =
                    &mut task.workflow
            {
                execution.continuation = active.artifact.generation.budget.clone();
                if execution.continuation.turn_count >= execution.continuation.max_turn_count
                    || execution.continuation.consecutive_no_progress
                        >= execution.continuation.max_consecutive_no_progress
                {
                    execution.record.state = PlanExecutionState::Stalled;
                }
            }
        }
        task.auto_accept_plan = planning_task.is_some_and(|task| task.auto_accept_plan);
        // The task keeps the choices for the whole execution: its entry is replaced when the
        // execution resumes, and a revision accepted later reuses these instead of asking again.
        task.plan_execution = Some(crate::session::tasks::PlanExecutionChoice {
            execution: execution_choice.clone(),
            comment: planning_task
                .and_then(|task| task.plan_execution.as_ref())
                .and_then(|choice| choice.comment.clone()),
        });
        task.request_entry(instruction, now_ms)?;
        task.entry
            .as_mut()
            .context("execution entry is missing")?
            .execution = Some(execution_choice);
        crate::session::tasks::Task::try_from(task)
    }
}

/// Prepared review decision owned by an open exchange.
pub(super) struct RecordedPlanApproval {
    exchange_id: String,
    selection: crate::session::command::PlanExecutionSelection,
    saved_digest: Option<String>,
    permit: crate::session::tasks::TaskPermit,
    next: crate::session::tasks::Task,
    plan: Vec<PlanRecord>,
    lifecycle: Vec<PlanLifecycleRecord>,
    receipt_id: String,
}

impl Session {
    /// Build the `question` event for the review questions a plan's acceptance is waiting on.
    ///
    /// Returns no event when the plan has no pending review questions, such as after a refused
    /// acceptance withdrew them.
    pub(crate) fn plan_review_question_event(
        &self,
        plan_id: &str,
    ) -> Result<Vec<SessionEvent>> {
        // Read committed history: the observer recorded the questions outside this session state's
        // store, which may still hold the plan as it was before acceptance.
        let Some(plan) =
            crate::history::ReadStore::current(&self.observer.data_root)?.load_plan(plan_id)?
        else {
            return Ok(Vec::new());
        };
        let Some(elicitation) = plan
            .review_questions()
            .filter(|questions| questions.has_pending_decisions())
        else {
            return Ok(Vec::new());
        };
        Ok(vec![self.event(
            forge_protocol::contract::SessionEventName::Question,
            ActiveElicitation {
                source: PlanQuestionSource::PlanReview,
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
                elicitation: elicitation.clone(),
            },
        )?])
    }

    /// Prepare and record a review decision without changing the active task.
    pub(crate) fn review_approval_record(
        &mut self,
        exchange_id: String,
        command: &crate::session::command::CommandId,
        selection: &crate::session::command::PlanExecutionSelection,
        validated: &ValidatedPlanExecution,
        record: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        if let Some(previous) = &self.recorded_plan_approval
            && previous.exchange_id == exchange_id
        {
            crate::error::ensure!(
                previous.selection == *selection,
                "another review decision is already recorded for this exchange"
            );
            return Ok(());
        }
        let task = self
            .tasks
            .current()?
            .context("active task missing")?;
        let (next, records) = self.observer.prepare_execution(
            validated.request(),
            self.goal_max_turns,
            self.clock.now_ms(),
        )?;
        record()?;
        self.recorded_plan_approval = Some(Box::new(RecordedPlanApproval {
            exchange_id,
            selection: selection.clone(),
            saved_digest: validated.request().saved_source_digest.clone(),
            permit: task.permit(),
            next,
            plan: records.plan,
            lifecycle: records.lifecycle,
            receipt_id: format!("plan_acceptance:{}", command.as_str()),
        }));
        Ok(())
    }

    /// Reject the recorded review without affecting a different exchange.
    pub(super) fn review_approval_reject(&mut self, exchange_id: &str, reason: &str) -> Result<()> {
        if let Some(approval) = &self.recorded_plan_approval
            && approval.exchange_id == exchange_id
        {
            self.store
                .reject_terminal_request(&self.info.id, &approval.receipt_id, reason)?;
            self.recorded_plan_approval = None;
        }

        Ok(())
    }

    /// Release the pending decision after its exchange commits.
    pub(super) fn review_approval_release(&mut self, exchange_id: &str) {
        if self
            .recorded_plan_approval
            .as_ref()
            .is_some_and(|approval| approval.exchange_id == exchange_id)
        {
            self.recorded_plan_approval = None;
        }
    }

    /// Recheck the reviewed source and select the decision owned by this close.
    pub(super) fn approval_prepare(
        &mut self,
        exchange: &Exchange,
        outcome: crate::session::ExchangeOutcome,
    ) -> Result<Option<crate::session::tasks::ApprovedPlanClose>> {
        let Some(approval) = self
            .recorded_plan_approval
            .as_ref()
            .filter(|approval| approval.exchange_id == exchange.id)
        else {
            return self.submitted_approval_prepare(exchange, outcome);
        };
        let runtime = self.observer.session_cache.runtime()?;
        let current = runtime.active_task.as_ref();
        let checked = (|| -> Result<()> {
            crate::error::ensure!(
                outcome == crate::session::ExchangeOutcome::Complete
                    && crate::session::tasks::latest_turn_completed_normally(exchange)
                    && !self.observer.questions.snapshot().required_pending(),
                "planning exchange did not complete normally"
            );
            approval.permit.validate_turn(current)?;
            let plan = runtime
                .active_plan()
                .context("reviewed plan is no longer active")?;
            approval.selection.source().validate(plan)?;
            let source = self.observer.plan_file.capture_review_source(
                &self.info.id,
                &plan.id,
                (plan.submitted_version == Some(plan.document_version))
                    .then_some(plan.model_revision),
                approval.selection.source().execution_digest()?,
            )?;
            crate::error::ensure!(
                approval.saved_digest.as_deref() == Some(source.saved_digest.as_str()),
                "saved plan source changed before exchange close"
            );
            let design = source
                .document
                .design
                .as_ref()
                .context("reviewed plan has no design")?;
            if let Some(current) = current
                && let crate::session::tasks::WorkflowSnapshot::Implement { execution } =
                    &current.workflow
                && let Some(baseline) = self.execution_baseline(&execution.record)?
            {
                design
                    .baseline_drift("execution checkpoint", |path| {
                        baseline
                            .read(&self.store.objects, path)
                            .map_err(crate::HarnessError::from)
                    })?
                    .require_fresh()?;
            } else {
                design
                    .workspace_drift(Path::new(&self.info.workspace))?
                    .require_fresh()?;
            }
            Ok(())
        })();
        if let Err(error) = checked {
            self.review_approval_reject(&exchange.id, &error.to_string())?;
            return Ok(None);
        }
        let mut lifecycle = approval.lifecycle.clone();
        for record in &mut lifecycle {
            record.anchor = Some(crate::session::planning::ExchangeAnchor::capture(exchange));
        }
        Ok(Some(crate::session::tasks::ApprovedPlanClose {
            permit: current.context("approved task disappeared")?.permit(),
            next: approval.next.clone(),
            records: crate::history::TaskRecords {
                plan: approval.plan.clone(),
                lifecycle,
                terminal_commit: Some(crate::history::TerminalCommit {
                    id: approval.receipt_id.clone(),
                    result: crate::history::TerminalResult::PlanAcceptance(
                        crate::history::PlanAcceptance { approved: true },
                    ),
                }),
                ..Default::default()
            },
        }))
    }

    /// Prepare automatic implementation from the revision approved by this exchange.
    pub(super) fn submitted_approval_prepare(
        &self,
        exchange: &Exchange,
        outcome: crate::session::ExchangeOutcome,
    ) -> Result<Option<crate::session::tasks::ApprovedPlanClose>> {
        if outcome != crate::session::ExchangeOutcome::Complete
            || !crate::session::tasks::latest_turn_completed_normally(exchange)
            || self.observer.questions.snapshot().required_pending()
        {
            return Ok(None);
        }
        let runtime = self.observer.session_cache.runtime()?;
        let Some(task) = runtime.active_task.as_ref() else {
            return Ok(None);
        };
        let session = &self.info;
        let (plan, amendment) = match &task.workflow {
            crate::session::tasks::WorkflowSnapshot::Plan { plan } if !plan.paused => {
                (&plan.artifact, None)
            }
            crate::session::tasks::WorkflowSnapshot::Implement { execution }
                if execution.record.state == PlanExecutionState::Active
                    && execution.record.pending_revision_reason.is_some() =>
            {
                let Some(plan) = runtime.active_plan().filter(|plan| {
                    plan.id == execution.record.plan_id
                        && plan.model_revision > execution.record.revision
                }) else {
                    return Ok(None);
                };
                (plan, Some(&execution.record))
            }
            crate::session::tasks::WorkflowSnapshot::Plan { .. }
            | crate::session::tasks::WorkflowSnapshot::Implement { .. }
            | crate::session::tasks::WorkflowSnapshot::Goal { .. } => return Ok(None),
        };
        let Some(approval) = task.submitted_approval.as_ref().filter(|approval| {
            approval.scope.exchange_id.as_str() == exchange.id
                && plan.review_digest.as_deref() == Some(approval.digest.as_str())
                && exchange.turn.iter().any(|turn| {
                    turn.provider().scope == approval.scope
                        && crate::session::tasks::turn_completed_normally(turn)
                })
        }) else {
            return Ok(None);
        };
        if plan.state != PlanState::AwaitingReview {
            return Ok(None);
        }
        let mut plan = plan.clone();
        let document =
            self.observer.plan_file
                .read_submitted_document(&session.id, &plan.id, plan.model_revision)?;
        let working = self
            .observer.plan_file
            .read_working_document(&session.id, &plan.id)?;
        let design = document
            .design
            .as_ref()
            .context("approved plan has no design")?;
        let stale_sources = match amendment {
            Some(record) => match self.execution_baseline(record)? {
                Some(baseline) => !design
                    .baseline_drift("execution checkpoint", |path| {
                        baseline
                            .read(&self.store.objects, path)
                            .map_err(crate::HarnessError::from)
                    })?
                    .paths()
                    .is_empty(),
                // Without a checkpoint the amendment tool validates against the frozen
                // implementation contract, not the already modified workspace.
                None => false,
            },
            None => !design
                .workspace_drift(Path::new(&session.workspace))?
                .paths()
                .is_empty(),
        };
        if forge_plan::digest_serialized(&document)? != approval.digest
            || forge_plan::digest_serialized(&working)? != approval.digest
            || stale_sources
        {
            return Ok(None);
        }
        let now_ms = self.clock.now_ms();
        let next = if amendment.is_some() {
            let mut next = task.draft();
            next.accept_execution_revision(
                &mut plan,
                approval.digest.clone(),
                design.document.manual_checks.clone(),
                crate::session::tasks::ExecutionRevisionApproval::Automatic,
                Some(crate::session::planning::ExchangeAnchor::capture(exchange)),
                now_ms,
            )?;
            crate::session::tasks::Task::try_from(next)?
        } else {
            plan.user_revision += 1;
            plan.accepted_digest = Some(approval.digest.clone());
            plan.accepted_revision = Some(plan.model_revision);
            plan.review = None;
            PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, now_ms)?;
            let choice = crate::session::tasks::ExecutionEntry {
                approval_mode: session.approval_mode,
                executor: session.plan_executor.clone(),
            };
            let mut session = session.clone();
            session.active_task = Some(task.clone());
            SessionObserver::implementation_task_prepare(
                &session,
                &plan,
                &document,
                choice,
                None,
                self.goal_max_turns,
                now_ms,
            )?
        };
        let lifecycle = PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor: Some(crate::session::planning::ExchangeAnchor::capture(exchange)),
            id: Uuid::new_v4().to_string(),
            session_id: session.id.clone(),
            plan_id: plan.id.clone(),
            kind: PlanLifecycleKind::Accepted,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: None,
            annotation: Vec::new(),
            question: None,
            answer: None,
            created_at_ms: now_ms,
        };
        Ok(Some(crate::session::tasks::ApprovedPlanClose {
            permit: task.permit(),
            next,
            records: crate::history::TaskRecords {
                plan: vec![plan],
                lifecycle: vec![lifecycle],
                ..Default::default()
            },
        }))
    }
}

#[cfg(test)]
mod tests;
