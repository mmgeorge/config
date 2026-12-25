//! Apply review decisions and start execution from the approved plan.

pub(super) mod approval;
mod implementation_review;

use super::*;
use crate::history::session_cache::SessionCache;
use forge_provider_api::registry::ProviderCatalog;
use crate::plan::{PlanDocument, WorkspaceDesign, check_edits, removed_test_edits};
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
    crate::session::review_feedback::prepare_body(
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
    request: crate::task::ExecuteSelection,
    approval_modes: Vec<ApprovalMode>,
}

impl ValidatedPlanExecution {
    /// Get the captured request; absent approval mode still requires an explicit review decision.
    pub(crate) fn request(&self) -> &crate::task::ExecuteSelection {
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
    reviewed: crate::plan::review_source::PlanReviewSource,
    approval_mode: ApprovalMode,
    approval_modes: Vec<ApprovalMode>,
    feedback: Option<ExecutionFeedback>,
}

struct ExecutionFeedback {
    annotations: Vec<crate::plan::PlanAnnotationInput>,
    comment: Option<String>,
    attachments: Vec<crate::attachment::AttachmentSelection>,
}

/// Borrow the files and identifiers required by plan operations.
pub(crate) struct SessionPlans<'session> {
    pub(super) session_id: &'session str,
    pub(super) data_root: &'session Path,
    pub(super) plan_file: &'session PlanFileStore,
}

impl<'session> SessionPlans<'session> {
    /// Access a session's plan files and saved records.
    pub(super) fn new(session_id: &'session str, data_root: &'session Path, plan_file: &'session PlanFileStore) -> Self {
        Self { session_id, data_root, plan_file }
    }

    /// Capture the named review or report at the expected digest.
    pub(crate) fn capture_plan_review(
        &self,
        plan_id: &str,
        expected_digest: &str,
    ) -> Result<crate::plan::review_source::PlanReviewSource> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        crate::error::ensure!(
            !plan_id.is_empty() && plan_id.len() <= 256,
            "invalid plan identity"
        );
        if let Some(exchange) = crate::plan::implementation_report::report_exchange(plan_id) {
            let report = store.execution_report(self.session_id, exchange)?;
            let source = self.plan_file.capture_report(&report, self.session_id, plan_id)?;
            crate::error::ensure!(
                source.saved_digest == expected_digest,
                "execution report changed"
            );
            return Ok(source);
        }
        let plan = store
            .load_plan(plan_id)?
            .context("plan review record is missing")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            plan.review_digest.as_deref() == Some(expected_digest),
            "plan review digest changed"
        );
        let mut source = self.plan_file.capture_review_source(
            self.session_id,
            &plan.id,
            (plan.submitted_version == Some(plan.document_version)).then_some(
                if plan.state == PlanState::Accepted {
                    plan.accepted_revision.unwrap_or(plan.model_revision)
                } else {
                    plan.model_revision
                },
            ),
            expected_digest,
        )?;
        source.execution_review = self.execution_review(plan_id)?;
        Ok(source)
    }

    /// Load the review source for a saved plan revision.
    pub(crate) fn capture_plan_revision(
        &self,
        plan_id: &str,
        revision: u32,
    ) -> Result<crate::plan::review_source::PlanReviewSource> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let plan = store
            .load_plan(plan_id)?
            .context("plan artifact not found")?;
        crate::error::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        crate::error::ensure!(
            revision > 0 && revision <= plan.model_revision,
            "plan revision is unavailable"
        );
        let mut source =
            self.plan_file
                .capture_revision_source(self.session_id, &plan.id, revision)?;
        source.execution_review = self.execution_review(plan_id)?;
        Ok(source)
    }

    fn execution_review(&self, plan_id: &str) -> Result<Option<String>> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let Some(execution) = store
            .list_plan_execution(self.session_id)?
            .into_iter()
            .find(|execution| execution.plan_id == plan_id)
        else {
            return Ok(None);
        };
        implementation_review::render(self.plan_file, self.session_id, plan_id, &execution)
            .map(Some)
    }


    /// Apply one captured plan-document edit and return guarded finite domain records.
    ///
    pub(crate) async fn prepare_plan_edit(
        &self,
        edit: &crate::session::command::PlanEdit,
        current: Option<&crate::task::Task>,
        now_ms: i64,
    ) -> std::result::Result<
        crate::session::tasks::ReviewedPlan,
        crate::session::command::TaskCommandError,
    > {
        use crate::session::command::{PlanEditChange, PlanEntitySelection, TaskCommandError};
        edit.validate_target(current)?;
        let store = crate::history::ReadStore::current(self.data_root)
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
            .read_working_document(self.session_id, &plan.id)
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
                        .rename_symbol_from_document(self.session_id, &document, symbol, name)?;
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
                            self.session_id,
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
                            self.session_id,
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
                            self.session_id,
                            &plan.id,
                            plan.document_version,
                            &digest,
                            crate::plan::PlanCheckSelection {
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
                    edits.extend(crate::plan::test_scope_edits(test_scopes));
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
        crate::plan::record_manual_changes(&mut plan.manual_changes, edits);
        plan.updated_at_ms = now_ms;
        self.plan_file
            .seal_plan_artifacts(&plan)
            .map_err(|error| TaskCommandError::rejected_with_cause(&error))?;
        let mut records = crate::history::TaskRecords::default();
        records.plan.push(plan.clone());
        let change = if let Some(task) = current.filter(|task| {
            matches!(&task.workflow,
            crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id)
        }) {
            let mut draft = task.draft();
            if let crate::task::WorkflowSnapshot::Plan { plan: active } = &mut draft.workflow {
                active.artifact = plan;
            }
            crate::session::tasks::ReviewTask::Revise(
                crate::task::Task::try_from(draft)
                    .map_err(|error| TaskCommandError::rejected_with_cause(&error))?,
            )
        } else {
            crate::session::tasks::ReviewTask::KeepCurrent
        };
        Ok(crate::session::tasks::ReviewedPlan { task: change, records })
    }

    /// Prepare the task and history changes for a review decision.
    pub(super) fn prepare_review_change(
        &self,
        decision: ReviewDecision,
        current: Option<&crate::task::Task>,
        now_ms: i64,
        providers: ProviderCatalog,
    ) -> Result<crate::session::tasks::ReviewedPlan> {
        use crate::session::tasks::ReviewTask;
        use crate::task::{Task, WorkflowSnapshot};
        let review = match &decision {
            ReviewDecision::Revise(review) | ReviewDecision::Cancel(review) => review,
        };
        let store = crate::history::ReadStore::current(self.data_root)?;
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
        let latest = store.latest_exchange(self.session_id)?;
        let anchor = latest
            .as_ref()
            .map(crate::plan::ExchangeAnchor::capture);
        let implementation = current.filter(|task| {
            matches!(&task.workflow, WorkflowSnapshot::Implement { execution }
                if execution.record.plan_id == plan.id
                    && execution.record.pending_revision_reason.is_some())
        });
        let proposed = if matches!(decision, ReviewDecision::Cancel(_)) {
            if let Some(implementation) = implementation {
                drop(latest);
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
                    self.session_id,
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
                    anchor,
                    "Plan revision rejected",
                    now_ms,
                )?;
                task
            } else {
                PlanStateMachine::apply(&mut plan, PlanEvent::Cancelled, now_ms)?;
                plan.review = None;
                records.lifecycle.push(self.review_lifecycle(
                    &plan,
                    anchor,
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
                    && let Some(mut exchange) = latest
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
            drop(latest);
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
                .load_session(self.session_id)?
                .context("session is missing")?;
            let stale_paths = if let Some(design) = &reviewed.document.design {
                Self::design_baseline_drift(&store, &session, &plan.id, design)?.paths()
            } else {
                Vec::new()
            };
            let annotation = crate::session::review_feedback::prepare_annotations(
                providers,
                self.data_root,
                &session,
                &reviewed.rendered,
                review.annotations.clone(),
            )?;
            let comment = prepare_overall_comment(
                providers,
                self.data_root,
                &session,
                review.comment.as_deref(),
                review.attachments.clone(),
            )?;
            let mut feedback = forge_plan_review::feedback::render(&reviewed.document, &annotation)?;
            self.stage_manual_review_revision(
                &store,
                &mut plan,
                &reviewed,
                anchor,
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
                plan.generation.budget.reset();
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
                    None => crate::task::TaskSnapshot::plan(plan.clone(), now_ms),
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
        reviewed: &crate::plan::review_source::PlanReviewSource,
        anchor: Option<crate::plan::ExchangeAnchor>,
        now_ms: i64,
    ) -> Result<(Option<PlanLifecycleRecord>, Option<PlanDocument>)> {
        if plan.submitted_version == Some(reviewed.document.version) {
            return Ok((None, None));
        }
        if plan.model_revision != 0 {
            let submitted = self.plan_file.read_submitted_document(
                self.session_id,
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
        reviewed: &crate::plan::review_source::PlanReviewSource,
        anchor: Option<crate::plan::ExchangeAnchor>,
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
                self.session_id,
                &plan.id,
                plan.model_revision,
            )?,
        };
        Ok(forge_plan::digest_serialized(&submitted)?)
    }

    fn review_lifecycle(
        &self,
        plan: &PlanRecord,
        anchor: Option<crate::plan::ExchangeAnchor>,
        kind: PlanLifecycleKind,
        comment: Option<String>,
        annotation: Vec<crate::plan::PlanAnnotation>,
        now_ms: i64,
    ) -> PlanLifecycleRecord {
        PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor,
            id: Uuid::new_v4().to_string(),
            session_id: self.session_id.to_owned(),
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
        task: &mut crate::task::TaskSnapshot,
        instruction: forge_provider_api::forge::TurnInput,
        anchor: Option<crate::plan::ExchangeAnchor>,
        title: &str,
        now_ms: i64,
    ) -> Result<()> {
        let crate::task::WorkflowSnapshot::Implement { execution } = &mut task.workflow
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
        let store = crate::history::ReadStore::current(self.data_root)?;
        let session = store
            .load_session(self.session_id)?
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
        design: &crate::plan::DeclarationDesign,
    ) -> Result<crate::plan::PlanSourceDrift> {
        let checkpoint = session
            .active_task
            .as_ref()
            .and_then(|task| match &task.workflow {
                crate::task::WorkflowSnapshot::Implement { execution }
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
        cache: &SessionCache,
        approval_modes: Vec<ApprovalMode>,
    ) -> std::result::Result<ValidatedPlanExecution, crate::session::command::TaskCommandError>
    {
        let request = selection.normalized_request();
        let captured = self.capture_execution(&request, cache, approval_modes).map_err(|error| {
            crate::session::command::TaskCommandError::rejected_with_cause(&error)
        })?;
        selection.source().validate(&captured.plan)?;
        let store = crate::history::ReadStore::current(self.data_root)
            .map_err(|_| crate::session::command::TaskCommandError::StateUnavailable)?;
        let source = crate::task_selection::PlanSourceGuard::Working(selection.source().clone());
        store.validate_plan_source(self.session_id, &source)?;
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
        cache: &SessionCache,
        approval_modes: Vec<ApprovalMode>,
    ) -> std::result::Result<PlanExecutionDecision, crate::session::command::TaskCommandError>
    {
        use crate::session::command::TaskCommandError;
        let mut validated = self.validate_plan_execution(selection, cache, approval_modes)?;
        let store = crate::history::ReadStore::current(self.data_root)
            .map_err(|_| TaskCommandError::StateUnavailable)?;
        let mut plan = store
            .load_plan(selection.source().id().as_str())
            .map_err(|_| TaskCommandError::StateUnavailable)?
            .ok_or(TaskCommandError::PlanChanged)?;
        let runtime = cache.runtime()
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
                crate::task::WorkflowSnapshot::Implement { execution }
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
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active }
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
            Some(task) if matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id) =>
            {
                let mut draft = task.draft();
                if let crate::task::WorkflowSnapshot::Plan { plan: active } =
                    &mut draft.workflow
                {
                    active.artifact = plan;
                }
                crate::session::tasks::ReviewTask::Revise(
                    crate::task::Task::try_from(draft)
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
        selection: &crate::task::ExecuteSelection,
        cache: &SessionCache,
        approval_modes: Vec<ApprovalMode>,
    ) -> Result<ExecutionCapture> {
        let store = crate::history::ReadStore::current(self.data_root)?;
        let mut session = store
            .load_session(self.session_id)?
            .context("session is missing")?;
        session.active_task.clone_from(&cache.runtime()?.active_task);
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
            crate::session::checks::load_effective(Path::new(&session.workspace), self.data_root)?;
        crate::error::ensure!(
            design.check_configuration.as_ref() == Some(&checks),
            "Configured checks changed. Reopen /plan to review them before acceptance."
        );
        let approval_mode = selection.approval_mode.unwrap_or(session.approval_mode);
        crate::error::ensure!(
            !approval_modes.is_empty(),
            "execution has no available approval mode"
        );
        if let Some(mode) = selection.approval_mode {
            crate::error::ensure!(
                approval_modes.contains(&mode),
                "requested execution approval mode is unavailable"
            );
        }
        if session.plan_executor.enabled {
            crate::error::ensure!(
                session.plan_executor.model.is_some() && session.plan_executor.effort.is_some(),
                "plan executor model and thinking must be configured"
            );
        }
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
            crate::plan::resolve_annotations(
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
        selection: &crate::task::ExecuteSelection,
        goal_max_turns: u32,
        now_ms: i64,
        providers: ProviderCatalog,
        cache: &SessionCache,
        approval_modes: Vec<ApprovalMode>,
    ) -> Result<(
        crate::task::Task,
        crate::history::TaskRecords<'static>,
    )> {
        let ExecutionCapture {
            session,
            mut plan,
            reviewed,
            approval_mode,
            approval_modes,
            feedback,
        } = self.capture_execution(selection, cache, approval_modes)?;
        crate::error::ensure!(
            approval_modes.contains(&approval_mode),
            "execution requires an available approval decision"
        );
        crate::error::ensure!(
            !session
                .active_task
                .as_ref()
                .is_some_and(|task| matches!(&task.workflow,
                crate::task::WorkflowSnapshot::Plan { plan: active }
                    if active.artifact.id == plan.id && active.paused)),
            "the plan task is paused; run /task resume to carry out the recorded acceptance"
        );
        let store = crate::history::ReadStore::current(self.data_root)?;
        let digest = plan
            .review_digest
            .clone()
            .context("submitted plan digest is missing")?;
        let prepared_comment = prepare_overall_comment(
            providers,
            self.data_root,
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
            && matches!(&current.workflow, crate::task::WorkflowSnapshot::Implement { execution }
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
                .map(crate::plan::ExchangeAnchor::capture);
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
            return Ok((crate::task::Task::try_from(task)?, records));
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
                providers,
            )?;
            let mut task = match prepared.task {
                crate::session::tasks::ReviewTask::Revise(task)
                | crate::session::tasks::ReviewTask::Start(task) => task.draft(),
                _ => crate::error::bail!("accepted feedback did not produce a revision task"),
            };
            task.plan_execution = Some(crate::task::PlanExecutionChoice {
                execution: crate::task::ExecutionEntry {
                    approval_mode,
                    executor: session.plan_executor,
                },
                comment: prepared_comment,
            });
            return Ok((
                crate::task::Task::try_from(task)?,
                prepared.records,
            ));
        }
        let anchor = store
            .latest_exchange(&session.id)?
            .as_ref()
            .map(crate::plan::ExchangeAnchor::capture);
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
        let execution_choice = crate::task::ExecutionEntry {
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
        document: &crate::plan::PlanDocument,
        execution_choice: crate::task::ExecutionEntry,
        comment: Option<String>,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<crate::task::Task> {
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
        let mut task = crate::task::TaskSnapshot::execute(
            plan.title.clone(),
            execution,
            crate::task::TurnBudget::new(goal_max_turns, 5),
            now_ms,
        );
        let planning_task = session.active_task.as_ref().filter(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id)
        });
        if let Some(planning_task) = planning_task {
            task.id = planning_task.id.clone();
            task.created_at_ms = planning_task.created_at_ms;
            task.last_recorded_turn = planning_task.last_recorded_turn.clone();
            if let crate::task::WorkflowSnapshot::Plan { plan: active } =
                &planning_task.workflow
                && let crate::task::WorkflowSnapshot::Implement { execution } =
                    &mut task.workflow
            {
                execution.budget = active.artifact.generation.budget.clone();
                if execution.budget.exhausted() {
                    execution.record.state = PlanExecutionState::Stalled;
                }
            }
        }
        task.auto_accept_plan = planning_task.is_some_and(|task| task.auto_accept_plan);
        // The task keeps the choices for the whole execution: its entry is replaced when the
        // execution resumes, and a revision accepted later reuses these instead of asking again.
        task.plan_execution = Some(crate::task::PlanExecutionChoice {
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
        crate::task::Task::try_from(task)
    }
}

#[cfg(test)]
mod tests;
