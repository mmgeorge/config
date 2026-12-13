use super::*;
use crate::plan::WorkspaceDesign;
use crate::plan::{check_edits, removed_test_edits};
use crate::session::SessionStore;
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
    session: &crate::session::HarnessSession,
    comment: Option<&str>,
    attachments: Vec<crate::attachment::AttachmentSelection>,
) -> Result<Option<String>> {
    if comment.is_none() && attachments.is_empty() {
        return Ok(None);
    }
    crate::plan::prepare_review_body(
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
    request: crate::task::command::ExecuteSelection,
    approval_modes: Vec<ApprovalMode>,
}

impl ValidatedPlanExecution {
    /// Get the captured request; absent approval mode still requires an explicit review decision.
    pub(crate) fn request(&self) -> &crate::task::command::ExecuteSelection {
        &self.request
    }

    /// Get normalized approval choices without exposing provider protocol fields.
    #[cfg(test)]
    pub(crate) fn approval_modes(&self) -> &[ApprovalMode] {
        &self.approval_modes
    }
}

/// Separate a frozen executable request from a durable request for reviewer input.
pub(crate) enum PlanExecutionPreparation {
    Ready(Box<ValidatedPlanExecution>),
    AwaitingInput {
        change: Box<super::plan_entry::PreparedTaskChange>,
        question_set: crate::exchange::command::PlanQuestionSetSelection,
    },
}

/// Keep read-only semantic validation separate from artifact preparation and task mutation.
struct ExecutionCapture {
    session: crate::session::HarnessSession,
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

impl BrokerObserver {
    /// Apply one captured plan-document edit and return guarded finite domain effects.
    ///
    /// `operation_id` correlates the edit's trace stages with the caller's request.
    pub(crate) async fn prepare_owner_plan_edit(
        &self,
        edit: &crate::exchange::command::PlanEdit,
        operation_id: &str,
        current: Option<&crate::task::Task>,
        now_ms: i64,
    ) -> std::result::Result<
        super::plan_entry::PreparedTaskChange,
        crate::exchange::command::TaskCommandFailure,
    > {
        use crate::exchange::command::{PlanEditChange, PlanEntitySelection, TaskCommandFailure};
        edit.validate_target(current)?;
        let store = crate::storage::HistoryReader::current(&self.data_root)
            .map_err(|_| TaskCommandFailure::StateUnavailable)?;
        let mut plan = store
            .load_plan(edit.source().id().as_str())
            .map_err(|_| TaskCommandFailure::StateUnavailable)?
            .ok_or(TaskCommandFailure::PlanMissing)?;
        edit.source().validate(&plan)?;
        if plan.session_id != self.session_id {
            return Err(TaskCommandFailure::PlanChanged);
        }
        let digest = plan
            .review_digest
            .clone()
            .ok_or(TaskCommandFailure::PlanChanged)?;
        let document = self
            .plan_file
            .read_working_document(&self.session_id, &plan.id)
            .map_err(|error| TaskCommandFailure::preparation(&error))?;
        let current_digest = crate::codec::to_vec(&document)
            .map(|bytes| crate::plan::digest(&bytes))
            .map_err(|error| TaskCommandFailure::preparation(&error.into()))?;
        if document.version != plan.document_version || current_digest != digest {
            return Err(TaskCommandFailure::PlanChanged);
        }
        let changed: Result<_> = async {
            match &edit.request().change {
                PlanEditChange::RenameEntity {
                    target: PlanEntitySelection::Symbol(symbol),
                    name,
                } => {
                    let trace = crate::plan::edit_trace::PlanEditTrace::new(
                        crate::plan::diagnostics(Arc::clone(&self.trace)),
                        &self.session_id,
                        "session.active.plan.entity.rename",
                        &json!({"operation_id": operation_id, "plan_id": plan.id,
                            "expected_version": document.version}),
                    );
                    let (previous, document, _, checksum) =
                        self.plan_file.rename_symbol_from_document(
                            &self.session_id,
                            &document,
                            symbol,
                            name,
                            Some(&trace),
                        )?;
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
                    let result = self.plan_file.rename_added_entity_from_document(
                        &self.session_id,
                        &document,
                        entity,
                        name.clone(),
                    )?;
                    let checksum = crate::plan::digest(&crate::codec::to_vec(&result.document)?);
                    Ok((
                        result.document,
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
                            None,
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
                            crate::plan::PlanCheckSelection {
                                invocations: invocations.as_deref(),
                                enabled,
                                test_scopes,
                                removed_tests: tests,
                            },
                            None,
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
            changed.map_err(|error| TaskCommandFailure::preparation(&error))?;
        plan.document_version = document.version;
        plan.title = document.title;
        plan.review_digest = Some(checksum);
        plan.review = None;
        crate::plan::record_manual_changes(&mut plan.manual_changes, edits);
        plan.updated_at_ms = now_ms;
        self.plan_file
            .seal_plan_artifacts(&plan)
            .map_err(|error| TaskCommandFailure::preparation(&error))?;
        let mut effects = crate::storage::TaskEffects::default();
        effects
            .source_plan
            .push(crate::exchange::command::PlanSourceGuard::Working(
                edit.source().clone(),
            ));
        effects.plan.push(plan.clone());
        let change = if let Some(task) = current.filter(|task| {
            matches!(&task.workflow,
            crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id)
        }) {
            let mut draft = task.draft();
            if let crate::task::WorkflowSnapshot::Plan { plan: active } = &mut draft.workflow {
                active.artifact = plan;
            }
            crate::task::TaskChange::Update(Box::new(
                crate::task::Task::try_from(draft)
                    .map_err(|error| TaskCommandFailure::preparation(&error))?,
            ))
        } else {
            crate::task::TaskChange::Preserve
        };
        Ok(super::plan_entry::PreparedTaskChange { change, effects })
    }

    /// Reconcile retained plan artifacts against the domain record committed by the owner.
    pub(crate) fn reconcile_plan_artifacts(&self, plan: &PlanRecord) -> Result<()> {
        self.plan_file.reconcile_plan_artifacts(plan)
    }

    pub(super) fn prepare_review_change(
        &self,
        action: &crate::task::command::SessionAction,
        current: Option<&crate::task::Task>,
        now_ms: i64,
    ) -> Result<super::plan_entry::PreparedTaskChange> {
        use crate::task::command::SessionAction;
        use crate::task::{Task, TaskChange, WorkflowSnapshot};
        let review = match action {
            SessionAction::RequestChanges { review } | SessionAction::CancelPlan { review } => {
                review
            }
            _ => anyhow::bail!("command is not a plan review decision"),
        };
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let plan_id = review
            .plan_id
            .as_deref()
            .or_else(|| {
                current.and_then(|task| match &task.workflow {
                    WorkflowSnapshot::Plan { plan } => Some(plan.artifact.id.as_str()),
                    WorkflowSnapshot::Implement { execution } => {
                        Some(execution.record.plan_id.as_str())
                    }
                    _ => None,
                })
            })
            .context("plan_id is required")?;
        let mut plan = store
            .load_plan(plan_id)?
            .context("plan record is missing")?;
        anyhow::ensure!(
            plan.session_id == self.session_id,
            "plan belongs to another session"
        );
        if let Some(digest) = &review.digest {
            anyhow::ensure!(
                plan.review_digest.as_ref() == Some(digest),
                "plan changed after the review action began"
            );
        }

        let mut effects = crate::storage::TaskEffects::default();
        effects.plan_guard.push(crate::storage::PlanArtifactGuard {
            id: plan.id.clone(),
            document_version: plan.document_version,
            review_digest: plan.review_digest.clone(),
        });
        let anchor = store
            .latest_exchange(&self.session_id)?
            .as_ref()
            .map(crate::plan::ExchangeAnchor::capture);
        let mut task = current.map(Task::draft);
        let executing=task.as_ref().is_some_and(|task| matches!(&task.workflow,WorkflowSnapshot::Implement { execution } if execution.record.plan_id==plan.id && execution.record.pending_revision_reason.is_some()));
        if matches!(action, SessionAction::CancelPlan { .. }) {
            if executing {
                let task = task.as_mut().unwrap();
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
                    anyhow::ensure!(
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
                execution
                    .record
                    .revision_history
                    .push(crate::plan::execution::ExecutionRevision {
                        revision: plan.model_revision,
                        reason: execution.record.pending_revision_reason.take().unwrap(),
                        approval: "rejected".into(),
                        recorded_at_ms: now_ms,
                    });
                execution.record.findings.push(
                    "The user rejected the proposed revision. Match the current accepted design."
                        .into(),
                );
                self.finish_review_execution(
                    task,
                    PlanPrompt::execution(PlanExecutionPromptKind::Continue),
                    anchor.clone(),
                    "Plan revision rejected",
                    now_ms,
                )?;
            } else {
                PlanStateMachine::apply(&mut plan, PlanEvent::Cancelled, now_ms)?;
                plan.review = None;
                effects.lifecycle.push(self.review_lifecycle(
                    &plan,
                    anchor.clone(),
                    PlanLifecycleKind::Cancelled,
                    None,
                    Vec::new(),
                    now_ms,
                ));
                self.plan_file.seal_plan_artifacts(&plan)?;
                effects.plan.push(plan.clone());
                let clearing=current.is_some_and(|task| matches!(&task.workflow,WorkflowSnapshot::Plan { plan:active } if active.artifact.id==plan.id));
                if clearing
                    && let Some(mut exchange) = store.latest_exchange(&self.session_id)?
                    && exchange.state() == ExchangeState::Running
                    && exchange.execution_started_at_ms().is_none()
                    && exchange
                        .turn
                        .iter()
                        .all(|turn| turn.state() != crate::turn::TurnState::Running)
                {
                    exchange.finish(crate::exchange::ExchangeOutcome::Cancelled, now_ms)?;
                    effects.exchange.push(exchange);
                }
                let change = if clearing {
                    TaskChange::Clear
                } else {
                    TaskChange::Preserve
                };
                return Ok(super::plan_entry::PreparedTaskChange { change, effects });
            }
        } else {
            anyhow::ensure!(
                matches!(plan.state, PlanState::AwaitingReview | PlanState::Accepted),
                "plan does not await review"
            );
            let digest = plan
                .review_digest
                .as_ref()
                .context("submitted plan digest is missing")?;
            let reviewed = self.capture_plan_review(&plan.id, digest)?;
            if let Some(expected) = &review.saved_source_digest {
                anyhow::ensure!(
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
            let annotation = crate::plan::prepare_review_annotations(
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
            let mut feedback =
                crate::plan::render_review_feedback(&reviewed.document, &annotation)?;
            {
                self.prepare_review_revision(
                    &mut plan,
                    &reviewed,
                    anchor.clone(),
                    &mut effects,
                    now_ms,
                )?;
                plan.user_revision += 1;
                {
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
                    let mut revised = if executing {
                        let mut revised = task.take().unwrap();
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
                        let mut revised=current.filter(|task|matches!(&task.workflow,WorkflowSnapshot::Plan { plan:active } if active.artifact.id==plan.id)).map(Task::draft).unwrap_or_else(||crate::task::TaskSnapshot::plan(plan.clone(),now_ms));
                        if let WorkflowSnapshot::Plan { plan: active } = &mut revised.workflow {
                            active.artifact = plan.clone();
                            active.paused = false;
                        }
                        revised
                    };
                    revised.request_resume_entry(instruction, now_ms)?;
                    effects.lifecycle.push(self.review_lifecycle(
                        &plan,
                        None,
                        PlanLifecycleKind::ChangesRequested,
                        review.comment.clone(),
                        annotation,
                        now_ms,
                    ));
                    task = Some(revised);
                }
            }
        }
        self.plan_file.seal_plan_artifacts(&plan)?;
        effects.plan.push(plan.clone());
        let change = if executing {
            crate::task::TaskChange::Update(Box::new(Task::try_from(task.unwrap())?))
        } else {
            let mut prepared=task.filter(|task|matches!(&task.workflow,WorkflowSnapshot::Plan { plan:active } if active.artifact.id==plan.id)).unwrap_or_else(||crate::task::TaskSnapshot::plan(plan.clone(),now_ms));
            if let WorkflowSnapshot::Plan { plan: active } = &mut prepared.workflow {
                active.artifact = plan;
                active.paused = false;
            }
            if current.is_some_and(|task|matches!(&task.workflow,WorkflowSnapshot::Plan { plan:active } if matches!(&prepared.workflow,WorkflowSnapshot::Plan { plan } if plan.artifact.id==active.artifact.id))) { TaskChange::Update(Box::new(Task::try_from(prepared)?)) } else { TaskChange::Install(Box::new(Task::try_from(prepared)?)) }
        };
        Ok(super::plan_entry::PreparedTaskChange { change, effects })
    }

    /// Decide whether the reviewed document is a new revision of the submitted one.
    ///
    /// A review edit advances the document version even when a later edit undoes it, such as a
    /// check toggled off and on again. Such a document matches the submission in everything but
    /// its version, so it is not a new revision.
    fn review_changed_submission(
        &self,
        plan: &PlanRecord,
        reviewed: &crate::plan::review_source::PlanReviewSource,
    ) -> Result<bool> {
        if plan.submitted_version == Some(reviewed.document.version) {
            return Ok(false);
        }
        if plan.model_revision == 0 {
            return Ok(true);
        }
        let submitted = self.plan_file.read_submitted_document(
            &self.session_id,
            &plan.id,
            plan.model_revision,
        )?;
        Ok(!submitted.plans_same_work(&reviewed.document)?)
    }

    /// Bind execution to the retained submission when a review edit leaves the work unchanged.
    fn execution_digest(&self, plan: &PlanRecord, review_digest: String) -> Result<String> {
        if plan.submitted_version == Some(plan.document_version) {
            return Ok(review_digest);
        }
        let submitted = self.plan_file.read_submitted_document(
            &self.session_id,
            &plan.id,
            plan.model_revision,
        )?;
        Ok(crate::plan::digest(&serde_json::to_vec(&submitted)?))
    }

    fn prepare_review_revision(
        &self,
        plan: &mut PlanRecord,
        reviewed: &crate::plan::review_source::PlanReviewSource,
        anchor: Option<crate::plan::ExchangeAnchor>,
        effects: &mut crate::storage::TaskEffects,
        now_ms: i64,
    ) -> Result<()> {
        if !self.review_changed_submission(plan, reviewed)? {
            return Ok(());
        }
        anyhow::ensure!(
            plan.document_version == reviewed.document.version,
            "plan version changed before review decision"
        );
        plan.model_revision = plan
            .model_revision
            .checked_add(1)
            .context("plan revision exhausted")?;
        let prior = crate::storage::HistoryReader::current(&self.data_root)?
            .load_plan(&plan.id)?
            .context("plan record is missing before artifact preparation")?;
        self.plan_file
            .submit_reviewed_revision_guarded(&prior, plan.model_revision, reviewed)?;
        plan.submitted_version = Some(reviewed.document.version);
        plan.updated_at_ms = now_ms;
        effects.lifecycle.push(self.review_lifecycle(
            plan,
            anchor,
            PlanLifecycleKind::RevisionCreated,
            Some(edit_summary(&plan.manual_changes)),
            Vec::new(),
            now_ms,
        ));
        Ok(())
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
        task: &mut crate::task::TaskSnapshot,
        instruction: forge_provider_api::forge::TurnInput,
        anchor: Option<crate::plan::ExchangeAnchor>,
        title: &str,
        now_ms: i64,
    ) -> Result<()> {
        let crate::task::WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
            anyhow::bail!("review no longer owns an execution task")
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
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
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
        store: &crate::storage::SqliteStore,
        session: &crate::session::HarnessSession,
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
            checkpoint.read(&store.objects, path)
        })
    }

    /// Validate immutable execution input and freeze its normalized configuration without writing artifacts.
    pub(crate) fn validate_plan_execution(
        &self,
        command: &crate::exchange::command::CommandId,
        selection: &crate::exchange::command::PlanExecutionSelection,
    ) -> std::result::Result<ValidatedPlanExecution, crate::exchange::command::TaskCommandFailure>
    {
        let request = selection.normalized_request();
        let captured = self.capture_execution(&request).map_err(|error| {
            tracing::dispatcher::with_default(&self.trace.dispatch(), || {
                tracing::warn!(target: "forge::plan", session_id = %self.session_id, error = %format!("{error:#}"), "Plan execution validation failed");
            });
            self.trace.record(&self.session_id, "exchange.plan_execution.validation_failed", json!({
                "command_id":command.as_str(),"plan_id":selection.source().id().as_str(),"reason":format!("{error:#}"),
            }));
            crate::exchange::command::TaskCommandFailure::preparation(&error)
        })?;
        selection.source().validate(&captured.plan)?;
        let store = crate::storage::HistoryReader::current(&self.data_root)
            .map_err(|_| crate::exchange::command::TaskCommandFailure::StateUnavailable)?;
        crate::exchange::command::PlanSourceGuard::Working(selection.source().clone())
            .validate_storage(&store, &self.session_id)?;
        let mut request = request;
        request.saved_source_digest = Some(captured.reviewed.saved_digest.clone());
        request.plan_executor = Some(captured.session.plan_executor.clone());
        request.plan_compact = Some(captured.session.plan_compact);
        Ok(ValidatedPlanExecution {
            request,
            approval_modes: captured.approval_modes,
        })
    }

    /// Prepare reviewer input without writing plan artifacts or replacing an accepted execution.
    pub(crate) fn prepare_plan_execution(
        &self,
        command: &crate::exchange::command::CommandId,
        selection: &crate::exchange::command::PlanExecutionSelection,
        now_ms: i64,
    ) -> std::result::Result<PlanExecutionPreparation, crate::exchange::command::TaskCommandFailure>
    {
        use crate::exchange::command::TaskCommandFailure;
        let mut validated = self.validate_plan_execution(command, selection)?;
        let store = crate::storage::HistoryReader::current(&self.data_root)
            .map_err(|_| TaskCommandFailure::StateUnavailable)?;
        let mut plan = store
            .load_plan(selection.source().id().as_str())
            .map_err(|_| TaskCommandFailure::StateUnavailable)?
            .ok_or(TaskCommandFailure::PlanChanged)?;
        let current = store
            .load_session(&self.session_id)
            .map_err(|_| TaskCommandFailure::StateUnavailable)?
            .ok_or(TaskCommandFailure::StateUnavailable)?
            .active_task;
        selection.validate_target(current.as_ref())?;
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
                        .map_err(|error| TaskCommandFailure::preparation(&error))?,
                );
            }
        }
        // A revision accepted during execution keeps the execution choices the user made
        // when the plan first entered execution; only entering execution asks for them. The
        // task holds them for the whole execution, across pauses and resumed entries.
        if validated.request.approval_mode.is_none()
            && let Some(recorded) = current.as_ref().and_then(|task| match &task.workflow {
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
            validated.request.plan_compact = Some(recorded.compact);
        }
        // An explicit pause holds through a review decision: the decision is recorded, and
        // `/task resume` carries it out.
        let paused = current.as_ref().is_some_and(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id && active.paused)
        });
        if validated.request.approval_mode.is_some() && !paused {
            return Ok(PlanExecutionPreparation::Ready(Box::new(validated)));
        }
        let mut review = match matching_review {
            Some(review) => review.clone(),
            None => PlanReview::new(
                validated
                    .request
                    .digest
                    .clone()
                    .ok_or(TaskCommandFailure::PlanChanged)?,
                &validated.approval_modes,
            )
            .map_err(|error| TaskCommandFailure::preparation(&error))?,
        };
        review.saved_source_digest = validated.request.saved_source_digest.clone();
        review.overall_comment = validated.request.comment.clone();
        review.annotations = validated.request.annotations.clone();
        review.execution_request = Some(validated.request);
        let question_set =
            crate::exchange::command::PlanQuestionSetSelection::capture(&review.elicitation)?;
        plan.review = Some(review);
        plan.updated_at_ms = now_ms;
        let mut effects = crate::storage::TaskEffects::default();
        effects.plan_guard.push(crate::storage::PlanArtifactGuard {
            id: plan.id.clone(),
            document_version: plan.document_version,
            review_digest: plan.review_digest.clone(),
        });
        effects.plan.push(plan.clone());
        let change = match current {
            Some(task) if matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active } if active.artifact.id == plan.id) =>
            {
                let mut draft = task.draft();
                if let crate::task::WorkflowSnapshot::Plan { plan: active } = &mut draft.workflow {
                    active.artifact = plan;
                }
                crate::task::TaskChange::Update(Box::new(
                    crate::task::Task::try_from(draft)
                        .map_err(|error| TaskCommandFailure::preparation(&error))?,
                ))
            }
            None | Some(_) => crate::task::TaskChange::Preserve,
        };
        Ok(PlanExecutionPreparation::AwaitingInput {
            change: Box::new(super::plan_entry::PreparedTaskChange { change, effects }),
            question_set,
        })
    }

    /// Read execution prerequisites without preparing revisions, changing tasks, or dispatching native work.
    fn capture_execution(
        &self,
        selection: &crate::task::command::ExecuteSelection,
    ) -> Result<ExecutionCapture> {
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
        let mut session = store
            .load_session(&self.session_id)?
            .context("session is missing")?;
        if let Some(executor) = &selection.plan_executor {
            session.plan_executor = executor.clone();
        }
        if let Some(compact) = selection.plan_compact {
            session.plan_compact = compact;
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
        anyhow::ensure!(
            plan.session_id == session.id,
            "plan belongs to another session"
        );
        anyhow::ensure!(
            matches!(plan.state, PlanState::AwaitingReview | PlanState::Accepted),
            "plan does not await review"
        );
        let digest = plan
            .review_digest
            .clone()
            .context("submitted plan digest is missing")?;
        if let Some(expected) = selection.digest.as_deref() {
            anyhow::ensure!(
                expected == digest,
                "plan changed after the accept action began"
            );
        }
        let reviewed = self.capture_plan_review(&plan.id, &digest)?;
        if let Some(expected) = selection.saved_source_digest.as_deref() {
            anyhow::ensure!(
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
            crate::exchange::command::TaskCommandFailure::stale_plan(stale_paths, error.to_string())
        })?;
        // The reviewed snapshot describes project defaults; task preferences apply at execution admission.
        let checks = crate::checks::load_effective(Path::new(&session.workspace), &self.data_root)?;
        anyhow::ensure!(
            design.check_configuration.as_ref() == Some(&checks),
            "Configured checks changed. Reopen /plan to review them before acceptance."
        );
        let approval_mode = selection.approval_mode.unwrap_or(session.approval_mode);
        let metadata = self
            .metadata
            .read()
            .map_err(|_| anyhow::anyhow!("observation metadata lock poisoned"))?;
        anyhow::ensure!(
            !metadata.capability.approval_mode_list.is_empty(),
            "execution has no available approval mode"
        );
        if let Some(mode) = selection.approval_mode {
            anyhow::ensure!(
                metadata.capability.approval_mode_list.contains(&mode),
                "requested execution approval mode is unavailable"
            );
        }
        if session.plan_compact {
            anyhow::ensure!(
                metadata.capability.native_compact && session.provider_session_id.is_some(),
                "current session cannot compact before execution"
            );
        }
        if session.plan_executor.enabled {
            anyhow::ensure!(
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
            anyhow::ensure!(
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
            crate::plan::resolve_annotations(&reviewed.rendered, feedback.annotations.clone())?;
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
        selection: &crate::task::command::ExecuteSelection,
        goal_max_turns: u32,
        now_ms: i64,
    ) -> Result<(crate::task::Task, crate::storage::TaskEffects<'static>)> {
        let ExecutionCapture {
            session,
            mut plan,
            reviewed,
            approval_mode,
            approval_modes,
            feedback,
        } = self.capture_execution(selection)?;
        anyhow::ensure!(
            approval_modes.contains(&approval_mode),
            "execution requires an available approval decision"
        );
        anyhow::ensure!(
            !session
                .active_task
                .as_ref()
                .is_some_and(|task| matches!(&task.workflow,
                crate::task::WorkflowSnapshot::Plan { plan: active }
                    if active.artifact.id == plan.id && active.paused)),
            "the plan task is paused; run /task resume to carry out the recorded acceptance"
        );
        let store = crate::storage::HistoryReader::current(&self.data_root)?;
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
            && matches!(&current.workflow, crate::task::WorkflowSnapshot::Implement { execution }
                if execution.record.plan_id == plan.id && execution.record.pending_revision_reason.is_some())
        {
            let mut effects = crate::storage::TaskEffects::default();
            effects.plan_guard.push(crate::storage::PlanArtifactGuard {
                id: plan.id.clone(),
                document_version: plan.document_version,
                review_digest: plan.review_digest.clone(),
            });
            let anchor = store
                .latest_exchange(&session.id)?
                .as_ref()
                .map(crate::plan::ExchangeAnchor::capture);
            self.prepare_review_revision(
                &mut plan,
                &reviewed,
                anchor.clone(),
                &mut effects,
                now_ms,
            )?;
            let mut task = current.draft();
            let digest = self.execution_digest(&plan, digest)?;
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
                crate::task::ExecutionRevisionApproval::Manual {
                    comment: prepared_comment.clone(),
                },
                anchor.clone(),
                now_ms,
            )?;
            effects.lifecycle.push(self.review_lifecycle(
                &plan,
                anchor,
                PlanLifecycleKind::Accepted,
                prepared_comment,
                Vec::new(),
                now_ms,
            ));
            self.plan_file.seal_plan_artifacts(&plan)?;
            effects.plan.push(plan);
            return Ok((crate::task::Task::try_from(task)?, effects));
        }
        // Prepare captured feedback before admitting implementation work.
        if let Some(ExecutionFeedback {
            annotations,
            comment,
            attachments,
        }) = feedback
        {
            let prepared = self.prepare_review_change(
                &crate::task::command::SessionAction::RequestChanges {
                    review: crate::task::command::PlanReviewRequest {
                        plan_id: Some(plan.id.clone()),
                        digest: Some(digest),
                        saved_source_digest: Some(reviewed.saved_digest.clone()),
                        comment: comment.clone(),
                        attachments,
                        annotations,
                        ..Default::default()
                    },
                },
                session.active_task.as_ref(),
                now_ms,
            )?;
            let mut task = match prepared.change {
                crate::task::TaskChange::Update(task) | crate::task::TaskChange::Install(task) => {
                    task.draft()
                }
                _ => anyhow::bail!("accepted feedback did not produce a revision task"),
            };
            task.plan_execution = Some(crate::task::PlanExecutionChoice {
                execution: crate::task::ExecutionEntry {
                    approval_mode,
                    executor: session.plan_executor,
                    compact: session.plan_compact,
                },
                comment: prepared_comment,
            });
            return Ok((crate::task::Task::try_from(task)?, prepared.effects));
        }
        let anchor = store
            .latest_exchange(&session.id)?
            .as_ref()
            .map(crate::plan::ExchangeAnchor::capture);
        let mut effects = crate::storage::TaskEffects::default();
        effects.plan_guard.push(crate::storage::PlanArtifactGuard {
            id: plan.id.clone(),
            document_version: plan.document_version,
            review_digest: plan.review_digest.clone(),
        });
        if self.review_changed_submission(&plan, &reviewed)? {
            anyhow::ensure!(
                plan.document_version == reviewed.document.version,
                "plan version changed before the review decision"
            );
            plan.model_revision = plan
                .model_revision
                .checked_add(1)
                .context("plan revision exhausted")?;
            let prior = store
                .load_plan(&plan.id)?
                .context("plan record is missing before artifact preparation")?;
            self.plan_file.submit_reviewed_revision_guarded(
                &prior,
                plan.model_revision,
                &reviewed,
            )?;
            plan.submitted_version = Some(reviewed.document.version);
            effects.lifecycle.push(PlanLifecycleRecord {
                title: plan.title.clone(),
                anchor: anchor.clone(),
                id: Uuid::new_v4().to_string(),
                session_id: session.id.clone(),
                plan_id: plan.id.clone(),
                kind: PlanLifecycleKind::RevisionCreated,
                model_revision: plan.model_revision,
                user_revision: plan.user_revision + 1,
                overall_comment: Some(edit_summary(&plan.manual_changes)),
                annotation: Vec::new(),
                question: None,
                answer: None,
                created_at_ms: now_ms,
            });
        }
        plan.user_revision += 1;
        plan.accepted_digest = Some(self.execution_digest(&plan, digest)?);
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
        effects.lifecycle.push(PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor,
            id: Uuid::new_v4().to_string(),
            session_id: session.id.clone(),
            plan_id: plan.id.clone(),
            kind: PlanLifecycleKind::Accepted,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            overall_comment: comment.clone(),
            annotation: Vec::new(),
            question: None,
            answer: None,
            created_at_ms: now_ms,
        });
        let execution_choice = crate::task::ExecutionEntry {
            approval_mode,
            executor: session.plan_executor.clone(),
            compact: session.plan_compact,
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
        effects.plan.push(plan);
        Ok((task, effects))
    }

    /// Prepare the next task from an accepted plan without reading session history.
    fn implementation_task_prepare(
        session: &crate::session::HarnessSession,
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
            observed_source: Default::default(),
            observed_checkpoint: None,
            observed_document_version: document.version,
            created_at_ms: now_ms,
            completed_at_ms: None,
        };
        // Accepting the plan is the review decision that reports the user's edits.
        let instruction = PlanPrompt::accepted(plan.model_revision, plan.manual_changes.clone());
        let mut task = crate::task::TaskSnapshot::execute(
            plan.title.clone(),
            execution,
            crate::session::continuation::ContinuationBudget::new(goal_max_turns, 5),
            now_ms,
        );
        let planning_task = session.active_task.as_ref().filter(|task| {
            matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan: active }
                if active.artifact.id == plan.id)
        });
        if let Some(planning_task) = planning_task {
            task.id = planning_task.id.clone();
            task.created_at_ms = planning_task.created_at_ms;
            task.observed_turn = planning_task.observed_turn.clone();
            if let crate::task::WorkflowSnapshot::Plan { plan: active } = &planning_task.workflow
                && let crate::task::WorkflowSnapshot::Implement { execution } = &mut task.workflow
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

/// Prepared review decision owned by an open exchange.
pub(super) struct RecordedPlanApproval {
    exchange_id: String,
    selection: crate::exchange::command::PlanExecutionSelection,
    saved_digest: Option<String>,
    permit: crate::task::TaskPermit,
    next: crate::task::Task,
    plan: Vec<PlanRecord>,
    lifecycle: Vec<PlanLifecycleRecord>,
    receipt_id: String,
}

impl HarnessBroker {
    /// Build the `question` event for the review questions a plan's acceptance is waiting on.
    ///
    /// Returns no event when the plan has no pending review questions, such as after a refused
    /// acceptance withdrew them.
    pub(crate) fn owner_plan_review_question_event(
        &self,
        plan_id: &str,
    ) -> Result<Vec<SessionEvent>> {
        // Read committed history: the observer recorded the questions outside this broker's
        // store, which may still hold the plan as it was before acceptance.
        let Some(plan) =
            crate::storage::HistoryReader::current(&self.data_root)?.load_plan(plan_id)?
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
            "question",
            serde_json::to_value(ActiveElicitation {
                owner: ElicitationOwner::PlanReview,
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
                elicitation: elicitation.clone(),
            })?,
        )?])
    }

    /// Prepare and record a review decision without changing the active task.
    pub(crate) fn review_approval_record(
        &mut self,
        exchange_id: String,
        command: &crate::exchange::command::CommandId,
        selection: &crate::exchange::command::PlanExecutionSelection,
        validated: &ValidatedPlanExecution,
        record: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        if let Some(previous) = &self.recorded_plan_approval
            && previous.exchange_id == exchange_id
        {
            anyhow::ensure!(
                previous.selection == *selection,
                "another review decision is already recorded for this exchange"
            );
            return Ok(());
        }
        let task = self
            .task_controller
            .current()?
            .context("active task missing")?;
        let (next, effects) = self.observer.prepare_execution(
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
            plan: effects.plan,
            lifecycle: effects.lifecycle,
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
                .reject_terminal_request(&self.session.id, &approval.receipt_id, reason)?;
            self.recorded_plan_approval = None;
        }

        Ok(())
    }

    /// Release the resident decision after its owning exchange commits.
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
        outcome: crate::exchange::ExchangeOutcome,
    ) -> Result<Option<crate::task::ApprovedPlanClose>> {
        let Some(approval) = self
            .recorded_plan_approval
            .as_ref()
            .filter(|approval| approval.exchange_id == exchange.id)
        else {
            return self.submitted_approval_prepare(exchange, outcome);
        };
        let current = self.task_controller.current()?;
        let runtime = self.observer.admission.runtime()?;
        let checked = (|| -> Result<()> {
            anyhow::ensure!(
                outcome == crate::exchange::ExchangeOutcome::Complete
                    && crate::task::latest_turn_completed_normally(exchange)
                    && !self.questions.snapshot()?.required_pending(),
                "planning exchange did not complete normally"
            );
            approval.permit.validate_observation(current.as_ref())?;
            let plan = runtime
                .active_plan
                .as_deref()
                .context("reviewed plan is no longer active")?;
            approval.selection.source().validate(plan)?;
            let source = self.plan_file.capture_review_source(
                &self.session.id,
                &plan.id,
                (plan.submitted_version == Some(plan.document_version))
                    .then_some(plan.model_revision),
                approval.selection.source().execution_digest()?,
            )?;
            anyhow::ensure!(
                approval.saved_digest.as_deref() == Some(source.saved_digest.as_str()),
                "saved plan source changed before exchange close"
            );
            let design = source
                .document
                .design
                .as_ref()
                .context("reviewed plan has no design")?;
            if let Some(current) = current.as_ref()
                && let crate::task::WorkflowSnapshot::Implement { execution } = &current.workflow
                && let Some(baseline) = self.execution_baseline(&execution.record)?
            {
                design
                    .baseline_drift("execution checkpoint", |path| {
                        baseline.read(&self.store.objects, path)
                    })?
                    .require_fresh()?;
            } else {
                design
                    .workspace_drift(Path::new(&self.session.workspace))?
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
            record.anchor = Some(crate::plan::ExchangeAnchor::capture(exchange));
        }
        Ok(Some(crate::task::ApprovedPlanClose {
            permit: current.context("approved task disappeared")?.permit(),
            next: approval.next.clone(),
            effects: crate::storage::TaskEffects {
                plan: approval.plan.clone(),
                lifecycle,
                terminal_commit: Some(crate::storage::TerminalCommit {
                    id: approval.receipt_id.clone(),
                    result: json!({"approved":true}),
                }),
                ..Default::default()
            },
        }))
    }

    /// Prepare automatic implementation from the revision approved by this exchange.
    pub(super) fn submitted_approval_prepare(
        &self,
        exchange: &Exchange,
        outcome: crate::exchange::ExchangeOutcome,
    ) -> Result<Option<crate::task::ApprovedPlanClose>> {
        if outcome != crate::exchange::ExchangeOutcome::Complete
            || !crate::task::latest_turn_completed_normally(exchange)
            || self.questions.snapshot()?.required_pending()
        {
            return Ok(None);
        }
        let session = self.resident_session_view()?;
        let Some(task) = session.active_task.as_ref() else {
            return Ok(None);
        };
        let runtime = self.observer.admission.runtime()?;
        let (plan, amendment) = match &task.workflow {
            crate::task::WorkflowSnapshot::Plan { plan } if !plan.paused => (&plan.artifact, None),
            crate::task::WorkflowSnapshot::Implement { execution }
                if execution.record.state == PlanExecutionState::Active
                    && execution.record.pending_revision_reason.is_some() =>
            {
                let Some(plan) = runtime.active_plan.as_deref().filter(|plan| {
                    plan.id == execution.record.plan_id
                        && plan.model_revision > execution.record.revision
                }) else {
                    return Ok(None);
                };
                (plan, Some(&execution.record))
            }
            crate::task::WorkflowSnapshot::Plan { .. }
            | crate::task::WorkflowSnapshot::Implement { .. }
            | crate::task::WorkflowSnapshot::Goal { .. } => return Ok(None),
        };
        let Some(approval) = task.submitted_approval.as_ref().filter(|approval| {
            approval.scope.exchange_id.as_str() == exchange.id
                && plan.review_digest.as_deref() == Some(approval.digest.as_str())
                && exchange.turn.iter().any(|turn| {
                    turn.provider().scope == approval.scope
                        && crate::task::turn_completed_normally(turn)
                })
        }) else {
            return Ok(None);
        };
        if plan.state != PlanState::AwaitingReview {
            return Ok(None);
        }
        let mut plan = plan.clone();
        let document =
            self.plan_file
                .read_submitted_document(&session.id, &plan.id, plan.model_revision)?;
        let working = self
            .plan_file
            .read_working_document(&session.id, &plan.id)?;
        let design = document
            .design
            .as_ref()
            .context("approved plan has no design")?;
        let stale_sources = match amendment {
            Some(record) => match self.execution_baseline(record)? {
                Some(baseline) => !design
                    .baseline_drift("execution checkpoint", |path| {
                        baseline.read(&self.store.objects, path)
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
        if crate::plan::digest(&serde_json::to_vec(&document)?) != approval.digest
            || crate::plan::digest(&serde_json::to_vec(&working)?) != approval.digest
            || stale_sources
        {
            self.trace.record(
                &session.id,
                "plan.approval_stale_at_close",
                json!({"plan_id": plan.id, "revision": plan.model_revision, "exchange_id": exchange.id}),
            );
            return Ok(None);
        }
        let now_ms = self.clock.now_ms();
        let next = if amendment.is_some() {
            let mut next = task.draft();
            next.accept_execution_revision(
                &mut plan,
                approval.digest.clone(),
                design.document.manual_checks.clone(),
                crate::task::ExecutionRevisionApproval::Automatic,
                Some(crate::plan::ExchangeAnchor::capture(exchange)),
                now_ms,
            )?;
            crate::task::Task::try_from(next)?
        } else {
            plan.user_revision += 1;
            plan.accepted_digest = Some(approval.digest.clone());
            plan.accepted_revision = Some(plan.model_revision);
            plan.review = None;
            PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, now_ms)?;
            let choice = crate::task::ExecutionEntry {
                approval_mode: session.approval_mode,
                executor: session.plan_executor.clone(),
                compact: session.plan_compact,
            };
            BrokerObserver::implementation_task_prepare(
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
            anchor: Some(crate::plan::ExchangeAnchor::capture(exchange)),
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
        Ok(Some(crate::task::ApprovedPlanClose {
            permit: task.permit(),
            next,
            effects: crate::storage::TaskEffects {
                plan: vec![plan],
                lifecycle: vec![lifecycle],
                ..Default::default()
            },
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::execution::ExecutionOperation;

    /// Create a submitted semantic plan without executing it or changing its task ownership.
    fn reviewed_execution_fixture() -> Result<(
        tempfile::TempDir,
        tempfile::TempDir,
        HarnessBroker,
        PlanRecord,
    )> {
        reviewed_execution_fixture_with(&[])
    }

    /// Create the submitted fixture plan with the given manual verification actions.
    fn reviewed_execution_fixture_with(
        manual_checks: &[&str],
    ) -> Result<(
        tempfile::TempDir,
        tempfile::TempDir,
        HarnessBroker,
        PlanRecord,
    )> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.save_session()?;
        let mut document = crate::plan::test_fixture("review-plan", "Review ownership");
        let mut design = crate::plan::DeclarationDesign::open(workspace.path())?;
        design.document.objective = "Preserve ownership".into();
        design.document.background = "A review fixture".into();
        design.document.design = "Keep state in its owner.".into();
        design.document.manual_checks = manual_checks.iter().map(|check| (*check).into()).collect();
        design.proposed_source.insert(
            "src/owner.rs".into(),
            "/// Own application state.\npub struct Owner;\n".into(),
        );
        design.parsed =
            crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
        document.design = Some(design);
        let mut plan = broker
            .plan_file
            .prepare_entry(
                &broker.session.id,
                "Review ownership".into(),
                Some(document),
                1,
            )?
            .record;
        let (document, _, digest) = broker.plan_file.submit_document_revision(
            &broker.session.id,
            &plan.id,
            1,
            plan.document_version,
        )?;
        plan.document_version = document.version;
        plan.submitted_version = Some(document.version);
        plan.model_revision = 1;
        plan.review_digest = Some(digest.clone());
        plan.state = PlanState::AwaitingReview;
        broker.store.save_plan(&plan)?;
        broker.snapshot()?;
        Ok((workspace, data, broker, plan))
    }

    /// Validation must leave artifacts/task state unchanged and guard the later preparation against file edits.
    #[test]
    fn execution_preflight_is_read_only_and_freezes_working_source_authority() -> Result<()> {
        let (_workspace, _data, broker, plan) = reviewed_execution_fixture()?;
        let current = broker.task_controller.current()?;
        let selection = crate::exchange::command::PlanExecutionSelection::capture(
            &plan,
            current.as_ref(),
            crate::task::command::ExecuteSelection {
                plan_compact: Some(false),
                ..Default::default()
            },
        )?;
        let before = serde_json::to_value(broker.store.load_plan(&plan.id)?)?;
        let task_before = serde_json::to_value(current)?;
        let lifecycle_before = broker.store.list_plan_lifecycle(&broker.session.id)?.len();
        let validated = broker.observer.validate_plan_execution(
            &crate::exchange::command::CommandId::new("execution-preflight")?,
            &selection,
        )?;
        assert!(
            validated.request().approval_mode.is_none(),
            "preflight manufactured the missing approval decision"
        );
        assert!(!validated.approval_modes().is_empty());
        assert!(validated.request().saved_source_digest.is_some());
        assert_eq!(validated.request().plan_compact, Some(false));
        assert_eq!(
            serde_json::to_value(broker.store.load_plan(&plan.id)?)?,
            before
        );
        assert_eq!(
            serde_json::to_value(broker.task_controller.current()?)?,
            task_before
        );
        assert_eq!(
            broker.store.list_plan_lifecycle(&broker.session.id)?.len(),
            lifecycle_before
        );
        let mut changed = broker
            .plan_file
            .read_working_document(&broker.session.id, &plan.id)?;
        changed.design.as_mut().unwrap().document.design = "Changed after validation".into();
        broker
            .plan_file
            .write_working_document(&broker.session.id, &plan.id, &changed)?;
        let mut approved = validated.request().clone();
        approved.approval_mode = Some(ApprovalMode::Ask);
        assert!(
            broker
                .observer
                .prepare_execution(&approved, 20, 100)
                .is_err()
        );
        assert_eq!(
            serde_json::to_value(broker.store.load_plan(&plan.id)?)?,
            before
        );
        assert!(
            broker
                .plan_file
                .read_submitted_document(&broker.session.id, &plan.id, plan.model_revision + 1)
                .is_err()
        );
        Ok(())
    }

    /// An execution in its Resolve phase with one accepted revision and a source exchange.
    struct ResolvingExecution {
        broker: HarnessBroker,
        plan: PlanRecord,
        exchange: Exchange,
        // Declared last: fields drop in order, and Windows cannot delete files still open.
        _workspace: tempfile::TempDir,
        _data: tempfile::TempDir,
    }

    /// Accept the reviewed fixture and enter Resolve, after writing `checkpointed_source` into the
    /// workspace so the execution checkpoint contains it.
    async fn resolving_execution(
        checkpointed_source: &[(&str, &str)],
    ) -> Result<ResolvingExecution> {
        resolving_execution_with(checkpointed_source, &[]).await
    }

    /// Enter Resolve as `resolving_execution` does, for a plan with manual verification actions.
    async fn resolving_execution_with(
        checkpointed_source: &[(&str, &str)],
        manual_checks: &[&str],
    ) -> Result<ResolvingExecution> {
        let (workspace, data, mut broker, plan) = reviewed_execution_fixture_with(manual_checks)?;
        for (path, source) in checkpointed_source {
            let target = workspace.path().join(path);
            std::fs::create_dir_all(target.parent().context("source path has a parent")?)?;
            std::fs::write(target, source)?;
        }
        let digest = plan
            .review_digest
            .clone()
            .context("review digest missing")?;
        broker.dispatch_session_command(
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":digest,"approval_mode":"ask","plan_compact":false}),
        )?;
        broker.ensure_execution_baseline().await?;
        let task = broker.task_controller.current()?.unwrap();
        broker
            .task_controller
            .update(&mut broker.store, &task.permit(), 2, |task| {
                task.entry.as_mut().unwrap().delivery = crate::task::TaskInputDelivery::Accepted;
                Ok(())
            })?;
        let mut exchange: Exchange = serde_json::from_value(json!({
            "id":"review-exchange","session_id":broker.session.id,
            "agent_id":broker.session.primary_agent_id,"ordinal":1,
            "prompt":"Revise ownership","state":"complete","kind":"plan_execution",
            "plan_id":plan.id,"created_at_ms":1,"completed_at_ms":2,
            "attributed_matches_checkpoint":true,"node_list":[]
        }))?;
        {
            exchange.phase = crate::exchange::ExchangePhase::Running;
            broker
                .store
                .save_allocated_exchange_opening(&mut exchange, None, None)?;
        }
        Ok(ResolvingExecution {
            _workspace: workspace,
            _data: data,
            broker,
            plan,
            exchange,
        })
    }

    /// Record a fixture invocation through the ordinary indexed start boundary.
    fn start_indexed_review_turn(
        broker: &mut HarnessBroker,
        exchange: &mut Exchange,
        now: i64,
    ) -> Result<crate::provider::TurnAddress> {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        let address = crate::storage::test::allocate_fixture_turn(&broker.store, exchange, now)?;
        let start = crate::exchange::fixture::start(
            exchange,
            &address.scope.clone().into(),
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(now)),
            },
        )?
        .context("fixture native turn was not admitted")?;
        assert!(broker.store.save_native_turn_start(exchange, &start, &[])?);
        Ok(address)
    }

    /// Commit the normal collection for a started fixture turn before applying terminal effects.
    fn complete_indexed_review_turn(
        broker: &mut HarnessBroker,
        exchange: &mut Exchange,
        address: &crate::provider::TurnAddress,
        now: i64,
    ) -> Result<()> {
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            now,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let completed =
            crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(address, &completed, now)?
            .context("fixture native turn was not available for collection")?;
        broker.store.save_terminal_turn(exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
        Ok(())
    }

    /// Close the fixture source that entered review, keeping its committed amendment visible.
    fn close_indexed_review_source(fixture: &mut ResolvingExecution) -> Result<()> {
        {
            if let Some(address) = fixture
                .exchange
                .turn
                .last()
                .map(|turn| turn.provider().clone())
            {
                complete_indexed_review_turn(
                    &mut fixture.broker,
                    &mut fixture.exchange,
                    &address,
                    5,
                )?;
            }
            fixture
                .exchange
                .finish(crate::exchange::ExchangeOutcome::Complete, 6)?;
            fixture
                .broker
                .store
                .save_event_exchange_close(&fixture.exchange)?;
        }
        Ok(())
    }

    /// Require protected source evidence for ordinary goals and retain it through settlement.
    #[tokio::test]
    async fn goal_completion_requires_and_retains_reserved_workspace() -> Result<()> {
        let workspace = super::super::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            super::super::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.dispatch_session_command(
            "session.active.goal.set",
            json!({"objective":"Complete with protected evidence"}),
        )?;
        let task = broker
            .task_controller
            .current()?
            .context("goal task missing")?;
        let entry = task.entry.as_ref().context("goal entry missing")?;
        broker.task_controller.acknowledge_entry(
            &mut broker.store,
            &task.revision,
            &entry.id,
            1,
        )?;
        let task = broker.task_controller.current()?.unwrap();
        let evidence = || crate::goal::TurnEvidence {
            structured_complete: true,
            ..Default::default()
        };
        let turn = crate::task::TaskTurnId {
            exchange_ordinal: 1,
            turn_ordinal: 1,
        };
        let owner = crate::timeline::TimelineOwner::session(&broker.session.id);
        let error = broker
            .apply_goal_evidence_strict(
                evidence(),
                Some(task.permit()),
                (turn.clone(), owner.clone()),
                None,
                None,
                &mut Vec::new(),
            )
            .expect_err("completion accepted unprotected evidence");
        assert!(error.to_string().contains("reserved workspace evidence"));
        let snapshot = super::super::execution::goal_effect::GoalWorkspace::Reserved(
            broker.prepare_workspace_capture().run_reserved().await?,
        );
        assert!(
            crate::checks::CheckReservation::acquire(
                &(workspace.path()).join("harness-state"),
                workspace.path(),
                crate::checks::CheckPurpose::Prepare
            )
            .is_err()
        );
        assert!(!broker.apply_goal_evidence_strict(
            evidence(),
            Some(task.permit()),
            (turn, owner),
            None,
            Some((&snapshot, None)),
            &mut Vec::new()
        )?);
        assert!(broker.task_controller.current()?.is_none());
        drop(snapshot);
        let _writer = crate::checks::CheckReservation::acquire(
            &(workspace.path()).join("harness-state"),
            workspace.path(),
            crate::checks::CheckPurpose::Prepare,
        )?;
        Ok(())
    }

    /// A phase tool acknowledges a proposal without changing the live execution.
    #[tokio::test]
    async fn phase_completion_remains_pending_without_normal_native_completion() -> Result<()> {
        phase_completion_case(false).await
    }

    /// A native completion cannot certify workspace content changed after validation.
    #[tokio::test]
    async fn phase_completion_rejects_workspace_changed_after_request() -> Result<()> {
        phase_completion_case(true).await
    }

    async fn phase_completion_case(changed: bool) -> Result<()> {
        let mut fixture = resolving_execution(&[]).await?;
        std::fs::create_dir_all(fixture._workspace.path().join("src"))?;
        std::fs::write(
            fixture._workspace.path().join("src/owner.rs"),
            "pub struct Owner;\n",
        )?;
        let broker = &mut fixture.broker;
        let address = start_indexed_review_turn(broker, &mut fixture.exchange, 3)?;
        let task = broker.task_controller.current()?.unwrap();
        let execution = broker.current_execution()?.unwrap();
        let evidence = broker
            .prepare_execution_control(
                &execution.id,
                execution.generation,
                &task.permit(),
                ExecutionOperation::Complete {
                    markdown: "Implementation is ready".into(),
                    explanations: Vec::new(),
                },
                &fixture.exchange,
                &address.scope,
            )?
            .run()
            .await?;
        let crate::broker::plan_execution::ExecutionControlStage::Report(job) =
            broker.apply_execution_control(evidence, &mut fixture.exchange)?
        else {
            anyhow::bail!("matched completion must capture a report");
        };
        let crate::broker::plan_execution::ReportDecision::Ready(pending) =
            broker.defer_execution_control_report(job.run().await?)?
        else {
            anyhow::bail!("matched completion requires no explanations");
        };
        assert_eq!(pending.acknowledgement()["result"], "requested");
        let current = broker.current_execution()?.unwrap();
        assert_eq!(current.state, PlanExecutionState::Active);
        assert_eq!(current.generation, execution.generation);
        let workspace = broker
            .prepare_plan_completion_workspace(&pending)?
            .run()
            .await?;
        assert!(
            broker
                .settle_execution_phase((*pending).clone(), &workspace, &mut fixture.exchange)
                .is_err()
        );
        drop(workspace);
        assert_eq!(
            broker.current_execution()?.unwrap().state,
            PlanExecutionState::Active
        );
        broker
            .store
            .record_terminal_request(&broker.session.id, pending.request_id(), &pending)?;
        {
            complete_indexed_review_turn(broker, &mut fixture.exchange, &address, 5)?;
        }
        if changed {
            std::fs::write(
                fixture._workspace.path().join("after-request.txt"),
                "late writer",
            )?;
        }
        let reservation = broker
            .prepare_plan_completion_workspace(&pending)?
            .run()
            .await;
        if changed {
            assert!(
                reservation
                    .err()
                    .context("changed workspace passed validation")?
                    .to_string()
                    .contains("Workspace changed")
            );
            assert_eq!(
                broker.current_execution()?.unwrap().state,
                PlanExecutionState::Active
            );
            return Ok(());
        }
        let reservation = reservation?;
        assert!(
            crate::checks::CheckReservation::acquire(
                &(fixture._workspace.path()).join("harness-state"),
                fixture._workspace.path(),
                crate::checks::CheckPurpose::Prepare,
            )
            .is_err()
        );
        let committed = broker.settle_execution_phase(
            (*pending).clone(),
            &reservation,
            &mut fixture.exchange,
        )?;
        assert_eq!(committed["status"], "complete");
        let replay =
            broker.settle_execution_phase(*pending, &reservation, &mut fixture.exchange)?;
        assert_eq!(replay["status"], "complete");
        drop(reservation);
        let _writer = crate::checks::CheckReservation::acquire(
            &(fixture._workspace.path()).join("harness-state"),
            fixture._workspace.path(),
            crate::checks::CheckPurpose::Prepare,
        )?;
        Ok(())
    }

    /// Draft and submit one execution-owned revision, returning the stored plan it produced.
    async fn submit_execution_revision(
        execution_fixture: &mut ResolvingExecution,
        revision: u32,
    ) -> Result<PlanRecord> {
        let ResolvingExecution {
            broker,
            plan,
            exchange,
            ..
        } = execution_fixture;
        let task = broker.task_controller.current()?.unwrap();
        let execution = broker.current_execution()?.unwrap();
        let mut document = broker
            .plan_file
            .read_working_document(&broker.session.id, &plan.id)?;
        document.version += 1;
        document.design.as_mut().unwrap().document.design =
            format!("Keep state in its owner, revision {revision}.");
        let baseline = broker
            .plan_file
            .read_working_document(&broker.session.id, &plan.id)?;
        let address = start_indexed_review_turn(broker, exchange, 4)?;
        broker
            .handle_execution_control(
                &execution.id,
                execution.generation,
                &task.permit(),
                ExecutionOperation::Submit {
                    baseline: Box::new(baseline),
                    document: Box::new(document),
                    reason: "Clarify ownership".into(),
                    resolution_remaining: crate::plan::resolution_deadline::LIMIT,
                },
                exchange,
                &address.scope,
            )
            .await?;
        Ok(broker.store.load_plan(&plan.id)?.unwrap())
    }

    /// A file first captured during Resolve takes its baseline from the execution checkpoint
    /// through the same capture as planning, so its classified calls and editable text describe
    /// the checkpointed source rather than the edited workspace.
    #[tokio::test]
    async fn resolve_draft_recaptures_new_baselines_from_the_checkpoint() -> Result<()> {
        let checkpointed =
            "/// Help once.\nfn helper() {}\n/// Run the helper.\nfn run() {\n    helper();\n}\n";
        let mut execution_fixture = resolving_execution(&[("src/extra.rs", checkpointed)]).await?;
        close_indexed_review_source(&mut execution_fixture)?;
        let ResolvingExecution {
            broker,
            _workspace: workspace,
            ..
        } = &mut { execution_fixture };
        std::fs::write(
            workspace.path().join("src/extra.rs"),
            "/// Help once.\nfn helper() {}\n/// Run the helper twice.\nfn run() {\n    helper();\n    helper();\n}\n",
        )?;
        let execution = broker.current_execution()?.unwrap();
        let scope = broker.amendment_scope(&execution)?;
        scope.prepare_capture("src/extra.rs")?()?;
        let (_, saved) = scope.snapshot()?;
        let design = saved.design.unwrap();
        let (expected, _) = design.capture_baseline("src/extra.rs", checkpointed)?;
        assert_eq!(design.baseline["src/extra.rs"], expected);
        assert_eq!(
            design.proposed_source["src/extra.rs"],
            expected.editable_text
        );
        Ok(())
    }

    /// Implement edits baseline files before Resolve revises the plan, so the revision's baselines
    /// describe the execution checkpoint, not the workspace; accepting it must not refuse the
    /// workspace edits that the execution itself made.
    #[tokio::test]
    async fn resolve_revision_is_accepted_after_implement_edited_a_baseline() -> Result<()> {
        let mut execution_fixture = resolving_execution(&[]).await?;
        std::fs::create_dir_all(execution_fixture._workspace.path().join("src"))?;
        std::fs::write(
            execution_fixture._workspace.path().join("src/owner.rs"),
            "/// Implemented by the execution.
pub fn owner() {}
",
        )?;
        let submitted = submit_execution_revision(&mut execution_fixture, 2).await?;
        close_indexed_review_source(&mut execution_fixture)?;
        let ResolvingExecution { broker, plan, .. } = &mut execution_fixture;
        assert_eq!(submitted.state, PlanState::AwaitingReview);
        broker.dispatch_session_command(
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":submitted.review_digest,"approval_mode":"ask"}),
        )?;
        let accepted = broker.store.load_plan(&plan.id)?.unwrap();
        assert_eq!(accepted.state, PlanState::Accepted);
        assert_eq!(accepted.model_revision, submitted.model_revision);
        Ok(())
    }

    /// Acceptance gives the revised contract to a fresh Implement turn and fences the submitter.
    #[tokio::test]
    async fn accepting_a_submitted_amendment_fences_the_old_turn() -> Result<()> {
        let mut execution_fixture = resolving_execution(&[]).await?;
        close_indexed_review_source(&mut execution_fixture)?;
        execution_fixture.exchange = serde_json::from_value(json!({
            "id":"resolve-exchange","session_id":execution_fixture.broker.session.id,
            "agent_id":execution_fixture.broker.session.primary_agent_id,"ordinal":2,
            "prompt":"Resolve the plan","state":"running","kind":"plan_execution",
            "plan_id":execution_fixture.plan.id,"created_at_ms":3,
            "attributed_matches_checkpoint":true,"node_list":[]
        }))?;
        {
            execution_fixture
                .broker
                .store
                .save_allocated_exchange_opening(&mut execution_fixture.exchange, None, None)?;
        }
        let submitted = submit_execution_revision(&mut execution_fixture, 2).await?;
        let ResolvingExecution { broker, plan, .. } = &mut execution_fixture;
        let before = broker.task_controller.current()?.unwrap();
        broker.dispatch_session_command(
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":submitted.review_digest,"approval_mode":"ask"}),
        )?;
        assert_eq!(
            broker.store.load_plan(&plan.id)?.unwrap().state,
            PlanState::Accepted
        );
        let after = broker.task_controller.current()?.unwrap();
        assert_ne!(after.revision, before.revision);
        let generation = |task: &crate::task::Task| match &task.workflow {
            crate::task::WorkflowSnapshot::Implement { execution } => execution.record.generation,
            _ => unreachable!(),
        };
        assert!(generation(&after) > generation(&before));
        assert_ne!(
            after.entry.as_ref().map(|entry| &entry.id),
            before.entry.as_ref().map(|entry| &entry.id)
        );
        assert!(
            after
                .entry
                .as_ref()
                .unwrap()
                .instruction
                .label()
                .contains("accepted")
        );
        Ok(())
    }

    /// A Resolve revision accepted after the execution was paused and resumed reuses the tool
    /// approval chosen when the plan entered execution instead of asking for it again.
    ///
    /// The choice lived only on the execution's first task entry, and resuming the execution
    /// replaced that entry, so accepting the revision opened "How should execution handle tool
    /// approval?" a second time.
    #[tokio::test]
    async fn resolve_revision_after_resume_reuses_the_execution_tool_approval() -> Result<()> {
        let mut execution_fixture = resolving_execution(&[]).await?;
        {
            let broker = &mut execution_fixture.broker;
            let running = broker.task_controller.current()?.unwrap();
            let paused = broker
                .task_controller
                .change(
                    &mut broker.store,
                    Some(&running.revision),
                    crate::task::TaskChange::Pause,
                    3,
                )?
                .unwrap();
            broker.task_controller.change(
                &mut broker.store,
                Some(&paused.revision),
                crate::task::TaskChange::ResumeWithEntry(crate::plan::task_step(
                    forge_provider_api::forge::TaskStep::ExecuteContinue,
                )),
                4,
            )?;
            let resumed = broker.task_controller.current()?.unwrap();
            broker
                .task_controller
                .update(&mut broker.store, &resumed.permit(), 5, |task| {
                    task.entry.as_mut().unwrap().delivery =
                        crate::task::TaskInputDelivery::Accepted;
                    Ok(())
                })?;
        }
        let submitted = submit_execution_revision(&mut execution_fixture, 2).await?;
        close_indexed_review_source(&mut execution_fixture)?;
        let ResolvingExecution { broker, .. } = &mut execution_fixture;
        let current = broker.task_controller.current()?;
        let selection = crate::exchange::command::PlanExecutionSelection::capture(
            &submitted,
            current.as_ref(),
            crate::task::command::ExecuteSelection {
                plan_id: Some(submitted.id.clone()),
                digest: submitted.review_digest.clone(),
                ..Default::default()
            },
        )?;
        let preparation = broker.observer.prepare_plan_execution(
            &crate::exchange::command::CommandId::new("accept-resolve-revision")?,
            &selection,
            6,
        )?;
        let PlanExecutionPreparation::Ready(validated) = preparation else {
            panic!("accepting the Resolve revision asked the execution questions again");
        };
        assert_eq!(validated.request().approval_mode, Some(ApprovalMode::Ask));
        Ok(())
    }

    /// Review annotations on an execution revision request changes and keep acceptance explicit.
    #[tokio::test]
    async fn inline_execution_review_annotations_request_changes() -> Result<()> {
        let mut execution_fixture = resolving_execution(&[]).await?;
        let submitted = submit_execution_revision(&mut execution_fixture, 2).await?;
        close_indexed_review_source(&mut execution_fixture)?;
        let ResolvingExecution { broker, plan, .. } = &mut execution_fixture;
        assert_eq!(submitted.state, PlanState::AwaitingReview);
        let waiting = broker.task_controller.current()?.unwrap();
        assert_eq!(waiting.status(), crate::task::TaskStatus::Waiting);
        assert_eq!(waiting.phase(), crate::task::TaskPhase::Implement);
        assert_eq!(waiting.next_action(), crate::task::TaskNextAction::Wait);
        assert!(!waiting.auto_accept_plan);
        let source = broker
            .observer
            .capture_plan_review(&plan.id, submitted.review_digest.as_deref().unwrap())?;
        let line = source.rendered.navigation.anchor.first().unwrap().line;
        let (_, events) = broker.dispatch_session_command(
            "session.active.plan.accept",
            json!({
                "plan_id":plan.id,"digest":submitted.review_digest,"approval_mode":"ask",
                "annotations":[{"start_line":line,"end_line":line,"body":"Clarify the owner."}]
            }),
        )?;
        assert!(
            events
                .iter()
                .any(|event| event.event == "plan_changes_requested")
        );
        let pending = broker.store.load_plan(&plan.id)?.unwrap();
        assert_eq!(pending.state, PlanState::Revising);
        assert!(!broker.task_controller.current()?.unwrap().auto_accept_plan);
        broker.dispatch_session_command(
            "session.active.command.apply",
            json!({"action":"plan_accept","enabled":true}),
        )?;
        let execution = broker.current_execution()?.unwrap();
        assert!(
            execution
                .findings
                .iter()
                .any(|finding| finding.contains("Clarify the owner."))
        );
        Ok(())
    }
}
