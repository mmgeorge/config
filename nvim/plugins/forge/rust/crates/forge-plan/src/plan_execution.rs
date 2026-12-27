use crate::{ExchangeAnchor, SemanticProgress};
use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

/// Identify who approved a submitted execution amendment.
pub enum ExecutionRevisionApproval {
    /// Accept at the submitting exchange's normal close.
    Automatic,
    /// Accept a separately reviewed revision and retain the reviewer's note.
    Manual { comment: Option<String> },
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Separates execution suspension from its preserved phase.
pub enum PlanExecutionState {
    Active,
    Complete,
    Paused,
    Stalled,
    Blocked,
    Cancelled,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Audits revision decisions independently from phase transitions.
pub struct ExecutionRevision {
    pub revision: u32,
    pub reason: String,
    pub approval: String,
    pub recorded_at_ms: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
/// Describes a durable execution event for the native timeline.
pub enum PlanExecutionLifecycleEvent {
    Completed {
        title: String,
    },
    Review {
        title: String,
        revision: u32,
        state: PlanExecutionState,
    },
}

impl PlanExecutionLifecycleEvent {
    /// Format the transcript heading for an implementation event.
    pub fn heading(&self) -> String {
        match self {
            Self::Review {
                title, revision, ..
            } => format!("{title} · revision {revision}"),
            Self::Completed { title } => format!("Plan complete: {title}"),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Positions an execution event within its owning exchange.
pub struct PlanExecutionLifecycleRecord {
    pub anchor: Option<ExchangeAnchor>,
    pub sequence: u64,
    pub occurred_at_ms: i64,
    #[serde(flatten)]
    pub event: PlanExecutionLifecycleEvent,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Owns an accepted design through implementation and settlement.
pub struct PlanExecutionRecord {
    pub id: String,
    pub session_id: String,
    pub plan_id: String,
    pub baseline_checkpoint: Option<String>,
    pub state: PlanExecutionState,
    pub original_revision: u32,
    pub revision: u32,
    pub generation: u64,
    /// Retain the manual actions associated with this accepted revision.
    pub manual_verification: Vec<String>,
    pub implementation_report: Option<super::implementation_report::ImplementationReportRef>,
    pub lifecycle: Vec<PlanExecutionLifecycleRecord>,
    pub findings: Vec<String>,
    /// Comparison saved with the completion, empty while the execution is unfinished.
    pub progress: SemanticProgress,
    pub revision_history: Vec<ExecutionRevision>,
    /// Carries accepted reviewer notes into initial, resumed, and live review responses.
    pub approval_comments: Vec<String>,
    pub pending_revision_reason: Option<String>,
    pub resume_after_review: bool,
    pub created_at_ms: i64,
    pub completed_at_ms: Option<i64>,
}

impl PlanExecutionRecord {
    /// Start implementation from the accepted design and freeze its verification requirements.
    pub fn start(
        id: String,
        session_id: String,
        revision: u32,
        document: &crate::PlanDocument,
        comment: Option<String>,
        now_ms: i64,
    ) -> Self {
        Self {
            id,
            session_id,
            plan_id: document.plan_id.clone(),
            baseline_checkpoint: None,
            state: PlanExecutionState::Active,
            implementation_report: None,
            original_revision: revision,
            revision,
            generation: 0,
            manual_verification: document.design.document.manual_checks(),
            lifecycle: Vec::new(),
            findings: Vec::new(),
            progress: Default::default(),
            revision_history: Vec::new(),
            approval_comments: comment.into_iter().collect(),
            pending_revision_reason: None,
            resume_after_review: false,
            created_at_ms: now_ms,
            completed_at_ms: None,
        }
    }

    /// Identify the execution that owns a pending amendment to this plan.
    pub fn reviewing_amendment(&self, plan_id: &str) -> bool {
        self.plan_id == plan_id && self.pending_revision_reason.is_some()
    }

    /// Compare a pending amendment against the execution's original checkpoint when available.
    pub fn review_checkpoint(&self, plan_id: &str) -> Option<&str> {
        self.reviewing_amendment(plan_id)
            .then_some(self.baseline_checkpoint.as_deref())
            .flatten()
    }

    /// Require an explanation and the exact accepted revision as the amendment's base.
    pub fn validate_amendment(
        &self,
        state: crate::PlanState,
        reason: &str,
        baseline: &crate::PlanDocument,
        accepted: &crate::PlanDocument,
    ) -> Result<()> {
        ensure!(!reason.trim().is_empty(), "execution revision requires a reason");
        ensure!(
            matches!(state, crate::PlanState::Accepted | crate::PlanState::Revising)
                && self.pending_revision_reason.is_none(),
            "revision submission is stale"
        );
        ensure!(
            baseline == accepted,
            "amendment base differs from the accepted revision. Preserve the draft and reconcile it before submitting"
        );
        Ok(())
    }

    /// Hold the accepted revision in force while the replacement awaits review.
    pub fn submit_amendment(&mut self, reason: String) {
        self.pending_revision_reason = Some(reason);
        self.resume_after_review = true;
        self.state = PlanExecutionState::Active;
        self.generation += 1;
    }

    /// Adopt the reviewed contract and discard comparison evidence from the preceding revision.
    /// Report whether the owner should schedule a new implementation turn.
    pub fn accept_amendment(
        &mut self,
        revision: u32,
        manual_verification: Vec<String>,
        approval: ExecutionRevisionApproval,
        anchor: Option<ExchangeAnchor>,
        now_ms: i64,
    ) -> Result<bool> {
        let reason = self.pending_revision_reason.take().context("submitted revision reason is missing")?;
        let resume_after_review = std::mem::take(&mut self.resume_after_review);
        let (approval, title, resume) = match approval {
            ExecutionRevisionApproval::Automatic => ("automatic", "Plan revision accepted (auto)", resume_after_review),
            ExecutionRevisionApproval::Manual { comment } => {
                self.generation += 1;
                if let Some(comment) = comment {
                    self.approval_comments.push(comment);
                }
                ("user", "Plan revision accepted", true)
            }
        };
        self.revision = revision;
        self.manual_verification = manual_verification;
        self.revision_history.push(ExecutionRevision {
            revision,
            reason,
            approval: approval.into(),
            recorded_at_ms: now_ms,
        });
        self.progress = Default::default();
        self.findings.clear();
        if resume {
            self.state = PlanExecutionState::Active;
        }
        if let Some(anchor) = anchor {
            self.append_lifecycle(anchor, now_ms, PlanExecutionLifecycleEvent::Review {
                title: title.into(),
                revision,
                state: self.state,
            });
        }
        Ok(resume)
    }

    /// Reject the proposed revision and retain the preceding implementation contract.
    pub fn reject_amendment(&mut self, revision: u32, now_ms: i64) -> Result<bool> {
        let reason = self.pending_revision_reason.take().context("submitted revision reason is missing")?;
        self.revision_history.push(ExecutionRevision {
            revision,
            reason,
            approval: "rejected".into(),
            recorded_at_ms: now_ms,
        });
        self.findings.push(
            "The user rejected the proposed revision. Match the current accepted design.".into(),
        );
        Ok(self.resume_review())
    }

    /// Return the amendment to drafting with the reviewer's feedback.
    pub fn revise_amendment(&mut self, comment: Option<&str>, feedback: &str) {
        self.findings.push(format!(
            "Revise the pending design using this review feedback: {}\n{feedback}",
            comment.unwrap_or_default()
        ));
        self.pending_revision_reason = None;
        self.resume_review();
    }

    /// Require a settled contract before comparing implementation results.
    pub fn require_completion(&self, state: crate::PlanState) -> Result<()> {
        ensure!(
            self.pending_revision_reason.is_none() && state != crate::PlanState::AwaitingReview,
            "review_pending: decide the submitted amendment before requesting completion"
        );
        Ok(())
    }

    /// Stage completion from one comparison or retain unavailable evidence for the next attempt.
    pub fn stage_completion(&mut self, progress: SemanticProgress, now_ms: i64) -> Result<()> {
        if !progress.unverified.is_empty() {
            let detail = progress.unverified.join("\n");
            self.findings = progress.unverified;
            crate::error::bail!("Comparison unavailable. {detail}");
        }
        self.progress = progress;
        self.findings.clear();
        self.completed_at_ms = Some(now_ms);
        self.state = PlanExecutionState::Complete;
        self.generation += 1;
        Ok(())
    }

    /// Describe the work bound to the accepted semantic contract.
    pub fn instructions(&self) -> String {
        "Implement the accepted revision in the project workspace. Run validation only \
         through check_run using saved definitions from check_definition_list (shown in /checks). \
         The accepted revision's effective check selections, planned cases, and manual actions \
         define the required verification. Do not treat older revisions, checkpoint summaries, \
         or suggested commands as additional requirements. Fix required check \
         failures and report what you ran or did not run. Once the accepted work and its \
         required verification are ready, write implementation.md and call plan_complete with no arguments. \
         Use the report to describe what changed and any important implementation decisions. \
         Harness records deviations from the accepted plan in the implementation report. \
         Report any blocker the tool returns. If the contract should change, edit the supplied \
         plan directory and call plan_submit with a reason. The current revision still applies \
         until the amendment is accepted."
            .into()
    }

    /// Append an event at the execution's current causal position.
    pub fn append_lifecycle(
        &mut self,
        anchor: ExchangeAnchor,
        occurred_at_ms: i64,
        event: PlanExecutionLifecycleEvent,
    ) {
        self.lifecycle.push(self.next_lifecycle(anchor, occurred_at_ms, event));
    }

    /// Prepare the same causal row for the close transaction and the live exchange.
    pub fn next_lifecycle(
        &self,
        anchor: ExchangeAnchor,
        occurred_at_ms: i64,
        event: PlanExecutionLifecycleEvent,
    ) -> PlanExecutionLifecycleRecord {
        PlanExecutionLifecycleRecord {
            anchor: Some(anchor),
            sequence: self.lifecycle.last().map_or(1, |record| record.sequence + 1),
            occurred_at_ms,
            event,
        }
    }

    fn resume_review(&mut self) -> bool {
        let resume = std::mem::take(&mut self.resume_after_review);
        if resume {
            self.state = PlanExecutionState::Active;
        }
        self.generation += 1;
        resume
    }
}
