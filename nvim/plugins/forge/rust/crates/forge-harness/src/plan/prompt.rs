//! Build typed planning and execution inputs.
//!
//! Each function returns a [`TurnInput`] whose kind decides the `<forge>` elements and the fixed
//! instruction text; no planning prompt is assembled from strings.

use forge_provider_api::PromptInput;
use forge_provider_api::forge::{
    PendingQuestion, PendingQuestions, PendingScope, PlanEdit, PlanReview, QuestionOption,
    ReviewFeedback, TaskStep, TurnInput, TurnKind,
};

/// Builds the Harness-owned planning and execution inputs.
pub(crate) struct PlanPrompt;

const PLANNING_CONTRACT: &str = include_str!("../prompts/planning.md");

impl PlanPrompt {
    /// Identify a typed decision that belongs to a new provider turn.
    pub(crate) fn is_review_decision(input: &TurnInput) -> bool {
        matches!(input.kind(), TurnKind::PlanReview { .. })
    }

    /// Identify the review decision that starts revision work in a new exchange.
    pub(crate) fn is_revision_request(input: &TurnInput) -> bool {
        matches!(
            input.kind(),
            TurnKind::PlanReview {
                review: PlanReview::ChangesRequested { .. }
            }
        )
    }

    /// Ask for check configuration before planning the user's request.
    pub(crate) fn checks_setup(request: &str) -> TurnInput {
        TurnInput::new(TurnKind::ChecksSetup {
            input: PromptInput::Text(request.to_owned()),
        })
    }

    /// Get the planning workflow contract that Harness delivers in the plan task section.
    pub(crate) fn planning_contract() -> &'static str {
        PLANNING_CONTRACT.trim_end()
    }

    /// Build the first planning turn's input: the user's request unchanged.
    pub(crate) fn draft(request: &str) -> TurnInput {
        TurnInput::user(PromptInput::Text(request.to_owned()))
    }

    /// Continue planning after a turn that neither submitted nor asked a question.
    pub(crate) fn next_turn(turn: u32, max_turns: u32) -> TurnInput {
        step(TaskStep::PlanContinue { turn, max_turns })
    }

    /// Begin the planning request after check setup finished at `revision`.
    pub(crate) fn checks_saved(revision: &str) -> TurnInput {
        step(TaskStep::ChecksSaved {
            revision: revision.to_owned(),
        })
    }

    /// Answer the user's chat message while a request's questions are still open.
    pub(crate) fn question_follow_up(
        elicitation: &super::PlanElicitation,
        input: PromptInput,
    ) -> TurnInput {
        TurnInput::new(TurnKind::PendingQuestions {
            input,
            questions: pending_questions(elicitation),
            scope: PendingScope::Chat,
        })
    }

    /// Revise the saved plan for the user's review comments, including comments saved on an
    /// earlier revision that no prompt delivered and whose lines the current revision lacks.
    pub(crate) fn revision(
        review_feedback: String,
        overall_comment: Option<&str>,
        edits: Vec<PlanEdit>,
        unplaced_comments: &[String],
    ) -> TurnInput {
        let review_feedback = with_unplaced_comments(review_feedback, unplaced_comments);
        let feedback = ReviewFeedback::new(overall_comment.map(str::to_owned), review_feedback)
            .or_else(|| ReviewFeedback::new(None, "No review comments were attached.".into()))
            .expect("fallback review feedback is not empty");
        TurnInput::new(TurnKind::PlanReview {
            review: PlanReview::ChangesRequested { feedback, edits },
        })
    }

    /// Deliver the reviewer's effective choices on acceptance.
    pub(crate) fn accepted(revision: u32, edits: Vec<PlanEdit>) -> TurnInput {
        TurnInput::new(TurnKind::PlanReview {
            review: PlanReview::Accepted { revision, edits },
        })
    }
}

/// Append review comments that have no lines in the current revision to rendered feedback.
pub(crate) fn with_unplaced_comments(mut feedback: String, unplaced_comments: &[String]) -> String {
    for body in unplaced_comments {
        if !feedback.is_empty() && !feedback.ends_with('\n') {
            feedback.push('\n');
        }
        feedback.push_str(
            "Comment saved on an earlier revision, whose lines this revision no longer has:\n",
        );
        feedback.push_str(body.trim_end());
        feedback.push('\n');
    }
    feedback
}

/// Build one Harness-started task step.
pub(crate) fn step(step: TaskStep) -> TurnInput {
    TurnInput::new(TurnKind::TaskStep { step })
}

/// Describe each question of an elicitation with any answer recorded so far.
fn pending_questions(elicitation: &super::PlanElicitation) -> PendingQuestions {
    PendingQuestions {
        questions: elicitation
            .question_set
            .questions
            .iter()
            .map(|question| PendingQuestion {
                id: question.id.clone(),
                revision: None,
                header: question.header.clone(),
                question: question.question.clone(),
                options: question
                    .options
                    .iter()
                    .map(|option| QuestionOption {
                        label: option.label.clone(),
                        description: option.description.clone(),
                        recommended: option.recommended,
                    })
                    .collect(),
                allow_freeform: question.allow_freeform,
                answer: elicitation
                    .answer
                    .iter()
                    .find(|answer| answer.question_id == question.id)
                    .map(|answer| response_text(&answer.response)),
            })
            .collect(),
    }
}

/// Describe a recorded response in one line.
fn response_text(response: &super::PlanQuestionResponse) -> String {
    match response {
        super::PlanQuestionResponse::Selected { option, feedback } => feedback
            .as_ref()
            .filter(|feedback| !feedback.trim().is_empty())
            .map(|feedback| format!("{option} — {feedback}"))
            .unwrap_or_else(|| option.clone()),
        super::PlanQuestionResponse::Other { text } => text.clone(),
        super::PlanQuestionResponse::Skipped => "[skipped]".into(),
    }
}

/// Record removed planned tests as review edits.
pub(crate) fn removed_test_edits(tests: &[super::PlanTestSelection]) -> Vec<PlanEdit> {
    tests
        .iter()
        .map(|test| PlanEdit::RemoveTest {
            file: test.file.clone(),
            name: test.name.clone(),
        })
        .collect()
}
