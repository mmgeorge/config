use super::question_event_test::{context, creation, fixture};
use super::*;

/// Commit a decision through production owner intake without running a native provider turn.
async fn answer(
    controller: &SessionController,
    question: &crate::question::QuestionId,
    message: &str,
) -> Result<()> {
    controller
        .exchange_owner
        .question_events()
        .change(crate::exchange::QuestionChange::user(
            crate::question::QuestionCommand {
                operation_id: message.into(),
                attachments: Vec::new(),
                question_id: question.clone(),
                revision: 1,
                action: crate::question::QuestionAction::Answer {
                    answer: crate::question::QuestionAnswer::Other {
                        text: "Workspace".into(),
                    },
                },
            },
        )?)
        .await?;
    Ok(())
}

/// Observe the reply recovered after the owner retires an abandoned wait.
async fn await_outbox(controller: &SessionController, message: &str) -> Result<()> {
    let mut changed = controller.questions.changed.subscribe();
    loop {
        if controller
            .questions
            .outbox()?
            .iter()
            .any(|reply| reply.id == message)
        {
            return Ok(());
        }
        changed.changed().await?;
    }
}

/// An abandoned wait recovers its answer into the outbox without another request.
#[tokio::test]
async fn late_abandonment_recovers_its_answer_without_an_unrelated_request() -> Result<()> {
    let (_root, controller, exchange) = fixture().await?;
    let wait = controller
        .exchange_owner
        .question_events()
        .begin_wait(creation(
            &context(&controller, &exchange),
            &exchange,
            "late-abandoned-wait",
        )?)
        .await?;
    let question = wait.question_ids()[0].clone();
    answer(&controller, &question, "answer-before-late-abandonment").await?;
    controller.exchange_owner.reconcile_questions(None).await?;
    assert!(controller.questions.outbox()?.is_empty());
    drop(wait);
    await_outbox(&controller, "answer-before-late-abandonment").await?;
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// A fast answer cannot disappear when its tool observer abandons the wait before reading it.
#[tokio::test]
async fn abandoned_wait_recovers_a_previously_suppressed_answer_once() -> Result<()> {
    let (_root, controller, exchange) = fixture().await?;
    let wait = controller
        .exchange_owner
        .question_events()
        .begin_wait(creation(
            &context(&controller, &exchange),
            &exchange,
            "abandoned-wait",
        )?)
        .await?;
    let question = wait.question_ids()[0].clone();
    answer(&controller, &question, "answer-before-abandonment").await?;
    assert!(controller.questions.outbox()?.is_empty());
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    drop(wait);
    await_outbox(&controller, "answer-before-abandonment").await?;
    controller.exchange_owner.reconcile_questions(None).await?;
    assert_eq!(controller.questions.outbox()?.len(), 1);
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    controller.finish_exchange_owner().await?;
    Ok(())
}
