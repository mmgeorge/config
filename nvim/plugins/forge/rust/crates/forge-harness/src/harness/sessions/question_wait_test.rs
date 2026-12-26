use super::question_event_test::{context, creation, fixture};
use super::*;

/// Submit a question decision through the session command queue.
async fn answer(
    handle: &SessionHandle,
    question: &crate::session::questions::QuestionId,
    message: &str,
) -> Result<()> {
    handle
        .sender
        .question_events()
        .change(crate::session::QuestionChange::user(
            crate::session::questions::QuestionCommand {
                operation_id: message.into(),
                attachments: Vec::new(),
                question_id: question.clone(),
                revision: 1,
                action: crate::session::questions::QuestionAction::Answer {
                    answer: crate::session::questions::QuestionAnswer::Other {
                        text: "Workspace".into(),
                    },
                },
            },
        )?)
        .await?;
    Ok(())
}

/// Wait for the reply recovered after the session releases an abandoned wait.
async fn await_outbox(handle: &SessionHandle, message: &str) -> Result<()> {
    let mut changed = handle.services.view.questions.changed.subscribe();
    loop {
        if handle
            .services
            .view
            .questions
            .pending_replies()?
            .iter()
            .any(|reply| reply.id == message)
        {
            return Ok(());
        }
        changed.changed().await?;
    }
}

/// Recover a suppressed answer once when its answer waiter disappears after reconciliation.
#[tokio::test]
async fn abandoned_wait_recovers_a_previously_suppressed_answer_once() -> Result<()> {
    let (_root, handle, exchange) = fixture().await?;
    let wait = handle
        .sender
        .question_events()
        .begin_wait(creation(
            &context(&handle, &exchange),
            &exchange,
            "abandoned-wait",
        )?)
        .await?;
    let question = wait.question_ids()[0].clone();
    answer(&handle, &question, "answer-before-abandonment").await?;
    let settled = crate::session::command::CommandId::new("settled")?;
    handle.sender.command_status(settled.clone()).await?;
    assert!(handle.services.view.questions.pending_replies()?.is_empty());
    assert!(handle.services.view.input.snapshot()?.messages.is_empty());
    drop(wait);
    await_outbox(&handle, "answer-before-abandonment").await?;
    handle.sender.command_status(settled).await?;
    assert_eq!(handle.services.view.questions.pending_replies()?.len(), 1);
    assert!(handle.services.view.input.snapshot()?.messages.is_empty());
    handle.finish_session_task().await?;
    Ok(())
}
