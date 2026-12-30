use {
  super::*,
  crate::protocol::question::{AnswerBatch, DecisionAction, QuestionDecision},
  forge_history::question,
};

fn decision(id: &QuestionId, revision: u64, text: &str) -> QuestionDecision {
  QuestionDecision {
    question_id: id.clone(),
    revision,
    action: DecisionAction::Answer {
      answer: QuestionAnswer::Other { text: text.into() },
    },
    attachments: Vec::new(),
  }
}

fn question_fixture(exchange_ids: &[&str]) -> Result<tempfile::TempDir> {
  let (root, mut store, _tasks) = crate::history::live_session::CommittedSession::test_goal();
  {
    for (ordinal, id) in (1..).zip(exchange_ids) {
      let mut exchange = crate::history::test::running_exchange(id);
      exchange.ordinal = ordinal;
      store.save_exchange_opening(&exchange)?;
    }
  }
  Ok(root)
}

/// Only the session that accepted a clarification can reuse its saved receipt.
#[test]
fn clarification_receipt_expires_with_its_recipient() -> Result<()> {
  let root = question_fixture(&["1"])?;
  let original = SessionQuestions::open(root.path(), "session")?;
  let questions =
    original.ask("planting-questions", "1", QuestionOrigin::Tool(None), vec![draft(
      QuestionRequirement::Required,
    )])?;
  let clarification = command(&questions[0], "clarify-spacing", QuestionAction::Clarify {
    text: "How far apart?".into(),
  });
  original.apply(clarification.clone())?;
  assert!(original.has_clarification_operation("clarify-spacing")?);
  let replacement = SessionQuestions::open(root.path(), "session")?;
  assert!(!replacement.has_clarification_operation("clarify-spacing")?);
  assert!(!original.has_clarification_operation("clarify-spacing")?);
  assert!(replacement.replay_mutation(&clarification)?.is_some());
  assert!(replacement.pending_replies()?.is_empty());
  Ok(())
}

/// A partial batch stays with its tool until the final decision and falls back
/// on rollback.
#[tokio::test]
async fn partial_wait_answers_survive_rollback_and_session_close() -> Result<()> {
  for session_closed in [true, false] {
    let root = question_fixture(&["1"])?;
    let questions = std::sync::Arc::new(SessionQuestions::open(root.path(), "session")?);
    let mut wait = questions.prepare_tool_wait(
      "wait-batch",
      "1",
      None,
      vec![
        draft(QuestionRequirement::Required),
        draft(QuestionRequirement::Required),
        draft(QuestionRequirement::Required),
      ],
      None,
      None,
    )?;
    let registration = wait
      .wait
      .as_mut()
      .context("missing question registration")?;
    let ids = registration.ids.clone();
    let batch = QuestionBatch::try_from(AnswerBatch {
      operation_id: "wait-answers".into(),
      answers: ids[..2].iter().map(|id| decision(id, 1, "Yes")).collect(),
    })?;
    questions.apply_batch(batch)?;
    assert!(questions.pending_replies()?.is_empty());
    let mut pending = Box::pin(registration.answers());
    assert!(futures_util::poll!(pending.as_mut()).is_pending());
    if session_closed {
      drop(pending);
      wait::retire_wait(
        &questions,
        &ids,
        &QuestionWaitEnd::SessionClosed,
        QuestionWaitPolicy::Closing,
      )?;
    }
    else {
      questions.apply(command(&ids[2], "withdraw", QuestionAction::Withdraw {
        reason: "The other answers settle this too".into(),
      }))?;
      let answers = pending.await?;
      assert_eq!(answers.len(), 3);
      assert!(answers.iter().all(|question| !question.pending()));
      assert!(questions.pending_replies()?.is_empty());
    }
    drop(wait);
    assert_eq!(questions.pending_replies()?.len(), 2);
    let restored = SessionQuestions::open(root.path(), "session")?;
    assert!(restored.pending_replies()?.is_empty());
  }
  Ok(())
}

/// A stale final entry must not commit the valid first answer or its queued
/// reply.
#[test]
fn batch_rejection_preserves_questions_and_pending_replies() -> Result<()> {
  let root = question_fixture(&["1", "2"])?;
  let questions = SessionQuestions::open(root.path(), "session")?;
  let ids = questions.ask("create-batch", "1", QuestionOrigin::Tool(None), vec![
    draft(QuestionRequirement::Required),
    draft(QuestionRequirement::Required),
  ])?;
  let before = questions.snapshot();
  let batch = QuestionBatch::try_from(AnswerBatch {
    operation_id: "stale-batch".into(),
    answers: vec![
      decision(&ids[0], 1, "first"),
      decision(&ids[1], 2, "second"),
    ],
  })?;
  assert!(questions.apply_batch(batch).is_err());
  assert_eq!(questions.snapshot(), before);
  assert!(questions.pending_replies()?.is_empty());
  let connection = crate::history::test::raw_connection(root.path())?;
  let refuse_receipt = {
    "CREATE TRIGGER fail_question_receipt BEFORE INSERT ON question_operation
         WHEN NEW.operation_id='failed-receipt'
         BEGIN SELECT RAISE(ABORT, 'test receipt write failed'); END;"
  };
  connection.execute_batch(refuse_receipt)?;
  let answer = command(&ids[0], "failed-receipt", QuestionAction::Answer {
    answer: QuestionAnswer::Other {
      text: "First".into(),
    },
  });
  let failure = questions
    .apply(answer.clone())
    .expect_err("receipt write must fail");
  assert!(format!("{failure:#}").contains("test receipt write failed"));
  assert_eq!(questions.snapshot(), before);
  assert!(questions.pending_replies()?.is_empty());
  assert!(questions.replay_mutation(&answer)?.is_none());

  connection.execute_batch("DROP TRIGGER fail_question_receipt")?;
  assert_eq!(&question::snapshot(&connection, "session")?, before.as_ref());
  assert!(questions.pending_replies()?.is_empty());
  assert!(questions.replay_mutation(&answer)?.is_none());

  let accepted = questions.apply(answer.clone())?;
  assert_eq!(
    accepted
      .questions
      .iter()
      .filter(|question| !question.pending())
      .count(),
    1
  );
  assert_eq!(questions.pending_replies()?.len(), 1);
  let resolved = questions.apply_batch(QuestionBatch::try_from(AnswerBatch {
    operation_id: "finish-batch".into(),
    answers: vec![decision(&ids[1], 1, "second")],
  })?)?;
  assert!(!resolved.required_pending());
  let other = questions
    .ask("second", "2", QuestionOrigin::Chat, vec![draft(QuestionRequirement::Optional)])?;
  assert_eq!(
    connection
      .execute("UPDATE question SET previous_content_json = '{}' WHERE exchange_id = 2", [])?,
    other.len()
  );
  let rows = questions.exchange_questions("1")?;
  assert!(rows.iter().map(|question| &question.id).eq(&ids));
  assert!(question::snapshot(&connection, "session").is_err());
  Ok(())
}

// A public batch resolves its questions and cannot then revise them. Seed a
// queued bundle which mentions a pending question to exercise invalidation of
// every reply in that bundle when a non-leading question changes.
#[test]
fn revising_any_question_invalidates_its_whole_pending_batch() -> Result<()> {
  let root = question_fixture(&["1"])?;
  let questions = SessionQuestions::open(root.path(), "session")?;
  let ids = questions.ask("choices", "1", QuestionOrigin::Tool(None), vec![
    draft(QuestionRequirement::Optional),
    draft(QuestionRequirement::Optional),
  ])?;
  stage_pending_bundle(&questions, &ids)?;
  questions.apply(command(&ids[1], "revise-layout", QuestionAction::Revise {
    draft: draft(QuestionRequirement::Optional),
  }))?;
  assert!(questions.pending_replies()?.is_empty());
  Ok(())
}

fn stage_pending_bundle(questions: &SessionQuestions, ids: &[QuestionId]) -> Result<()> {
  let mut state = questions.load_state();
  let mut replies = ids.iter().enumerate().map(|(index, id)| forge_provider_api::QuestionReply {
    question_id: id.as_str().into(),
    revision: 1,
    message_id: format!("layout-choice-{index}"),
    question: "Which layout?".into(),
    response: forge_provider_api::QuestionReplyResponse::Answer {
      answer: "Tabs".into(),
      required_questions_remain: false,
    },
  });
  state.new_replies.push(PendingQuestionReply {
    id: "layout:delivery:0".into(),
    question_id: ids[0].clone(),
    task_id: None,
    kind: QuestionMessageKind::Answer,
    text: "Layout: Tabs".into(),
    reply: replies.next().context("missing first layout")?,
    additional_replies: replies.collect(),
  });
  pending_replies::pending_changes(questions, &mut state)?.publish(&questions.pending_inputs);
  assert_eq!(questions.pending_replies()?.len(), 1);
  Ok(())
}

fn draft(requirement: QuestionRequirement) -> QuestionDraft {
  QuestionDraft {
    header: "Layout".into(),
    question: "Which layout?".into(),
    requirement,
    options: vec![crate::plan::PlanQuestionOption {
      recommended: true,
      label: "Tabs".into(),
      description: "Compact navigation".into(),
    }],
  }
}

fn command(id: &QuestionId, operation: &str, action: QuestionAction) -> QuestionCommand {
  QuestionCommand {
    operation_id: operation.into(),
    attachments: Vec::new(),
    question_id: id.clone(),
    revision: 1,
    action,
  }
}
