use super::super::{ExchangeState, PromptMode, Request, publication};
use super::test_support::{fixture_state, repository};
use crate::error::{Context, Result};
use std::sync::Arc;

/// Preserve a required tool question's exchange when clarification has released its native waiter.
#[tokio::test]
async fn detached_required_answer_continues_original_exchange_before_or_after_completion()
-> Result<()> {
    use crate::session::provider::test_support::{
        EventFixtureProvider, host_fixture_provider, io_failure,
    };
    use crate::session::questions::{
        QuestionAction, QuestionAnswer, QuestionCommand, QuestionDraft, QuestionMessageKind,
        QuestionOrigin, QuestionRequirement,
    };
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    for answer_before_completion in [false, true] {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut session_state = fixture_state(repository.path(), data.path());
        let (mut original, _, _) = session_state
            .test_stage_interaction_for_turn("Choose a format then produce a sample", true, 1)
            .await?;

        session_state.begin_exchange_runtime(&mut original, 1)?;
        session_state.present_admitted_interaction(original.clone())?;

        let optional = session_state
            .questions
            .ask(
                "optional-tool",
                &original.id,
                QuestionOrigin::Tool(None),
                vec![QuestionDraft {
                    header: "Notes".into(),
                    question: "Anything else?".into(),
                    requirement: QuestionRequirement::Optional,
                    options: Vec::new(),
                }],
            )?
            .remove(0);
        let question_id = session_state
            .questions
            .ask(
                "required-tool",
                &original.id,
                QuestionOrigin::Tool(None),
                vec![QuestionDraft {
                    header: "Format".into(),
                    question: "Which format?".into(),
                    requirement: QuestionRequirement::Required,
                    options: Vec::new(),
                }],
            )?
            .remove(0);
        let answer = QuestionCommand {
            operation_id: "answer".into(),
            attachments: Vec::new(),
            question_id: question_id.clone(),
            revision: 1,
            action: QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "JSON".into(),
                },
            },
        };
        if answer_before_completion {
            let answer = Arc::new(std::sync::Mutex::new(Some(answer.clone())));
            let questions = session_state.questions.clone();
            let descriptor = session_state.provider_runtime.provider.descriptor().clone();
            let provider = EventFixtureProvider::new(descriptor, move |request, _, start, _| {
                let answer = answer.clone();
                let questions = questions.clone();
                async move {
                    start.observed(10).await?;
                    if let Some(answer) = answer.lock().unwrap().take() {
                        questions
                            .apply(answer)
                            .map_err(|error| io_failure(std::io::Error::other(error)))?;
                    }
                    Ok(forge_provider_api::TurnResult::new(
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                        11,
                        None,
                        request.input_coverage(),
                        Vec::new(),
                        None,
                    )
                    .expect("fixture coverage"))
                }
            });
            session_state.set_provider_for_test(host_fixture_provider(
                &session_state.data_root,
                session_state.permission_coordinator.clone(),
                provider,
            ));
        }
        let (discussion, _) = session_state
            .run_interaction(
                "Explain the two formats without selecting one".into(),
                PromptMode::Chat,
                None,
            )
            .await?;
        let waiting = session_state.owner_current_exchange()?.with_context(|| {
            format!(
                "exchange {} lost its required question wait (answer_before_completion={answer_before_completion}, discussion={})",
                original.id, discussion.exchange_id().unwrap_or("none"),
            )
        })?;
        assert_eq!(waiting.id, original.id);
        if !answer_before_completion {
            assert!(waiting.awaiting_input());
        }
        assert!(
            waiting.execution_started_at_ms().is_none(),
            "question wait kept the execution clock active"
        );
        assert_eq!(waiting.state(), ExchangeState::Running);
        if !answer_before_completion {
            session_state.questions.apply(answer)?;
        }
        let packet = session_state
            .questions
            .outbox()?
            .into_iter()
            .find(|message| message.kind == QuestionMessageKind::Answer)
            .unwrap();
        session_state.input_purpose = crate::session::input::InputPurpose::Question {
            additional_replies: Vec::new(),
            content_revision: None,
            question_id,
            task_id: None,
            message_kind: QuestionMessageKind::Answer,
            reply: packet.reply.clone(),
        };
        let (sink, updates) = publication::channel();
        let dispatch = session_state.begin_foreground_dispatch(
            Request::new(
                2,
                "session.active.prompt.submit",
                crate::session::state::PromptParameters { text: &packet.text },
            )?,
            sink,
        )?;
        let result = session_state
            .drive_local_foreground(dispatch, updates)
            .await?;
        assert!(
            result.response.error().is_none(),
            "answer_before_completion={answer_before_completion}: {:?}",
            result.response.error()
        );
        let exchanges = session_state
            .store
            .list_exchange(&session_state.session.id)?;
        assert_eq!(exchanges.len(), 1, "answer created another exchange");
        assert_eq!(exchanges[0].id, original.id);
        assert_eq!(exchanges[0].state(), ExchangeState::Complete);
        assert_eq!(exchanges[0].turn.len(), 2);
        assert!(
            session_state
                .questions
                .snapshot()?
                .questions
                .iter()
                .any(|question| question.id == optional && question.pending())
        );
        assert!(
            !session_state.question_discussion,
            "required continuation used the temporary Ask model"
        );
    }
    Ok(())
}
