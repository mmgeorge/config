use super::super::{ExchangeState, PromptMode, Request};
use super::test_support::{fixture_broker, repository};
use anyhow::{Context, Result};
use std::sync::Arc;

/// Preserve a required tool question's exchange when clarification has released its native waiter.
#[tokio::test]
async fn detached_required_answer_continues_original_exchange_before_or_after_completion()
-> Result<()> {
    use crate::provider::test_support::{EventFixtureProvider, host_fixture_provider, io_failure};
    use crate::question::{
        QuestionAction, QuestionAnswer, QuestionCommand, QuestionDraft, QuestionMessageKind,
        QuestionOrigin, QuestionRequirement,
    };
    use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
    for answer_before_completion in [false, true] {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut broker = fixture_broker(repository.path(), data.path());
        let (mut original, _, _) = broker
            .test_stage_interaction_for_turn("Choose a format then produce a sample", true, 1)
            .await?;

        broker.begin_exchange_runtime(&mut original, 1)?;
        broker.present_admitted_interaction(original.clone())?;

        let optional = broker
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
        let question_id = broker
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
            let questions = broker.questions.clone();
            let descriptor = broker.provider.descriptor().clone();
            let provider = EventFixtureProvider::new(descriptor, move |request, _, start, _| {
                let answer = answer.clone();
                let questions = questions.clone();
                async move {
                    start.observed(10).await?;
                    if let Some(answer) = answer.lock().unwrap().take() {
                        questions.apply(answer).map_err(|error| {
                            io_failure(std::io::Error::other(error.into_boxed_dyn_error()))
                        })?;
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
            broker.provider = host_fixture_provider(
                &broker.data_root,
                broker.permission_coordinator.clone(),
                broker.trace.clone(),
                provider,
            );
        }
        let (discussion, _) = broker
            .run_interaction(
                "Explain the two formats without selecting one".into(),
                PromptMode::Chat,
                None,
            )
            .await?;
        let waiting = broker.owner_current_exchange()?.with_context(|| {
            format!(
                "exchange {} lost its required question wait (answer_before_completion={answer_before_completion}, discussion={})",
                original.id, discussion["exchange"],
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
            broker.questions.apply(answer)?;
        }
        let packet = broker
            .questions
            .outbox()?
            .into_iter()
            .find(|message| message.kind == QuestionMessageKind::Answer)
            .unwrap();
        broker.input_purpose = crate::input::InputPurpose::Question {
            additional_replies: Vec::new(),
            content_revision: None,
            question_id,
            task_id: None,
            message_kind: QuestionMessageKind::Answer,
            reply: packet.reply.clone(),
        };
        let result = broker
            .dispatch(Request {
                id: 2,
                method: "session.active.prompt.submit".into(),
                params: serde_json::to_value(crate::broker::PromptParameters {
                    text: &packet.text,
                })?,
            })
            .await;
        assert!(
            result.response.error().is_none(),
            "answer_before_completion={answer_before_completion}: {:?}",
            result.response.error()
        );
        let exchanges = broker.store.list_exchange(&broker.session.id)?;
        assert_eq!(exchanges.len(), 1, "answer created another exchange");
        assert_eq!(exchanges[0].id, original.id);
        assert_eq!(exchanges[0].state(), ExchangeState::Complete);
        assert_eq!(exchanges[0].turn.len(), 2);
        assert!(
            broker
                .questions
                .snapshot()?
                .questions
                .iter()
                .any(|question| question.id == optional && question.pending())
        );
        assert!(
            !broker.question_discussion,
            "required continuation used the temporary Ask model"
        );
    }
    Ok(())
}
