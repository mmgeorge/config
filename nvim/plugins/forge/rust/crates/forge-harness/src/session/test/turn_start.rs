use super::super::exchange::{Input, start::ExchangeDraft};
use super::super::{
    EditorUpdate, ExchangeState, InputRequest, PromptMode, phase::SessionPhase, updates,
};
use super::test_support::{fixture_state, repository};
use crate::error::{Context, Result};
use std::sync::Arc;

/// Keep a detached question's exchange paused across turn end until the reply can resume it.
#[tokio::test]
async fn detached_required_answer_resumes_the_original_exchange() -> Result<()> {
    use crate::session::provider::test_support::{
        EventFixtureProvider, host_fixture_provider, io_failure,
    };
    use crate::session::questions::{
        QuestionAction, QuestionAnswer, QuestionCommand, QuestionDraft, QuestionMessageKind,
        QuestionOrigin, QuestionRequirement,
    };
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
    for answer_before_turn_end in [false, true] {
        let repository = repository();
        let data = tempfile::tempdir()?;
        let mut live = fixture_state(repository.path(), data.path());
        let mut original = crate::session::exchange::open_exchange::test_open_exchange(&mut live, "Choose a format then produce a sample", 1)
            .await?;

        crate::session::exchange::open_exchange::start_exchange(&mut live, &mut original, 1)?;
        crate::session::exchange::timeline_updates::update_live_exchange(&live, original.clone())?;

        let optional = live
            .view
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
        let question_id = live
            .view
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
        if answer_before_turn_end {
            let answer = Arc::new(std::sync::Mutex::new(Some(answer.clone())));
            let questions = live.view.questions.clone();
            let descriptor = live.provider_runtime.provider.descriptor().clone();
            let provider = EventFixtureProvider::new(descriptor, move |request, _, start, _| {
                let answer = answer.clone();
                let questions = questions.clone();
                async move {
                    start.publish_started(10).await?;
                    if let Some(answer) = answer.lock().unwrap().take() {
                        questions
                            .apply(answer)
                            .map_err(|error| io_failure(std::io::Error::other(error)))?;
                    }
                    Ok(forge_provider_api::TurnResult::new(
                        TurnOutcome::Completed {
                            stop_reason: TurnEndReason::Normal,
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
            live.set_provider_for_test(host_fixture_provider(&live.view.data_root, provider));
        }
        let events = crate::session::exchange::local::run_interaction(&mut live,
                "Explain the two formats without selecting one".into(),
                PromptMode::Chat,
                None,
            )
            .await?;
        let paused_exchange = crate::session::exchange::open_exchange::current_exchange(&live)?.with_context(|| {
            format!(
                "exchange {} lost its required question wait (answer_before_turn_end={answer_before_turn_end})",
                original.id,
            )
        })?;
        assert_eq!(paused_exchange.id, original.id);
        assert!(paused_exchange.awaiting_input());
        assert!(
            paused_exchange.execution_started_at_ms().is_none(),
            "question wait kept the execution clock active"
        );
        assert_eq!(paused_exchange.state(), ExchangeState::Running);
        let published_status = latest_transcript_status(&events)?;
        assert_eq!(
            published_status,
            SessionPhase::AwaitingInput {
                plan_id: None,
                exchange_id: Some(paused_exchange.id.clone()),
            },
            "last transcript status (answer_before_turn_end={answer_before_turn_end})"
        );
        assert_eq!(
            published_status,
            live.snapshot()?.status,
            "published and freshly read status differ (answer_before_turn_end={answer_before_turn_end})"
        );

        if !answer_before_turn_end {
            live.view.questions.apply(answer)?;
        }
        let packet = live
            .view
            .questions
            .pending_replies()?
            .into_iter()
            .find(|message| message.kind == QuestionMessageKind::Answer)
            .unwrap();
        let kind = crate::session::input::InputKind::Question {
            additional_replies: Vec::new(),
            content_revision: None,
            question_id,
            task_id: None,
            message_kind: QuestionMessageKind::Answer,
            reply: packet.reply.clone(),
        };
        let (sink, updates) = updates::channel();
        let answer_turn = InputRequest::new(
            Input::new(kind, sink),
            ExchangeDraft::new(&live, packet.text)?,
        );
        let result = crate::session::exchange::local::run_local_input(&mut live, answer_turn, updates).await?;
        assert!(
            result.response.is_ok(),
            "answer_before_turn_end={answer_before_turn_end}: {:?}",
            result.response.as_ref().err()
        );
        let exchanges = live.store.list_exchange(&live.info.id)?;
        assert_eq!(exchanges.len(), 1, "answer created another exchange");
        assert_eq!(exchanges[0].id, original.id);
        assert_eq!(exchanges[0].state(), ExchangeState::Complete);
        assert_eq!(exchanges[0].turn.len(), 2);
        assert!(
            live.view
                .questions
                .snapshot()
                .questions
                .iter()
                .any(|question| question.id == optional && question.pending())
        );
        assert!(
            live.question_model.is_none(),
            "required continuation used the temporary Ask model"
        );
    }
    Ok(())
}

#[tokio::test]
async fn clarification_for_a_missing_review_keeps_the_session_model() -> Result<()> {
    use crate::session::input::InputKind;
    use forge_exchange::input::{ApprovalQuestionSetId, InputSubmissionTarget, PlanId};

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut session = fixture_state(workspace.path(), data.path());
    let kind = InputKind::Clarification {
        target: InputSubmissionTarget::PlanReview {
            id: PlanId::new("missing-plan")?,
            set_id: ApprovalQuestionSetId::new("planting")?,
            question_id: "seedling".to_owned().try_into()?,
        },
    };
    let (sink, updates) = updates::channel();
    let draft = ExchangeDraft::new(&session, "Which tray?".into())?;
    let turn = InputRequest::new(Input::new(kind, sink), draft);
    let Err(error) = crate::session::exchange::local::run_local_input(&mut session, turn, updates).await else {
        crate::error::bail!("accepted a clarification for a missing review");
    };
    assert!(
        error
            .display_message()
            .contains("selected clarification question changed before dispatch"),
        "{error:#}"
    );
    assert!(session.question_model.is_none());
    assert!(session.question_model.is_none());
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn restarted_steering_leaves_status_before_the_next_provider_event() -> Result<()> {
    use super::super::{ProviderInput, SessionTimeline, TurnTarget};
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::width::WidthProfile;

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut state = fixture_state(workspace.path(), data.path());
    let mut exchange = crate::session::exchange::open_exchange::test_open_exchange(&mut state, "Map the meadow", 1).await?;
    let turn = crate::history::test::allocate_fixture_turn(&state.store, &exchange, 2)?;
    exchange.start_turn(turn.clone(), 2)?;
    let text = "Mark the wildflowers";
    exchange.append_acknowledged_input(
        &turn.scope,
        Some("flowers".into()),
        Some(forge_provider_api::SubmissionId::try_from("original")?),
        crate::session::input::UserInputContent::user_text(text.into()),
        3,
    )?;
    exchange.pause_for_restart(4)?;
    crate::session::exchange::timeline_updates::update_live_exchange(&state, exchange)?;
    let document = DocumentId("meadow".into());
    let opened = SessionTimeline::lock(&state.view.timeline)?.open(
        document.clone(),
        ViewId("map".into()),
        WidthProfile::default(),
    )?;
    let delay = opened
        .state
        .activity_due_in_ms
        .context("missing pending steering")?;
    tokio::time::advance(std::time::Duration::from_millis(delay + 1)).await;
    let revision = opened.transcript.revision;
    let before = SessionTimeline::lock(&state.view.timeline)?
        .sync(&document, revision)?
        .status
        .context("missing steering row")?;
    assert!(
        before.block.iter().any(|block| block
            .text
            .wire_rows()
            .iter()
            .any(|row| row.contains(text)))
    );

    let mut input = ProviderInput::from_user_text("Finish the map");
    input.set_restarted_steering(vec![("flowers".into(), text.into())]);
    let staged = crate::session::exchange::start::stage_turn(&mut state,
        "Finish the map",
        PromptMode::Chat,
        TurnTarget::Resume(&turn.scope.exchange_id),
        input,
        None,
    )?;
    let exchange = crate::session::exchange::open_exchange::live_exchange(&state, staged.exchange_id.as_str())?
        .context("staged exchange")?;
    assert!(exchange.pending_status_inputs().next().is_none());
    let after = SessionTimeline::lock(&state.view.timeline)?
        .sync(&document, revision)?
        .status
        .context("steering row was not removed")?;
    assert!(
        !after.block.iter().any(|block| block
            .text
            .wire_rows()
            .iter()
            .any(|row| row.contains(text)))
    );
    Ok(())
}

fn latest_transcript_status(updates: &[EditorUpdate]) -> Result<SessionPhase> {
    // The local driver can deliver a new update before forwarding earlier buffered events.
    updates
        .iter()
        .filter_map(|update| match update {
            EditorUpdate::Document(change) => Some((change.revision, change.status()?)),
            _ => None,
        })
        .reduce(|latest, next| if next.0 > latest.0 { next } else { latest })
        .map(|(_, status)| status.clone())
        .context("missing published transcript status")
}
