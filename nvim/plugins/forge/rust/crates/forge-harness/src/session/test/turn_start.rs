use super::super::{
    PlanQuestionSource, ExchangeState, ForegroundTurn, PromptMode, phase::SessionPhase,
    turn::start::TurnStart, updates,
};
use super::test_support::{fixture_state, repository};
use crate::error::{Context, Result};
use forge_protocol::{contract::SessionEventName, message::SessionEvent};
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
        let mut original = live
            .test_open_exchange("Choose a format then produce a sample", 1)
            .await?;

        live.begin_exchange_runtime(&mut original, 1)?;
        live.update_live_exchange(original.clone())?;

        let optional = live
            .observer.questions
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
            .observer.questions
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
            let questions = live.observer.questions.clone();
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
            live.set_provider_for_test(host_fixture_provider(
                &live.observer.data_root,
                live.observer.approvals.clone(),
                provider,
            ));
        }
        let (_, events) = live
            .run_interaction(
                "Explain the two formats without selecting one".into(),
                PromptMode::Chat,
                None,
            )
            .await?;
        let paused_exchange = live.current_exchange()?.with_context(|| {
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
                source: PlanQuestionSource::Interaction,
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
            live.observer.questions.apply(answer)?;
        }
        let packet = live
            .observer.questions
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
        let answer_turn = ForegroundTurn::Starting(TurnStart::begin(
            &mut live,
            packet.text,
            kind,
            sink,
        )?);
        let result = live.drive_local_foreground(answer_turn, updates).await?;
        assert!(
            result.response.is_ok(),
            "answer_before_turn_end={answer_before_turn_end}: {:?}",
            result.response.as_ref().err()
        );
        let exchanges = live
            .store
            .list_exchange(&live.info.id)?;
        assert_eq!(exchanges.len(), 1, "answer created another exchange");
        assert_eq!(exchanges[0].id, original.id);
        assert_eq!(exchanges[0].state(), ExchangeState::Complete);
        assert_eq!(exchanges[0].turn.len(), 2);
        assert!(
            live
                .observer.questions
                .snapshot()
                .questions
                .iter()
                .any(|question| question.id == optional && question.pending())
        );
        assert!(
            !live.question_discussion,
            "required continuation used the temporary Ask model"
        );
    }
    Ok(())
}

#[tokio::test]
async fn rejected_clarification_restores_the_session_model() -> Result<()> {
    use crate::session::command::{ApprovalQuestionSetId, InputSubmissionTarget};
    use crate::session::input::InputKind;

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut session = fixture_state(workspace.path(), data.path());
    let kind = InputKind::Clarification {
        target: InputSubmissionTarget::Interaction {
            id: crate::session::provider::ExchangeId::from("closed-exchange"),
            set_id: ApprovalQuestionSetId::new("planting")?,
            revision: std::num::NonZeroU32::MIN,
            question_id: "seedling".to_owned().try_into()?,
        },
    };
    let (sink, updates) = updates::channel();
    let start = TurnStart::begin(&mut session, "Which tray?".into(), kind, sink)?;
    let turn = ForegroundTurn::Starting(start);
    let Err(error) = session.drive_local_foreground(turn, updates).await else {
        crate::error::bail!("accepted a clarification for a closed exchange");
    };
    assert!(
        error.display_message().contains("selected question exchange is no longer active"),
        "{error:#}"
    );
    assert!(!session.question_discussion);
    assert!(session.question_model.is_none());
    Ok(())
}

/// Preserve the author's question once across clarification and a configuration restart.
#[tokio::test]
async fn configuration_restart_reuses_the_original_clarification() -> Result<()> {
    use crate::session::command::{ApprovalQuestionSetId, InputSubmissionTarget};
    use crate::session::input::InputKind;
    use crate::session::planning::{PlanElicitation, PlanQuestion, PlanQuestionSet};
    use crate::session::provider_settings::SelectedContinuation;

    let workspace = repository();
    let data = tempfile::tempdir()?;
    let mut state = fixture_state(workspace.path(), data.path());
    let mut exchange = state.test_open_exchange("Schedule a visit", 1).await?;
    exchange.set_elicitation(Some(PlanElicitation::new(PlanQuestionSet {
        id: "booking".into(),
        questions: vec![PlanQuestion {
            id: "time".into(),
            header: "Arrival".into(),
            question: "When can you arrive?".into(),
            options: Vec::new(),
            allow_freeform: true,
        }],
    })));
    exchange.set_awaiting_input(true);
    exchange.pause(2);
    state.store.save_interaction_question(&exchange, 2)?;
    let id = crate::session::provider::ExchangeId::from(exchange.id.as_str());
    state.update_live_exchange(exchange)?;
    let kind = InputKind::Clarification {
        target: InputSubmissionTarget::Interaction {
            id: id.clone(),
            set_id: ApprovalQuestionSetId::new("booking").unwrap(),
            revision: std::num::NonZeroU32::MIN,
            question_id: "time".to_owned().try_into()?,
        },
    };
    let (sink, _updates) = updates::channel();
    let text = "Which time zone?";
    let mut start = TurnStart::begin(&mut state, text.into(), kind, sink)?;
    let staged = state.prepare_selected_clarification(&mut start)?
        .context("clarification was not admitted")?;
    let mut clarification_exchange = Arc::unwrap_or_clone(staged.exchange);
    clarification_exchange.pause_for_restart(3)?;
    state.update_live_exchange(clarification_exchange)?;
    let SelectedContinuation::Staged { interaction, .. } =
        state.prepare_selected_continuation(&id, "Local time".into(), None)?
    else {
        crate::error::bail!("clarification did not resume");
    };
    let questions: Vec<_> = interaction.exchange.input_nodes()
        .filter(|input| input.intent == crate::session::InputIntent::Clarification)
        .map(|input| input.text.as_str())
        .collect();
    assert_eq!(questions, [text]);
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
    let mut exchange = state.test_open_exchange("Map the meadow", 1).await?;
    let turn = crate::history::test::allocate_fixture_turn(&state.store, &exchange, 2)?;
    exchange.start_turn(turn.clone(), 2)?;
    let text = "Mark the wildflowers";
    exchange.append_acknowledged_input(
        &turn.scope,
        Some("flowers".into()),
        Some(forge_provider_api::SubmissionId::try_from("original")?),
        crate::session::InputIntent::user_text(text.into()),
        text.into(),
        3,
    )?;
    exchange.pause_for_restart(4)?;
    state.update_live_exchange(exchange)?;
    let document = DocumentId("meadow".into());
    let opened = SessionTimeline::lock(&state.observer.timeline)?.open(
        document.clone(), ViewId("map".into()), WidthProfile::default(),
    )?;
    let delay = opened.activity_due_in_ms.context("missing pending steering")?;
    tokio::time::advance(std::time::Duration::from_millis(delay + 1)).await;
    let revision = opened.transcript.revision;
    let before = SessionTimeline::lock(&state.observer.timeline)?.sync(&document, revision)?
        .status.context("missing steering row")?;
    assert!(before.block.iter().any(|block| block.text.wire_rows().iter().any(|row| row.contains(text))));

    let mut input = ProviderInput::from_user_text("Finish the map");
    input.set_restarted_steering(vec![("flowers".into(), text.into())]);
    let staged = state.stage_turn(
        "Finish the map", PromptMode::Chat, TurnTarget::Resume(&turn.scope.exchange_id), input, None,
    )?;
    assert!(staged.exchange.pending_status_inputs().next().is_none());
    let after = SessionTimeline::lock(&state.observer.timeline)?.sync(&document, revision)?
        .status.context("steering row was not removed")?;
    assert!(!after.block.iter().any(|block| block.text.wire_rows().iter().any(|row| row.contains(text))));
    Ok(())
}

fn latest_transcript_status(events: &[SessionEvent]) -> Result<SessionPhase> {
    #[derive(serde::Deserialize)]
    struct TranscriptChange {
        revision: u64,
        status: Option<SessionPhase>,
    }

    // The local driver can deliver a new update before forwarding earlier buffered events.
    let mut latest = None;
    for event in events
        .iter()
        .filter(|event| event.event == SessionEventName::DocumentChanged.as_str())
    {
        let change: TranscriptChange = event.decode_payload()?;
        if let Some(status) = change.status
            && latest
                .as_ref()
                .is_none_or(|(revision, _)| change.revision > *revision)
        {
            latest = Some((change.revision, status));
        }
    }
    latest
        .map(|(_, status)| status)
        .context("missing published transcript status")
}
