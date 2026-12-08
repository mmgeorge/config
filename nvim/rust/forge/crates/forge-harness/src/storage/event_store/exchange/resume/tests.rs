use std::sync::Arc;

use crate::{
    exchange::InputConsumption,
    provider::{
        ProviderCatalogRequest, ProviderInput, ThreadOwner, TurnAddress,
        session_execution::AcceptedInputDelivery, submission::SubmissionStore,
    },
    session::SessionStore,
    storage::test::{running_exchange, session},
    trace::TraceStore,
};
use forge_provider_api::{
    InvocationScope, ItemEvent, ItemId, ItemStart, ProviderEvent, TurnEvent, UserMessageStart,
    turn::{TurnOutcome, TurnStarted},
};

use super::super::super::{
    admission,
    admitted_input::AdmittedTurnInput,
    steering::AcceptedPrompt,
    turn::{TurnFinish, TurnTiming},
};
use super::*;

#[test]
fn parked_exchange_adopts_the_unsent_prompt_and_its_attachment() -> Result<()> {
    use crate::input::{
        InputDraft, InputIntent, InputMessage, InputPurpose, InputSnapshot, SteeringTransfer,
    };

    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("session", "workspace"))?;
    let mut exchange = running_exchange("adoption");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let file = directory.path().join("settings.txt");
    std::fs::write(&file, "keep this setting")?;
    let selection = file.clone();
    let text = "Use these settings".to_owned();
    let mut message = InputMessage::queued(InputDraft {
        id: "queued-steering".into(),
        text: text.clone(),
        purpose: InputPurpose::User,
        attachments: vec![serde_json::to_value(&selection)?],
        config: None,
        intent: InputIntent::Auto,
    });
    let snapshot = InputSnapshot::default();
    let prompt_id;
    {
        let transaction = store.connection.transaction()?;
        let turn_id = admission::allocate_turn(
            &transaction,
            &exchange.session_id,
            &exchange.id.as_str().into(),
            "mock",
            None,
            30,
            &AdmittedTurnInput::new(
                ProviderInput::from_user_text(&exchange.prompt),
                Vec::new(),
                Vec::new(),
            ),
        )?;
        let turn = TurnOwner {
            session_id: &exchange.session_id,
            exchange_id: &exchange.id,
            turn_id: turn_id.as_str(),
        };
        turn.observe_timing(
            &transaction,
            30,
            TurnTiming {
                native_started_at_ms: Some(30),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        prompt_id = crate::storage::authored_insert(
            &transaction,
            &crate::provider::SessionId::from(exchange.session_id.as_str()),
            directory.path(),
            &crate::attachment::PromptDraft {
                text: text.clone(),
                attachments: vec![selection.clone()],
            },
            crate::storage::RecallEligibility::Submitted,
        )?;
        transaction.commit()?;
    }
    message.bind_prompt(prompt_id);
    let mut exchange = store
        .load_exchange(&exchange.id)?
        .context("running exchange")?;
    let previous_clock = exchange.clock;
    exchange.pause_for_restart(35)?;
    store.save_event_restart_pause(&exchange, previous_clock, 35)?;

    assert!(store.parked_steering_predecessor_matches(&exchange)?);
    let rows = store.resolve_steering_attachments(&exchange.session_id, vec![selection])?;
    let adopted = exchange.prepare_unsent_steer(&message, rows.clone(), 36)?;
    let source_start = exchange.source_node_count();
    let removed = [(0, message)];
    let transfer = || SteeringTransfer {
        revision: snapshot.revision,
        control_revision: snapshot.control_revision,
        previous_control: None,
        message_count: 1,
        operation_id: "interrupt",
        removed: &removed,
        source_start,
    };
    store.connection.execute_batch(
        "CREATE TRIGGER refuse_adoption BEFORE INSERT ON session_event WHEN NEW.kind = 'steering_adopted'
         BEGIN SELECT RAISE(ABORT, 'adoption refused'); END;",
    )?;
    let failed = exchange
        .commit_unsent_steering(vec![adopted.clone()], |staged| {
            store.transfer_exchange_inputs(staged, transfer())
        })
        .expect_err("trigger must reject event adoption");
    assert!(format!("{failed:#}").contains("adoption refused"));
    assert!(exchange.input_node("queued-steering").is_none());
    assert_eq!(
        store.recall_event_prompt(None)?.map(|(id, _)| id),
        Some(prompt_id.get())
    );
    store
        .connection
        .execute_batch("DROP TRIGGER refuse_adoption")?;
    let stale = store
        .load_exchange(&exchange.id)?
        .context("prior parked exchange")?;
    exchange.commit_unsent_steering(vec![adopted], |staged| {
        store.transfer_exchange_inputs(staged, transfer())
    })?;
    assert!(!store.parked_steering_predecessor_matches(&stale)?);

    let mut reopened = store
        .load_exchange(&exchange.id)?
        .context("parked exchange")?;
    let adopted = reopened
        .input_node("queued-steering")
        .context("adopted steer")?;
    assert_eq!(adopted.text, text);
    assert_eq!(
        adopted.adopted_attachments.as_deref(),
        Some(rows.as_slice())
    );
    assert_eq!(adopted.submission_id, None);
    assert_eq!(adopted.consumption, InputConsumption::Unconfirmed);
    assert_eq!(
        store.recall_event_prompt(None)?.map(|(id, _)| id),
        Some(prompt_id.get())
    );

    let introduction: i64 = store.connection.query_row(
        "SELECT event_id FROM session_event WHERE kind = 'steering_adopted'",
        [],
        |row| row.get(0),
    )?;
    let before = hydrate::load_through(
        &store.connection,
        &exchange.id,
        Some(directory.path()),
        true,
        introduction - 1,
    )?
    .context("exchange before adoption")?;
    assert!(before.input_node("queued-steering").is_none());
    let submissions = SubmissionStore::open(
        directory.path(),
        Arc::new(TraceStore::open(directory.path())?),
    )?;
    let mut input = ProviderInput::from_user_text("Resume work").with_attachments(rows.clone());
    input.set_restarted_steering(vec![("queued-steering".into(), text)]);
    let replacement = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: exchange.session_id.clone(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: ApprovalMode::Ask,
            provider_session_id: None,
        },
        input,
        forge_providers::registry::nonselectable_id().context("test provider")?,
        None,
    )?;
    let previous = ExchangeResumePredecessor::capture(
        &reopened,
        ["queued-steering"].into_iter(),
        replacement.receipt_id(),
    );
    reopened.bind_restarted_steering("queued-steering", replacement.receipt_id().clone())?;
    reopened.resume(38)?;
    store.save_resumed_exchange(&reopened, &previous)?;
    let address = {
        let transaction = store.connection.transaction()?;
        let input = replacement.record()?.request.input;
        let turn_id = admission::allocate_turn(
            &transaction,
            &reopened.session_id,
            &reopened.id.as_str().into(),
            "mock",
            None,
            39,
            &AdmittedTurnInput::new(input, Vec::new(), Vec::new()),
        )?;
        let turn = TurnOwner {
            session_id: &reopened.session_id,
            exchange_id: &reopened.id,
            turn_id: turn_id.as_str(),
        };
        turn.observe_timing(
            &transaction,
            39,
            TurnTiming {
                native_started_at_ms: Some(39),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        transaction.commit()?;
        let mut address = crate::turn::test_support::address(&reopened, "replacement");
        address.scope.turn_id = turn_id.clone();
        address.turn_id = turn_id;
        address
    };
    replacement.sending(None)?;
    reopened.start_turn(address.clone(), 39)?;
    let observed = reopened.observe_provider_evidence(
        &address.scope.clone().into(),
        &ProviderEvent::Item {
            thread_id: address.thread_id,
            turn_id: address.turn_id,
            item_id: ItemId::new("echo")?,
            event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: replacement.record()?.request.input.text(),
                submission_id: Some(replacement.receipt_id().clone()),
            })),
        },
        40,
        Vec::new(),
    )?;
    assert!(
        store.save_addressed_native_input(
            &reopened,
            observed
                .message
                .as_ref()
                .zip(observed.native_input.as_ref())
        )?
    );
    let reopened = store
        .load_exchange(&exchange.id)?
        .context("resumed exchange")?;
    let adopted = reopened
        .input_node("queued-steering")
        .context("consumed adoption")?;
    assert_eq!(adopted.consumption, InputConsumption::Consumed);
    assert_eq!(
        adopted.adopted_attachments.as_deref(),
        Some(rows.as_slice())
    );
    assert!(adopted.submission_id.is_none());
    let rows = super::super::super::activity::exchange(
        &store.connection,
        admission::row_id(&exchange.id)?,
    )?;
    let row = rows
        .iter()
        .find(|row| row.position.introduction_id() == introduction)
        .context("original adopted steer display row")?;
    let super::super::super::activity::Activity::Steer(steer) = &row.activity else {
        anyhow::bail!("adopted input has the wrong display row kind");
    };
    assert!(!steer.unconfirmed);
    Ok(())
}

#[test]
fn resume_persists_the_carried_steers_until_the_exact_replacement_consumes_them() -> Result<()> {
    verify_restarted_steering_confirmation(false)
}

#[test]
fn replacement_start_confirms_the_existing_steer_rows_without_an_echo() -> Result<()> {
    verify_restarted_steering_confirmation(true)
}

fn verify_restarted_steering_confirmation(confirm_on_start: bool) -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("session", "workspace"))?;
    let mut exchange = running_exchange("restart");
    store.save_allocated_exchange_opening(&mut exchange, None, None)?;
    let owner = ExchangeOwner {
        session_id: &exchange.session_id,
        exchange_id: &exchange.id,
    };
    let scope = InvocationScope {
        thread_id: ThreadOwner::root(owner.session_id).thread_id(),
        exchange_id: owner.exchange_id.into(),
        turn_id: forge_provider_api::TurnId::new("1")?,
    };
    let turn = TurnOwner {
        session_id: owner.session_id,
        exchange_id: owner.exchange_id,
        turn_id: scope.turn_id.as_str(),
    };
    let steers = [
        (
            "carried-steer",
            "original-steering",
            "Keep this requirement",
        ),
        (
            "carried-follow-up",
            "follow-up-steering",
            "Preserve the example",
        ),
    ];
    {
        let transaction = store.connection.transaction()?;
        turn.request(&transaction, 2)?;
        turn.observe_timing(
            &transaction,
            2,
            TurnTiming {
                native_started_at_ms: Some(2),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
        for (id, _, text) in steers {
            let admission = crate::storage::event_store::admitted_input::admit_steering(
                &transaction,
                &scope,
                id,
                3,
                &ProviderInput::from_user_text(text),
            )?;
            AcceptedPrompt {
                input: crate::storage::event_store::steering::InputObservation {
                    turn,
                    input_id: id,
                    steer_admission_event_id: Some(admission),
                },
                delivery: AcceptedInputDelivery::Steering,
            }
            .retain(&transaction, 3)?;
        }
        let active = hydrate::load(&transaction, owner.exchange_id, None, true)?
            .context("active exchange disappeared")?;
        assert_eq!(active.awaiting_inputs().count(), steers.len());
        for (id, _, _) in steers {
            let pending = active
                .input_node(id)
                .context("accepted steer disappeared")?;
            assert_eq!(
                pending.consumption,
                InputConsumption::AwaitingConsumption {
                    invocation: scope.clone(),
                }
            );
        }
        turn.finish(
            &transaction,
            4,
            &TurnFinish {
                outcome: TurnOutcome::Interrupted,
                checkpoint_id: None,
                observed_duration_ms: None,
                reported_duration_ms: None,
                cause: None,
            },
        )?;
        transaction.commit()?;
    }

    exchange = store
        .load_exchange(&exchange.id)?
        .context("test exchange disappeared")?;
    let submissions = SubmissionStore::open(root.path(), Arc::new(TraceStore::open(root.path())?))?;
    let mut input = ProviderInput::from_user_text("Resume the work");
    input.set_restarted_steering(
        steers
            .into_iter()
            .map(|(id, _, text)| (id.to_owned(), text.to_owned()))
            .collect(),
    );
    let replacement = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: exchange.session_id.clone(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: ApprovalMode::Ask,
            provider_session_id: None,
        },
        input,
        forge_providers::registry::nonselectable_id().context("test provider is unavailable")?,
        None,
    )?;
    let previous = ExchangeResumePredecessor::capture(
        &exchange,
        steers.into_iter().map(|(id, _, _)| id),
        replacement.receipt_id(),
    );
    let previous_clock = exchange.clock;
    exchange.approval_mode = Some(ApprovalMode::Ask);
    for (id, _, _) in steers {
        exchange.bind_restarted_steering(id, replacement.receipt_id().clone())?;
    }
    exchange.resume(5)?;
    store.connection().execute_batch(
        "CREATE TEMP TRIGGER refuse_restart BEFORE INSERT ON session_event
         WHEN NEW.kind = 'exchange_resumed'
         BEGIN SELECT RAISE(ABORT, 'restart refused'); END;",
    )?;
    let error = store
        .save_resumed_exchange(&exchange, &previous)
        .expect_err("a refused durable restart must roll back the resume");
    assert!(format!("{error:#}").contains("restart refused"));
    let unchanged = store
        .load_exchange(&exchange.id)?
        .context("original exchange disappeared")?;
    assert_eq!(unchanged.clock, previous_clock);
    for (id, _, _) in steers {
        let steer = unchanged
            .input_node(id)
            .context("carried steer disappeared")?;
        assert!(steer.restarted_submission.is_none());
    }
    store
        .connection()
        .execute_batch("DROP TRIGGER refuse_restart")?;
    store.save_resumed_exchange(&exchange, &previous)?;

    let retained = store
        .load_exchange(&exchange.id)?
        .context("resumed exchange disappeared")?;
    assert_eq!(retained.approval_mode, exchange.approval_mode);
    for (id, _, _) in steers {
        let carried = retained
            .input_node(id)
            .context("carried steer disappeared")?;
        assert!(carried.restarted_submission.is_none());
        assert_eq!(carried.consumption, InputConsumption::Unconfirmed);
    }
    let exchange_id = exchange.id.clone();
    let session_id = exchange.session_id.clone();
    let mut recovered = exchange;

    let mut request = replacement.record()?.request;
    request.submission = Some(replacement.clone());
    let provider = forge_providers::registry::nonselectable_id().context("test provider")?;
    let resumed = store.admit_provider_scope(
        &request,
        provider.as_str(),
        exchange_id.as_str().into(),
        None,
        6,
    )?;
    let resumed_turn = TurnOwner {
        session_id: &session_id,
        exchange_id: &exchange_id,
        turn_id: resumed.turn_id.as_str(),
    };
    let transaction = store.connection.transaction()?;
    if !confirm_on_start {
        resumed_turn.observe_timing(
            &transaction,
            6,
            TurnTiming {
                native_started_at_ms: Some(6),
                observed_duration_ms: None,
                access_label: None,
            },
        )?;
    }
    transaction.commit()?;
    replacement.sending(None)?;
    let record = replacement.record()?;
    let address = TurnAddress {
        scope: resumed.clone(),
        thread_id: resumed.thread_id.clone(),
        turn_id: resumed.turn_id.clone(),
    };
    if confirm_on_start {
        let start = recovered
            .observe_provider_evidence(
                &resumed.clone().into(),
                &ProviderEvent::Turn {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    event: TurnEvent::Started(TurnStarted::new(6)),
                },
                6,
                Vec::new(),
            )?
            .turn_start
            .context("replacement did not start")?;
        assert_eq!(
            store.save_root_native_turn_start(&mut recovered, &start, None)?,
            (true, true)
        );
        let saved = store
            .load_exchange(&exchange_id)?
            .context("replacement exchange disappeared")?;
        for retained in [&recovered, &saved] {
            assert!(retained.turn_by_address(&address).is_some());
            assert_eq!(retained.input_nodes().count(), steers.len());
            for (id, _, _) in steers {
                let prompt = retained
                    .input_node(id)
                    .context("carried steer lost its row")?;
                assert_eq!(prompt.consumption, InputConsumption::Consumed);
                assert!(prompt.restarted_submission.is_none());
            }
        }
        return Ok(());
    }
    recovered.start_turn(address.clone(), 6)?;
    let echo_id = ItemId::new("replacement-echo")?;
    let observed = recovered.observe_provider_evidence(
        &resumed.clone().into(),
        &ProviderEvent::Item {
            thread_id: resumed.thread_id.clone(),
            turn_id: resumed.turn_id.clone(),
            item_id: echo_id.clone(),
            event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                text: record.request.input.text(),
                submission_id: Some(replacement.receipt_id().clone()),
            })),
        },
        7,
        Vec::new(),
    )?;
    let edit = observed
        .native_input
        .as_ref()
        .context("replacement echo has no input edit")?;
    assert_eq!(edit.restarted.len(), steers.len());
    assert!(steers.into_iter().all(|(id, _, _)| {
        edit.restarted
            .iter()
            .any(|restarted| restarted.as_str() == id)
    }));
    {
        let transaction = store.connection.transaction()?;
        assert!(
            SqliteStore::consume_event_restarted_steering(
                &transaction,
                &recovered,
                &scope,
                &record,
                &edit.restarted,
                7,
            )
            .is_err()
        );
    }
    let echo = observed.message.as_ref().zip(Some(edit));
    store.connection().execute_batch(
        "CREATE TEMP TRIGGER refuse_second_restart_consumption BEFORE INSERT ON session_event
         WHEN NEW.kind = 'steering_restart_consumed' AND EXISTS (
            SELECT 1 FROM session_event WHERE session_id = NEW.session_id
              AND exchange_id = NEW.exchange_id AND turn_id = NEW.turn_id AND kind = NEW.kind
         )
         BEGIN SELECT RAISE(ABORT, 'second restart consumption refused'); END;",
    )?;
    let error = store
        .save_addressed_native_input(&recovered, echo)
        .expect_err("a refused carried steer must roll back the whole native echo");
    assert!(format!("{error:#}").contains("second restart consumption refused"));
    let unchanged = store
        .load_exchange(&exchange_id)?
        .context("original carried steers disappeared")?;
    assert!(
        unchanged
            .turn_by_address(&address)
            .context("replacement turn disappeared")?
            .provider_message(&echo_id)
            .is_none()
    );
    for (id, _, _) in steers {
        let steer = unchanged
            .input_node(id)
            .context("carried steer disappeared")?;
        assert!(steer.restarted_submission.is_none());
        assert_eq!(steer.consumption, InputConsumption::Unconfirmed);
    }
    store
        .connection()
        .execute_batch("DROP TRIGGER refuse_second_restart_consumption")?;
    assert!(store.save_addressed_native_input(&recovered, echo)?);
    let recovered = store
        .load_exchange(&exchange_id)?
        .context("settled exchange disappeared")?;
    for (id, _, _) in steers {
        let steer = recovered
            .input_node(id)
            .context("settled steer disappeared")?;
        assert_eq!(steer.consumption, InputConsumption::Consumed);
        assert!(steer.restarted_submission.is_none());
    }
    assert_eq!(recovered.input_nodes().count(), steers.len());
    Ok(())
}
