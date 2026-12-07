use super::*;
use crate::storage::event_store::schema;
use rusqlite::Connection;

#[test]
fn legacy_generated_continuation_recovers_through_its_original_receipt() -> anyhow::Result<()> {
    use crate::input::{InputDelivery, InputDraft, InputMessage, InputPurpose};
    use crate::provider::submission::SubmissionStore;
    use crate::storage::SqliteStore;
    use std::sync::Arc;

    let mut connection = database();
    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::TraceStore::open(root.path())?),
    )?;
    let message = InputMessage::queued(InputDraft {
        id: "workflow-reservation".into(),
        text: "Continue after question".into(),
        purpose: InputPurpose::QuestionContinuation {
            exchange_id: "exchange".into(),
        },
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    });
    let transaction = connection.transaction()?;
    SqliteStore::save_event_generated_queue(
        &transaction,
        root.path(),
        "root",
        false,
        std::slice::from_ref(&message),
        None,
        &Default::default(),
    )?;
    SqliteStore::save_event_generated_queue(
        &transaction,
        root.path(),
        "root",
        false,
        &[],
        None,
        &Default::default(),
    )?;
    transaction.commit()?;
    let transaction = connection.transaction()?;
    let restored =
        SqliteStore::restore_event_generated_queue(&transaction, "root", false, 71, &submissions)?;
    assert_eq!(restored.len(), 1);
    assert_eq!(restored[0].id, message.id);
    assert_eq!(restored[0].revision, 71);
    assert_eq!(restored[0].delivery(), InputDelivery::Queued);
    assert!(
        SqliteStore::restore_event_generated_queue(&transaction, "root", true, 72, &submissions)?
            .is_empty()
    );
    assert!(
        SqliteStore::restore_event_generated_queue(&transaction, "fork", false, 73, &submissions)?
            .is_empty()
    );
    let receipt = submissions.prepare_input(
        &crate::provider::ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: "root".into(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        crate::provider::ProviderInput::from_user_text(&message.text),
        forge_providers::registry::nonselectable_id().expect("fixture provider"),
        Some(message.id.clone()),
    )?;
    receipt.sending(None)?;
    let claimed = InputMessage::restore_prompt(
        message.clone().into_draft(),
        71,
        None,
        InputDelivery::Delivering,
        Some(InputRoute::Turn),
        Some(receipt.receipt_id().clone()),
        None,
    )?;
    SqliteStore::save_event_generated_queue(
        &transaction,
        root.path(),
        "root",
        false,
        &[claimed],
        None,
        &Default::default(),
    )?;
    let uncertain =
        SqliteStore::restore_event_generated_queue(&transaction, "root", false, 73, &submissions)?;
    assert_eq!(uncertain[0].delivery(), InputDelivery::Unknown);
    assert_eq!(uncertain[0].submission_id(), Some(receipt.id()));
    receipt.accepted(None)?;
    assert!(
        SqliteStore::restore_event_generated_queue(&transaction, "root", false, 74, &submissions)?
            .is_empty()
    );
    assert!(SqliteStore::has_event_generated_acceptance(
        &transaction,
        "root",
        &message.id,
        receipt.receipt_id()
    )?);
    assert_eq!(
        SqliteStore::event_generated_admissions(&transaction, "root", false)?.len(),
        1
    );
    assert!(recall(&transaction, None, 10)?.is_empty());
    transaction.commit()?;
    Ok(())
}

#[test]
fn retracted_copy_keeps_committed_source_and_only_original_is_recalled() -> anyhow::Result<()> {
    use crate::input::{InputDelivery, InputDraft, InputMessage, InputPurpose, InputSnapshot};
    use crate::provider::submission::SubmissionStore;
    use crate::storage::SqliteStore;
    use std::sync::Arc;

    let mut connection = database();
    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::TraceStore::open(root.path())?),
    )?;
    let message = InputMessage::queued(InputDraft {
        id: "authored".into(),
        text: "Keep my original prompt".into(),
        purpose: InputPurpose::User,
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    });
    let transaction = connection.transaction()?;
    for (entry, removed) in [
        (message.clone(), Default::default()),
        (
            message.retracted_copy("retracted:copy".into()),
            [message.id.as_str()].into(),
        ),
    ] {
        let snapshot = InputSnapshot {
            messages: vec![entry],
            ..Default::default()
        };
        SqliteStore::save_event_prompt_queue(
            &transaction,
            root.path(),
            "root",
            &snapshot,
            &Default::default(),
            None,
            &removed,
        )?;
    }
    transaction.commit()?;
    let transaction = connection.transaction()?;
    let restored =
        SqliteStore::load_event_prompt_queue(&transaction, root.path(), "root", 91, &submissions)?;
    assert!(restored.suspended);
    assert_eq!(restored.messages.len(), 1);
    assert_eq!(
        restored.messages[0].source_prompt(),
        Some(message.id.as_str())
    );
    assert_eq!(restored.messages[0].delivery(), InputDelivery::Failed);
    let entries = recall(&transaction, None, 10)?;
    assert_eq!(entries.len(), 1);
    assert_eq!(entries[0].id.as_str(), message.id);
    transaction.commit()?;
    Ok(())
}

#[test]
fn event_attachment_round_trip_shares_bytes_and_recalls_without_opening_them() -> anyhow::Result<()>
{
    use crate::attachment::{Attachment, PromptDraft};
    use crate::input::{InputDraft, InputMessage, InputPurpose, InputSnapshot};
    use crate::storage::SqliteStore;
    use forge_provider_api::input::ImageAttachmentDelivery;

    let directory = tempfile::tempdir()?;
    let root = directory.path().join("state-root");
    let first_file = directory.path().join("first.png");
    let second_file = directory.path().join("second.png");
    let image = b"\x89PNG\r\n\x1a\n";
    std::fs::write(&first_file, image)?;
    std::fs::write(&second_file, image)?;
    let mut store = SqliteStore::open_event_history(&root)?;
    store.connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('first', '/workspace', 'first', '{}', 'mock', '{}', 0, 1, 1),
                ('second', '/workspace', 'second', '{}', 'mock', '{}', 0, 1, 1)",
    )?;
    let objects = store.objects.clone();
    let first = Attachment::import_in(&objects, &first_file)?;
    let second = Attachment::import_in(&objects, &second_file)?;
    assert_eq!(first.object_id(), second.object_id());
    let first_selection = first.selection(1)?;
    let mut second_selection = second.selection(2)?;
    second_selection.start = first_selection.label.len() + 1;
    second_selection.end = second_selection.start + second_selection.label.len();
    let draft = PromptDraft {
        text: format!("{} {}", first_selection.label, second_selection.label),
        attachments: vec![first_selection, second_selection],
    };
    let resolved = store.resolve_steering_attachments(draft.attachments.clone())?;
    assert_eq!(
        resolved[0]
            .prepare(ImageAttachmentDelivery::Inline)?
            .media_type,
        "image/png"
    );
    let message = InputMessage::queued(InputDraft {
        id: "stable-file-prompt".into(),
        text: draft.text.clone(),
        purpose: InputPurpose::User,
        attachments: draft
            .attachments
            .iter()
            .map(serde_json::to_value)
            .collect::<serde_json::Result<_>>()?,
        config: None,
        intent: InputIntent::Auto,
    });
    let snapshot = InputSnapshot {
        messages: vec![message.clone()],
        ..Default::default()
    };
    let transaction = store.connection.transaction()?;
    SqliteStore::save_event_prompt_queue(
        &transaction,
        &root,
        "first",
        &snapshot,
        &Default::default(),
        None,
        &Default::default(),
    )?;
    let counts: (i64, i64) = transaction.query_row(
        "SELECT (SELECT count(*) FROM artifact), (SELECT count(*) FROM artifact_reference)",
        [],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert_eq!(counts, (1, 2));
    transaction.commit()?;
    store.record_prompt_history(
        "second",
        &PromptDraft {
            text: "/local".into(),
            attachments: Vec::new(),
        },
        2,
    )?;
    std::fs::remove_file(objects.path(first.object_id())?)?;
    let recalled = store.list_prompt_history()?;
    assert_eq!(recalled[0].text, "/local");
    assert_eq!(recalled[1], draft);
    assert!(SqliteStore::event_prompt_is_replay(
        &store.connection,
        &root,
        "first",
        &message
    )?);
    assert!(
        resolved[0]
            .prepare(ImageAttachmentDelivery::Inline)
            .is_err()
    );
    Ok(())
}

#[test]
fn canonical_acceptance_waits_for_consumption_and_reuses_the_native_receipt() -> anyhow::Result<()>
{
    use std::sync::Arc;

    use crate::provider::submission::SubmissionStore;
    use crate::provider::{ProviderCatalogRequest, ProviderInput, ThreadOwner};
    use crate::storage::SqliteStore;
    use crate::storage::event_store::turn::TurnOwner;

    let mut connection = database();
    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::TraceStore::open(root.path())?),
    )?;
    let session = SessionId::from("root");
    let exchange = ExchangeId::from("exchange");
    let id = InputId::new("confirmed-input")?;
    let scope =
        forge_provider_api::InvocationScope::new(ThreadOwner::root("root"), exchange.clone());
    let wrong_turn =
        forge_provider_api::InvocationScope::new(ThreadOwner::root("root"), exchange.clone());
    let receipt = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: session.as_str().to_owned(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::from_user_text("steering text"),
        forge_providers::registry::nonselectable_id().expect("fixture provider"),
        Some(id.as_str().to_owned()),
    )?;
    receipt.bind_steering_scope(receipt.record()?.attempt_id, scope.clone())?;
    receipt.sending(None)?;
    receipt.accepted(None)?;
    let record = receipt.record()?;
    let transaction = connection.transaction()?;
    let key = PromptKey {
        session_id: &session,
        id: &id,
    };
    let authored = Draft {
        text: "steering text".into(),
        attachments: Vec::new(),
    };
    key.admit(
        &transaction,
        &authored,
        Some(Admission {
            intent: InputIntent::Auto,
            ordinal: 0,
            submission: &Submission::default(),
            delivery_attachments: None,
        }),
    )?;
    key.transition(
        &transaction,
        Transition::Send {
            exchange_id: &exchange,
            delivery: Delivery {
                route: InputRoute::Steering,
                receipt: Some(receipt.receipt_id().clone()),
            },
        },
    )?;
    for invocation in [&scope, &wrong_turn] {
        TurnOwner {
            session_id: session.as_str(),
            exchange_id: exchange.as_str(),
            turn_id: invocation.turn_id.as_str(),
        }
        .request(&transaction, 1)?;
    }
    assert!(
        SqliteStore::retain_event_prompt_acceptance(
            &transaction,
            &wrong_turn,
            &record,
            &id,
            true,
            2,
        )
        .is_err()
    );
    assert_eq!(key.get(&transaction)?.unwrap().state, State::Sending);
    SqliteStore::retain_event_prompt_acceptance(&transaction, &scope, &record, &id, false, 3)?;
    assert!(SqliteStore::has_event_prompt_acceptance(
        &transaction,
        session.as_str(),
        exchange.as_str(),
        id.as_str(),
        receipt.receipt_id(),
    )?);
    assert!(restore_queue(&transaction, &session)?.is_empty());
    let confirmed_count = || {
        transaction.query_row(
            "SELECT count(*) FROM session_event WHERE kind = 'steering_confirmed'",
            [],
            |row| row.get::<_, i64>(0),
        )
    };
    assert_eq!(confirmed_count()?, 0);
    assert_eq!(
        SqliteStore::event_prompt_consumption(&transaction, &scope, &id, receipt.receipt_id())?,
        Some(crate::exchange::InputConsumption::AwaitingConsumption {
            invocation: scope.clone()
        }),
    );
    SqliteStore::retain_event_prompt_acceptance(&transaction, &scope, &record, &id, true, 4)?;
    SqliteStore::retain_event_prompt_acceptance(&transaction, &scope, &record, &id, true, 5)?;
    assert_eq!(confirmed_count()?, 1);
    assert_eq!(
        SqliteStore::event_prompt_consumption(&transaction, &scope, &id, receipt.receipt_id())?,
        Some(crate::exchange::InputConsumption::Consumed),
    );
    transaction.commit()?;
    Ok(())
}

#[test]
fn indexed_acceptance_commits_prompt_and_child_wait_release_together() -> anyhow::Result<()> {
    use std::collections::BTreeSet;

    use crate::exchange::InputIntent;
    use crate::provider::session_execution::AcceptedInputDelivery;
    use crate::storage::SqliteStore;

    let directory = tempfile::tempdir()?;
    let (mut store, mut exchange, address, receipt) = indexed_steering(directory.path())?;
    exchange.commit_agent_wait(true, 40, |staged, previous| {
        store.save_agent_wait(staged, previous)
    })?;
    exchange.commit_question_waits(
        &BTreeSet::from(["answer".into()]),
        50,
        |staged, clock, previous, blockers| {
            store.save_question_waits(staged, clock, previous, blockers)
        },
    )?;
    let prepared = exchange.prepare_accepted_input(
        &address.scope,
        "steer".into(),
        receipt.receipt_id().clone(),
        InputIntent::user_text("follow up".into()),
        "follow up".into(),
        AcceptedInputDelivery::Steering,
        60,
    )?;
    let accept = |store: &mut SqliteStore| {
        let edit = exchange
            .accepted_input_source_edit(&prepared)
            .expect("addressed steering edit");
        store.save_addressed_input_acceptance(
            &exchange,
            &address.scope,
            receipt.receipt_id(),
            prepared.prompt(&exchange),
            edit,
            60,
        )
    };
    let reopened = crate::storage::test::event_history(directory.path())?;
    store.connection().execute_batch(
        "CREATE TEMP TRIGGER refuse_child_wait_release BEFORE INSERT ON session_event
         WHEN NEW.kind = 'exchange_wait_changed' AND NEW.item_id = 'agent_wait'
         BEGIN SELECT RAISE(ABORT,'child wait release refused'); END;",
    )?;
    let error =
        accept(&mut store).expect_err("a refused child wait release must reject acceptance");
    assert!(format!("{error:#}").contains("child wait release refused"));
    let before = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange still waiting");
    assert!(before.metrics.waiting_for_agent());
    assert!(before.metrics.awaiting_answer());
    assert!(!reopened.has_durable_input_acceptance(&exchange, "steer", receipt.receipt_id())?);

    store
        .connection()
        .execute_batch("DROP TRIGGER refuse_child_wait_release")?;
    accept(&mut store)?;
    let retained = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange after acceptance");
    assert!(!retained.metrics.waiting_for_agent());
    assert!(retained.metrics.awaiting_answer());
    assert!(reopened.has_durable_input_acceptance(&exchange, "steer", receipt.receipt_id())?);
    Ok(())
}

#[test]
fn indexed_steering_echo_keeps_native_turn_evidence() -> anyhow::Result<()> {
    use forge_provider_api::{
        ItemCompletion, ItemEvent, ItemId, ItemStart, MessageCompletion, MessageItemEvent,
        MessageOutcome, ProviderEvent, UserMessageStart,
    };

    let directory = tempfile::tempdir()?;
    let (mut store, mut exchange, address, receipt) = indexed_steering(directory.path())?;
    let item_id = ItemId::new("native-steering-echo")?;
    let event = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    };
    let observed = exchange.observe_provider_evidence(
        &address.scope.clone().into(),
        &event(ItemEvent::Started(ItemStart::UserMessage(
            UserMessageStart {
                text: "follow up".into(),
                submission_id: Some(receipt.receipt_id().clone()),
            },
        ))),
        40,
        Vec::new(),
    )?;
    let anchor = exchange
        .source_node(0)
        .expect("native echo reserves a source position");
    assert!(!exchange.displays_node(anchor));
    let reopened = crate::storage::test::event_history(directory.path())?;
    let native_edit = observed
        .message
        .as_ref()
        .zip(observed.native_input.as_ref());
    store.connection().execute_batch(
        "CREATE TEMP TRIGGER refuse_native_slot BEFORE INSERT ON session_event
         WHEN NEW.kind = 'steering_source_slot'
         BEGIN SELECT RAISE(ABORT, 'steering source slot refused'); END;",
    )?;
    let error = store
        .save_addressed_native_input(&exchange, native_edit)
        .expect_err("refusing the source slot must reject the native echo");
    assert!(format!("{error:#}").contains("steering source slot refused"));
    let unchanged = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange before native evidence");
    assert!(unchanged.turn[0].provider_message(&item_id).is_none());
    assert_eq!(unchanged.source_node_count(), 0);
    store
        .connection()
        .execute_batch("DROP TRIGGER refuse_native_slot")?;
    assert!(store.save_addressed_native_input(&exchange, native_edit)?);
    let retained = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange with native evidence");
    let message = retained.turn[0]
        .provider_message(&item_id)
        .expect("native echo in its original turn");
    assert_eq!(message.text(), "follow up");
    assert_eq!(message.submission_id(), Some(receipt.receipt_id()));
    assert!((0..retained.source_node_count()).all(|position| {
        !retained.displays_node(retained.source_node(position).expect("retained source"))
    }));

    let opening_id = reopened.connection.query_row(
        "SELECT event_id FROM session_event WHERE exchange_id = ?1 AND kind = 'exchange_opened'",
        [&exchange.id],
        |row| row.get(0),
    )?;
    let page = super::super::transcript::exchange_page(
        &reopened.connection,
        "session",
        opening_id,
        None,
        4,
    )?;
    assert!(page.display.entries.is_empty());

    let delta = exchange.observe_provider_evidence(
        &address.scope.clone().into(),
        &event(ItemEvent::Message {
            event: MessageItemEvent::Delta(" λ".into()),
        }),
        41,
        Vec::new(),
    )?;
    assert!(store.save_addressed_native_input(
        &exchange,
        delta.message.as_ref().zip(delta.native_input.as_ref()),
    )?);
    let retained = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange with appended echo");
    assert_eq!(
        retained.turn[0]
            .provider_message(&item_id)
            .expect("appended echo")
            .text(),
        "follow up λ"
    );

    let completed = exchange.observe_provider_evidence(
        &address.scope.clone().into(),
        &event(ItemEvent::Completed(ItemCompletion::UserMessage(
            MessageCompletion {
                text: "follow up ω".to_owned().into(),
                outcome: MessageOutcome::Completed,
            },
        ))),
        42,
        Vec::new(),
    )?;
    let completion_edit = completed
        .message
        .as_ref()
        .zip(completed.native_input.as_ref());
    store.connection().execute_batch(
        "CREATE TEMP TRIGGER refuse_steering_confirmation BEFORE INSERT ON session_event
         WHEN NEW.kind = 'steering_confirmed'
         BEGIN SELECT RAISE(ABORT, 'steering confirmation refused'); END;",
    )?;
    let error = store
        .save_addressed_native_input(&exchange, completion_edit)
        .expect_err("refusing consumption must reject the native completion");
    assert!(format!("{error:#}").contains("steering confirmation refused"));
    let unchanged = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange before native completion");
    let message = unchanged.turn[0]
        .provider_message(&item_id)
        .expect("the appended echo survived");
    assert_eq!(message.text(), "follow up λ");
    assert_ne!(message.state(), crate::turn::MessageState::Completed);
    assert!(!reopened.has_durable_input_acceptance(&exchange, "steer", receipt.receipt_id())?);
    store
        .connection()
        .execute_batch("DROP TRIGGER refuse_steering_confirmation")?;
    assert!(store.save_addressed_native_input(&exchange, completion_edit)?);
    let retained = reopened
        .load_exchange(&exchange.id)?
        .expect("exchange with completed echo");
    let message = retained.turn[0]
        .provider_message(&item_id)
        .expect("completed echo");
    assert_eq!(message.text(), "follow up ω");
    assert_eq!(message.submission_id(), Some(receipt.receipt_id()));
    assert_eq!(message.state(), crate::turn::MessageState::Completed);
    let page = super::super::transcript::exchange_page(
        &reopened.connection,
        "session",
        opening_id,
        None,
        4,
    )?;
    assert_eq!(page.display.entries.len(), 1);
    assert_eq!(
        page.display.entries[0].introduction.kind,
        super::super::transcript::EventKind::SteeringConfirmed
    );
    Ok(())
}

fn indexed_steering(
    root: &std::path::Path,
) -> anyhow::Result<(
    crate::storage::SqliteStore,
    crate::exchange::Exchange,
    crate::provider::TurnAddress,
    std::sync::Arc<crate::provider::submission::Submission>,
)> {
    use std::sync::Arc;

    use crate::provider::{ProviderCatalogRequest, ProviderInput, submission::SubmissionStore};
    use crate::session::SessionStore;
    use crate::storage::test::{event_history, running_exchange, seed_event_turn_request, session};
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let mut store = event_history(root)?;
    store.save_session(&session("session", "."))?;
    let mut exchange = running_exchange("steering");
    store.save_event_exchange_opening(&exchange)?;
    let address = crate::turn::test_support::address(&exchange, "turn");
    seed_event_turn_request(&store, &address.scope, 30)?;
    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(30)),
    };
    let start = exchange
        .observe_provider_evidence(&address.scope.clone().into(), &event, 30, Vec::new())?
        .turn_start
        .expect("admitted native start");
    assert!(store.save_native_turn_start(&exchange, &start)?);

    let submissions = SubmissionStore::open(root, Arc::new(crate::trace::TraceStore::open(root)?))?;
    let receipt = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: exchange.session_id.clone(),
            workspace: ".".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::from_user_text("follow up"),
        forge_providers::registry::nonselectable_id().expect("fixture provider"),
        Some("steer".into()),
    )?;
    receipt.bind_steering_scope(receipt.record()?.attempt_id, address.scope.clone())?;
    let transaction = store.connection.transaction()?;
    let key = PromptKey {
        session_id: &SessionId::from("session"),
        id: &InputId::new("steer")?,
    };
    key.admit(
        &transaction,
        &Draft {
            text: "follow up".into(),
            attachments: Vec::new(),
        },
        Some(Admission {
            intent: InputIntent::Auto,
            ordinal: 0,
            submission: &Submission::default(),
            delivery_attachments: None,
        }),
    )?;
    key.transition(
        &transaction,
        Transition::Send {
            exchange_id: &address.scope.exchange_id,
            delivery: Delivery {
                route: InputRoute::Steering,
                receipt: Some(receipt.receipt_id().clone()),
            },
        },
    )?;
    transaction.commit()?;
    receipt.sending(None)?;
    receipt.accepted(None)?;
    Ok((store, exchange, address, receipt))
}

#[test]
fn indexed_recovery_settles_steering_before_finalization() -> anyhow::Result<()> {
    use crate::exchange::{ExchangeState, InputConsumption, InputIntent};
    use crate::provider::session_execution::AcceptedInputDelivery;
    use crate::question::{QuestionContent, QuestionDelivery, QuestionId, QuestionRequirement};
    use crate::storage::event_questions;

    for waiting in [false, true] {
        let directory = tempfile::tempdir()?;
        let (mut store, exchange, address, receipt) = indexed_steering(directory.path())?;
        store.lock_session(&exchange.session_id, "replacement")?;
        let prepared = exchange.prepare_accepted_input(
            &address.scope,
            "steer".into(),
            receipt.receipt_id().clone(),
            InputIntent::user_text("follow up".into()),
            "follow up".into(),
            AcceptedInputDelivery::Steering,
            40,
        )?;
        store.save_indexed_input_acceptance(
            &exchange,
            &address.scope,
            receipt.receipt_id(),
            prepared.prompt(&exchange),
            40,
        )?;
        let before = store
            .load_exchange(&exchange.id)?
            .expect("accepted steer owner");
        assert_eq!(before.awaiting_inputs().count(), 1);
        if waiting {
            let transaction = store.connection.transaction()?;
            event_questions::open(
                &transaction,
                &exchange.session_id,
                &exchange.id,
                &QuestionId::try_from("required-question".to_owned())?,
                &event_questions::Opening {
                    task_id: None,
                    phase: None,
                    requirement: QuestionRequirement::Required,
                    delivery: QuestionDelivery::Message,
                    content: QuestionContent {
                        revision: 1,
                        header: "Scope".into(),
                        question: "Which part?".into(),
                        options: Vec::new(),
                    },
                },
                41,
            )?;
            transaction.commit()?;
        }

        for _ in 0..2 {
            store.interrupt_detached_execution(&exchange.session_id)?;
            let recovered = store
                .load_exchange(&exchange.id)?
                .expect("recovered steer owner");
            let state = if waiting {
                ExchangeState::Running
            } else {
                ExchangeState::Finalizing
            };
            assert_eq!(recovered.state(), state);
            assert_eq!(recovered.awaiting_input(), waiting);
            assert_eq!(recovered.awaiting_inputs().count(), 0);
            let mut inputs = recovered.input_nodes();
            let steer = inputs.next().expect("recovery retains the original steer");
            assert!(inputs.next().is_none());
            assert_eq!(steer.id, "steer");
            assert_eq!(steer.text, "follow up");
            assert_eq!(steer.submission_id.as_ref(), Some(receipt.receipt_id()));
            assert_eq!(steer.consumption, InputConsumption::Unconfirmed);
        }
    }
    Ok(())
}

#[test]
fn recovered_accepted_steer_stays_visible_without_a_consumption_report() -> anyhow::Result<()> {
    use std::sync::Arc;

    use crate::exchange::{ExchangeState, InputConsumption};
    use crate::provider::submission::SubmissionStore;
    use crate::provider::{ProviderCatalogRequest, ProviderInput, ThreadOwner};
    use crate::storage::SqliteStore;
    use crate::storage::event_store::{
        exchange::{ExchangeOwner, Opening, OpeningInput, OpeningText, hydrate},
        transcript::{self, EventKind},
        turn::{InterruptionCause, TurnFinish, TurnOwner, TurnTiming},
    };

    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::TraceStore::open(root.path())?),
    )?;
    let session = SessionId::from("root");
    let exchange = ExchangeId::from("accepted-work");
    let id = InputId::new("accepted-steer")?;
    let scope =
        forge_provider_api::InvocationScope::new(ThreadOwner::root("root"), exchange.clone());
    let text = "Keep the steer the provider accepted";
    let receipt = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: session.as_str().to_owned(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::from_user_text(text),
        forge_providers::registry::nonselectable_id().expect("fixture provider"),
        Some(id.as_str().to_owned()),
    )?;
    receipt.bind_steering_scope(receipt.record()?.attempt_id, scope.clone())?;
    let mut connection = database();
    let transaction = connection.transaction()?;
    let opening = ExchangeOwner {
        session_id: session.as_str(),
        exchange_id: exchange.as_str(),
    }
    .open_with_prompt(
        &transaction,
        1,
        &Opening {
            ordinal: 1,
            state: ExchangeState::Running,
            prompt_id: None,
            approval_mode: None,
            access_label: None,
            input: OpeningInput::UserText,
        },
        Some(OpeningText::Dispatched("Open the turn")),
    )?;
    let turn = TurnOwner {
        session_id: session.as_str(),
        exchange_id: exchange.as_str(),
        turn_id: scope.turn_id.as_str(),
    };
    turn.request(&transaction, 2)?;
    turn.observe_timing(
        &transaction,
        3,
        TurnTiming {
            native_started_at_ms: Some(3),
            observed_duration_ms: None,
            access_label: None,
        },
    )?;
    let key = PromptKey {
        session_id: &session,
        id: &id,
    };
    key.admit(
        &transaction,
        &Draft {
            text: text.into(),
            attachments: Vec::new(),
        },
        Some(Admission {
            intent: InputIntent::Auto,
            ordinal: 0,
            submission: &Submission::default(),
            delivery_attachments: None,
        }),
    )?;
    key.transition(
        &transaction,
        Transition::Send {
            exchange_id: &exchange,
            delivery: Delivery {
                route: InputRoute::Steering,
                receipt: Some(receipt.receipt_id().clone()),
            },
        },
    )?;
    transaction.commit()?;
    receipt.sending(None)?;
    receipt.accepted(None)?;

    let transaction = connection.transaction()?;
    turn.finish(
        &transaction,
        4,
        &TurnFinish {
            outcome: forge_provider_api::turn::TurnOutcome::Interrupted,
            checkpoint_id: None,
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: Some(InterruptionCause::OwnerLost),
        },
    )?;
    let restored = SqliteStore::load_event_prompt_queue(
        &transaction,
        root.path(),
        session.as_str(),
        17,
        &submissions,
    )?;
    assert!(restored.messages.is_empty());
    assert_eq!(key.get(&transaction)?.unwrap().state, State::Accepted);
    transaction.commit()?;

    let reopened = hydrate::load(&connection, exchange.as_str(), None, true)?.unwrap();
    let steers: Vec<_> = reopened
        .input_nodes()
        .filter(|input| input.submission_id.as_ref() == Some(receipt.receipt_id()))
        .collect();
    let [steer] = steers.as_slice() else {
        anyhow::bail!("the original exchange should retain the accepted steer once");
    };
    assert_eq!(steer.id, id.as_str());
    assert_eq!(steer.text, text);
    assert_eq!(steer.consumption, InputConsumption::Unconfirmed);

    let page = transcript::exchange_page(&connection, session.as_str(), opening, None, 5)?;
    let [visible] = page.display.entries.as_slice() else {
        anyhow::bail!("the indexed transcript should display one unconfirmed steer");
    };
    assert_eq!(visible.introduction.kind, EventKind::SteeringUnconfirmed);
    assert_eq!(
        visible.introduction.stream_id.as_deref(),
        Some(key.get(&connection)?.unwrap().body_stream_id.as_str())
    );
    let visible_at = visible.introduction.event_id;
    let transaction = connection.transaction()?;
    transaction.execute(
        "UPDATE session SET fork_event_id = ?1 WHERE id = 'fork'",
        [visible_at],
    )?;
    SqliteStore::retain_event_prompt_acceptance(
        &transaction,
        &scope,
        &receipt.record()?,
        &id,
        true,
        5,
    )?;
    transaction.commit()?;

    for (viewer, expected) in [
        ("root", EventKind::SteeringConfirmed),
        ("fork", EventKind::SteeringUnconfirmed),
    ] {
        let page = transcript::exchange_page(&connection, viewer, opening, None, 5)?;
        let [visible] = page.display.entries.as_slice() else {
            anyhow::bail!("a viewer should display the receipt once");
        };
        assert_eq!(visible.introduction.kind, expected);
    }
    Ok(())
}

#[test]
fn prepared_prompt_receipt_keeps_the_prompt_queued_until_turn_admission() -> anyhow::Result<()> {
    use crate::input::{
        InputDelivery, InputDraft, InputMessage, InputPurpose, InputRoute, InputSnapshot,
    };
    use crate::provider::{ProviderCatalogRequest, ProviderInput, submission::SubmissionStore};
    use crate::storage::SqliteStore;
    use std::sync::Arc;

    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(
        root.path(),
        Arc::new(crate::trace::TraceStore::open(root.path())?),
    )?;
    let session = SessionId::from("root");
    let id = InputId::new("opening-prompt")?;
    let draft = InputDraft {
        id: id.as_str().into(),
        text: "user prompt".into(),
        purpose: InputPurpose::User,
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    };
    let receipt = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: session.as_str().into(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        ProviderInput::from_user_text(&draft.text),
        forge_providers::registry::nonselectable_id().expect("fixture provider"),
        Some(draft.id.clone()),
    )?;
    let mut connection = database();
    let transaction = connection.transaction()?;
    let mut snapshot = InputSnapshot {
        messages: vec![InputMessage::queued(draft.clone())],
        ..Default::default()
    };
    SqliteStore::save_event_prompt_queue(
        &transaction,
        root.path(),
        session.as_str(),
        &snapshot,
        &Default::default(),
        None,
        &Default::default(),
    )?;
    snapshot.messages[0] = InputMessage::restore_prompt(
        draft,
        1,
        None,
        InputDelivery::Delivering,
        Some(InputRoute::Turn),
        Some(receipt.receipt_id().clone()),
        None,
    )?;
    SqliteStore::save_event_prompt_queue(
        &transaction,
        root.path(),
        session.as_str(),
        &snapshot,
        &Default::default(),
        None,
        &Default::default(),
    )?;
    let key = PromptKey {
        session_id: &session,
        id: &id,
    };
    let saved = key.get(&transaction)?.expect("authored prompt is retained");
    assert_eq!(saved.state, State::Queued);
    assert!(saved.exchange_id.is_none());
    assert!(saved.delivery().is_none());

    receipt.sending(None)?;
    let error = SqliteStore::save_event_prompt_queue(
        &transaction,
        root.path(),
        session.as_str(),
        &snapshot,
        &Default::default(),
        None,
        &Default::default(),
    )
    .expect_err("a dispatched prompt requires an exchange");
    assert!(
        error
            .to_string()
            .contains("dispatched prompt requires an exchange")
    );
    transaction.commit()?;
    Ok(())
}

#[test]
fn live_prompt_adapter_round_trips_queue_and_admission_on_event_schema() -> anyhow::Result<()> {
    use crate::input::{InputDraft, InputMessage, InputPurpose, InputSnapshot};
    use crate::storage::SqliteStore;

    let mut connection = database();
    connection.pragma_update(None, "user_version", 107)?;
    assert!(SqliteStore::uses_event_prompts(&connection)?);
    let mut message = InputMessage::queued(InputDraft {
        id: "live-prompt".into(),
        text: "original".into(),
        purpose: InputPurpose::User,
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    });
    let mut snapshot = InputSnapshot {
        messages: vec![message.clone()],
        ..Default::default()
    };
    let root = std::path::Path::new(".");
    let transaction = connection.transaction()?;
    assert!(!SqliteStore::event_prompt_is_replay(
        &transaction,
        root,
        "root",
        &message
    )?);
    SqliteStore::save_event_prompt_queue(
        &transaction,
        root,
        "root",
        &snapshot,
        &Default::default(),
        None,
        &Default::default(),
    )?;
    assert!(SqliteStore::event_prompt_is_replay(
        &transaction,
        root,
        "root",
        &message
    )?);
    assert!(SqliteStore::event_prompt_is_replay(&transaction, root, "fork", &message).is_err());
    message.text = "edited".into();
    snapshot.messages[0] = message.clone();
    SqliteStore::save_event_prompt_queue(
        &transaction,
        root,
        "root",
        &snapshot,
        &["live-prompt"].into_iter().collect(),
        None,
        &Default::default(),
    )?;
    assert!(SqliteStore::event_prompt_is_replay(&transaction, root, "root", &message).is_err());
    snapshot.messages.clear();
    SqliteStore::save_event_prompt_queue(
        &transaction,
        root,
        "root",
        &snapshot,
        &Default::default(),
        None,
        &["live-prompt"].into_iter().collect(),
    )?;
    assert!(restore_queue(&transaction, &SessionId::from("root"))?.is_empty());
    let entries = recall(&transaction, None, 10)?;
    assert_eq!(entries[0].draft(&transaction)?.text, "original");
    transaction.commit()?;
    Ok(())
}

#[test]
fn queue_bridge_restores_local_edits_and_fresh_owner_controls() -> anyhow::Result<()> {
    use super::queue::{AdmissionResult, PromptQueue};
    use crate::attachment::{AttachmentSelection, PromptDraft};
    use crate::input::{InputDelivery, InputDraft, InputMessage, InputPurpose};
    use crate::provider::submission::SubmissionStore;
    use crate::trace::TraceStore;
    use std::sync::Arc;

    let root = tempfile::tempdir()?;
    let submissions = SubmissionStore::open(root.path(), Arc::new(TraceStore::open(root.path())?))?;
    let mut connection = database();
    let session = SessionId::from("root");
    let fork = SessionId::from("fork");
    let authored = PromptDraft {
        text: "[file] original".into(),
        attachments: vec![AttachmentSelection {
            id: "selection".into(),
            name: "file.txt".into(),
            label: "[file]".into(),
            media_type: "text/plain".into(),
            start: 0,
            end: 6,
        }],
    };
    let mut message = InputMessage::queued(InputDraft {
        id: "stable-prompt".into(),
        text: authored.text.clone(),
        intent: InputIntent::Queue,
        purpose: InputPurpose::User,
        attachments: vec![serde_json::to_value(&authored.attachments[0])?],
        config: Some(serde_json::json!({"context_window": null})),
    });
    let register = |_: &AttachmentSelection| Ok("original".to_owned());
    let project = |id: &str, selection: &str, name: &str| {
        assert_eq!((id, name), ("original", "file.txt"));
        Ok((selection.into(), "text/plain".into()))
    };
    let transaction = connection.transaction()?;
    let queue = PromptQueue {
        connection: &transaction,
        session_id: &session,
    };
    let fork_queue = PromptQueue {
        connection: &transaction,
        session_id: &fork,
    };
    assert_eq!(
        queue.admit(&message, Some(&authored), 5, register)?,
        AdmissionResult::Inserted
    );
    assert_eq!(
        queue.admit(&message, Some(&authored), 8, register)?,
        AdmissionResult::Existing
    );
    message.text = "[file] edited".into();
    queue.edit(&message, register)?;
    fork_queue.remember(
        &InputId::new("local-command")?,
        &PromptDraft {
            text: "/local".into(),
            attachments: Vec::new(),
        },
        register,
    )?;
    let restored = queue.restore(&submissions, 42, project, |_| unreachable!())?;
    assert!(restored.suspended);
    assert_eq!(restored.control_revision, 42);
    assert!(restored.control_operation_id.is_none());
    let [restored] = restored.messages.as_slice() else {
        panic!("expected exactly one restored user prompt");
    };
    assert_eq!(restored.revision, 42);
    assert_eq!(restored.id, message.id);
    assert_eq!(restored.text, message.text);
    assert_eq!(restored.attachments, message.attachments);
    assert_eq!(restored.config, message.config);
    assert_eq!(restored.delivery(), InputDelivery::Queued);
    assert!(
        !fork_queue
            .restore(&submissions, 70, project, |_| unreachable!())?
            .suspended
    );
    let drafts = queue::recall(&transaction, None, 10, project)?;
    assert_eq!(drafts[0].1.text, "/local");
    assert_eq!(drafts[1].1, authored);
    transaction.commit()?;

    let provider = forge_providers::registry::nonselectable_id().expect("fixture provider");
    let receipt = submissions.prepare_input(
        &crate::provider::ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: "root".into(),
            workspace: "workspace".into(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
        },
        crate::provider::ProviderInput::from_user_text(&message.text),
        provider,
        Some(message.id.clone()),
    )?;
    receipt.sending(None)?;
    let id = InputId::new(&message.id)?;
    let exchange_id = ExchangeId::from("exchange");
    let transaction = connection.transaction()?;
    let key = PromptKey {
        session_id: &session,
        id: &id,
    };
    key.transition(
        &transaction,
        Transition::Send {
            exchange_id: &exchange_id,
            delivery: Delivery {
                route: InputRoute::Turn,
                receipt: Some(receipt.receipt_id().clone()),
            },
        },
    )?;
    transaction.commit()?;

    let transaction = connection.transaction()?;
    let queue = PromptQueue {
        connection: &transaction,
        session_id: &session,
    };
    let pending = queue.restore(&submissions, 43, project, |_| unreachable!())?;
    assert_eq!(pending.messages[0].delivery(), InputDelivery::Unknown);
    assert_eq!(pending.messages[0].submission_id(), Some(receipt.id()));
    transaction.commit()?;

    receipt.accepted(None)?;
    let transaction = connection.transaction()?;
    let queue = PromptQueue {
        connection: &transaction,
        session_id: &session,
    };
    assert!(
        queue
            .restore(&submissions, 44, project, |_| anyhow::bail!(
                "exchange write failed"
            ))
            .is_err()
    );
    assert_eq!(key.get(&transaction)?.unwrap().state, State::Sending);
    transaction.rollback()?;

    let transaction = connection.transaction()?;
    let queue = PromptQueue {
        connection: &transaction,
        session_id: &session,
    };
    let settled = queue.restore(&submissions, 45, project, |accepted| {
        assert_eq!(accepted.input_id, &id);
        assert_eq!(accepted.exchange_id, &exchange_id);
        assert_eq!(accepted.message.delivery(), InputDelivery::Accepted);
        assert_eq!(accepted.receipt.id, receipt.id());
        Ok(())
    })?;
    assert!(settled.messages.is_empty());
    assert_eq!(key.get(&transaction)?.unwrap().state, State::Accepted);
    transaction.commit()?;
    Ok(())
}

#[test]
fn exact_retry_reuses_the_prompt_after_edit_acceptance_and_removal() {
    let mut connection = database();
    let session = SessionId::from("root");
    let exchange = ExchangeId::from("exchange");
    let id = InputId::new("prompt").unwrap();
    let removed_id = InputId::new("removed").unwrap();
    let key = PromptKey {
        session_id: &session,
        id: &id,
    };
    let removed = PromptKey {
        session_id: &session,
        id: &removed_id,
    };
    let authored = draft("see [file]", "original");
    let edited = draft("try [file]", "replacement");
    let input = Submission::default();
    let admission = || {
        Some(Admission {
            intent: InputIntent::Auto,
            ordinal: 4,
            submission: &input,
            delivery_attachments: None,
        })
    };

    {
        let transaction = connection.transaction().unwrap();
        assert!(matches!(
            key.admit(&transaction, &authored, admission()).unwrap(),
            AdmissionOutcome::Inserted(Prompt {
                state: State::Queued,
                ..
            })
        ));
        assert!(matches!(
            key.admit(&transaction, &authored, admission()).unwrap(),
            AdmissionOutcome::Replayed(Prompt {
                state: State::Queued,
                ..
            })
        ));
        key.edit(&transaction, &edited, input.clone()).unwrap();
        let AdmissionOutcome::Replayed(prompt) =
            key.admit(&transaction, &authored, admission()).unwrap()
        else {
            panic!("retry created a second prompt");
        };
        assert_eq!(prompt.authored_draft(&transaction).unwrap(), authored);
        assert_eq!(prompt.delivery_draft(&transaction).unwrap(), edited);
        assert!(key.admit(&transaction, &edited, admission()).is_err());

        let receipt = SubmissionId::try_from("receipt".to_owned()).unwrap();
        key.transition(
            &transaction,
            Transition::Send {
                exchange_id: &exchange,
                delivery: Delivery {
                    route: InputRoute::Turn,
                    receipt: Some(receipt.clone()),
                },
            },
        )
        .unwrap();
        key.transition(
            &transaction,
            Transition::Accept {
                exchange_id: &exchange,
                route: InputRoute::Turn,
                receipt: receipt.clone(),
            },
        )
        .unwrap();
        key.transition(
            &transaction,
            Transition::Accept {
                exchange_id: &exchange,
                route: InputRoute::Turn,
                receipt,
            },
        )
        .unwrap();
        removed.admit(&transaction, &authored, admission()).unwrap();
        removed
            .transition(&transaction, Transition::Remove)
            .unwrap();
        removed
            .transition(&transaction, Transition::Remove)
            .unwrap();
        transaction.commit().unwrap();
    }

    let transaction = connection.transaction().unwrap();
    for (key, expected) in [(key, State::Accepted), (removed, State::Removed)] {
        let AdmissionOutcome::Replayed(prompt) =
            key.admit(&transaction, &authored, admission()).unwrap()
        else {
            panic!("settled prompt was admitted again");
        };
        assert_eq!(prompt.state, expected);
        assert!(prompt.ordinal.is_none());
        assert!(key.transition(&transaction, Transition::Queue).is_err());
    }
    assert!(restore_queue(&transaction, &session).unwrap().is_empty());
    assert_eq!(recall(&transaction, None, 10).unwrap().len(), 2);
    let refs = transaction
        .query_row(
            "SELECT COUNT(*) FROM artifact_reference WHERE owner_kind = 'prompt'",
            [],
            |row| row.get::<_, i64>(0),
        )
        .unwrap();
    assert_eq!(refs, 3);
}

#[test]
fn restore_uses_session_and_queue_order_while_recall_uses_global_insertion_order() {
    let mut connection = database();
    let root = SessionId::from("root");
    let fork = SessionId::from("fork");
    let exchange = ExchangeId::from("exchange");
    let first = InputId::new("z-first").unwrap();
    let second = InputId::new("b-second").unwrap();
    let third = InputId::new("c-third").unwrap();
    let other = InputId::new("a-fork").unwrap();
    let local = InputId::new("local").unwrap();
    let input = Submission::default();
    let admission = |ordinal| {
        Some(Admission {
            intent: InputIntent::Queue,
            ordinal,
            submission: &input,
            delivery_attachments: None,
        })
    };
    let draft = draft("same [file]", "original");
    let first_key = PromptKey {
        session_id: &root,
        id: &first,
    };
    let second_key = PromptKey {
        session_id: &root,
        id: &second,
    };
    let third_key = PromptKey {
        session_id: &root,
        id: &third,
    };
    let fork_key = PromptKey {
        session_id: &fork,
        id: &other,
    };
    let recall_key = PromptKey {
        session_id: &root,
        id: &local,
    };
    {
        let transaction = connection.transaction().unwrap();
        first_key.admit(&transaction, &draft, admission(0)).unwrap();
        second_key
            .admit(&transaction, &draft, admission(1))
            .unwrap();
        third_key.admit(&transaction, &draft, admission(2)).unwrap();
        fork_key.admit(&transaction, &draft, admission(0)).unwrap();
        recall_key.admit(&transaction, &draft, None).unwrap();
        first_key.set_ordinal(&transaction, 3).unwrap();
        second_key
            .transition(&transaction, Transition::Fail("delivery failed".into()))
            .unwrap();
        third_key
            .transition(
                &transaction,
                Transition::Send {
                    exchange_id: &exchange,
                    delivery: Delivery {
                        route: InputRoute::Turn,
                        receipt: None,
                    },
                },
            )
            .unwrap();
        transaction.commit().unwrap();
    }

    let transaction = connection.transaction().unwrap();
    let foreign = PromptKey {
        session_id: &fork,
        id: &first,
    };
    assert!(foreign.admit(&transaction, &draft, admission(3)).is_err());
    assert!(foreign.get(&transaction).unwrap().is_none());
    assert!(foreign.set_ordinal(&transaction, 7).is_err());
    let restored = restore_queue(&transaction, &root).unwrap();
    assert_eq!(
        restored
            .iter()
            .map(|prompt| (&prompt.id, prompt.state))
            .collect::<Vec<_>>(),
        [
            (&second, State::Failed),
            (&third, State::Sending),
            (&first, State::Queued)
        ]
    );
    assert_eq!(restored[0].failure(), Some("delivery failed"));
    assert_eq!(restored[1].exchange_id.as_ref(), Some(&exchange));
    assert_eq!(restored[1].delivery().unwrap().route, InputRoute::Turn);
    assert_eq!(restored[2].intent, Some(InputIntent::Queue));
    assert!(restored[2].submission().is_some());
    assert_eq!(restore_queue(&transaction, &fork).unwrap()[0].id, other);

    let page = recall(&transaction, None, 2).unwrap();
    assert_eq!(page[0].id, local);
    assert_eq!(
        recall_key.get(&transaction).unwrap().unwrap().state,
        State::RecallOnly
    );
    assert_eq!(page[0].draft(&transaction).unwrap(), draft);
    assert_eq!(page[1].id, other);
    assert_eq!(page[1].session_id, fork);
    let page = recall(&transaction, Some(page[1].recall_order), 10).unwrap();
    assert_eq!(
        page.iter().map(|prompt| &prompt.id).collect::<Vec<_>>(),
        [&third, &second, &first]
    );
}

#[test]
fn failed_attachment_write_rolls_back_the_prompt_and_its_body() {
    let mut connection = database();
    let session = SessionId::from("root");
    let id = InputId::new("atomic").unwrap();
    let key = PromptKey {
        session_id: &session,
        id: &id,
    };
    let mut invalid = draft("save [file]", "original");
    invalid
        .attachments
        .extend(draft("save [file]", "missing").attachments);
    assert!(key.admit(&connection, &invalid, None).is_err());
    assert!(key.get(&connection).unwrap().is_none());
    {
        let mut transaction = connection.transaction().unwrap();
        let mut savepoint = transaction.savepoint().unwrap();
        assert!(key.admit(&savepoint, &invalid, None).is_err());
        savepoint.rollback().unwrap();
        savepoint.commit().unwrap();
        transaction.commit().unwrap();
    }
    let transaction = connection.transaction().unwrap();
    assert!(recall(&transaction, None, 10).unwrap().is_empty());
    let count = transaction
        .query_row(
            "SELECT (SELECT COUNT(*) FROM content_chunk) +
                (SELECT COUNT(*) FROM artifact_reference)",
            [],
            |row| row.get::<_, i64>(0),
        )
        .unwrap();
    assert_eq!(count, 0);
    let valid = draft("retry [file]", "original");
    assert!(matches!(
        key.admit(&transaction, &valid, None).unwrap(),
        AdmissionOutcome::Inserted(_)
    ));
    assert!(matches!(
        key.admit(&transaction, &valid, None).unwrap(),
        AdmissionOutcome::Replayed(_)
    ));
}

fn database() -> Connection {
    let mut connection = Connection::open_in_memory().unwrap();
    connection
        .pragma_update(None, "foreign_keys", true)
        .unwrap();
    schema::initialize(&mut connection, 1).unwrap();
    connection.execute_batch(
        "INSERT INTO session (
            id, workspace_path, name, purpose, parent_id, provider, settings,
            deleted, created_at_ms, updated_at_ms
        ) VALUES
            ('root', '/workspace', 'root', '{}', NULL, 'test', '{}', 0, 0, 0),
            ('fork', '/workspace', 'fork', '{}', 'root', 'test', '{}', 0, 0, 0);
        INSERT INTO exchange (id, session_id, state) VALUES ('exchange', 'root', 'running');
        INSERT INTO artifact (id, storage_kind, object_key, byte_length)
            VALUES ('original', 'object', 'original', 1), ('replacement', 'object', 'replacement', 1);"
    ).unwrap();
    connection
}

fn draft(text: &str, artifact_id: &str) -> Draft {
    let start = text.find("[file]").unwrap();
    Draft {
        text: text.to_owned(),
        attachments: vec![Attachment {
            artifact_id: artifact_id.to_owned(),
            details: AttachmentDetails {
                selection_id: None,
                name: "file.txt".into(),
                label: "[file]".into(),
                start,
                end: start + "[file]".len(),
            },
        }],
    }
}
