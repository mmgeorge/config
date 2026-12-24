use super::*;

/// Recover an admitted opening when its owner exits before requesting the native turn.
#[tokio::test]
async fn indexed_opening_before_turn_request_stays_unchanged_on_restore() -> Result<()> {
    use crate::session::input::{
        InputAction, InputDraft, InputIntent, InputMessage, InputOperation, InputKind,
        InputRoute,
    };
    use crate::session::provider::submission::{SubmissionStatus, SubmissionPolicy};

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let initialize = |client: &str, session: Option<&str>| {
        let mut request = crate::session::test::initialize_request(
            workspace.path(),
            data.path(),
            client,
        );
        request.model = "mock-model".into();
        request.effort = "low".into();
        request.session_id = session.map(str::to_owned);
        request
    };
    let mut live = Session::initialize(
        forge_provider_fixtures::catalog(),
        initialize("first", None),
    )?;
    let session = live.info.id.clone();
    let queue = live.observer().input.clone();
    let input = crate::session::command::InputId::new("opening-input")?;
    let text = "Retain this interrupted opening";
    let admitted = queue.apply(InputOperation {
        id: "submit-opening".into(),
        control_revision: queue.snapshot()?.control_revision,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(InputDraft {
                id: input.clone(),
                text: text.into(),
                kind: InputKind::User,
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })),
        },
    })?;
    let revision = admitted.upsert.first().context("admitted input")?.revision;
    let message = queue
        .claim(input.as_str(), revision, InputRoute::Turn)?
        .context("claimed input")?
        .message;
    let request = live
        .input_submission_request(ProviderInput::from_message(&message), PromptMode::Chat)?;
    let submission = live.submission_store.prepare_input_request(
        &request,
        live
            .provider_runtime
            .provider
            .descriptor()
            .kind
            .clone(),
        SubmissionPolicy::Editable(input.clone()),
    )?;
    queue.set_status(
        input.as_str(),
        Some(crate::session::input::InputStatus::Sending),
        Some(submission.id().into()),
        None,
    )?;

    let (sink, _stream) = updates::channel();
    let mut foreground = live.begin_queued_turn(
        message,
        submission.clone(),
        Vec::new(),
        sink,
        None,
    )?;
    let requested = foreground.next().await?;
    assert!(matches!(&requested, ForegroundSignal::StartRequested));
    let ForegroundAction::Run(catalog @ ForegroundJob::QuestionCatalog(_)) =
        live.step_foreground(&mut foreground, requested)?
    else {
        crate::error::bail!("opening must verify the inherited model before dispatch");
    };
    assert!(matches!(
        live.step_foreground(&mut foreground, catalog.run().await?)?,
        ForegroundAction::Wait
    ));
    let prepared = foreground.next().await?;
    assert!(matches!(&prepared, ForegroundSignal::InputStaged));
    assert!(matches!(
        live.step_foreground(&mut foreground, prepared)?,
        ForegroundAction::Run(ForegroundJob::Stream(_))
    ));
    let ForegroundTurn::Starting(start) = &foreground else {
        crate::error::bail!("the turn must still be starting");
    };
    let exchange = start
        .staged_turn
        .as_ref()
        .context("committed opening")?
        .exchange
        .id
        .clone();
    let connection = crate::history::test::raw_connection(data.path())?;
    let turn_count = || -> Result<i64> {
        Ok(connection.query_row(
            "SELECT count(*) FROM turn JOIN exchange ON exchange.id = turn.exchange_id
             WHERE exchange.session_id = ?1 AND exchange.id = ?2",
            (&session, &exchange),
            |row| row.get(0),
        )?)
    };
    assert_eq!(turn_count()?, 0);
    assert_eq!(submission.record()?.send_state, SubmissionStatus::Prepared);
    let authored_text: String = connection.query_row(
        "SELECT prompt.authored_text FROM exchange JOIN prompt ON prompt.id = exchange.opening_prompt_id
         WHERE exchange.session_id = ?1 AND exchange.opening_input_id = ?2 AND exchange.id = ?3
           AND prompt.session_id = exchange.session_id AND exchange.closed_at_ms IS NULL",
        (&session, input.as_str(), &exchange),
        |row| row.get(0),
    )?;
    assert_eq!(authored_text, text);
    drop(foreground);
    drop(queue);
    drop(live);

    let recovered = Session::initialize(
        forge_provider_fixtures::catalog(),
        initialize("replacement", Some(&session)),
    )?;
    let exchanges = recovered.store.list_exchange(&session)?;
    let [opening] = exchanges.as_slice() else {
        crate::error::bail!("recovery must keep exactly one exchange for the opening");
    };
    assert_eq!(opening.id, exchange);
    assert_eq!(opening.prompt, text);
    let (cause, closed_at_ms, intent): (Option<String>, Option<i64>, Option<String>) =
        connection.query_row(
            "SELECT close_cause, closed_at_ms, close_intent_json FROM exchange
         WHERE session_id = ?1 AND id = ?2",
            (&session, &exchange),
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
    assert_eq!((cause, closed_at_ms, intent), (None, None, None));
    assert!(opening.completed_at_ms().is_none());
    assert_eq!(turn_count()?, 0);
    let queue = recovered.observer().input.snapshot()?;
    assert!(
        queue.messages.is_empty(),
        "the interrupted opening reentered the queue: {:?}",
        queue.messages
    );
    assert_eq!(submission.record()?.send_state, SubmissionStatus::Prepared);
    Ok(())
}
