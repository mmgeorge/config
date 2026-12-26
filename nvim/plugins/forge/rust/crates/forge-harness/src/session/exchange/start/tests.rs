use super::*;

impl Session {
    /// Preserve the mode, input and exchange selected by the local command.
    pub(in crate::session) fn begin_local_turn(
        &mut self,
        text: String,
        mode: PromptMode,
        display: Option<ExchangeAdmission>,
        input: ProviderInput,
        sink: updates::SessionUpdateSink,
    ) -> Result<InputRequest> {
        let mut input_state = Input::new(Default::default(), sink);
        let mut draft = ExchangeDraft::new(self, text)?;
        draft.local_interaction = Some((mode, display, input));
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .tasks
                .current()?
                .context("planning requires an active task")?;
            input_state.planning = self.planning_context(&task, mode)?;
        }
        Ok(InputRequest::new(input_state, draft))
    }
}

/// Recover an admitted opening when its owner exits before requesting the native turn.
#[tokio::test]
async fn indexed_opening_before_turn_request_stays_unchanged_on_restore() -> Result<()> {
    use crate::session::input::{
        InputAction, InputDraft, InputKind, InputMessage, InputOperation, InputRoute,
    };
    use crate::session::provider::submission::{SubmissionPolicy, SubmissionStatus};

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let initialize = |client: &str, session: Option<&str>| {
        let mut request =
            crate::session::test::initialize_request(workspace.path(), data.path(), client);
        request.model = "mock-model".into();
        request.effort = "low".into();
        request.session_id = session.map(str::to_owned);
        request
    };
    let mut live = crate::session::test::initialize(initialize("first", None))?;
    let session = live.info.id.clone();
    let queue = live.view().input.clone();
    let input = crate::session::command::InputId::new("opening-input")?;
    let text = "Retain this interrupted opening";
    let admitted = queue.apply(InputOperation {
        id: "submit-opening".into(),
        pause_revision: queue.snapshot()?.pause_revision,
        after_pause: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(InputDraft {
                id: input.clone(),
                text: text.into(),
                kind: InputKind::User,
                attachments: Vec::new(),
                config: None,
                can_steer: true,
            })),
        },
    })?;
    let revision = admitted.upsert.first().context("admitted input")?.revision;
    let message = queue
        .claim(input.as_str(), revision, InputRoute::Turn)?
        .context("claimed input")?
        .message;
    let request =
        live.input_submission_request(ProviderInput::from_message(&message), PromptMode::Chat)?;
    let submission = live
        .submission_store
        .prepare_input_request(&request, SubmissionPolicy::Editable(input.clone()))?;
    queue.set_status(
        input.as_str(),
        Some(crate::session::input::InputStatus::Sending),
        Some(submission.id().into()),
        None,
    )?;

    let (sink, updates) = updates::channel();
    let mut input_request =
        live.begin_queued_turn(message, submission.clone(), Vec::new(), sink, None)?;
    let mut jobs = super::super::jobs::ExchangeJobs::new(updates, None);
    let mut waiting = None;
    jobs.accepts_changes = true;
    while input_request.prepared_submission().is_none() {
        jobs.start(true);
        let super::super::jobs::ExchangeWake::Event(event) =
            jobs.next(Some(&mut input_request)).await
        else {
            continue;
        };
        let action = live.update_exchange(&mut input_request, &mut waiting, *event)?;
        jobs.schedule(action)?;
    }
    assert!(
        input_request.running().is_none(),
        "provider work started before the opening"
    );
    let exchange = input_request
        .opening()?
        .draft
        .prepared_prompt
        .as_ref()
        .context("committed opening")?
        .exchange_id
        .to_string();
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
    drop(jobs);
    drop(input_request);
    drop(queue);
    drop(live);

    let recovered = crate::session::test::initialize(initialize("replacement", Some(&session)))?;
    let exchanges = recovered.store.list_exchange(&session)?;
    let [opening] = exchanges.as_slice() else {
        crate::error::bail!("recovery must keep exactly one exchange for the opening");
    };
    assert_eq!(opening.id, exchange);
    assert_eq!(opening.prompt, text);
    let (cause, closed_at_ms, intent): (Option<String>, Option<i64>, Option<String>) = connection
        .query_row(
        "SELECT close_cause, closed_at_ms, close_intent_json FROM exchange
         WHERE session_id = ?1 AND id = ?2",
        (&session, &exchange),
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    )?;
    assert_eq!((cause, closed_at_ms, intent), (None, None, None));
    assert!(opening.completed_at_ms().is_none());
    assert_eq!(turn_count()?, 0);
    let queue = recovered.view().input.snapshot()?;
    assert!(
        queue.messages.is_empty(),
        "the interrupted opening reentered the queue: {:?}",
        queue.messages
    );
    assert_eq!(submission.record()?.send_state, SubmissionStatus::Prepared);
    Ok(())
}
