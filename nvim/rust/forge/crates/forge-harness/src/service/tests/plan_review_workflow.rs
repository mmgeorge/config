//! Drive plan review decisions through the service and the mock provider.
//!
//! Each case reaches a submitted plan through the mock planner, then exercises one review
//! decision, revision outcome, or cleanup boundary that the editor relies on.

use super::super::{HarnessService, SessionController};
use super::bootstrap::{initialize, service};
use crate::session::SessionStore;
use crate::storage::SqliteStore;
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::{Value, json};
use std::sync::{Arc, Mutex};
use std::time::Duration;

/// Owns one mock session whose responses the cases read by request identity.
struct ReviewFixture {
    root: tempfile::TempDir,
    service: HarnessService,
    controller: Arc<SessionController>,
    session_id: String,
    sink: forge_protocol::outbound::MessageSender,
    frame_list: Arc<Mutex<Vec<Value>>>,
    reader: tokio::task::JoinHandle<Result<()>>,
}

impl ReviewFixture {
    /// Check for refusal as well as successful completion while awaiting a requested close.
    fn completion_committed(&self) -> Result<bool> {
        if let Some(error) = self
            .frame_list
            .lock()
            .unwrap()
            .iter()
            .find(|frame| frame["payload"]["code"] == "plan_completion_refused")
        {
            anyhow::bail!("implementation completion was refused: {error}");
        }
        Ok(self.controller.task_controller.current()?.is_none())
    }

    /// Open a mock session, optionally without project checks so planning starts with setup.
    async fn open(configure_checks: bool) -> Result<Self> {
        let root = tempfile::tempdir()?;
        if configure_checks {
            crate::checks::configure_fixture(root.path());
        }
        let service = service();
        service.open_session(1, initialize(&root, "mock")).await?;
        let registry = service.registry().await?;
        let session_id = registry.initial_session_id().to_owned();
        let controller = registry.resolve(&session_id).await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let frame_list = Arc::new(Mutex::new(Vec::new()));
        let received = Arc::clone(&frame_list);
        let reader = tokio::spawn(async move {
            while let Some(frame) = output.recv().await? {
                received
                    .lock()
                    .unwrap()
                    .push(serde_json::from_slice(frame.bytes())?);
            }
            Ok::<(), anyhow::Error>(())
        });
        controller.attach_input(&sink).await?;
        Ok(Self {
            root,
            service,
            controller,
            session_id,
            sink,
            frame_list,
            reader,
        })
    }

    async fn dispatch(&self, id: u64, method: &str, params: Value) -> Result<()> {
        self.service
            .dispatch(
                Some(self.session_id.clone()),
                Request {
                    id,
                    method: method.into(),
                    params,
                },
                &self.sink,
            )
            .await
    }

    async fn start_plan(&self, id: u64, text: &str) -> Result<()> {
        self.dispatch(
            id,
            "session.active.command.apply",
            json!({"operation_id":format!("plan-{id}"),"action":"plan","text":text}),
        )
        .await
    }

    async fn set_plan_acceptance(&self, id: u64, enabled: bool) -> Result<()> {
        self.dispatch(
            id,
            "session.active.command.apply",
            json!({"operation_id":format!("plan-accept-{id}"),"action":"plan_accept","enabled":enabled}),
        )
        .await
    }

    async fn clear_task(&self, id: u64) -> Result<()> {
        self.dispatch(
            id,
            "session.active.goal.clear",
            json!({"operation_id":format!("clear-{id}")}),
        )
        .await
    }

    async fn prompt(&self, id: u64, text: &str) -> Result<()> {
        self.dispatch(
            id,
            "session.active.prompt.submit",
            json!({"operation_id":format!("prompt-{id}"),"text":text}),
        )
        .await
    }

    /// Wait for the response frame that answers `id`.
    async fn response(&self, id: u64) -> Result<Value> {
        tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                if let Some(frame) = self
                    .frame_list
                    .lock()
                    .unwrap()
                    .iter()
                    .find(|frame| frame["id"] == id)
                {
                    break frame.clone();
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .with_context(|| format!("request {id} was never answered"))
    }

    async fn preview_lines(&self, id: u64) -> Result<Vec<String>> {
        self.dispatch(id, "session.preview", json!({"session_id":self.session_id}))
            .await?;
        let response = self.response(id).await?;
        let preview: forge_buffer::patch::BufferSnapshot =
            serde_json::from_value(response["result"].clone())
                .with_context(|| format!("preview failed: {response}"))?;
        Ok(preview
            .block
            .iter()
            .flat_map(|block| block.text.rows().map(str::to_owned))
            .collect())
    }

    fn plan(&self) -> Result<Option<crate::plan::PlanRecord>> {
        Ok(self
            .controller
            .task_controller
            .current()?
            .and_then(|task| match &task.workflow {
                crate::task::WorkflowSnapshot::Plan { plan } => Some(plan.artifact.clone()),
                _ => None,
            }))
    }

    /// Wait until no turn holds the session and the condition holds.
    async fn settled(&self, what: &str, condition: impl Fn(&Self) -> Result<bool>) -> Result<()> {
        self.wait_until(what, true, condition).await
    }

    /// Wait until the condition holds while a held turn keeps the session busy.
    async fn settled_while_running(
        &self,
        what: &str,
        condition: impl Fn(&Self) -> Result<bool>,
    ) -> Result<()> {
        self.wait_until(what, false, condition).await
    }

    /// Wait until the condition holds, and also until no turn holds the session when `idle`.
    async fn wait_until(
        &self,
        what: &str,
        idle: bool,
        condition: impl Fn(&Self) -> Result<bool>,
    ) -> Result<()> {
        tokio::time::timeout(Duration::from_secs(8), async {
            loop {
                if (!idle || self.controller.coordinator.execution.available_permits() == 1)
                    && condition(self)?
                {
                    break Ok::<(), anyhow::Error>(());
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .with_context(|| {
            let plan = self.plan().ok().flatten();
            let exchange = self
                .store()
                .ok()
                .and_then(|store| store.latest_exchange(&self.session_id).ok().flatten());
            let task = self.controller.task_controller.current().ok().flatten();
            let queue = self
                .controller
                .coordinator
                .submissions
                .snapshot()
                .ok()
                .map(|snapshot| {
                    snapshot
                        .messages
                        .iter()
                        .map(|message| (message.text.clone(), message.delivery()))
                        .collect::<Vec<_>>()
                });
            format!(
                "{what} never settled: queue {queue:?}; task turn {:?} budget {:?}; plan {:?} revision {:?}, latest exchange {:?} {:?}",
                task.as_ref().map(|task| (&task.turn, &task.observed_turn, task.status())),
                plan.as_ref().map(|plan| &plan.generation),
                plan.as_ref().map(|plan| plan.state),
                plan.as_ref().map(|plan| plan.model_revision),
                exchange.as_ref().map(|exchange| exchange.ordinal),
                exchange.as_ref().map(|exchange| exchange.state()),
            )
        })?
    }

    /// Plan through the mock planner until its first revision awaits review.
    async fn plan_in_review(&self) -> Result<crate::plan::PlanRecord> {
        self.start_plan(3, "Add an isolated callable").await?;
        self.settled("planning", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.state == crate::plan::PlanState::AwaitingReview && plan.model_revision == 1
            }))
        })
        .await?;
        self.plan()?.context("planning task disappeared")
    }

    /// Queue provider responses that answer with prose and never submit a plan.
    async fn script_prose_responses(&self, count: usize) -> Result<()> {
        use crate::provider::mock_response::MockResponseCommand;
        use forge_provider_api::testing::{
            TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
            TestPromptTerminal,
        };
        let control = self
            .controller
            .provider_handle()
            .mock_response_control()
            .context("mock controls missing")?;
        for _ in 0..count {
            control
                .dispatch(
                    &self.session_id,
                    MockResponseCommand::Script {
                        script: TestPromptScript {
                            acceptance: TestInputAcceptance::BeforeResponse,
                            steps: vec![TestPromptStep::Message {
                                content: TestMessageContent::Response,
                                text: "The plan needs no change, so I did not resubmit it.".into(),
                            }],
                            terminal: TestPromptTerminal::Completed,
                        },
                    },
                )
                .await?;
        }
        Ok(())
    }

    fn task(&self) -> Result<crate::task::Task> {
        self.controller
            .task_controller
            .current()?
            .context("the task disappeared")
    }

    /// Resume the task the way `/task resume` does, and require that the command succeeded.
    async fn resume(&self, id: u64) -> Result<Value> {
        self.dispatch(
            id,
            "session.active.goal.resume",
            json!({"operation_id":format!("resume-{id}")}),
        )
        .await?;
        let response = self.response(id).await?;
        assert!(response.get("error").is_none(), "{response}");
        Ok(response)
    }

    /// Count the transcript rows that announce execution, which only an Execute task's start writes.
    fn entered_execution_rows(&self) -> Result<usize> {
        Ok(self
            .store()?
            .list_session_event(&self.session_id)?
            .iter()
            .filter(|event| {
                matches!(&event.detail, crate::timeline::SessionEventKind::TaskAdvancement { message }
                    if message == "Approved plan entered execution")
            })
            .count())
    }

    /// Require that no plan acceptance was recorded as failed, which the transcript draws as an
    /// `Execution did not start` row, and that execution was announced exactly once.
    fn assert_execution_started_once(&self) -> Result<()> {
        let refused = self
            .store()?
            .list_session_event(&self.session_id)?
            .into_iter()
            .filter_map(|event| match event.detail {
                crate::timeline::SessionEventKind::TaskAdvancement { message }
                    if message.starts_with("Execution did not start") =>
                {
                    Some(message)
                }
                _ => None,
            })
            .collect::<Vec<_>>();
        assert!(refused.is_empty(), "an acceptance was refused: {refused:?}");
        let exchanges = self.store()?.list_exchange(&self.session_id)?;
        assert_eq!(
            exchanges
                .iter()
                .filter(|exchange| matches!(
                    &exchange.opening,
                    crate::exchange::ExchangeOpening::TaskStarted { start }
                        if start.kind == crate::task::TaskKind::Implement
                ))
                .count(),
            1,
            "the approved revision must start exactly one implementation exchange"
        );
        Ok(())
    }

    /// Count the editor notices that automatic acceptance stopped without submitting again.
    fn stopped_acceptance_notices(&self) -> usize {
        self.frame_list
            .lock()
            .unwrap()
            .iter()
            .filter(|frame| {
                frame["event"] == "provider_event"
                    && frame["payload"]["code"] == "automatic_acceptance_stopped"
            })
            .count()
    }

    /// Accept the plan in review and answer its execution questions.
    async fn accept_and_answer(&self, first_id: u64) -> Result<()> {
        let plan = self.plan()?.context("planning task disappeared")?;
        self.dispatch(
            first_id,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
        self.response(first_id).await?;
        self.settled("acceptance questions", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.review_questions().is_some()))
        })
        .await?;
        self.answer_acceptance(first_id + 1).await?;
        Ok(())
    }

    /// Accept with explicit implementation permissions so scripted tool calls can run.
    async fn accept_implementation(&self, id: u64) -> Result<()> {
        let plan = self.plan()?.context("planning task disappeared")?;
        self.dispatch(
            id,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest,
                   "approval_mode":"allow","plan_compact":false}),
        )
        .await?;
        let response = self.response(id).await?;
        assert!(
            response.get("error").is_none(),
            "{response}, provider errors: {:?}",
            self.frame_list
                .lock()
                .unwrap()
                .iter()
                .filter(
                    |frame| frame.pointer("/payload/kind").and_then(Value::as_str) == Some("error")
                )
                .filter_map(|frame| frame.pointer("/payload/text").and_then(Value::as_str))
                .collect::<Vec<_>>()
        );
        Ok(())
    }

    /// Pause the task the way `/task pause` does, without a provider turn.
    fn pause(&self) -> Result<()> {
        let task = self.task()?;
        self.controller.task_controller.change(
            &mut self.store()?,
            Some(&task.revision),
            crate::task::TaskChange::Pause,
            1,
        )?;
        assert_eq!(self.task()?.status(), crate::task::TaskStatus::Paused);
        Ok(())
    }

    fn store(&self) -> Result<SqliteStore> {
        SqliteStore::open(&self.controller.data_root)
    }

    /// Read the session trace records whose event name starts with `event_prefix`, oldest first.
    fn trace_events(&self, event_prefix: &str) -> Vec<Value> {
        self.controller
            .trace
            .flush()
            .expect("the session trace could not be flushed");
        let path = self
            .controller
            .trace
            .session_status(self.controller.observer.session_id())
            .path;
        std::fs::read_to_string(path)
            .unwrap_or_default()
            .lines()
            .filter_map(|line| serde_json::from_str::<Value>(line).ok())
            .filter(|record| {
                record["event"]
                    .as_str()
                    .is_some_and(|event| event.starts_with(event_prefix))
            })
            .collect()
    }

    /// Save one inline comment on the reviewed plan the way the review document does: keyed by
    /// the saved working document, before the editor submits its decision.
    fn save_comment(&self, plan: &crate::plan::PlanRecord, body: &str) -> Result<()> {
        let digest = plan
            .review_digest
            .as_deref()
            .context("plan has no review digest")?;
        let source = self
            .controller
            .observer
            .capture_plan_review(&plan.id, digest)?;
        let anchor = source
            .rendered
            .navigation
            .anchor
            .first()
            .context("the reviewed plan has no anchored line")?;
        let line = anchor.line;
        // `save_annotations` anchors each comment to the semantic target of its rows, so the
        // comment survives a later re-render of the same document.
        let target = serde_json::to_value(&anchor.target)?;
        let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
        let working_digest = crate::plan::digest(&std::fs::read(&working)?);
        let saved = json!({"source_digest":working_digest,"annotation":[
            {"id":"comment-1","source":{"start_line":line,"end_line":line,"body":body},
                "anchor":{"start":target,"end":target}}
        ]});
        std::fs::write(
            working.with_file_name(format!("review-annotations-{working_digest}.json")),
            serde_json::to_vec(&saved)?,
        )?;
        Ok(())
    }

    /// Answer every pending acceptance question with its first option, then continue.
    /// Returns the editor reply to the continuation.
    async fn answer_acceptance(&self, first_id: u64) -> Result<Value> {
        let continue_id = self.answer_acceptance_questions(first_id).await?;
        self.continue_acceptance(continue_id).await?;
        self.response(continue_id).await
    }

    /// Answer every pending acceptance question with its first option, using request identities
    /// from `first_id`. Returns the next unused request identity.
    async fn answer_acceptance_questions(&self, first_id: u64) -> Result<u64> {
        let plan = self.plan()?.context("planning task disappeared")?;
        let questions = plan
            .review_questions()
            .context("acceptance raised no questions")?
            .clone();
        let mut id = first_id;
        for question in &questions.question_set.questions {
            let option = question.options.first().context("question has no option")?;
            self.dispatch(
                id,
                "session.active.question.answer",
                json!({
                    "operation_id":format!("answer-{id}"),
                    "target":{"owner":"plan_review","id":plan.id,"set_id":questions.question_set.id,"revision":questions.revision},
                    "question_id":question.id,
                    "response":{"kind":"selected","option":option.label},
                }),
            )
            .await?;
            self.response(id).await?;
            id += 1;
        }
        Ok(id)
    }

    /// Submit the answered acceptance questions as request `id` without waiting for its reply.
    async fn continue_acceptance(&self, id: u64) -> Result<()> {
        let plan = self.plan()?.context("planning task disappeared")?;
        let questions = plan
            .review_questions()
            .context("acceptance questions disappeared")?
            .clone();
        self.dispatch(
            id,
            "session.active.question.continue",
            json!({"operation_id":format!("continue-{id}"),
                "target":{"owner":"plan_review","id":plan.id,"set_id":questions.question_set.id,"revision":questions.revision}}),
        )
        .await
    }

    /// Require that the comment reached a revision before any acceptance: a `ChangesRequested`
    /// record carries it, no `Accepted` record precedes it, and the revision instruction quotes it.
    fn assert_revised_before_accepted(&self, body: &str, accepted: bool) -> Result<()> {
        let lifecycle = self.store()?.list_plan_lifecycle(&self.session_id)?;
        let kinds = lifecycle
            .iter()
            .map(|record| record.kind)
            .collect::<Vec<_>>();
        let requested = lifecycle
            .iter()
            .position(|record| {
                record.kind == crate::plan::PlanLifecycleKind::ChangesRequested
                    && serde_json::to_string(&record.annotation)
                        .is_ok_and(|annotation| annotation.contains(body))
            })
            .with_context(|| format!("no revision carried the saved comment: {kinds:?}"))?;
        let first_accepted = lifecycle
            .iter()
            .position(|record| record.kind == crate::plan::PlanLifecycleKind::Accepted);
        assert!(
            first_accepted.is_none_or(|accepted| accepted > requested),
            "the plan was accepted before its comment was revised: {kinds:?}"
        );
        assert_eq!(first_accepted.is_some(), accepted, "{kinds:?}");
        let instruction = self
            .store()?
            .list_exchange(&self.session_id)?
            .into_iter()
            .filter(|exchange| {
                exchange.opening
                    == crate::exchange::ExchangeOpening::task_continuation("Revision requested")
                    || serde_json::to_string(&exchange.turn).is_ok_and(|turn| turn.contains(body))
            })
            .count();
        assert!(
            instruction > 0,
            "no revision turn carried the saved comment"
        );
        Ok(())
    }

    /// Roll the conversation back to before `exchange_id`, as `/undo` with Conversation only
    /// does, and return the response.
    async fn undo_conversation(&self, id: u64, exchange_id: &str) -> Result<Value> {
        let latest = self
            .store()?
            .latest_exchange(&self.session_id)?
            .context("the session has no exchange")?
            .id;
        self.dispatch(
            id,
            "session.active.command.apply",
            json!({"operation_id":format!("undo-{id}"),"action":"undo","rollback":{
                "scope":"conversation","exchange_id":exchange_id,"latest_exchange_id":latest}}),
        )
        .await?;
        self.response(id).await
    }

    async fn finish(self) -> Result<()> {
        self.controller.finish_exchange_owner().await?;
        self.reader.abort();
        let result = self.reader.await;
        assert!(result.is_ok() || result.is_err_and(|error| error.is_cancelled()));
        drop(self.root);
        Ok(())
    }
}

/// A change request with no overall comment, no inline comment, and no review edit gives
/// the model nothing to act on, so admission refuses it and the plan stays in review.
#[tokio::test]
async fn empty_change_request_is_refused_and_plan_stays_in_review() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let exchange_count = fixture.store()?.list_exchange(&fixture.session_id)?.len();
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"empty-change","plan_id":plan.id,"comment":"  "}),
        )
        .await?;
    let response = fixture.response(20).await?;
    assert_eq!(
        response["error"]["code"], "plan_revision_empty",
        "{response}"
    );
    let current = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(current.state, crate::plan::PlanState::AwaitingReview);
    assert_eq!(current.user_revision, plan.user_revision);
    assert_eq!(
        fixture.store()?.list_exchange(&fixture.session_id)?.len(),
        exchange_count
    );
    fixture.finish().await
}

/// Send ordinary review feedback and the occupied proposal path in the same revision input.
#[tokio::test]
async fn request_changes_sends_workspace_drift_with_review_feedback() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let source = fixture.root.path().join("src/change.rs");
    std::fs::create_dir_all(source.parent().context("source path has no parent")?)?;
    std::fs::write(&source, "pub fn workspace_change() {}\n")?;
    fixture
        .script_prose_responses(usize::from(
            plan.generation.budget.max_consecutive_no_progress,
        ))
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,
                "comment":"Rename the callable","annotations":[
                    {"start_line":1,"end_line":1,"body":"Clarify the objective"}]}),
        )
        .await?;
    let response = fixture.response(20).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture
        .settled("revision with stale sources", |fixture| {
            Ok(fixture.plan()?.is_some_and(|current| {
                current.user_revision > plan.user_revision
                    && current.state == crate::plan::PlanState::AwaitingReview
            }))
        })
        .await?;
    let turn = fixture
        .submitted_turns()?
        .into_iter()
        .find(|turn| turn["kind"]["kind"] == "plan_review")
        .context("planner did not receive the review decision")?;
    let feedback = &turn["kind"]["review"]["feedback"];
    assert_eq!(feedback["overall"], "Rename the callable");
    let comments = feedback["comments"].as_str().context("missing comments")?;
    assert!(comments.contains("Clarify the objective"), "{comments}");
    assert!(comments.contains("src/change.rs"), "{comments}");
    assert!(comments.contains("reconcile"), "{comments}");
    assert!(comments.contains("resubmit"), "{comments}");
    fixture.finish().await
}

/// Keep authored paths and skills with the review question and the planner's revision feedback.
#[tokio::test]
async fn review_prompt_draft_reaches_the_owning_provider() -> Result<()> {
    use crate::plan::ReviewAnnotation;
    use crate::plan::review_document::ReadOnlyPlanReview;
    use forge_buffer::identity::{DocumentId, ViewId};

    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let workspace = fixture.root.path();
    let skill = workspace.join(".rulesync/skills/review-draft");
    std::fs::create_dir_all(&skill)?;
    std::fs::write(
        skill.join("SKILL.md"),
        "---\nname: review-draft\ndescription: Review saved evidence.\n---\nInspect the selected evidence.\n",
    )?;
    std::fs::write(workspace.join("review-source.txt"), "Selected evidence")?;
    std::fs::write(workspace.join("replacement.txt"), "Replacement evidence")?;
    let files = crate::plan::PlanFileStore::new(&fixture.controller.data_root, workspace)?;
    let source = files.capture_review_source(
        &fixture.session_id,
        &plan.id,
        Some(plan.model_revision),
        plan.review_digest
            .as_deref()
            .context("review digest is missing")?,
    )?;
    let saved_digest = source.saved_digest.clone();
    let line = source.rendered.navigation.anchor[0].line;
    let document_id = DocumentId("review-draft".into());
    let view = ViewId("plan".into());
    let document = ReadOnlyPlanReview::new(
        document_id.clone(),
        view.clone(),
        source,
        Default::default(),
        None,
    )?;
    let snapshot = document.snapshot();
    let block = &snapshot.block[0];
    let target = &block.metadata.target[0];
    let review = json!({"document":document_id,"revision":snapshot.revision,"view":view,"sequence":1,
        "action":"session.active.plan.question.answer","block":block.id,"position":target.range.start,"target":target.id});
    let store = &fixture.controller.plan_review;
    store.insert(document, store.admit(document_id.clone())?)?;
    let input = json!({"id":"question","kind":"question","attachments":["review-source.txt"],
        "source":{"start_line":line,"end_line":line,"body":"$review-draft Explain this change"}});
    let mut annotations: Vec<ReviewAnnotation> = serde_json::from_value(json!([input]))?;
    store.save_annotations(&document_id, &saved_digest, annotations.clone())?;
    let captured = store
        .questions(&fixture.session_id, serde_json::from_value(review.clone())?)?
        .pop()
        .context("question was not captured")?;
    fixture
        .dispatch(
            20,
            "session.active.plan.question.answer",
            json!({"review":review,"question_ids":["question"]}),
        )
        .await?;
    let response = fixture.response(20).await?;
    assert_eq!(
        response["result"]["annotation"][0]["reply"]["question_attachments"],
        json!(["review-source.txt"]),
        "{response}"
    );
    let registry = fixture.service.registry().await?;
    let children = registry.controller_by_id.read().await.clone();
    let mut read_only_turn = None;
    for child in children.keys().filter(|id| *id != &fixture.session_id) {
        read_only_turn = fixture
            .submitted_inputs_for(child)?
            .into_iter()
            .find(|input| input["turn"]["kind"]["kind"] == "plan_review_question");
        if read_only_turn.is_some() {
            break;
        }
    }
    let input = read_only_turn.context("read-only question was not submitted")?;
    let turn = &input["turn"];
    assert_eq!(
        input["attachments"],
        json!([workspace.join("review-source.txt")])
    );
    assert_eq!(
        turn["kind"]["input"]["skill"],
        json!({"name":"review-draft","arguments":"Explain this change"}),
    );
    assert!(turn["kind"]["context"].is_string());

    annotations[0].attachments = vec!["replacement.txt".into()];
    store.save_annotations(&document_id, &saved_digest, annotations)?;
    assert!(store.annotations(&document_id)?[0].reply.is_none());
    assert!(
        store
            .answer(&document_id, &captured, "Stale answer".into(), 1)
            .is_err()
    );

    fixture
        .script_prose_responses(usize::from(
            plan.generation.budget.max_consecutive_no_progress,
        ))
        .await?;
    fixture.dispatch(21, "session.active.command.apply", json!({
        "action":"request_changes","operation_id":"review-draft-revision","plan_id":plan.id,
        "attachments":["replacement.txt"],
        "annotations":[{"start_line":line,"end_line":line,"body":"$review-draft Revise this change",
            "attachments":["review-source.txt"],"thread_context":"Previous discussion\n"}],
    })).await?;
    let response = fixture.response(21).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture
        .settled("review draft revision", |fixture| {
            Ok(fixture
                .submitted_turns()?
                .iter()
                .any(|turn| turn["kind"]["kind"] == "plan_review"))
        })
        .await?;
    let turn = fixture
        .submitted_turns()?
        .into_iter()
        .find(|turn| turn["kind"]["kind"] == "plan_review")
        .context("planner did not receive the review feedback")?;
    let comment = turn["kind"]["review"]["feedback"]["comments"]
        .as_str()
        .context("planner feedback is missing")?;
    assert!(
        turn["kind"]["review"]["feedback"]["overall"]
            .as_str()
            .is_some_and(|overall| overall.contains("replacement.txt"))
    );
    for expected in [
        "Previous discussion",
        "Inspect the selected evidence.",
        "Revise this change",
        "review-source.txt",
    ] {
        assert!(comment.contains(expected), "{comment}");
    }
    fixture.finish().await
}

/// A revision whose turns never resubmit returns the plan to review at its last submitted
/// revision, records why the revision stopped, and keeps the review comments it was sent.
#[tokio::test]
async fn abandoned_revision_returns_to_review_and_keeps_comments() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
    let working_digest = crate::plan::digest(&std::fs::read(&working)?);
    let comment_path = working.with_file_name(format!("review-annotations-{working_digest}.json"));
    let comments = json!({"source_digest":working_digest,"annotation":[
        {"id":"comment-1","source":{"start_line":1,"end_line":1,"body":"Rename the callable"}}
    ]});
    std::fs::write(&comment_path, serde_json::to_vec(&comments)?)?;
    let budget = plan.generation.budget.max_consecutive_no_progress;
    fixture.script_prose_responses(usize::from(budget)).await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Rename the callable"}),
        )
        .await?;
    fixture.response(20).await?;
    fixture
        .settled("abandoned revision", |fixture| {
            Ok(fixture.plan()?.is_some_and(|current| {
                current.user_revision > plan.user_revision
                    && !matches!(
                        current.state,
                        crate::plan::PlanState::Revising | crate::plan::PlanState::Generating
                    )
            }))
        })
        .await?;
    let current = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(current.state, crate::plan::PlanState::AwaitingReview);
    assert_eq!(current.model_revision, plan.model_revision);
    assert_eq!(current.review_digest, plan.review_digest);
    let stopped = fixture
        .store()?
        .list_plan_lifecycle(&fixture.session_id)?
        .into_iter()
        .filter(|lifecycle| lifecycle.kind == crate::plan::PlanLifecycleKind::RevisionStopped)
        .count();
    assert_eq!(stopped, 1);
    assert_eq!(
        crate::plan::digest(&std::fs::read(&working)?),
        working_digest
    );
    assert_eq!(
        serde_json::from_slice::<Value>(&std::fs::read(&comment_path)?)?,
        comments
    );
    fixture.finish().await
}

/// Requesting changes directly after submission leaves the submission exchange finished.
#[tokio::test]
async fn revision_after_submission_starts_its_own_exchange() -> Result<()> {
    assert_revision_starts_its_own_exchange(None).await
}

/// A later discussion stays finished when the reviewer requests changes.
#[tokio::test]
async fn revision_after_discussion_starts_its_own_exchange() -> Result<()> {
    assert_revision_starts_its_own_exchange(Some("Explain the proposed callable.")).await
}

async fn assert_revision_starts_its_own_exchange(discussion: Option<&str>) -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    if let Some(prompt) = discussion {
        fixture.script_prose_responses(1).await?;
        fixture.prompt(10, prompt).await?;
        fixture
            .settled("discussion", |fixture| {
                Ok(fixture
                    .store()?
                    .latest_exchange(&fixture.session_id)?
                    .is_some_and(|exchange| exchange.is_finished() && exchange.ordinal == 2))
            })
            .await?;
    }
    let previous = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("previous exchange is missing")?;
    fixture
        .script_prose_responses(usize::from(
            plan.generation.budget.max_consecutive_no_progress,
        ))
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Rename the callable"}),
        )
        .await?;
    fixture
        .settled("revision", |fixture| {
            Ok(fixture.plan()?.is_some_and(|current| {
                current.user_revision > plan.user_revision
                    && current.state != crate::plan::PlanState::Revising
            }))
        })
        .await?;
    let store = fixture.store()?;
    let reloaded = store
        .list_exchange(&fixture.session_id)?
        .into_iter()
        .find(|exchange| exchange.id == previous.id)
        .context("previous exchange disappeared")?;
    assert_eq!(
        reloaded.turn.len(),
        previous.turn.len(),
        "revision reopened the previous exchange"
    );
    assert_eq!(reloaded.state(), previous.state());
    assert_eq!(reloaded.completed_at_ms(), previous.completed_at_ms());
    let revision = store
        .list_exchange(&fixture.session_id)?
        .into_iter()
        .find(|exchange| exchange.ordinal == previous.ordinal + 1)
        .context("the revision did not start its own exchange")?;
    assert_eq!(
        revision.opening,
        crate::exchange::ExchangeOpening::task_continuation("Revision requested")
    );
    let request = store
        .list_plan_lifecycle(&fixture.session_id)?
        .into_iter()
        .find(|record| record.kind == crate::plan::PlanLifecycleKind::ChangesRequested)
        .context("revision request is missing")?;
    let anchor = request.anchor.context("revision request has no exchange")?;
    assert_eq!(anchor.exchange_id, revision.id);
    assert_eq!(anchor.node_count, 0);
    fixture.finish().await
}

/// Turning automatic acceptance off also clears execution questions left by an older session.
#[tokio::test]
async fn automatic_acceptance_off_withdraws_legacy_pending_questions() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture
        .dispatch(
            10,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    fixture
        .settled("pending execution questions", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.review_questions()
                    .is_some_and(|questions| questions.has_pending_decisions())
            }))
        })
        .await?;
    fixture.set_plan_acceptance(11, false).await?;
    fixture
        .settled("manual acceptance", |fixture| {
            Ok(fixture
                .controller
                .task_controller
                .current()?
                .is_some_and(|task| !task.auto_accept_plan))
        })
        .await?;
    let plan = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(plan.state, crate::plan::PlanState::AwaitingReview);
    assert!(
        plan.review_questions().is_none(),
        "a question stayed pending"
    );
    fixture.finish().await
}

/// Automatic acceptance keeps Ask mode and goes straight to execution.
#[tokio::test]
async fn automatic_acceptance_keeps_ask() -> Result<()> {
    automatic_acceptance_keeps_mode(crate::session::ApprovalMode::Ask).await
}

/// Automatic acceptance keeps Deny mode and goes straight to execution.
#[tokio::test]
async fn automatic_acceptance_keeps_deny() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = ReviewFixture::open(true).await?;
    fixture
        .controller
        .trace
        .configure_default(crate::trace::LogLevel::Trace)?;
    let original = fixture.plan_in_review().await?;
    let directory =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?
            .authoring_directory(&fixture.session_id, &original.id);
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("before-submit")?,
                        },
                        TestPromptStep::FileWrite {
                            path: directory.join("docs/overview.md").to_string_lossy().into_owned(),
                            text: "# Rename the callable\n\n## Objective\nRename the callable.\n\n## Design\nApply the rename at its owning boundary.\n".into(),
                        },
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":original.id}),
                        },
                        TestPromptStep::CollectionBarrier {
                            id: TestHoldId::new("after-submit")?,
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise-before-deny","plan_id":original.id,"comment":"Rename the callable"}),
        )
        .await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "before-submit".into(),
            },
        )
        .await?;
    fixture.set_plan_acceptance(21, true).await?;
    assert!(fixture.response(21).await?.get("error").is_none());
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "before-submit".into(),
            },
        )
        .await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "after-submit".into(),
            },
        )
        .await?;
    fixture
        .settled_while_running("approval recorded before close", |fixture| {
            let task = fixture.task()?;
            Ok(task.submitted_approval.as_ref().is_some_and(|approval| {
                fixture.plan().is_ok_and(|plan| {
                    plan.is_some_and(|plan| plan.review_digest.as_deref() == Some(&approval.digest))
                })
            }))
        })
        .await?;
    assert_eq!(fixture.task()?.kind(), crate::task::TaskKind::Plan);
    fixture
        .dispatch(
            22,
            "session.active.command.apply",
            json!({
                "operation_id": "deny-during-plan-handoff",
                "action": "permission",
                "change": {"kind": "set_approval", "mode": "deny"},
            }),
        )
        .await?;
    let response = fixture.response(22).await?;
    assert!(response.get("error").is_none(), "{response}");
    assert_eq!(
        fixture
            .store()?
            .load_session(&fixture.session_id)?
            .context("missing session")?
            .approval_mode,
        crate::session::ApprovalMode::Deny,
        "the policy change must commit before the planner closes"
    );
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "after-submit".into(),
            },
        )
        .await?;
    fixture
        .settled("approved revision", |fixture| {
            let task = fixture.task()?;
            Ok(task.kind() == crate::task::TaskKind::Implement && task.entry_accepted())
        })
        .await?;
    assert_eq!(
        fixture.stopped_acceptance_notices(),
        0,
        "/deny canceled plan approval"
    );
    assert_eq!(
        fixture
            .task()?
            .plan_execution
            .as_ref()
            .context("execution was not installed")?
            .execution
            .approval_mode,
        crate::session::ApprovalMode::Deny
    );
    fixture.assert_execution_started_once()?;
    fixture.finish().await
}

/// Automatic acceptance keeps Allow mode and goes straight to execution.
#[tokio::test]
async fn automatic_acceptance_keeps_allow() -> Result<()> {
    automatic_acceptance_keeps_mode(crate::session::ApprovalMode::Allow).await
}

async fn automatic_acceptance_keeps_mode(mode: crate::session::ApprovalMode) -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture
        .dispatch(
            10,
            "session.active.permission.set",
            json!({"operation_id":"set-approval","change":{"kind":"set_approval","mode":mode}}),
        )
        .await?;
    let response = fixture.response(10).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture.set_plan_acceptance(11, true).await?;
    fixture.response(11).await?;
    fixture
        .dispatch(
            12,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"submit-after-enabling","plan_id":plan.id,"comment":"Rename the callable"}),
        )
        .await?;
    fixture
        .settled("execution", |fixture| {
            assert!(
                fixture
                    .plan()?
                    .is_none_or(|plan| plan.review_questions().is_none()),
                "automatic acceptance opened execution questions"
            );
            let task = fixture.task()?;
            Ok(task.kind() == crate::task::TaskKind::Implement && task.entry_accepted())
        })
        .await?;
    let task = fixture.task()?;
    let choice = task
        .plan_execution
        .as_ref()
        .context("missing execution choice")?;
    assert_eq!(choice.execution.approval_mode, mode);
    let session = fixture
        .store()?
        .load_session(&fixture.session_id)?
        .context("missing session")?;
    assert_eq!(session.approval_mode, mode);
    fixture.assert_execution_started_once()?;
    assert_eq!(fixture.stopped_acceptance_notices(), 0);
    fixture.finish().await
}

/// List stale paths before approval and preserve them if acceptance detects later drift.
#[tokio::test]
async fn acceptance_reports_stale_review_paths() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let selection = json!({"plan_id":plan.id,"digest":plan.review_digest});
    fixture
        .dispatch(20, "session.active.plan.freshness", selection.clone())
        .await?;
    let fresh = fixture.response(20).await?;
    assert_eq!(fresh["result"]["paths"], json!([]), "{fresh}");

    std::fs::create_dir(fixture.root.path().join("src"))?;
    std::fs::write(
        fixture.root.path().join("src/change.rs"),
        "pub fn existing() {}\n",
    )?;
    fixture
        .dispatch(21, "session.active.plan.freshness", selection.clone())
        .await?;
    let stale = fixture.response(21).await?;
    let paths = json!(["src/change.rs"]);
    assert_eq!(stale["result"]["paths"], paths, "{stale}");

    fixture
        .dispatch(22, "session.active.plan.accept", selection)
        .await?;
    let refused = fixture.response(22).await?;
    assert_eq!(refused["error"]["code"], "plan_stale", "{refused}");
    assert_eq!(refused["error"]["data"]["paths"], paths, "{refused}");
    let current = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(current.state, crate::plan::PlanState::AwaitingReview);
    assert_eq!(current.user_revision, plan.user_revision);
    assert!(current.review_questions().is_none());
    fixture.finish().await
}

/// Enable the policy without promoting a revision already waiting for review.
#[tokio::test]
async fn enabling_auto_accept_only_affects_later_submissions() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let exchanges = fixture.store()?.list_exchange(&fixture.session_id)?.len();
    fixture.set_plan_acceptance(12, true).await?;
    let response = fixture.response(12).await?;
    assert!(response.get("error").is_none(), "{response}");
    assert!(fixture.task()?.auto_accept_plan);
    let retained = fixture
        .plan()?
        .context("the previous revision must remain in review")?;
    assert_eq!(retained.state, crate::plan::PlanState::AwaitingReview);
    assert_eq!(retained.review_digest, plan.review_digest);
    assert_eq!(
        fixture.store()?.list_exchange(&fixture.session_id)?.len(),
        exchanges
    );
    fixture.accept_implementation(20).await?;
    fixture.finish().await
}

/// An explicit pause holds through `oY`: the acceptance and its questions are recorded, nothing
/// starts, and `/task resume` presents the questions the acceptance raised.
#[tokio::test]
async fn review_acceptance_keeps_an_explicit_pause() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture.pause()?;
    fixture
        .dispatch(
            20,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    let response = fixture.response(20).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture
        .settled("recorded acceptance", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.review
                    .as_ref()
                    .is_some_and(|review| review.execution_request.is_some())
            }))
        })
        .await?;
    let task = fixture.task()?;
    assert_eq!(task.status(), crate::task::TaskStatus::Paused);
    assert_eq!(task.kind(), crate::task::TaskKind::Plan);
    assert_eq!(
        fixture.entered_execution_rows()?,
        0,
        "a paused acceptance announced execution"
    );
    fixture.resume(21).await?;
    fixture
        .settled("resume", |fixture| {
            Ok(fixture.task()?.status() != crate::task::TaskStatus::Paused)
        })
        .await?;
    let plan = fixture.plan()?.context("planning task disappeared")?;
    assert!(
        plan.review_questions()
            .is_some_and(|questions| questions.has_pending_decisions()),
        "resume did not present the recorded acceptance's questions"
    );
    assert_eq!(fixture.entered_execution_rows()?, 0);
    fixture.answer_acceptance(30).await?;
    fixture
        .settled("execution", |fixture| {
            Ok(fixture.task()?.kind() == crate::task::TaskKind::Implement)
        })
        .await?;
    assert_eq!(fixture.entered_execution_rows()?, 1);
    fixture.finish().await
}

/// An acceptance whose questions were answered before the pause is carried out at once by
/// `/task resume`.
#[tokio::test]
async fn resume_carries_out_an_acceptance_recorded_while_paused() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture
        .dispatch(
            20,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    fixture.response(20).await?;
    fixture
        .settled("acceptance questions", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.review_questions().is_some()))
        })
        .await?;
    fixture.pause()?;
    fixture.answer_acceptance(21).await?;
    fixture.settled("recorded acceptance", |_| Ok(true)).await?;
    let task = fixture.task()?;
    assert_eq!(task.status(), crate::task::TaskStatus::Paused);
    assert_eq!(
        task.kind(),
        crate::task::TaskKind::Plan,
        "a paused plan entered Execute"
    );
    fixture.resume(30).await?;
    fixture
        .settled("execution", |fixture| {
            Ok(fixture.task()?.kind() == crate::task::TaskKind::Implement)
        })
        .await?;
    fixture.finish().await
}

/// An interrupt with nothing running leaves a plan that waits for review waiting.
///
/// Cancellation paused every unfinished task, so a `Ctrl-C` after submission turned the plan
/// into `plan · review · paused` beside a status that still said it waited for review.
#[tokio::test]
async fn idle_interrupt_keeps_a_plan_in_review_waiting() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    fixture.plan_in_review().await?;
    fixture
        .dispatch(
            30,
            "session.active.turn.cancel",
            json!({"operation_id":"idle-cancel","restore_prompt_if_no_output":true}),
        )
        .await?;
    fixture.response(30).await?;
    fixture.settled("idle interrupt", |_| Ok(true)).await?;
    let task = fixture
        .controller
        .task_controller
        .current()?
        .context("planning task disappeared")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Waiting);
    fixture.finish().await
}

/// Shutting the owner down leaves a plan that waits for review waiting, so a restarted session
/// opens it in review rather than as `plan · review · paused`.
#[tokio::test]
async fn shutdown_keeps_a_plan_in_review_waiting() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    fixture.plan_in_review().await?;
    let store = fixture.store()?;
    let session_id = fixture.session_id.clone();
    fixture.service.shutdown(Duration::from_secs(2)).await?;
    let task = store
        .load_active_task(&session_id)?
        .context("planning task disappeared")?;
    assert_eq!(task.status(), crate::task::TaskStatus::Waiting);
    fixture.reader.abort();
    Ok(())
}

#[tokio::test]
async fn submitted_plan_keeps_its_artifact_and_transcript_row() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let store = fixture.store()?;
    let exchange = store
        .latest_exchange(&fixture.session_id)?
        .context("the submitting exchange is missing")?;
    let connection = crate::storage::test::raw_connection(&fixture.controller.data_root)?;
    let retained: i64 = connection.query_row(
        "SELECT count(*) FROM notice
         WHERE session_id = ?1 AND exchange_id = ?2 AND plan_id = ?3
           AND plan_revision = 1 AND artifact_id IS NOT NULL
           AND heading LIKE 'Plan submitted:%'",
        rusqlite::params![fixture.session_id, exchange.id, plan.id],
        |row| row.get(0),
    )?;
    assert_eq!(
        retained, 1,
        "the submitting exchange lost its anchored review artifact"
    );
    let lines = fixture.preview_lines(20).await?;
    assert_eq!(
        lines
            .iter()
            .filter(|line| line.contains("Plan submitted") && line.contains("revision 1"))
            .count(),
        1,
        "saved preview must show the submitted revision once: {lines:?}"
    );
    fixture.finish().await
}

/// A plan waiting for review after an abrupt close stays waiting once the next owner recovers
/// the session, as it does after a clean shutdown: recovery pauses only work that was running.
#[tokio::test]
async fn abrupt_close_keeps_a_plan_in_review_waiting() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    fixture.plan_in_review().await?;
    let owner = fixture
        .controller
        .exchange_task
        .lock()
        .await
        .take()
        .context("planning session has no exchange owner")?;
    owner.abort();
    assert!(owner.await.is_err_and(|error| error.is_cancelled()));
    fixture
        .controller
        .input_stopping
        .store(true, std::sync::atomic::Ordering::Release);
    fixture
        .controller
        .coordinator
        .submissions
        .changed
        .notify_one();
    fixture
        .controller
        .stop_session_tasks("before replacement recovery")
        .await?;
    fixture.controller.broker.lock().await.release_lease()?;

    {
        let mut store = fixture.store()?;
        let session_id = &fixture.session_id;
        store.lock_session(session_id, "replacement-review-owner")?;
        store.interrupt_detached_execution(session_id)?;
        let task = store
            .load_active_task(session_id)?
            .context("planning task disappeared")?;
        assert_eq!(task.status(), crate::task::TaskStatus::Waiting);
    }
    fixture.finish().await
}

/// `oY` with an empty decision comment and automatic acceptance off: the saved inline comment
/// is revised first, and the revision returns to review instead of entering Execute.
#[tokio::test]
async fn manual_acceptance_revises_a_saved_comment_first() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture.save_comment(&plan, "Rename the callable to compute_total")?;
    fixture
        .dispatch(
            20,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    let accepted = fixture.response(20).await?;
    assert!(accepted.get("error").is_none(), "{accepted}");
    fixture
        .settled("acceptance questions", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.review_questions().is_some()))
        })
        .await?;
    fixture.answer_acceptance(21).await?;
    // Settle on either outcome, so a plan that skipped its revision fails the assertion below
    // instead of the wait.
    fixture
        .settled("revision", |fixture| {
            Ok(fixture.task()?.kind() == crate::task::TaskKind::Implement
                || fixture.plan()?.is_some_and(|current| {
                    current.model_revision > plan.model_revision
                        && current.state == crate::plan::PlanState::AwaitingReview
                }))
        })
        .await?;
    fixture.assert_revised_before_accepted("compute_total", false)?;
    assert_eq!(
        fixture.entered_execution_rows()?,
        0,
        "the revision announced execution"
    );
    fixture.accept_and_answer(40).await?;
    fixture
        .settled("execution", |fixture| {
            Ok(fixture.task()?.kind() == crate::task::TaskKind::Implement)
        })
        .await?;
    assert_eq!(fixture.entered_execution_rows()?, 1);
    fixture.finish().await
}

/// The provider thread keeps a cancelled plan's turns, so the next plan's first turn says the
/// cancelled plan must not be continued.
#[tokio::test]
async fn new_plan_after_a_cancelled_plan_says_so() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let cancelled = fixture.plan_in_review().await?;
    fixture.clear_task(10).await?;
    fixture
        .settled("cancellation", |fixture| {
            Ok(fixture.controller.task_controller.current()?.is_none())
        })
        .await?;
    fixture.start_plan(11, "Add a second callable").await?;
    fixture
        .settled("second plan", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.id != cancelled.id && plan.state == crate::plan::PlanState::AwaitingReview
            }))
        })
        .await?;
    let task = fixture.task()?;
    let entry = serde_json::to_string(
        &task
            .entry
            .as_ref()
            .context("the new plan has no entry")?
            .instruction,
    )?;
    assert!(
        entry.contains("plan_abandoned") && entry.contains(&cancelled.title),
        "the new plan's first turn did not say the earlier plan was cancelled: {entry}"
    );
    fixture.finish().await
}

/// Explicit review sends a saved comment back to planning before approving the next submission.
#[tokio::test(start_paused = true)]
async fn automatic_acceptance_in_review_revises_a_saved_comment_first() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture.save_comment(&plan, "Rename the callable to compute_total")?;
    fixture.set_plan_acceptance(20, true).await?;
    fixture.response(20).await?;
    fixture
        .dispatch(
            21,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest,"approval_mode":"allow"}),
        )
        .await?;
    let response = fixture.response(21).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture
        .settled("revised acceptance", |fixture| {
            let task = fixture.task()?;
            Ok(task.kind() == crate::task::TaskKind::Implement && task.entry_accepted())
        })
        .await?;
    fixture.assert_revised_before_accepted("compute_total", true)?;
    fixture.assert_execution_started_once()?;
    assert_eq!(fixture.stopped_acceptance_notices(), 0);
    fixture.finish().await
}

/// A draft turn the provider fails leaves the plan failed, not drafting with nothing running,
/// so `/plan retry` starts the draft again and the planner can submit.
#[tokio::test]
async fn failed_draft_turn_is_retryable() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestInputAcceptance, TestPromptScript, TestPromptTerminal};
    let fixture = ReviewFixture::open(true).await?;
    fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: Vec::new(),
                    terminal: TestPromptTerminal::Failed(
                        forge_provider_api::error::ProviderFailureKind::Protocol,
                    ),
                },
            },
        )
        .await?;
    fixture.start_plan(3, "Add an isolated callable").await?;
    fixture
        .settled("failed draft", |fixture| {
            Ok(fixture.task()?.status() == crate::task::TaskStatus::Failed)
        })
        .await?;
    fixture.resume(4).await?;
    fixture
        .settled("retried draft", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.state == crate::plan::PlanState::AwaitingReview))
        })
        .await?;
    fixture.finish().await
}

/// `/task resume` on a task that is not paused is refused with a reason the editor shows.
#[tokio::test]
async fn resume_of_a_running_task_says_why_it_was_refused() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    fixture.plan_in_review().await?;
    fixture
        .dispatch(
            20,
            "session.active.goal.resume",
            json!({"operation_id":"resume-20"}),
        )
        .await?;
    let response = fixture.response(20).await?;
    let message = response
        .pointer("/error/message")
        .and_then(Value::as_str)
        .unwrap_or_default();
    assert!(message.contains("nothing to resume"), "{response}");
    fixture.finish().await
}

/// Execution refuses an acceptance whose proposed file appeared in the workspace after review.
/// The editor's reply names that reason, and the refused decision is withdrawn: no acceptance
/// question stays pending and no recorded acceptance replays it later.
#[tokio::test]
async fn refused_acceptance_withdraws_its_decision_and_says_why() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture
        .dispatch(
            20,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    fixture.response(20).await?;
    fixture
        .settled("acceptance questions", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.review_questions().is_some()))
        })
        .await?;
    let workspace = fixture.root.path().join("src");
    std::fs::create_dir_all(&workspace)?;
    std::fs::write(
        workspace.join("change.rs"),
        "pub fn requested_change() {}\n",
    )?;
    let reply = fixture.answer_acceptance(21).await?;
    let message = reply
        .pointer("/error/message")
        .and_then(Value::as_str)
        .unwrap_or_default();
    assert!(message.contains("already exists"), "{reply}");
    let current = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(current.state, crate::plan::PlanState::AwaitingReview);
    assert!(
        current.review_questions().is_none(),
        "an acceptance question stayed pending"
    );
    assert!(
        current
            .review
            .as_ref()
            .is_none_or(|review| review.execution_request.is_none()),
        "the refused acceptance stayed recorded"
    );
    fixture.finish().await
}

/// A check toggled on and off again during review leaves the submitted plan unchanged, so accepting
/// it creates no user revision and executes the revision the planner submitted.
#[tokio::test]
async fn acceptance_after_an_undone_check_toggle_creates_no_revision() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let config_path = fixture.root.path().join(".forge.json");
    let mut config: Value = serde_json::from_slice(&std::fs::read(&config_path)?)?;
    config["checks"] = json!([{"name":"build","command":{"type":"build","run":{
        "select":[{"type":"all","argv":["must-not-run"]}]
    }}}]);
    std::fs::write(&config_path, serde_json::to_vec(&config)?)?;
    let mut plan = fixture.plan_in_review().await?;
    for (id, invocations) in [
        (
            20,
            json!([{"check":"build","operation":"run","select":{"type":"all"}}]),
        ),
        (21, json!([])),
    ] {
        fixture
            .dispatch(
                id,
                "session.active.plan.check.update",
                json!({"plan_id":plan.id,"digest":plan.review_digest,
                    "expected_version":plan.document_version,"invocations":invocations}),
            )
            .await?;
        let reply = fixture.response(id).await?;
        assert!(reply.get("error").is_none(), "{reply}");
        plan = fixture.plan()?.context("planning task disappeared")?;
    }
    fixture
        .dispatch(
            22,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest}),
        )
        .await?;
    fixture.response(22).await?;
    fixture
        .settled("acceptance questions", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.review_questions().is_some()))
        })
        .await?;
    fixture.answer_acceptance(23).await?;
    fixture
        .settled("execution", |fixture| {
            Ok(fixture.task()?.kind() == crate::task::TaskKind::Implement)
        })
        .await?;
    let kinds = fixture
        .store()?
        .list_plan_lifecycle(&fixture.session_id)?
        .into_iter()
        .map(|event| (event.kind, event.model_revision))
        .collect::<Vec<_>>();
    assert!(
        !kinds
            .iter()
            .any(|(kind, _)| *kind == crate::plan::PlanLifecycleKind::RevisionCreated),
        "an undone check toggle created a revision: {kinds:?}"
    );
    assert!(
        kinds.contains(&(crate::plan::PlanLifecycleKind::Accepted, 1)),
        "{kinds:?}"
    );
    fixture.finish().await
}

/// Cancellation preserves authored work for reopening and leaves empty drafts out of the picker.
#[tokio::test]
async fn cancelled_plan_preserves_the_draft_for_reopening() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let empty = files.prepare_entry(&fixture.session_id, "Empty draft".into(), None, 100)?;
    fixture.store()?.save_plan(&empty.record)?;
    let authoring = files.authoring_directory(&fixture.session_id, &plan.id);
    let overview_path = authoring.join("docs/overview.md");
    let draft = format!(
        "{}\n## Follow-up\n\nKeep this unsubmitted draft note.\n",
        std::fs::read_to_string(&overview_path)?
    );
    std::fs::write(&overview_path, &draft)?;
    fixture.clear_task(10).await?;
    fixture
        .settled("cancellation", |fixture| {
            Ok(fixture.controller.task_controller.current()?.is_none())
        })
        .await?;
    assert_eq!(std::fs::read_to_string(&overview_path)?, draft);
    fixture.dispatch(11, "session.plan.list", json!({})).await?;
    let response = fixture.response(11).await?;
    let choices = response["result"]
        .as_array()
        .context("plan choices missing")?;
    assert_eq!(choices.len(), 1, "{response}");
    assert_eq!(choices[0]["id"], plan.id);
    assert_eq!(choices[0]["state"], "cancelled");
    assert!(std::path::Path::new(&plan.working_path).exists());
    let snapshot = fixture.controller.observer.snapshot()?;
    assert!(
        snapshot
            .artifact
            .iter()
            .all(|artifact| artifact.id != plan.id),
        "the cancelled plan stayed in the artifact list"
    );
    fixture.script_prose_responses(1).await?;
    fixture
        .dispatch(
            12,
            "session.active.command.apply",
            json!({"action":"fork","plan_id":plan.id,"operation_id":"reopen-draft"}),
        )
        .await?;
    let response = fixture.response(12).await?;
    assert!(response.get("error").is_none(), "{response}");
    let reopened = fixture.plan()?.context("reopened plan missing")?;
    assert_ne!(reopened.id, plan.id);
    assert_eq!(
        std::fs::read_to_string(
            files
                .authoring_directory(&fixture.session_id, &reopened.id)
                .join("docs/overview.md")
        )?,
        draft
    );
    fixture.finish().await
}

/// Planning without definitions starts drafting without changing the editing preference.
#[tokio::test]
async fn check_setup_leaves_the_check_editing_setting_unchanged() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    let fixture = ReviewFixture::open(false).await?;
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let hold = control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
    fixture.start_plan(3, "Add an isolated callable").await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: hold_id.clone(),
            },
        ),
    )
    .await??;
    assert_eq!(
        fixture.plan()?.map(|plan| plan.state),
        Some(crate::plan::PlanState::Generating)
    );
    let check_editing = || {
        fixture
            .controller
            .observer
            .check_editing
            .load(std::sync::atomic::Ordering::Acquire)
    };
    assert!(!check_editing(), "check setup changed the session setting");
    fixture.clear_task(4).await?;
    fixture
        .settled("cancelled setup", |fixture| {
            Ok(fixture.controller.task_controller.current()?.is_none())
        })
        .await?;
    assert!(!check_editing());
    fixture.finish().await
}

/// A review edit that a plan discussion delivered retires with the revision the discussion led
/// to, so the next decision does not report it again. The discussion carries the edit and the
/// saved comment pending on the plan; the mock planner then rewrites its draft from scratch and
/// submits, as a model that writes whole files does.
#[tokio::test]
async fn edits_a_discussion_delivered_retire_with_the_revision_it_led_to() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let config_path = fixture.root.path().join(".forge.json");
    let mut config: Value = serde_json::from_slice(&std::fs::read(&config_path)?)?;
    config["checks"] = json!([{"name":"build","command":{"type":"build","run":{
        "select":[{"type":"all","argv":["must-not-run"]}]
    }}}]);
    std::fs::write(&config_path, serde_json::to_vec(&config)?)?;
    let plan = fixture.plan_in_review().await?;
    fixture
        .dispatch(
            20,
            "session.active.plan.check.update",
            json!({"plan_id":plan.id,"digest":plan.review_digest,
                "expected_version":plan.document_version,
                "invocations":[{"check":"build","operation":"run","select":{"type":"all"}}]}),
        )
        .await?;
    let reply = fixture.response(20).await?;
    assert!(reply.get("error").is_none(), "{reply}");
    let plan = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(plan.manual_changes.len(), 1, "{:?}", plan.manual_changes);
    fixture.save_comment(&plan, "Say whether zero parts are rejected.")?;
    fixture.prompt(21, "Explain the design.").await?;
    fixture
        .settled("discussion revision", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.state == crate::plan::PlanState::AwaitingReview && plan.model_revision == 2
            }))
        })
        .await?;
    let plan = fixture.plan()?.context("planning task disappeared")?;
    assert!(
        plan.manual_changes.is_empty() && plan.unplaced_review_comments.is_empty(),
        "the delivered review stayed pending on the next revision: {:?} {:?}",
        plan.manual_changes,
        plan.unplaced_review_comments
    );
    fixture
        .dispatch(
            22,
            "session.active.plan.changes.request",
            json!({"plan_id":plan.id,"digest":plan.review_digest,"comment":"Tighten the design."}),
        )
        .await?;
    let reply = fixture.response(22).await?;
    assert!(reply.get("error").is_none(), "{reply}");
    fixture
        .settled("requested revision", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.state == crate::plan::PlanState::AwaitingReview && plan.model_revision == 3
            }))
        })
        .await?;
    let revision_turns = fixture
        .store()?
        .list_exchange(&fixture.session_id)?
        .into_iter()
        .map(|exchange| serde_json::to_string(&exchange.turn))
        .collect::<serde_json::Result<Vec<_>>>()?;
    let requested = revision_turns
        .iter()
        .find(|turn| turn.contains("Tighten the design."))
        .context("no turn carried the revision request")?;
    assert!(
        !requested.contains("set_check") && !requested.contains("zero parts"),
        "the revision request replayed review from an earlier revision: {requested}"
    );
    fixture.finish().await
}

/// Submission refreshes stale captures and lets the planner retry in the same task.
#[tokio::test]
async fn submission_refreshes_changed_sources_before_resubmission() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let source = fixture.root.path().join("existing.rs");
    std::fs::write(&source, "pub fn existing() { configure_color(); }\n")?;
    crate::plan::capture_fixture_source(&files, &fixture.session_id, &plan.id, "existing.rs")?;
    let proposal = files
        .authoring_directory(&fixture.session_id, &plan.id)
        .join("files/existing.rs");
    let proposed = "/// Existing callable.\npub fn existing();\n/// Add a callable.\npub fn added();\nAlgorithm\n  return true\n";
    std::fs::write(&proposal, proposed)?;
    std::fs::write(&source, "pub fn existing() {}\n")?;
    let config = fixture.root.path().join("settings.toml");
    std::fs::write(&config, "size = 1\n")?;
    crate::plan::capture_fixture_source(&files, &fixture.session_id, &plan.id, "settings.toml")?;
    let deleted_proposal = files
        .authoring_directory(&fixture.session_id, &plan.id)
        .join("files/settings.toml");
    std::fs::remove_file(&deleted_proposal)?;
    std::fs::write(&config, "size = 2\n")?;
    let obsolete = fixture.root.path().join("obsolete.rs");
    std::fs::write(&obsolete, "pub fn obsolete() {}\n")?;
    crate::plan::capture_fixture_source(&files, &fixture.session_id, &plan.id, "obsolete.rs")?;
    std::fs::remove_file(proposal.with_file_name("obsolete.rs"))?;
    std::fs::remove_file(obsolete)?;
    fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id}),
                        },
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id}),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.dispatch(20, "session.active.command.apply", json!({"action":"request_changes","operation_id":"resubmit","plan_id":plan.id,"comment":"Resubmit the draft."})).await?;
    fixture
        .settled("resubmission", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| plan.model_revision == 2))
        })
        .await?;
    let design = files
        .read_submitted_document(&fixture.session_id, &plan.id, 2)?
        .design
        .unwrap();
    design.check_workspace(fixture.root.path())?;
    assert_eq!(design.proposed_source["existing.rs"], proposed);
    assert!(!deleted_proposal.exists());
    assert!(!design.proposed_source.contains_key("settings.toml"));
    assert!(!design.baseline.contains_key("obsolete.rs"));
    {
        let presentation = fixture.controller.presentation.lock().unwrap();
        let revision = presentation
            .latest_resident_exchange()
            .context("missing resident revision exchange")?;
        for message in [
            "Draft not submitted",
            "No changes to captured declarations",
            "-size = 1",
            "+size = 2",
            "-pub fn obsolete();",
            "resubmit it as is",
        ] {
            assert!(
                revision
                    .tools()
                    .any(|(_, tool)| tool.output.contains(message)),
                "missing submission feedback: {message}"
            );
        }
    }
    fixture.finish().await
}

/// A package omitted from the plan leaves its dependencies unverified without recursively
/// qualifying the same missing name through a wildcard in the proposed crate root.
#[tokio::test]
async fn submission_with_an_uncaptured_package_and_wildcard_reaches_review() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let directory = files.authoring_directory(&fixture.session_id, &plan.id);
    let write = |path: &str, text: &str| TestPromptStep::FileWrite {
        path: directory.join(path).to_string_lossy().into_owned(),
        text: text.into(),
    };
    fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        write("files/Cargo.toml", "[workspace]\nmembers = []\n"),
                        write(
                            "files/engine/src/lib.rs",
                            "pub use bridge::AppDefinition;\npub use runtime::{executor::*, fetch::*, macros::*};\n",
                        ),
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id}),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes",
        "operation_id":"wildcard-revision","plan_id":plan.id,"comment":"Expose the bridge type."}),
        )
        .await?;
    fixture
        .settled("wildcard submission", |fixture| {
            Ok(fixture.plan()?.is_some_and(|plan| {
                plan.state == crate::plan::PlanState::AwaitingReview && plan.model_revision == 2
            }))
        })
        .await?;
    let document = files.read_submitted_document(&fixture.session_id, &plan.id, 2)?;
    let design = document.design.context("missing declaration design")?;
    let report = design
        .parsed()?
        .validation
        .as_ref()
        .context("missing validation report")?;
    let lookup = report
        .diagnostic
        .iter()
        .find(|entry| entry.reference == "bridge::AppDefinition")
        .context("missing warning for the uncaptured dependency")?;
    assert!(
        !lookup.error && lookup.reason.contains("unavailable"),
        "{lookup:?}"
    );
    fixture.finish().await
}

/// The live transcript draws `Plan submitted` as soon as the submission is committed, while the
/// turn that submitted it still runs, so it shows the same rows a restored transcript shows.
#[tokio::test]
async fn live_transcript_shows_a_submission_before_its_turn_settles() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let fixture = ReviewFixture::open(true).await?;
    let transcript = forge_buffer::identity::DocumentId("transcript:live-submission".into());
    fixture.controller.presentation.lock().unwrap().open(
        transcript.clone(),
        forge_buffer::identity::ViewId("view:live-submission".into()),
        forge_buffer::width::WidthProfile::default(),
    )?;
    let plan = fixture.plan_in_review().await?;
    let directory =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?
            .authoring_directory(&fixture.session_id, &plan.id);
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::FileWrite {
                            path: directory.join("docs/overview.md").to_string_lossy().into_owned(),
                            text: "# Implement the requested change\n\n## Objective\nRename the callable.\n\n## Background\nThe review asked for a clearer name.\n\n## Design\nApply the rename at its owning boundary.\n\n## Manual checks\n- Confirm the renamed interface behaves as designed.\n".into(),
                        },
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id}),
                        },
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("revision-submitted")?,
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Response,
                            text: "Submitted the revised plan.".into(),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Rename the callable"}),
        )
        .await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "revision-submitted".into(),
            },
        ),
    )
    .await??;
    let submitted = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(
        submitted.model_revision, 2,
        "the revision was not submitted"
    );
    let rows = {
        let mut presentation = fixture.controller.presentation.lock().unwrap();
        let previous = presentation.snapshot(&transcript)?.revision;
        presentation.sync(&transcript, previous)?;
        presentation
            .snapshot(&transcript)?
            .block
            .iter()
            .flat_map(|block| block.text.rows().map(str::to_owned).collect::<Vec<_>>())
            .collect::<Vec<_>>()
    };
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "revision-submitted".into(),
            },
        )
        .await?;
    assert!(
        rows.iter()
            .any(|row| row.contains("Plan submitted") && row.contains("revision 2")),
        "the live transcript omitted the submission: {rows:#?}"
    );
    assert_eq!(
        rows.iter()
            .filter(|row| row.contains("Plan revision requested:"))
            .count(),
        1,
        "the live transcript must show one opening review decision: {rows:#?}"
    );
    assert!(
        !rows.iter().any(|row| row.ends_with("Revision requested")),
        "the revision entry duplicated the decision heading: {rows:#?}"
    );
    fixture
        .settled("revision", |fixture| {
            Ok(fixture
                .plan()?
                .is_some_and(|plan| plan.state == crate::plan::PlanState::AwaitingReview))
        })
        .await?;
    fixture.finish().await
}

/// An explicit approval waits for the submitting exchange without starting implementation early.
#[tokio::test(start_paused = true)]
async fn acceptance_during_an_unsettled_revision_turn_runs_after_it_settles() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let fixture = ReviewFixture::open(true).await?;
    fixture
        .controller
        .trace
        .configure_default(crate::trace::LogLevel::Trace)?;
    let plan = fixture.plan_in_review().await?;
    let directory =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?
            .authoring_directory(&fixture.session_id, &plan.id);
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::FileWrite {
                            path: directory.join("docs/overview.md").to_string_lossy().into_owned(),
                            text: "# Implement the requested change\n\n## Objective\nRename the callable.\n\n## Background\nThe review asked for a clearer name.\n\n## Design\nApply the rename at its owning boundary.\n\n## Manual checks\n- Confirm the renamed interface behaves as designed.\n".into(),
                        },
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id}),
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Response,
                            text: "Submitted the revised plan.".into(),
                        },
                        TestPromptStep::CollectionBarrier {
                            id: TestHoldId::new("revision-unsettled")?,
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Rename the callable"}),
        )
        .await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "revision-unsettled".into(),
            },
        )
        .await?;
    let revised = fixture.plan()?.context("planning task disappeared")?;
    assert_eq!(revised.model_revision, 2, "the revision was not submitted");
    let operation_id = "approve-open-revision".to_owned();
    fixture
        .dispatch(
            21,
            "session.active.command.apply",
            json!({
                "action": "execute",
                "operation_id": operation_id,
                "plan_id":revised.id,
                "digest":revised.review_digest,
                "approval_mode":"allow",
            }),
        )
        .await?;
    let response = fixture.response(21).await?;
    assert!(response.get("error").is_none(), "{response}");
    {
        assert_eq!(
            fixture.task()?.kind(),
            crate::task::TaskKind::Plan,
            "execution started before the revision turn settled"
        );
        fixture
            .dispatch(
                22,
                "session.active.command.apply",
                json!({
                    "action": "permission",
                    "operation_id": "deny-while-review-approval-waits",
                    "change": {"kind":"set_approval","mode":"deny"},
                }),
            )
            .await?;
        let response = fixture.response(22).await?;
        assert!(response.get("error").is_none(), "{response}");
        control
            .dispatch(
                &fixture.session_id,
                MockResponseCommand::Release {
                    id: "revision-unsettled".into(),
                },
            )
            .await?;
    }
    fixture
        .settled("accepted revision", |fixture| {
            Ok(fixture.stopped_acceptance_notices() > 0
                || fixture
                    .store()?
                    .list_exchange(&fixture.session_id)?
                    .iter()
                    .any(|exchange| {
                        matches!(
                            &exchange.opening,
                            crate::exchange::ExchangeOpening::TaskStarted { start }
                                if start.kind == crate::task::TaskKind::Implement
                        )
                    }))
        })
        .await?;
    if fixture.stopped_acceptance_notices() != 0 {
        let store = fixture.store()?;
        let receipt = store.terminal_disposition(
            &fixture.session_id,
            &format!("plan_acceptance:{operation_id}"),
        )?;
        let saved = store.latest_exchange(&fixture.session_id)?;
        let presentation = fixture.controller.presentation.lock().unwrap();
        let resident = saved
            .as_ref()
            .and_then(|exchange| presentation.resident_exchange(&exchange.id));
        let describe = |exchange: &crate::exchange::Exchange| {
            (
                exchange.id.clone(),
                exchange.state(),
                exchange
                    .turn
                    .last()
                    .map(|turn| (turn.id().to_owned(), turn.state())),
                exchange.finalization_error.clone(),
            )
        };
        anyhow::bail!(
            "automatic acceptance stopped with receipt {receipt:?}, saved {:?}, resident {:?}: {:?}",
            saved.as_ref().map(describe),
            resident.map(describe),
            fixture.trace_events("plan.acceptance_"),
        );
    }
    assert_eq!(
        fixture.task()?.kind(),
        crate::task::TaskKind::Implement,
        "the revision was never accepted"
    );
    fixture.assert_execution_started_once()?;
    fixture.finish().await
}

/// Rolling back the exchange that started a plan removes the plan from the session's artifacts
/// once the plan was accepted, as it does while the plan is in review: the winbar count and the
/// artifact picker no longer offer a plan whose start the transcript no longer shows.
#[tokio::test]
async fn rolling_back_an_accepted_plan_start_removes_its_artifact() -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        node::NodeKind,
        patch::BufferSnapshot,
    };

    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let opened_activity = {
        fixture
            .settled("closed plan submission", |fixture| {
                let store = fixture.store()?;
                let Some(exchange) = store.latest_exchange(&fixture.session_id)? else {
                    return Ok(false);
                };
                store.has_exchange_summary(&fixture.session_id, &exchange.id)
            })
            .await?;
        let store = fixture.store()?;
        let exchange = store
            .latest_exchange(&fixture.session_id)?
            .context("missing closed planning exchange")?;
        let document = DocumentId("acceptance-refresh".into());
        let view = ViewId("acceptance-refresh-view".into());
        let width = forge_buffer::width::WidthProfile::default();
        let opened = fixture
            .service
            .document(
                Some(fixture.session_id.clone()),
                PresentationRequest::Open {
                    document: document.clone(),
                    view: view.clone(),
                    width: width.clone(),
                },
                &fixture.sink,
            )
            .await?;
        let snapshot: BufferSnapshot = serde_json::from_value(opened["transcript"].clone())?;
        let activity = snapshot
            .block
            .iter()
            .find_map(|block| {
                block.metadata.node.as_ref().filter(|node| {
                    node.kind == NodeKind::Exchange
                        && block.metadata.transcript_exchange.as_deref()
                            == Some(exchange.id.as_str())
                })
            })
            .context("missing closed planning activity")?;
        fixture
            .service
            .document(
                Some(fixture.session_id.clone()),
                serde_json::from_value(json!({
                    "operation":"node", "document":document, "view":view, "sequence":1,
                    "node":activity.id.0, "generation":activity.generation,
                    "action":"set_expansion", "expanded":true, "rows":1, "width":width,
                }))?,
                &fixture.sink,
            )
            .await?;
        Some((document, exchange.id))
    };
    fixture.accept_and_answer(20).await?;
    fixture
        .settled("accepted plan execution settled", |fixture| {
            // A finished exchange can still have a queued execution continuation. Wait for
            // execution to stop requesting work before undo captures the rollback authority.
            let store = fixture.store()?;
            Ok(store
                .load_plan(&plan.id)?
                .is_some_and(|plan| plan.state == crate::plan::PlanState::Accepted)
                && fixture.entered_execution_rows()? == 1
                && fixture
                    .controller
                    .task_controller
                    .current()?
                    .is_none_or(|task| task.next_action() != crate::task::TaskNextAction::Model)
                && store
                    .latest_exchange(&fixture.session_id)?
                    .is_some_and(|exchange| exchange.ordinal > 1 && exchange.is_finished()))
        })
        .await?;
    if let Some((document, exchange_id)) = opened_activity {
        let snapshot = fixture
            .controller
            .presentation
            .lock()
            .unwrap()
            .snapshot(&document)?;
        let notice_owners = snapshot
            .block
            .iter()
            .filter(|block| {
                block
                    .text
                    .rows()
                    .any(|row| row.contains("Approved plan entered execution"))
            })
            .map(|block| block.metadata.transcript_exchange.as_deref())
            .collect::<Vec<_>>();
        assert_eq!(
            notice_owners,
            [Some(exchange_id.as_str())],
            "the open transcript should show one committed acceptance for the planning exchange"
        );
    }
    let start = fixture
        .store()?
        .list_exchange(&fixture.session_id)?
        .into_iter()
        .next()
        .context("the plan start exchange is missing")?;
    let response = fixture.undo_conversation(30, &start.id).await?;
    assert!(response.get("error").is_none(), "{response}");
    let snapshot = fixture.controller.observer.snapshot()?;
    assert!(
        snapshot
            .artifact
            .iter()
            .all(|artifact| artifact.id != plan.id),
        "the rolled-back plan stayed in the artifact list"
    );
    fixture.finish().await
}

/// Rolling back a discussion exchange while the plan waits in review, with nothing running,
/// leaves the plan in review as it was: a plan waiting for the user would not continue by itself,
/// so the rollback has nothing to pause.
#[tokio::test]
async fn rolling_back_a_discussion_keeps_the_plan_in_review() -> Result<()> {
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    fixture.script_prose_responses(1).await?;
    fixture.prompt(10, "Explain the proposed callable.").await?;
    fixture
        .settled("discussion", |fixture| {
            Ok(fixture
                .store()?
                .latest_exchange(&fixture.session_id)?
                .is_some_and(|exchange| exchange.is_finished() && exchange.ordinal == 2))
        })
        .await?;
    let discussion = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("discussion exchange is missing")?;
    let response = fixture.undo_conversation(20, &discussion.id).await?;
    assert!(response.get("error").is_none(), "{response}");
    assert_eq!(fixture.task()?.status(), crate::task::TaskStatus::Waiting);
    let current = fixture.plan()?.context("the plan disappeared")?;
    assert_eq!(current.id, plan.id);
    assert_eq!(current.state, crate::plan::PlanState::AwaitingReview);
    assert_eq!(current.model_revision, plan.model_revision);
    fixture.finish().await
}

/// A `/compact` that stops a revision turn runs that turn again with the review it was given:
/// the change request, the saved comments, and the edits, together with the notice that says
/// why the turn runs again.
///
/// The turn that ran again once received only "Continue the interrupted request…" followed by
/// the task's first prompt, so the model revised without the review and resubmitted the plan
/// unchanged.
#[tokio::test]
async fn compaction_during_a_revision_runs_it_again_with_the_review() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let fixture = ReviewFixture::open(true).await?;
    fixture
        .controller
        .trace
        .configure_default(crate::trace::LogLevel::Trace)?;
    let plan = fixture.plan_in_review().await?;
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![TestPromptStep::Barrier {
                        id: TestHoldId::new("revision-before-compaction")?,
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            20,
            "session.active.command.apply",
            json!({"action":"request_changes","operation_id":"revise","plan_id":plan.id,"comment":"Name the leftover rule in the summary."}),
        )
        .await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "revision-before-compaction".into(),
            },
        ),
    )
    .await??;
    fixture
        .dispatch(
            21,
            "session.active.command.apply",
            json!({"operation_id":"compact-revision","action":"compact"}),
        )
        .await?;
    let response = fixture.response(21).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture
        .settled_while_running("the revision that ran again", |fixture| {
            let latest = fixture.store()?.latest_exchange(&fixture.session_id)?;
            if latest
                .as_ref()
                .is_some_and(|exchange| exchange.state() == crate::exchange::ExchangeState::Failed)
            {
                let command_failures = fixture.trace_events("exchange.configuration.effect_failed");
                let foreground_failures = fixture.trace_events("exchange.turn.failure_classified");
                anyhow::bail!(
                    "compaction replacement failed. Command: {command_failures:#?}. Foreground: {foreground_failures:#?}"
                );
            }
            Ok(
                fixture.controller.coordinator.execution.available_permits() == 1
                    && latest.is_some_and(|exchange| exchange.turn.len() > 1),
            )
        })
        .await?;
    let turns = fixture.submitted_turns()?;
    let review = turns
        .iter()
        .filter(|turn| turn["kind"]["kind"] == "plan_review")
        .collect::<Vec<_>>();
    assert_eq!(
        review.len(),
        2,
        "the turn that ran again lost its review: {turns:#?}"
    );
    let stopped = review[0];
    let rerun = review[1];
    assert_eq!(rerun["kind"], stopped["kind"], "{turns:#?}");
    assert_eq!(
        rerun["kind"]["review"]["feedback"]["overall"],
        "Name the leftover rule in the summary."
    );
    assert!(
        rerun["notices"].as_array().is_some_and(|notices| notices
            .iter()
            .any(|notice| notice["kind"] == "turn_restarted")),
        "the turn that ran again does not say why: {rerun:#}"
    );
    fixture.finish().await
}

impl ReviewFixture {
    /// Read the typed input of every turn the session submitted, in submission order.
    fn submitted_turns(&self) -> Result<Vec<Value>> {
        self.submitted_turns_for(&self.session_id)
    }

    fn submitted_turns_for(&self, session_id: &str) -> Result<Vec<Value>> {
        Ok(self
            .submitted_inputs_for(session_id)?
            .into_iter()
            .map(|mut input| input["turn"].take())
            .collect())
    }

    fn submitted_inputs_for(&self, session_id: &str) -> Result<Vec<Value>> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .submitted_inputs(session_id)
            .into_iter()
            .map(|input| Ok(serde_json::to_value(input)?))
            .collect()
    }
}

/// Admit the built-in only within Implement, and prepare every follow-up from its parent task.
#[tokio::test]
async fn plan_implementor_delegates_from_the_accepted_execution() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestPromptScript, TestPromptStep, TestPromptTerminal};

    let fixture = ReviewFixture::open(true).await?;
    fixture.controller.agent_coordinator.set_enabled(true);
    fixture.controller.attach_agents(&fixture.sink).await?;
    fixture
        .dispatch(
            2,
            "session.active.agent.start",
            json!({"profile":"plan-implementor","text":"Inspect the proposed declaration."}),
        )
        .await?;
    let response = fixture.response(2).await?;
    assert!(response.get("error").is_some(), "{response}");
    assert!(
        fixture
            .store()?
            .list_agent_task(&fixture.session_id)?
            .is_empty()
    );
    let plan = fixture.plan_in_review().await?;
    fixture.controller.provider_handle().mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::ToolCall {
                            name: "agent_spawn".into(),
                            arguments: json!({"profile":"plan-implementor","text":"Inspect the proposed declaration."}),
                        },
                        TestPromptStep::ToolCall {
                            name: "agent_followup".into(),
                            arguments: json!({"target":"/root/plan-implementor-1","message":"Identify the planned test."}),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.accept_implementation(20).await?;
    fixture
        .settled_while_running("built-in assignments", |fixture| {
            let store = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
            let assignments = store.list_agent_task(&fixture.session_id)?;
            Ok(assignments.len() == 2
                && assignments
                    .iter()
                    .all(|assignment| assignment.completed_at_ms.is_some()))
        })
        .await?;

    let store = fixture.store()?;
    let assignments = store.list_agent_task(&fixture.session_id)?;
    assert!(
        assignments
            .iter()
            .all(|assignment| assignment.state == crate::exchange::ExchangeState::Complete),
        "{assignments:?}"
    );
    assert_eq!(assignments[0].agent_id, assignments[1].agent_id);
    let agent = store
        .list_agent_run(&fixture.session_id)?
        .into_iter()
        .find(|agent| agent.id == assignments[0].agent_id)
        .context("missing built-in child")?;
    assert_eq!(
        agent.selection.context("missing profile")?.builtin,
        Some(crate::agent::BuiltinAgentId::PlanImplementor)
    );
    let owner = { &agent.id };
    let turns = fixture.submitted_turns_for(owner)?;
    let child_prompts = turns
        .iter()
        .filter_map(|turn| turn["kind"]["task"]["builtin_prompt"].as_str())
        .collect::<Vec<_>>();
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let snapshot = files.submitted_document_path(&fixture.session_id, &plan.id, 1);
    assert_eq!(child_prompts.len(), 2);
    for prompt in child_prompts {
        assert!(
            prompt.contains(&format!("Submitted plan snapshot: {}", snapshot.display())),
            "{prompt}"
        );
        assert!(prompt.contains("Accepted revision: 1"), "{prompt}");
    }
    fixture.finish().await
}

/// Restart an active implementation turn without opening another exchange.
#[tokio::test]
async fn effort_change_restarts_current_implementation_turn() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestHoldId, TestPromptScript, TestPromptStep};

    let fixture = ReviewFixture::open(true).await?;
    fixture.plan_in_review().await?;
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![TestPromptStep::Barrier {
                        id: TestHoldId::new("implementing")?,
                    }],
                    terminal: forge_provider_api::testing::TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.accept_implementation(20).await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "implementing".into(),
            },
        ),
    )
    .await??;
    let original = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("implementation exchange missing")?;
    let before = fixture
        .submitted_turns()?
        .pop()
        .context("implementation input missing")?;
    fixture
        .dispatch(21, "session.active.configure", json!({"effort":"high"}))
        .await?;
    let response = fixture.response(21).await?;
    assert!(
        response.get("error").is_none() && response["result"].get("error").is_none(),
        "{response}"
    );
    fixture
        .settled_while_running("replacement turn", |fixture| {
            Ok(fixture
                .store()?
                .latest_exchange(&fixture.session_id)?
                .is_some_and(|exchange| exchange.id == original.id && exchange.turn.len() == 2))
        })
        .await?;
    let after = fixture
        .submitted_turns()?
        .pop()
        .context("replacement input missing")?;
    assert_eq!(before["kind"], after["kind"]);
    assert!(after.to_string().contains("turn_restarted"), "{after}");
    assert_eq!(
        fixture
            .controller
            .broker
            .lock()
            .await
            .snapshot()?
            .session
            .effort,
        "high"
    );
    fixture.finish().await
}

/// Keep a repaired plan active until exchange close commits its report and completion.
#[tokio::test]
async fn implementation_completion_commits_with_exchange_close() -> Result<()> {
    implementation_completion_case(false).await
}

/// Feed a close-time completion refusal into the next implementation exchange.
#[tokio::test]
async fn implementation_completion_refusal_reaches_the_successor() -> Result<()> {
    implementation_completion_case(true).await
}

/// Exercise a completion request whose source stays current or changes before close.
async fn implementation_completion_case(change_source: bool) -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = ReviewFixture::open(true).await?;
    let config_path = fixture.root.path().join(".forge.json");
    let mut config: Value = serde_json::from_slice(&std::fs::read(&config_path)?)?;
    config["checks"] = json!([{"name":"must-stay-unrun","command":{"type":"test","run":{
        "select":[{"type":"all","argv":["must-stay-unrun"]},
                  {"type":"file","argv":["must-stay-unrun","{path}"]}]
    }}}]);
    std::fs::write(&config_path, serde_json::to_vec(&config)?)?;
    crate::checks::ConfigSnapshot::load(fixture.root.path())?;
    let plan = fixture.plan_in_review().await?;
    fixture.dispatch(10, "session.active.plan.check.update", json!({
        "plan_id":plan.id,"digest":plan.review_digest,"expected_version":plan.document_version,
        "invocations":[{"check":"must-stay-unrun","operation":"run","select":{"type":"all"}}]
    })).await?;
    let edit = fixture.response(10).await?;
    assert!(edit.get("error").is_none(), "{edit}");
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let complete = || TestPromptStep::ToolCall {
        name: "plan_complete".into(),
        arguments: json!({"summary":"Implemented the requested change. Checks and manual actions were not run."}),
    };
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        complete(),
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("after-mismatch")?,
                        },
                        complete(),
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("before-settlement")?,
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.accept_implementation(20).await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "after-mismatch".into(),
            },
        ),
    )
    .await??;
    let task = fixture.task()?;
    let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
        anyhow::bail!("expected Implement after review");
    };
    assert!(
        execution
            .record
            .findings
            .iter()
            .any(|finding| finding.contains("src/change.rs")),
        "findings: {:?}, latest tools: {:#?}",
        execution.record.findings,
        fixture
            .store()?
            .latest_exchange(&fixture.session_id)?
            .iter()
            .flat_map(|exchange| exchange.tools().map(|(_, tool)| tool))
            .collect::<Vec<_>>(),
    );
    let accepted = fixture
        .store()?
        .load_plan(&plan.id)?
        .context("accepted plan missing")?;
    let revision = accepted
        .accepted_revision
        .context("accepted revision missing")?;
    assert!(
        revision > 1,
        "reviewer selection must be sealed in the accepted revision"
    );
    let source = fixture.root.path().join("src/change.rs");
    std::fs::create_dir_all(source.parent().context("source path has no parent")?)?;
    std::fs::write(
        &source,
        "pub fn requested_change() {}\nfn private_helper() {}\n",
    )?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "after-mismatch".into(),
            },
        )
        .await?;
    tokio::time::timeout(
        Duration::from_secs(2),
        control.dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "before-settlement".into(),
            },
        ),
    )
    .await??;
    assert_eq!(fixture.task()?.kind(), crate::task::TaskKind::Implement);
    let before = fixture.store()?.list_plan_execution(&fixture.session_id)?;
    assert_eq!(before.len(), 1);
    assert_eq!(before[0].state, crate::plan::PlanExecutionState::Active);
    assert!(before[0].implementation_report.is_none());
    let exchange = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("implementation exchange missing")?;
    assert!(!exchange.is_finished());
    if change_source {
        std::fs::write(
            &source,
            "pub fn requested_change() { let _changed = (); }\n",
        )?;
        control
            .dispatch(
                &fixture.session_id,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: Default::default(),
                        steps: vec![TestPromptStep::Barrier {
                            id: TestHoldId::new("after-completion-refusal")?,
                        }],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
    }
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "before-settlement".into(),
            },
        )
        .await?;
    if change_source {
        tokio::time::timeout(
            Duration::from_secs(2),
            control.dispatch(
                &fixture.session_id,
                MockResponseCommand::Wait {
                    id: "after-completion-refusal".into(),
                },
            ),
        )
        .await??;
        let turns = fixture.submitted_turns()?;
        assert_eq!(turns.len(), 3, "{turns:#?}");
        let reason = turns[2]["plan_completion_refusal"]
            .as_str()
            .context("successor did not carry the completion refusal")?;
        assert!(reason.contains("Workspace changed"), "{reason}");
        let execution = fixture.store()?.list_plan_execution(&fixture.session_id)?;
        assert_eq!(execution[0].state, crate::plan::PlanExecutionState::Active);
        assert!(execution[0].implementation_report.is_none());
        return fixture.finish().await;
    }
    fixture
        .settled("plan completion", ReviewFixture::completion_committed)
        .await?;
    let after = fixture.store()?.list_plan_execution(&fixture.session_id)?;
    assert_eq!(after.len(), 1);
    assert_eq!(after[0].state, crate::plan::PlanExecutionState::Complete);
    assert_eq!(after[0].revision, revision);
    assert!(after[0].implementation_report.is_some());
    let closed = fixture
        .store()?
        .load_exchange(&exchange.id)?
        .context("closed implementation exchange missing")?;
    assert_eq!(closed.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(after[0].completed_at_ms, closed.completed_at_ms());
    assert_eq!(
        after[0]
            .lifecycle
            .iter()
            .filter(|entry| matches!(
                entry.event,
                crate::plan::PlanExecutionLifecycleEvent::Completed { .. }
            ))
            .count(),
        1
    );
    let turns = fixture.submitted_turns()?;
    assert_eq!(turns.len(), 2, "{turns:#?}");
    assert_eq!(turns[1]["kind"]["review"]["decision"], "accepted");
    assert!(
        turns[1].to_string().contains("must-stay-unrun"),
        "{turns:#?}"
    );
    fixture.assert_execution_started_once()?;
    fixture.finish().await
}

/// Keep a frozen amendment in review when the submitting exchange fails.
#[tokio::test]
async fn auto_accepted_amendment_survives_submitting_turn_failure() -> Result<()> {
    automatic_amendment_close(false).await
}

/// Adopt an automatically approved amendment exactly once after the submitting exchange closes.
#[tokio::test]
async fn auto_accepted_amendment_is_adopted_on_normal_close() -> Result<()> {
    automatic_amendment_close(true).await
}

async fn automatic_amendment_close(completes_normally: bool) -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let amendment = crate::storage::state::directory(&fixture.controller.data_root)
        .join("plan-workspaces")
        .join(&fixture.session_id)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("before-amendment")?,
                        },
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id,"reason":"Rename the callable."}),
                        },
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("after-amendment")?,
                        },
                    ],
                    terminal: if completes_normally {
                        TestPromptTerminal::Completed
                    } else {
                        TestPromptTerminal::Failed(
                            forge_provider_api::error::ProviderFailureKind::Protocol,
                        )
                    },
                },
            },
        )
        .await?;
    fixture.accept_implementation(20).await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "before-amendment".into(),
            },
        )
        .await?;
    fixture.set_plan_acceptance(21, true).await?;
    fixture.response(21).await?;
    let submitting_task = fixture.task()?;
    assert!(submitting_task.auto_accept_plan);
    std::fs::write(
        &amendment,
        "/// Apply the requested behavior.\npub fn apply_change();\n",
    )?;
    let source = fixture.root.path().join("src/change.rs");
    std::fs::create_dir_all(source.parent().context("source path has no parent")?)?;
    std::fs::write(&source, "pub fn apply_change() {}\n")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "before-amendment".into(),
            },
        )
        .await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "after-amendment".into(),
            },
        )
        .await?;
    let store = fixture.store()?;
    let submitted = store.load_plan(&plan.id)?.context("plan missing")?;
    assert_eq!(submitted.model_revision, 2);
    assert_eq!(submitted.accepted_revision, Some(1));
    let task = fixture.task()?;
    assert!(task.submitted_approval.is_some());
    if !completes_normally {
        control
            .dispatch(
                &fixture.session_id,
                MockResponseCommand::Release {
                    id: "after-amendment".into(),
                },
            )
            .await?;
        fixture
            .settled("failed amendment exchange", |fixture| {
                Ok(fixture
                    .store()?
                    .list_exchange(&fixture.session_id)?
                    .last()
                    .is_some_and(|exchange| exchange.is_finished()))
            })
            .await?;
        let retained = store
            .load_plan(&plan.id)?
            .context("amendment disappeared")?;
        assert_eq!(retained.model_revision, 2);
        assert_eq!(retained.accepted_revision, Some(1));
        assert!(!fixture.submitted_turns()?.iter().any(|turn| {
            turn["kind"]["review"]["decision"] == "accepted"
                && turn["kind"]["review"]["revision"] == 2
        }));
        return fixture.finish().await;
    }
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![TestPromptStep::ToolCall {
                        name: "plan_complete".into(),
                        arguments: json!({"summary":"Implemented the amended callable."}),
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "after-amendment".into(),
            },
        )
        .await?;
    fixture
        .settled("completion of the accepted amendment", |fixture| {
            Ok(fixture.controller.task_controller.current()?.is_none())
        })
        .await?;
    let turns = fixture.submitted_turns()?;
    let accepted_amendment = turns
        .iter()
        .filter(|turn| {
            turn["kind"]["review"]["decision"] == "accepted"
                && turn["kind"]["review"]["revision"] == 2
        })
        .count();
    assert_eq!(accepted_amendment, 1, "{turns:#?}");
    fixture.finish().await
}

/// Start a separate exchange when the user accepts an implementation amendment.
#[tokio::test]
async fn manual_amendment_acceptance_starts_a_new_exchange() -> Result<()> {
    accept_amendment_in_new_exchange(false).await
}

/// Treat approval as an explicit resume even if the implementation is paused at review.
#[tokio::test]
async fn paused_manual_amendment_acceptance_starts_a_new_exchange() -> Result<()> {
    accept_amendment_in_new_exchange(true).await
}

/// Drive a manual review decision through the editor command and inspect its handoff.
async fn accept_amendment_in_new_exchange(paused: bool) -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("write-amendment")?,
                        },
                        TestPromptStep::ToolCall {
                            name: "plan_submit".into(),
                            arguments: json!({"plan_id":plan.id,"reason":"Rename the callable."}),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.accept_implementation(20).await?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "write-amendment".into(),
            },
        )
        .await?;
    let amendment = crate::storage::state::directory(&fixture.controller.data_root)
        .join("plan-workspaces")
        .join(&fixture.session_id)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    std::fs::write(
        amendment,
        "/// Apply the requested behavior.\npub fn apply_change();\n",
    )?;
    let source = fixture.root.path().join("src/change.rs");
    std::fs::create_dir_all(source.parent().context("source path has no parent")?)?;
    std::fs::write(source, "pub fn apply_change() {}\n")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "write-amendment".into(),
            },
        )
        .await?;
    fixture
        .settled("amendment review", |fixture| {
            Ok(fixture.task()?.status() == crate::task::TaskStatus::Waiting)
        })
        .await?;
    let store = fixture.store()?;
    let pending = store.load_plan(&plan.id)?.context("amendment missing")?;
    let review = store
        .latest_exchange(&fixture.session_id)?
        .context("amendment exchange missing")?;
    assert_eq!(review.state(), crate::exchange::ExchangeState::Complete);
    if paused {
        fixture.pause()?;
    }
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![TestPromptStep::ToolCall {
                        name: "plan_complete".into(),
                        arguments: json!({"summary":"Implemented the amended callable."}),
                    }],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            21,
            "session.active.command.apply",
            json!({"action":"execute","operation_id":"accept-amendment",
                   "plan_id":plan.id,"digest":pending.review_digest}),
        )
        .await?;
    let response = fixture.response(21).await?;
    assert!(response.get("error").is_none(), "{response}");
    let resumed = store
        .latest_exchange(&fixture.session_id)?
        .context("implementation exchange missing")?;
    assert_ne!(resumed.id, review.id, "approval must open a new exchange");
    fixture
        .settled("amended implementation", |fixture| {
            Ok(fixture.controller.task_controller.current()?.is_none())
        })
        .await?;
    let retained = store
        .load_exchange(&review.id)?
        .context("review disappeared")?;
    assert_eq!(retained.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(retained.turn.len(), review.turn.len());
    let completed = store.list_plan_execution(&fixture.session_id)?;
    assert_eq!(completed.len(), 1);
    assert_eq!(completed[0].revision, 2);
    assert_eq!(
        completed[0].state,
        crate::plan::PlanExecutionState::Complete
    );
    fixture.finish().await
}

/// Keep completion bound to the accepted revision while an independently authored amendment awaits review.
#[tokio::test]
async fn rejected_amendment_keeps_the_accepted_contract() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestHoldId, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let amendment = crate::storage::state::directory(&fixture.controller.data_root)
        .join("plan-workspaces")
        .join(&fixture.session_id)
        .join("amendments")
        .join("1")
        .join(&plan.id)
        .join("files/src/change.rs");
    let control = fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let complete = || TestPromptStep::ToolCall {
        name: "plan_complete".into(),
        arguments: json!({"summary":"Implemented the accepted callable."}),
    };
    let submit = |arguments| TestPromptStep::ToolCall {
        name: "plan_submit".into(),
        arguments,
    };
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("amendment-created")?,
                        },
                        submit(json!({"plan_id":plan.id})),
                        submit(json!({"plan_id":plan.id,"reason":"   "})),
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("reason-required")?,
                        },
                        submit(
                            json!({"plan_id":plan.id,"reason":"Give the callable a domain name."}),
                        ),
                        complete(),
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("amendment-submitted")?,
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture.accept_implementation(20).await?;
    let wait_for = |id: &'static str| {
        let control = &control;
        let session_id = &fixture.session_id;
        async move {
            tokio::time::timeout(
                Duration::from_secs(2),
                control.dispatch(session_id, MockResponseCommand::Wait { id: id.into() }),
            )
            .await
            .with_context(|| format!("implementation did not reach {id}"))??;
            Ok::<_, anyhow::Error>(())
        }
    };
    let release = |id: &'static str| {
        let control = &control;
        let session_id = &fixture.session_id;
        async move {
            control
                .dispatch(session_id, MockResponseCommand::Release { id: id.into() })
                .await
        }
    };
    wait_for("amendment-created").await?;
    std::fs::write(
        &amendment,
        "/// Apply the requested behavior.\npub fn apply_change();\n",
    )?;
    let source = fixture.root.path().join("src/change.rs");
    std::fs::create_dir_all(source.parent().context("source path has no parent")?)?;
    std::fs::write(
        &source,
        "pub fn requested_change() {}\nfn private_helper() {}\n",
    )?;
    release("amendment-created").await?;
    wait_for("reason-required").await?;
    let current = fixture
        .store()?
        .load_plan(&plan.id)?
        .context("plan missing")?;
    assert_eq!(current.model_revision, 1);
    assert_eq!(current.state, crate::plan::PlanState::Accepted);
    assert!(std::fs::read_to_string(&amendment)?.contains("apply_change"));
    release("reason-required").await?;
    wait_for("amendment-submitted").await?;
    let pending = fixture
        .store()?
        .load_plan(&plan.id)?
        .context("amendment missing")?;
    assert_eq!(pending.accepted_revision, Some(1));
    assert_eq!(pending.state, crate::plan::PlanState::AwaitingReview);
    let amendment_exchange = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("amendment has no originating exchange")?;
    {
        let presentation = fixture.controller.presentation.lock().unwrap();
        let owner = presentation
            .resident_exchange(&amendment_exchange.id)
            .context("amendment has no resident exchange")?;
        let diff = owner
            .node_list
            .iter()
            .find_map(|node| match node {
                crate::exchange::ExchangeNode::ArtifactChange { change }
                    if change.revision_request =>
                {
                    Some(change)
                }
                _ => None,
            })
            .context("amendment diff was not published")?;
        assert_eq!(
            diff.declaration.as_ref().unwrap().reason.as_deref(),
            Some("Give the callable a domain name.")
        );
        assert!(
            diff.diff_text.contains("apply_change") && !diff.diff_text.contains("private_helper")
        );
    }
    release("amendment-submitted").await?;
    fixture
        .settled("amendment review", |fixture| {
            Ok(fixture.task()?.status() == crate::task::TaskStatus::Waiting)
        })
        .await?;
    let review_exchange = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("amendment has no originating exchange")?;
    let lines = fixture.preview_lines(25).await?;
    assert!(
        lines
            .iter()
            .any(|line| line.contains("Plan revision requested · revision 2")),
        "the saved preview omitted the amendment heading: {lines:?}"
    );
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![complete()],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    fixture
        .dispatch(
            30,
            "session.active.plan.cancel",
            json!({"plan_id":plan.id,"digest":pending.review_digest}),
        )
        .await?;
    let rejection = fixture.response(30).await?;
    assert!(rejection.get("error").is_none(), "{rejection}");
    fixture
        .settled(
            "completion of original contract",
            ReviewFixture::completion_committed,
        )
        .await?;
    let completed = fixture.store()?.list_plan_execution(&fixture.session_id)?;
    assert_eq!(completed.len(), 1);
    assert_eq!(
        completed[0].state,
        crate::plan::PlanExecutionState::Complete
    );
    assert_eq!(completed[0].revision, 1);
    let resumed = fixture
        .store()?
        .latest_exchange(&fixture.session_id)?
        .context("amendment continuation disappeared")?;
    assert_ne!(resumed.id, review_exchange.id);
    let retained = fixture
        .store()?
        .load_exchange(&review_exchange.id)?
        .context("review disappeared")?;
    assert_eq!(retained.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(retained.turn.len(), review_exchange.turn.len());
    fixture.finish().await
}

/// Unfold changed test declarations through the same file-body request the editor sends.
#[tokio::test]
async fn unfolded_rust_tests_follow_declaration_visibility() -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use crate::plan::review_document::ReadOnlyPlanReview;
    use crate::plan::review_files::ReviewFiles;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::patch::BufferPatch;

    let fixture = ReviewFixture::open(true).await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let path = "tests/editor_ui_test.rs";
    let declaration = "#[testing::test]\nasync fn private_case();\n#[test]\npub fn public_case();\n#[cfg(test)]\nmod tests {\n  pub fn nested_case();\n}\n";
    let mut plan = crate::plan::test_fixture("review", "Review the editor tests.");
    let mut design = crate::plan::DeclarationDesign::scratch(
        [
            (path.into(), declaration.into()),
            ("imports.rs".into(), "use std::path::Path;\n".into()),
            (
                "mixed.rs".into(),
                "use std::path::Path;\npub fn production();\nfn private_helper();\n#[cfg(test)]\nmod mixed_tests {\n  pub fn inline_case();\n}\n".into(),
            ),
        ]
        .into(),
    )?;
    design.document.objective = "Review the editor tests.".into();
    design.document.background = "The editor has a test harness.".into();
    design.document.requirements = vec!["Exercise each visibility.".into()];
    design.document.design = "Add editor test cases.".into();
    plan.design = Some(design);
    files.write_working_document(&fixture.session_id, "review", &plan)?;
    let (_, _, digest) = files.submit_document_revision(&fixture.session_id, "review", 1, 1)?;

    for filter in forge_diff::syntax::DeclarationFilter::modes() {
        let public_only = filter.public_only;
        let mut source =
            files.capture_review_source(&fixture.session_id, "review", Some(1), &digest)?;
        source.filter = filter;
        source.files = Some(ReviewFiles::new(
            source.document.design.as_ref().unwrap(),
            &source.rendered,
            &Default::default(),
        )?);
        let saved_source_digest = source.saved_digest.clone();
        let document = DocumentId(format!("review-{}", filter.index()));
        let review = ReadOnlyPlanReview::new(
            document.clone(),
            ViewId("plan".into()),
            source,
            Default::default(),
            None,
        )?;
        let import_heading = format!("plan:design:file:{}", crate::plan::digest(b"imports.rs"));
        assert_eq!(
            review
                .snapshot()
                .block
                .iter()
                .any(|block| block.id.0 == import_heading),
            filter.show_imports,
            "import-only files follow import visibility"
        );
        let test_heading = format!("plan:design:file:{}", crate::plan::digest(path.as_bytes()));
        let snapshot = review.snapshot();
        assert_eq!(
            snapshot
                .block
                .iter()
                .any(|block| block.id.0 == test_heading),
            filter.show_tests
        );
        assert_eq!(
            snapshot
                .block
                .iter()
                .any(|block| block.id.0 == "plan:section:tests"),
            filter.show_tests
        );
        let store = &fixture.controller.plan_review;
        store.insert(review, store.admit(document.clone())?)?;
        let mixed = fixture
            .service
            .document(
                Some(fixture.session_id.clone()),
                PresentationRequest::PlanBody {
                    document: document.clone(),
                    saved_source_digest: saved_source_digest.clone(),
                    file: format!("plan:design:file:{}", crate::plan::digest(b"mixed.rs")),
                },
                &fixture.sink,
            )
            .await?;
        let mixed: BufferPatch = serde_json::from_value(mixed["patch"].clone())?;
        let mixed = mixed
            .text_edit
            .iter()
            .flat_map(|edit| edit.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(mixed.contains("pub fn production"));
        assert_eq!(mixed.contains("fn private_helper"), !public_only);
        assert_eq!(mixed.contains("use std::path::Path;"), filter.show_imports);
        assert_eq!(
            mixed.contains("fn inline_case"),
            filter.show_tests && !public_only
        );
        if filter.show_imports {
            let result = fixture
                .service
                .document(
                    Some(fixture.session_id.clone()),
                    PresentationRequest::PlanBody {
                        document: document.clone(),
                        saved_source_digest: saved_source_digest.clone(),
                        file: import_heading,
                    },
                    &fixture.sink,
                )
                .await?;
            let patch: BufferPatch = serde_json::from_value(result["patch"].clone())?;
            assert!(
                patch
                    .text_edit
                    .iter()
                    .flat_map(|edit| edit.text.wire_rows())
                    .any(|row| row.contains("use std::path::Path;"))
            );
        }
        if !filter.show_tests {
            continue;
        }
        let result = fixture
            .service
            .document(
                Some(fixture.session_id.clone()),
                PresentationRequest::PlanBody {
                    document,
                    saved_source_digest,
                    file: test_heading,
                },
                &fixture.sink,
            )
            .await?;
        let patch: BufferPatch = serde_json::from_value(result["patch"].clone())?;
        let body = patch
            .text_edit
            .iter()
            .flat_map(|edit| edit.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        for (name, visible) in [
            ("public_case", true),
            ("private_case", !public_only),
            ("nested_case", !public_only),
        ] {
            assert_eq!(
                body.contains(name),
                visible,
                "public_only={public_only}, {name}: {body}"
            );
        }
    }
    fixture.finish().await
}

#[tokio::test]
async fn visual_file_review_moves_only_selected_files_in_one_request() -> Result<()> {
    use crate::plan::review_document::ReadOnlyPlanReview;
    use forge_buffer::identity::{DocumentId, ViewId};

    let fixture = ReviewFixture::open(true).await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let mut plan = crate::plan::test_fixture("review", "Review multiple files.");
    let mut design = crate::plan::DeclarationDesign::scratch(
        ["a", "b", "c"]
            .map(|name| {
                (
                    format!("{name}.rs"),
                    format!("pub fn {name}();\npub fn more_{name}();\n"),
                )
            })
            .into(),
    )?;
    design.document.objective = "Review multiple files.".into();
    design.document.background = "Three files change.".into();
    design.document.requirements = vec!["Track each file.".into()];
    design.document.design = "Add three functions.".into();
    plan.design = Some(design);
    files.write_working_document(&fixture.session_id, "review", &plan)?;
    let (_, _, digest) = files.submit_document_revision(&fixture.session_id, "review", 1, 1)?;
    let open = |name: &str| {
        ReadOnlyPlanReview::new(
            DocumentId(name.into()),
            ViewId("view".into()),
            files.capture_review_source(&fixture.session_id, "review", Some(1), &digest)?,
            Default::default(),
            None,
        )
    };
    let review = open("batch")?;
    let snapshot = review.snapshot();
    let headings: Vec<_> = snapshot
        .block
        .iter()
        .filter(|block| {
            block.id.0.starts_with("plan:design:file:") && !block.id.0.contains(":hunk:")
        })
        .collect();
    assert_eq!(headings.len(), 3);
    let target = &headings[1].metadata.target[0];
    let store = &fixture.controller.plan_review;
    store.insert(review, store.admit(snapshot.document.clone())?)?;
    let request = serde_json::from_value(json!({"operation":"plan_action",
        "input":{"document":snapshot.document,"revision":snapshot.revision,"view":"view","sequence":1,
            "action":"viewed","block":headings[1].id,"position":target.range.start,"target":target.id},
        "selected_blocks":[headings[0].id,headings[1].id]}))?;
    fixture
        .service
        .document(Some(fixture.session_id.clone()), request, &fixture.sink)
        .await?;
    let reopened = open("reopened")?.snapshot();
    let viewed: Vec<_> = reopened
        .block
        .iter()
        .skip_while(|block| block.id.0 != "plan:section:changes:viewed")
        .filter(|block| headings.iter().any(|heading| heading.id == block.id))
        .map(|block| &block.id)
        .collect();
    assert_eq!(viewed, [&headings[0].id, &headings[1].id]);
    // A Visual U on a single changed line splits only that file, even after reopening.
    let file = &headings[0].id.0;
    let changed: Vec<_> = reopened
        .block
        .iter()
        .filter(|b| {
            b.metadata.change_scope.as_ref().is_some_and(|s| {
                &s.file == file
                    && matches!(s.target, forge_buffer::change::ChangeTarget::Line { .. })
            })
        })
        .collect();
    assert!(changed.len() >= 2);
    let block = changed[0];
    let request = serde_json::from_value(json!({"operation":"plan_action",
        "input":{"document":"reopened","revision":reopened.revision,"view":"view","sequence":1,
        "action":"unviewed","block":block.id,"position":{"row":0,"column":0},"target":block.metadata.target.first().map(|t| &t.id)},
        "selected_blocks":[block.id]}))?;
    store.insert(open("reopened")?, store.admit(reopened.document.clone())?)?;
    fixture
        .service
        .document(Some(fixture.session_id.clone()), request, &fixture.sink)
        .await?;
    let split = open("partial")?.snapshot();
    let index = |id: &str| split.block.iter().position(|b| b.id.0 == id).unwrap();
    let boundary = index("plan:section:changes:viewed");
    assert!(index(&changed[0].id.0) < boundary && index(&changed[1].id.0) > boundary);
    assert!(index(file) < boundary && index(&format!("{file}:review-viewed")) > boundary);
    fixture.finish().await
}

/// Keep fenced language captures on the same saved source row after reflow.
#[tokio::test]
async fn saved_narrative_fence_highlights_survive_reflow() -> Result<()> {
    use crate::plan::review_document::ReadOnlyPlanReview;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::patch::{BufferPatch, BufferSnapshot, apply_snapshot_reference};
    use forge_buffer::width::WidthProfile;

    let fixture = ReviewFixture::open(true).await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let mut plan = crate::plan::test_fixture("review", "Review the example.");
    let mut design = crate::plan::DeclarationDesign::scratch(
        [(
            "src/example.rs".into(),
            "/// Identifies the declaration referenced in the example.\npub struct Example;\n"
                .into(),
        )]
        .into(),
    )?;
    design.document.overview_markdown = Some(
        concat!(
            "| Name | Details |\n",
            "| --- | --- |\n",
            "| Example | This description occupies more table rows at the narrower review width. |\n\n",
            "> ```rust\n> fn fenced() {}\n> ```\n",
        )
        .into(),
    );
    plan.design = Some(design);
    files.write_working_document(&fixture.session_id, "review", &plan)?;
    let (_, _, digest) = files.submit_document_revision(&fixture.session_id, "review", 1, 1)?;
    let mut source =
        files.capture_review_source(&fixture.session_id, "review", Some(1), &digest)?;
    crate::service::analyze_plan_source(&mut source, &fixture.service.syntax, || Ok(()), None)
        .await?;

    let document = DocumentId("fence-review".into());
    let view = ViewId("plan".into());
    let review = ReadOnlyPlanReview::new(
        document.clone(),
        view.clone(),
        source,
        WidthProfile::default(),
        None,
    )?;
    let snapshot = review.snapshot();
    let require_highlight = |snapshot: &BufferSnapshot| {
        let block = snapshot
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .row(0)
                    .is_some_and(|row| row.ends_with("fn fenced() {}"))
            })
            .context("missing fenced source row")?;
        let column = block.text.row(0).unwrap().find("fn").unwrap();
        assert!(column > 0, "the quote prefix must shift the capture");
        assert!(block.metadata.decoration.iter().any(|span| {
            span.capture == "@keyword.function.rust"
                && span.range.start.column == column
                && span.range.end.column == column + 2
        }));
        assert!(
            !block.metadata.target.is_empty(),
            "the source row lost its anchor"
        );
        Ok::<_, anyhow::Error>((block.id.clone(), block.metadata.target.clone()))
    };
    let anchor = require_highlight(&snapshot)?;
    let store = &fixture.controller.plan_review;
    store.insert(review, store.admit(document.clone())?)?;
    let reflowed = store.view(
        &document,
        view,
        Some(WidthProfile {
            columns: 36,
            ..WidthProfile::default()
        }),
    )?;
    let patch: BufferPatch = serde_json::from_value(reflowed["patch"].clone())?;
    assert_ne!(patch.next_rows, patch.base_rows);
    let reflowed = apply_snapshot_reference(&snapshot, &patch)?;
    assert_eq!(require_highlight(&reflowed)?, anchor);
    fixture.finish().await
}

/// Toggle complete behavior bodies and preserve signature diffs and navigation.
#[tokio::test]
async fn behavior_bodies_open_in_full_and_fold_at_their_signatures() -> Result<()> {
    use crate::plan::review_document::ReadOnlyPlanReview;
    use crate::plan::{DeclarationDesign, DeclarationFile, FunctionBehavior, FunctionBody};
    use forge_buffer::block::TextPosition;
    use forge_buffer::identity::{DocumentId, InputSequence, ViewId};
    use forge_buffer::input::DocumentInput;
    use forge_buffer::patch::{BufferPatch, BufferSnapshot};

    let fixture = ReviewFixture::open(true).await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let path = "app.rs";
    let old = concat!(
        "pub fn app() -> App;\npub fn changed() -> u32;\npub fn removed();\n",
        "pub fn initialize(\n",
        "    transport: &AcpConnection,\n",
        "    obsolete: bool,\n",
        "    requirement: &RuntimeRequirement,\n",
        "    operation: ProviderOperation,\n",
        ") -> Result<Value, ProviderError>;\n",
    );
    std::fs::write(fixture.root.path().join(path), old)?;
    let new = concat!(
        "pub fn app() -> App;\npub fn changed() -> u64;\n",
        "pub fn initialize(\n",
        "    transport: &AcpConnection,\n",
        "    requirement: Option<&RuntimeRequirement>,\n",
        "    operation: ProviderOperation,\n",
        ") -> Result<Value, ProviderError>;\n",
        "/// Process new requests.\n",
        "pub fn added();\n",
    );
    let mut design = DeclarationDesign::default();
    design.baseline.insert(
        path.into(),
        DeclarationFile::new(path, old.into(), crate::plan::digest(old.as_bytes()), &[])?,
    );
    let change = "- plugin ← Plugin::default()";
    design.parsed_insert(
        path,
        new.into(),
        [
            (
                "app",
                FunctionBehavior::Change(format!(
                    "...\n{change}\n+ plugin ← Plugin::configured()\n  open(plugin)\n... # handle result\n+ if plugin.ready\n    ... # existing request handling"
                )),
            ),
            (
                "changed",
                FunctionBehavior::Change("Return the counter.".into()),
            ),
            (
                "initialize",
                FunctionBehavior::Change("+ configure(requirement)".into()),
            ),
            (
                "added",
                FunctionBehavior::Algorithm(
                    "if ready\n  return true\nrecord_retry()\nreturn false".into(),
                ),
            ),
        ]
        .map(|(owner, behavior)| FunctionBody {
            owner: owner.into(),
            behavior: Some(behavior),
        })
        .into(),
    )?;
    design.document.objective = "Update the application.".into();
    design.document.requirements = vec!["Install the plugin.".into()];
    design.document.background = "The application has an existing entry point.".into();
    design.document.design = "Update its behavior and change the counter type.".into();
    let mut plan = crate::plan::test_fixture("review", "Update the application.");
    plan.design = Some(design);
    files.write_working_document(&fixture.session_id, "review", &plan)?;
    let (_, _, digest) = files.submit_document_revision(&fixture.session_id, "review", 1, 1)?;
    let mut source =
        files.capture_review_source(&fixture.session_id, "review", Some(1), &digest)?;
    crate::service::analyze_plan_source(&mut source, &fixture.service.syntax, || Ok(()), None)
        .await?;
    let id = DocumentId("review".into());
    let review = ReadOnlyPlanReview::new(
        id.clone(),
        ViewId("plan".into()),
        source,
        Default::default(),
        None,
    )?;
    let store = &fixture.controller.plan_review;
    let result = store.insert(review, store.admit(id)?)?;
    let snapshot: BufferSnapshot = serde_json::from_value(result["snapshot"].clone())?;
    let visible = |text| {
        snapshot.block.iter().find(|block| {
            block.text.row(0) == Some(text)
                && !block.metadata.conceal.iter().any(|conceal| conceal.line)
        })
    };
    let gutter = |row: &forge_buffer::block::BufferBlock| {
        row.metadata
            .gutter
            .iter()
            .flat_map(|mark| &mark.chunk)
            .map(|chunk| chunk.text.as_str())
            .collect::<String>()
    };
    // This revision predates precomputed declaration summaries.
    let heading = snapshot
        .block
        .iter()
        .filter_map(|block| block.text.row(0))
        .find(|text| text.starts_with("Modified") && text.contains("app.rs"))
        .unwrap();
    assert_eq!(heading, "Modified app.rs");
    let app = visible("pub fn app() -> App;").context("missing declaration")?;
    assert_eq!(
        gutter(app).split_whitespace().collect::<Vec<_>>(),
        ["1", "1"]
    );
    assert_eq!(
        snapshot
            .block
            .iter()
            .filter(
                |block| block.text.row(0) == app.text.row(0) && block.metadata.conceal.is_empty()
            )
            .count(),
        1
    );
    assert!(visible("pub fn changed() -> u32;").is_none());
    assert!(gutter(visible("pub fn changed() -> u64;").unwrap()).ends_with("~ "));
    assert!(
        gutter(visible("pub fn initialize(").unwrap())
            .trim_end()
            .ends_with(char::is_numeric)
    );
    assert!(
        gutter(visible(") -> Result<Value, ProviderError>;").unwrap())
            .trim_end()
            .ends_with(char::is_numeric)
    );
    assert!(gutter(visible("  obsolete: bool,").unwrap()).ends_with("- "));
    assert!(visible("  requirement: &RuntimeRequirement,").is_none());
    let parameter = visible("  requirement: Option<&RuntimeRequirement>,")
        .context("missing modified parameter")?;
    assert!(gutter(parameter).ends_with("~ "));
    assert!(
        parameter
            .metadata
            .visible_decoration
            .iter()
            .any(|span| span.capture == "ForgeModifyRange")
    );
    assert!(visible("  Change").is_none());
    assert!(visible("  Algorithm").is_none());
    assert!(visible("}").is_none());
    let separator = visible("    ...").context("missing leading elision")?;
    let marker = |row: &forge_buffer::block::BufferBlock, capture: &str| {
        row.metadata
            .gutter
            .iter()
            .flat_map(|gutter| &gutter.chunk)
            .any(|chunk| chunk.capture == capture)
    };
    assert!(!gutter(separator).contains('└'));
    assert!(marker(separator, "ForgeContextBg"));
    let removal = visible("    plugin ← Plugin::default()").unwrap();
    let addition = visible("    plugin ← Plugin::configured()").unwrap();
    for (row, sign, number, background) in [
        (removal, "- ", "ForgeDeleteLineNr", "ForgeDeleteBg"),
        (addition, "+ ", "ForgeAddLineNr", "ForgeAddBg"),
    ] {
        assert!(gutter(row).ends_with(sign));
        assert!(marker(row, number));
        assert!(
            row.metadata
                .decoration
                .iter()
                .any(|span| span.capture == background)
        );
    }
    let context = visible("    open(plugin)").unwrap();
    assert!(marker(context, "ForgeContextBg"));
    let addition_text = addition.text.row(0).unwrap();
    assert!(addition.metadata.visible_decoration.iter().any(|span| {
        span.capture == "@type.algorithm"
            && addition_text.get(span.range.start.column..span.range.end.column) == Some("Plugin")
    }));
    assert!([removal, addition, context].into_iter().all(|row| {
        row.metadata
            .visible_decoration
            .iter()
            .all(|span| span.capture != "@function.call.algorithm")
    }));
    for (row, start) in [
        (separator, 4),
        (visible("      ... # existing request handling").unwrap(), 6),
    ] {
        assert!(row.metadata.visible_decoration.iter().any(|span| {
            span.capture == "Comment"
                && span.range.start.column == start
                && span.range.end.column == row.text.row(0).unwrap().len()
        }));
    }
    let legacy = visible("    Return the counter.").context("missing historical prose Change")?;
    assert!(gutter(legacy).ends_with("~ "));
    assert!(
        legacy
            .metadata
            .visible_decoration
            .iter()
            .all(|span| !span.capture.ends_with(".algorithm"))
    );
    assert!(gutter(visible("    if ready").unwrap()).ends_with("+ "));
    assert!(gutter(visible("      return true").unwrap()).ends_with("+ "));
    assert!(visible("    return false").is_some());
    let use_text = "    configure(requirement)";
    let use_row = visible(use_text).unwrap();
    assert!(gutter(use_row).ends_with("+ "));
    let position = TextPosition {
        row: 0,
        column: use_text.find("requirement").unwrap(),
    };
    let target = use_row
        .metadata
        .target
        .iter()
        .find(|target| target.range.start <= position && position < target.range.end)
        .context("missing Change navigation target")?;
    let destination = store.action(
        DocumentInput {
            document: snapshot.document.clone(),
            revision: snapshot.revision,
            view: ViewId("plan".into()),
            sequence: InputSequence(1),
            action: "jump_entity".into(),
            block: use_row.id.clone(),
            position,
            target: Some(target.id.clone()),
        },
        None,
    )?;
    assert_eq!(destination["jump"]["block"], parameter.id.0);
    let mut revision = snapshot.revision;
    let mut sequence = 1;
    for (signature, rows) in [
        (
            "pub fn app() -> App;",
            &[
                "    ...",
                "    plugin ← Plugin::default()",
                "    plugin ← Plugin::configured()",
                "    open(plugin)",
                "    ... # handle result",
                "    if plugin.ready",
                "      ... # existing request handling",
            ][..],
        ),
        (
            "pub fn added();",
            &[
                "    if ready",
                "      return true",
                "    record_retry()",
                "    return false",
            ][..],
        ),
        ("pub fn changed() -> u64;", &["    Return the counter."][..]),
    ] {
        let signature = visible(signature).context("missing fold signature")?;
        let fold = signature
            .metadata
            .collapse
            .first()
            .context("missing body fold")?;
        assert!(!fold.closed);
        assert_eq!(fold.opening.block, signature.id);
        let body = rows
            .iter()
            .map(|row| visible(row).context("missing expanded body row"))
            .collect::<Result<Vec<_>>>()?;
        let mut toggle = |revision| -> Result<BufferPatch> {
            sequence += 1;
            let result = store.action(
                DocumentInput {
                    document: snapshot.document.clone(),
                    revision,
                    view: ViewId("plan".into()),
                    sequence: InputSequence(sequence),
                    action: "toggle_declaration".into(),
                    block: signature.id.clone(),
                    position: TextPosition { row: 0, column: 0 },
                    target: signature
                        .metadata
                        .target
                        .first()
                        .map(|target| target.id.clone()),
                },
                None,
            )?;
            assert_eq!(result["jump"]["block"], signature.id.0);
            Ok(serde_json::from_value(result["patch"].clone())?)
        };
        let closed = toggle(revision)?;
        assert!(
            body.iter()
                .all(|row| closed.removed_block.contains(&row.id))
        );
        assert!(!closed.removed_block.contains(&signature.id));
        let open = toggle(closed.next)?;
        assert!(rows.iter().all(|row| {
            open.text_edit
                .iter()
                .any(|edit| edit.text.wire_rows().contains(row))
        }));
        revision = open.next;
    }
    let baseline = snapshot
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("pub fn app() -> App;"))
        .context("missing baseline comment anchor")?;
    forge_recorded_fixtures::assert_matches_recording(
        "plan-review-behavior-signature.json",
        &json!({
            "baseline": baseline.metadata.conceal,
            "signature": app.metadata.gutter,
        }),
    );
    fixture.finish().await
}

/// Follow an intervening comment on one chain and start another chain at the same plan line.
#[tokio::test]
async fn review_asks_reuse_the_comment_chain_session() -> Result<()> {
    use crate::plan::review_document::ReadOnlyPlanReview;
    use forge_buffer::identity::{DocumentId, ViewId};

    let fixture = ReviewFixture::open(true).await?;
    let files =
        crate::plan::PlanFileStore::new(&fixture.controller.data_root, fixture.root.path())?;
    let mut plan = crate::plan::test_fixture("review", "Explain ownership.");
    let mut design = crate::plan::DeclarationDesign::scratch(
        [(
            "owner.rs".into(),
            "/// Own state.\npub struct Owner;\n".into(),
        )]
        .into(),
    )?;
    design.document.objective = "Explain ownership.".into();
    design.document.background = "The plan introduces an owner.".into();
    design.document.requirements = vec!["Preserve state.".into()];
    design.document.design = "Add an owner.".into();
    plan.design = Some(design);
    files.write_working_document(&fixture.session_id, "review", &plan)?;
    let (_, _, digest) = files.submit_document_revision(&fixture.session_id, "review", 1, 1)?;
    let store = &fixture.controller.plan_review;
    let open_review = |id: &DocumentId| -> Result<_> {
        let source =
            files.capture_review_source(&fixture.session_id, "review", Some(1), &digest)?;
        let saved_digest = source.saved_digest.clone();
        let line = source.rendered.navigation.anchor[0].line;
        let view = ViewId("plan".into());
        let document =
            ReadOnlyPlanReview::new(id.clone(), view.clone(), source, Default::default(), None)?;
        let snapshot = document.snapshot();
        let block = &snapshot.block[0];
        let target = &block.metadata.target[0];
        let review = json!({"document":id,"revision":snapshot.revision,"view":view,"sequence":1,
            "action":"session.active.plan.question.answer","block":block.id,"position":target.range.start,"target":target.id});
        store.insert(document, store.admit(id.clone())?)?;
        Ok((review, saved_digest, line))
    };
    let id = DocumentId("review".into());
    let (mut review, saved_digest, line) = open_review(&id)?;
    let mut first_binding = None;
    let mut annotations = Vec::new();
    for (index, (name, parent, kind)) in [
        ("first", None, "question"),
        ("feedback", Some("first"), "comment"),
        ("follow-up", Some("feedback"), "question"),
        ("inherit", Some("follow-up"), "question"),
        ("independent", None, "question"),
    ]
    .into_iter()
    .enumerate()
    {
        let configuration = match name {
            "first" => Some(json!({"model":"mock-model","effort":"low"})),
            "follow-up" => Some(
                json!({"ask_model":{"model":"mock-alternate","effort":"high","service_tier":"fast"}}),
            ),
            "inherit" => Some(json!({"ask_model":{}, "effort":"medium"})),
            _ => None,
        };
        if let Some(configuration) = configuration {
            let request = 20 + index as u64;
            fixture
                .dispatch(request, "session.active.configure", configuration)
                .await?;
            let response = fixture.response(request).await?;
            assert_eq!(response["result"]["state"], "completed", "{response}");
        }
        if name == "follow-up" {
            store.close(&id).await?;
            (review, _, _) = open_review(&DocumentId("reopened".into()))?;
        }
        annotations.push(json!({"id":name, "parent_id":parent, "kind":kind,
            "source":{"start_line":line,"end_line":line,"body":name}}));
        let request = 10 + index as u64;
        fixture.dispatch(request, "session.active.plan.question.answer", json!({"review":review,
            "draft_source_digest":saved_digest,"draft_annotation":annotations,"question_ids":[name]})).await?;
        let response = fixture.response(request).await?;
        annotations = serde_json::from_value(response["result"]["annotation"].clone())
            .with_context(|| format!("missing answered annotations: {response}"))?;
        assert_eq!(
            annotations.last().unwrap()["reply"]["body"].is_string(),
            kind == "question"
        );
        let registry = fixture.service.registry().await?;
        let children: Vec<_> = registry
            .controller_by_id
            .read()
            .await
            .iter()
            .filter(|(child, _)| **child != fixture.session_id)
            .map(|(child, _)| child.clone())
            .collect();
        assert_eq!(
            children.len(),
            if name == "independent" { 2 } else { 1 },
            "{name}"
        );
        if matches!(name, "first" | "follow-up" | "inherit") {
            use crate::session::SessionStore;
            let history = fixture.store()?;
            assert!(!history.event_session_inherited_history(&children[0])?);
            let session = history
                .load_session(&children[0])?
                .context("missing review session")?;
            let exchange = history
                .latest_exchange(&children[0])?
                .context("missing review exchange")?;
            let observed_model = exchange
                .turn
                .last()
                .and_then(|turn| turn.resolved_model())
                .context("mock provider did not report its invocation model")?;
            let (model, effort, tier) = match name {
                "follow-up" => ("mock-alternate", "high", crate::provider::ServiceTier::Fast),
                "inherit" => (
                    "mock-model",
                    "medium",
                    crate::provider::ServiceTier::Standard,
                ),
                _ => ("mock-model", "low", crate::provider::ServiceTier::Standard),
            };
            assert_eq!(observed_model.model_id.as_str(), model);
            assert_eq!(
                (session.effort.as_str(), session.service_tier),
                (effort, tier)
            );
            let binding = session
                .provider_session_id
                .context("missing native conversation")?;
            if name == "first" {
                first_binding = Some(binding);
            } else {
                assert_eq!(Some(binding), first_binding);
            }
        }
        if name == "follow-up" {
            assert_eq!(fixture.store()?.list_exchange(&children[0])?.len(), 2);
        }
    }
    fixture.finish().await
}

/// Read file review progress from the opening snapshot after replacing the session owner.
#[tokio::test]
async fn old_review_markers_do_not_prevent_reopening_or_saving_new_progress() -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_buffer::patch::BufferSnapshot;

    let mut fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let working = std::path::Path::new(&plan.working_path).with_file_name("working.json");
    let digest = crate::plan::digest(&std::fs::read(&working)?);
    let legacy = working.with_file_name(format!("review-viewed-{digest}.json"));
    let previous = serde_json::to_vec(&[format!(
        "plan:design:file:{}",
        crate::plan::digest(b"src/change.rs")
    )])?;
    std::fs::write(&legacy, &previous)?;
    let open = |name: &str, revision| PresentationRequest::PlanOpen {
        document: DocumentId(name.into()),
        view: ViewId("plan".into()),
        plan_id: plan.id.clone(),
        digest: plan.review_digest.clone().unwrap(),
        revision,
        width: Default::default(),
        expanded_files: if revision.is_some() {
            [format!(
                "plan:design:file:{}",
                crate::plan::digest(b"src/change.rs")
            )]
            .into()
        } else {
            Default::default()
        },
        focused_annotation: None,
        saved_source_digest: None,
    };
    for (index, (name, revision, expected, action)) in [
        ("first", None, false, Some("viewed")),
        ("history", Some(1), true, Some("unviewed")),
        ("reopened", None, false, None),
    ]
    .into_iter()
    .enumerate()
    {
        if index == 1 {
            fixture.service.shutdown(Duration::from_secs(2)).await?;
            drop(fixture.controller);
            fixture.service = service();
            let mut options = initialize(&fixture.root, "mock");
            options.session_id = Some(fixture.session_id.clone());
            fixture
                .service
                .open_session(2, options)
                .await?
                .result()
                .context("session restart failed")?;
            fixture.controller = fixture
                .service
                .registry()
                .await?
                .resolve(&fixture.session_id)
                .await?;
        }
        let opened = fixture
            .service
            .document(
                Some(fixture.session_id.clone()),
                open(name, revision),
                &fixture.sink,
            )
            .await?;
        let snapshot: BufferSnapshot = serde_json::from_value(opened["snapshot"].clone())?;
        let file = snapshot
            .block
            .iter()
            .position(|block| block.id.0.starts_with("plan:design:file:"))
            .context("missing changed file")?;
        let viewed = snapshot
            .block
            .iter()
            .position(|block| block.id.0 == "plan:section:changes:viewed")
            .context("missing Viewed Changes")?;
        assert_eq!(file > viewed, expected, "{name}");
        assert!(
            snapshot.block[file].text.row(0).unwrap().ends_with(" +1"),
            "{name}"
        );
        if revision.is_some() {
            assert!(
                snapshot
                    .block
                    .iter()
                    .filter_map(|block| block.text.row(0))
                    .any(|text| text.starts_with("@@ +") && text.split_whitespace().count() == 3)
            );
        }
        if let Some(action) = action {
            let heading = &snapshot.block[file];
            let target = &heading.metadata.target[0];
            let input = serde_json::from_value(
                json!({"document":name,"view":"plan","revision":snapshot.revision,
                "sequence":1,"action":action,"block":heading.id,"position":target.range.start,"target":target.id}),
            )?;
            fixture
                .service
                .document(
                    Some(fixture.session_id.clone()),
                    PresentationRequest::PlanAction {
                        input,
                        selected_blocks: None,
                    },
                    &fixture.sink,
                )
                .await?;
        }
        fixture
            .service
            .document(
                Some(fixture.session_id.clone()),
                PresentationRequest::PlanClose {
                    document: DocumentId(name.into()),
                },
                &fixture.sink,
            )
            .await?;
    }
    assert_eq!(std::fs::read(legacy)?, previous);
    fixture.finish().await
}

/// Open an editable review and observe its idle provider binding before any question is sent.
#[tokio::test]
async fn plan_tab_warms_an_idle_answer_fork() -> Result<()> {
    use crate::buffer::session::PresentationRequest;
    use forge_buffer::identity::{DocumentId, ViewId};
    let fixture = ReviewFixture::open(true).await?;
    let plan = fixture.plan_in_review().await?;
    let mut settings = crate::settings::SettingsStore::open(&fixture.controller.data_root)?;
    let workspace = fixture.root.path().to_string_lossy();
    let revision = settings
        .get(&workspace, &fixture.session_id, "mock")?
        .revision;
    settings.save_provider(
        revision,
        "mock",
        &json!({"ask_model":{"model":"mock-alternate","effort":"low"}}),
    )?;
    let document = DocumentId("warm-review".into());
    let view = ViewId("review".into());
    let opened = fixture
        .service
        .document(
            Some(fixture.session_id.clone()),
            PresentationRequest::PlanOpen {
                document: document.clone(),
                view: view.clone(),
                plan_id: plan.id.clone(),
                digest: plan.review_digest.clone().unwrap(),
                revision: None,
                width: Default::default(),
                expanded_files: Default::default(),
                focused_annotation: None,
                saved_source_digest: None,
            },
            &fixture.sink,
        )
        .await?;
    let registry = fixture.service.registry().await?;
    let ready_child = |excluded: Option<String>| {
        let registry = registry.clone();
        let source = fixture.session_id.clone();
        async move {
            tokio::time::timeout(Duration::from_secs(2), async {
                loop {
                    if let Some(child) = registry.review_standby.lock().await.ready_child(&source)
                        && Some(&child.observer.session_id().to_owned()) != excluded.as_ref()
                    {
                        return child.observer.session_id().to_owned();
                    }
                    tokio::task::yield_now().await;
                }
            })
            .await
            .context("review has no ready standby")
        }
    };
    let first = ready_child(None).await?;
    {
        let history = fixture.store()?;
        assert!(history.list_exchange(&first)?.is_empty());
        assert!(history.event_session_inherited_history(&first)?);
        let source = history
            .load_session(&fixture.session_id)?
            .context("missing planner session")?;
        assert!(source.git_checkpoints_enabled());
        let answer = history
            .load_session(&first)?
            .context("missing answer session")?;
        assert!(
            !answer.git_checkpoints_enabled(),
            "standby answer sessions must not capture Git workspace checkpoints"
        );
    }
    let snapshot: forge_buffer::patch::BufferSnapshot =
        serde_json::from_value(opened["snapshot"].clone())?;
    let block = &snapshot.block[0];
    let target = &block.metadata.target[0];
    let input = json!({"document":document,"view":view,"revision":snapshot.revision,"sequence":1,
        "action":"session.active.plan.question.answer","block":block.id,"position":target.range.start,"target":target.id});
    fixture.dispatch(44,"session.active.plan.question.answer",json!({"review":input,
        "draft_source_digest":opened["saved_source_digest"],"draft_annotation":[{"id":"first","kind":"question",
        "source":{"start_line":1,"end_line":1,"body":"Explain the objective."}}]})).await?;
    let exchanges = fixture.store()?.list_exchange(&first)?;
    assert_eq!(exchanges.len(), 1);
    assert!(exchanges[0].checkpoint_before.is_none() && exchanges[0].checkpoint_after.is_none());
    assert!(exchanges[0].native_checkpoint().is_some());
    let spare = ready_child(Some(first.clone())).await?;
    assert!(fixture.store()?.list_exchange(&spare)?.is_empty());
    // Only thinking effort changes. This external save sends no configure event to this host.
    let revision = settings
        .get(&registry.initialize.workspace, &fixture.session_id, "mock")?
        .revision;
    settings.save_provider(
        revision,
        "mock",
        &json!({"ask_model":{"model":"mock-alternate","effort":"high"}}),
    )?;
    let mut annotations = fixture.response(44).await?["result"]["annotation"]
        .as_array()
        .unwrap()
        .clone();
    annotations.push(json!({"id":"second","kind":"question","source":{"start_line":1,"end_line":1,"body":"How does this work?"}}));
    fixture
        .dispatch(
            45,
            "session.active.plan.question.answer",
            json!({"review":input,"draft_source_digest":opened["saved_source_digest"],
        "draft_annotation":annotations,"question_ids":["second"]}),
        )
        .await?;
    let replacement = ready_child(Some(spare.clone())).await?;
    assert!(fixture.store()?.list_exchange(&spare)?.is_empty());
    let controllers = registry.controller_by_id.read().await.clone();
    let mut answering = Vec::new();
    for child in controllers.keys().filter(|id| *id != &fixture.session_id) {
        if let Some(exchange) = fixture.store()?.latest_exchange(child)? {
            answering.push(child.clone());
            if child != &first {
                let model = exchange.turn.last().unwrap().resolved_model().unwrap();
                assert_eq!(model.model_id.as_str(), "mock-alternate");
                assert_ne!(child, &replacement);
            }
        }
    }
    assert_eq!(answering.len(), 2);
    annotations.push(
        json!({"id":"followup","parent_id":"first","kind":"question",
        "source":{"start_line":1,"end_line":1,"body":"Explain the first answer."}}),
    );
    fixture
        .dispatch(
            46,
            "session.active.plan.question.answer",
            json!({"review":input,"draft_source_digest":opened["saved_source_digest"],
        "draft_annotation":annotations,"question_ids":["followup"]}),
        )
        .await?;
    assert_eq!(fixture.store()?.list_exchange(&first)?.len(), 2);
    assert_eq!(
        registry
            .review_standby
            .lock()
            .await
            .ready_child(&fixture.session_id)
            .unwrap()
            .observer
            .session_id(),
        replacement
    );
    fixture
        .service
        .document(
            Some(fixture.session_id.clone()),
            PresentationRequest::PlanClose { document },
            &fixture.sink,
        )
        .await?;
    super::super::review_standby::shutdown(&registry).await?;
    assert!(
        !registry
            .controller_by_id
            .read()
            .await
            .contains_key(&replacement)
    );
    assert!(!registry.controller_by_id.read().await.contains_key(&spare));
    assert!(registry.controller_by_id.read().await.contains_key(&first));
    fixture.finish().await
}

/// A request admitted before its standby worker is polled takes the ordinary fork path.
#[tokio::test]
async fn opening_standby_does_not_delay_a_new_chain() -> Result<()> {
    use super::super::review_standby;
    use forge_buffer::identity::DocumentId;
    let fixture = ReviewFixture::open(true).await?;
    let registry = fixture.service.registry().await?;
    let (selection, _) = fixture.controller.broker.lock().await.review_settings()?;
    let document = DocumentId("pending-review".into());
    review_standby::activate(
        &registry,
        &fixture.controller,
        document.clone(),
        &fixture.sink,
    )
    .await;
    // This current-thread test has not yielded to the spawned preparation worker.
    assert!(
        registry
            .review_standby
            .lock()
            .await
            .ready_child(&fixture.session_id)
            .is_none()
    );
    let chain = uuid::Uuid::new_v4();
    let child = review_standby::claim(
        &registry,
        &fixture.controller,
        chain,
        &selection,
        &fixture.sink,
    )
    .await?;
    assert_eq!(child.observer.session_id(), chain.to_string());
    registry
        .review_standby
        .lock()
        .await
        .close_view(&fixture.session_id, &document);
    review_standby::shutdown(&registry).await?;
    fixture.finish().await
}
