//! Task changes that arrive while a turn runs: steering the running turn, and the collection
//! path that pause, resume, and clear keep.

use super::super::{SessionController, SessionFixture};
use super::bootstrap::{initialize, service};
use crate::provider::mock_response::MockResponseCommand;
use crate::storage::SqliteStore;
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::time::Duration;

/// Own one mock-provider service session and the frames it sends to the editor.
struct Fixture {
    service: SessionFixture,
    controller: Arc<SessionController>,
    session: String,
    sink: forge_protocol::outbound::MessageSender,
    frames: Arc<std::sync::Mutex<Vec<serde_json::Value>>>,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

impl Fixture {
    async fn start() -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let service = service();
        service.open_session(1, initialize(&root, "mock")).await?;
        let registry = service.registry().await?;
        let session = registry.initial_session_id().to_owned();
        let controller = registry.resolve(&session).await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let frames = Arc::new(std::sync::Mutex::new(Vec::<serde_json::Value>::new()));
        let received = frames.clone();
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
            service,
            controller,
            session,
            sink,
            frames,
            reader,
            _root: root,
        })
    }

    async fn control(&self, command: MockResponseCommand) -> Result<serde_json::Value> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .dispatch(&self.session, command)
            .await
    }

    async fn hold(&self) -> Result<String> {
        let held = self
            .control(MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            })
            .await?;
        Ok(held["id"].as_str().context("provider hold")?.to_owned())
    }

    async fn wait_hold(&self, id: &str) -> Result<()> {
        self.control(MockResponseCommand::Wait { id: id.into() })
            .await
            .map(drop)
    }

    async fn dispatch(&self, id: u64, method: &str, params: serde_json::Value) -> Result<()> {
        self.service
            .dispatch(
                Some(self.session.clone()),
                Request {
                    id,
                    method: method.into(),
                    params,
                },
                &self.sink,
            )
            .await
    }

    async fn submit(&self, id: u64, text: &str) -> Result<()> {
        let input = format!("input-{id}");
        let revision = self
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .control_revision;
        self.dispatch(
            id,
            "session.active.input.apply",
            json!({"id":input,"control_revision":revision,"action":{"kind":"submit","message":{
                "id":input,"text":text,"intent":"auto","attachments":[]}}}),
        )
        .await
    }

    /// Wait for the response to request `id`.
    async fn response(&self, id: u64) -> Result<serde_json::Value> {
        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                if let Some(frame) = self
                    .frames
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

    /// Wait until the running exchange has admitted its first provider turn.
    async fn running_exchange(&self) -> Result<crate::exchange::Exchange> {
        let history = crate::storage::HistoryReader::current(&self.controller.data_root)?;
        tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                if let Some(exchange) = history.latest_exchange(&self.session)?
                    && !exchange.turn.is_empty()
                    && !exchange.is_finished()
                {
                    break Ok::<_, anyhow::Error>(exchange);
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .context("no exchange started a turn")?
    }

    fn task(&self) -> Result<crate::task::Task> {
        self.controller
            .task_controller
            .current()?
            .context("no current task")
    }

    async fn finish(self) -> Result<()> {
        self.service.shutdown(Duration::from_secs(2)).await?;
        drop(self.sink);
        self.reader.abort();
        let _ = self.reader.await;
        Ok(())
    }
}

/// Start a task with `method` and `params` while a chat turn is held, and return the fixture,
/// the held chat exchange, and the hold its successor turn will reach.
async fn start_task_during_a_turn(
    method: &str,
    params: serde_json::Value,
) -> Result<(Fixture, crate::exchange::Exchange, String, String)> {
    let fixture = Fixture::start().await?;
    fixture
        .controller
        .trace
        .configure_default(forge_trace::LogLevel::Trace)?;
    let chat = fixture.hold().await?;
    fixture.submit(2, "Inspect startup").await?;
    fixture.wait_hold(&chat).await?;
    let running = fixture.running_exchange().await?;
    let successor = fixture.hold().await?;
    fixture.dispatch(10, method, params).await?;
    let response = fixture.response(10).await?;
    assert!(
        response.get("error").is_none() && response["result"]["state"] != "failed",
        "the task change failed: {response}"
    );
    Ok((fixture, running, chat, successor))
}

/// Finish the held chat turn and return the exchange its successor opened.
async fn finish_turn_and_reach_successor(
    fixture: &Fixture,
    running: &crate::exchange::Exchange,
    chat: String,
    successor: &str,
) -> Result<crate::exchange::Exchange> {
    fixture
        .control(MockResponseCommand::Release { id: chat })
        .await?;
    tokio::time::timeout(Duration::from_secs(4), fixture.wait_hold(successor))
        .await
        .context("the new task's entry never reached the provider")??;
    let history = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
    let previous = history
        .load_exchange(&running.id)?
        .context("the chat exchange disappeared")?;
    assert_eq!(
        previous.state(),
        crate::exchange::ExchangeState::Complete,
        "the task change stopped the running turn: {:?}",
        previous.finalization_error
    );
    let next = history
        .latest_exchange(&fixture.session)?
        .context("the successor has no exchange")?;
    assert_ne!(
        next.id, running.id,
        "the task entry ran inside the chat exchange"
    );
    assert!(
        matches!(
            next.opening,
            crate::exchange::ExchangeOpening::TaskStarted { .. }
        ),
        "{:?}",
        next.opening
    );
    Ok(next)
}

/// Commit an answer after Stop has released the original invocation.
async fn stopped_goal_with_answer() -> Result<Fixture> {
    use crate::question::{QuestionDraft, QuestionOrigin, QuestionRequirement};

    let fixture = Fixture::start().await?;
    let first = fixture.hold().await?;
    fixture
        .dispatch(
            2,
            "session.active.goal.set",
            json!({"operation_id":"start","objective":"Choose a storage format"}),
        )
        .await?;
    fixture.wait_hold(&first).await?;
    let running = fixture.running_exchange().await?;
    let questions = &fixture.controller.questions;
    let ids = questions.ask(
        "storage-choice",
        &running.id,
        QuestionOrigin::Task(&fixture.task()?),
        vec![QuestionDraft {
            header: "Storage".into(),
            question: "Which format?".into(),
            requirement: QuestionRequirement::Optional,
            options: Vec::new(),
        }],
    )?;
    fixture
        .dispatch(3, "session.active.turn.cancel", json!({}))
        .await?;
    let stopped = fixture.response(3).await?;
    assert!(stopped.get("error").is_none(), "{stopped}");
    fixture
        .dispatch(
            4,
            "session.active.question.answer_batch",
            json!({
                "operation_id":"storage-answer",
                "answers":[{"question_id":ids[0],"revision":1,"action":{
                    "kind":"answer","answer":{"kind":"other","text":"Use format Delta"}}}]
            }),
        )
        .await?;
    let answer = fixture.response(4).await?;
    assert_eq!(
        answer["result"]["questions"][0]["resolution"]["kind"], "answered",
        "{answer}"
    );
    assert_eq!(questions.outbox()?.len(), 1, "lost the answer after Stop");
    assert_eq!(fixture.task()?.status(), crate::task::TaskStatus::Paused);
    Ok(fixture)
}

/// Deliver an optional answer on the first resumed goal request after Stop.
#[tokio::test]
async fn stopped_goal_answer_accompanies_resume() -> Result<()> {
    let fixture = stopped_goal_with_answer().await?;
    let questions = &fixture.controller.questions;
    let reopened =
        crate::question::QuestionController::open(&fixture.controller.data_root, &fixture.session)?;
    assert_eq!(reopened.outbox()?.len(), 1);
    assert!(!reopened.replies_block_work()?);
    drop(reopened);
    let resumed = fixture.hold().await?;
    fixture
        .dispatch(
            5,
            "session.active.goal.resume",
            json!({"operation_id":"resume"}),
        )
        .await?;
    let response = fixture.response(5).await?;
    assert!(response.get("error").is_none(), "{response}");
    let held = fixture
        .control(MockResponseCommand::Wait {
            id: resumed.clone(),
        })
        .await?;
    let prompt = held["prompt"].as_str().context("missing resume prompt")?;
    assert_eq!(prompt.matches("Use format Delta").count(), 1, "{prompt}");
    assert!(questions.outbox()?.is_empty());
    fixture
        .control(MockResponseCommand::Cancel { id: resumed })
        .await?;
    fixture.finish().await
}

/// Paused answers must neither leak into unrelated chat nor survive the owning task.
#[tokio::test]
async fn stopped_goal_answer_stays_with_its_task() -> Result<()> {
    let fixture = stopped_goal_with_answer().await?;
    let chat = fixture.hold().await?;
    fixture.submit(6, "Inspect startup").await?;
    let held = tokio::time::timeout(
        Duration::from_secs(3),
        fixture.control(MockResponseCommand::Wait { id: chat }),
    )
    .await
    .context("unrelated chat never reached the provider")??;
    let prompt = held["prompt"].as_str().context("missing chat prompt")?;
    assert!(
        prompt.contains("Inspect startup") && !prompt.contains("Use format Delta"),
        "{prompt}"
    );
    assert_eq!(fixture.controller.questions.outbox()?.len(), 1);
    fixture
        .dispatch(
            7,
            "session.active.goal.clear",
            json!({"operation_id":"clear-7"}),
        )
        .await?;
    let cleared = fixture.response(7).await?;
    assert!(cleared.get("error").is_none(), "{cleared}");
    assert!(fixture.controller.questions.outbox()?.is_empty());
    fixture.finish().await
}

/// `/goal` sent while a turn runs commits at once and leaves that turn running.
///
/// The goal change used to interrupt and collect the running turn, park its exchange, and start
/// the goal in a new turn. Now the goal is current as soon as the command answers, the chat turn
/// finishes on its own, and the goal's entry runs as the next turn, even if the notice steered
/// into the chat turn was never read.
#[tokio::test]
async fn goal_set_during_a_turn_commits_without_stopping_it() -> Result<()> {
    let (fixture, running, chat, successor) = start_task_during_a_turn(
        "session.active.goal.set",
        json!({"operation_id":"goal-during-turn","objective":"Follow the new goal"}),
    )
    .await?;
    let task = fixture.task()?;
    assert!(
        matches!(&task.workflow, crate::task::WorkflowSnapshot::Goal { goal }
            if goal.objective == "Follow the new goal"),
        "{:?}",
        task.workflow
    );
    // Keep the original invocation open until the provider has actually accepted the notice.
    tokio::time::timeout(Duration::from_secs(3), async {
        let trace = &fixture.controller.trace;
        let path = trace.session_status(&fixture.session).path;
        loop {
            trace.flush()?;
            for line in std::fs::read_to_string(&path)?.lines() {
                let event: serde_json::Value = serde_json::from_str(line)?;
                if event["event"] == "provider.operation.completed"
                    && event["payload"]["operation"] == "turn_steer"
                    && event["payload"]["success"] == true
                {
                    return Ok::<_, anyhow::Error>(());
                }
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the provider never accepted the task notice")??;
    assert!(
        super::super::cancellation::capture_steering_interrupt(&fixture.controller)?.is_none(),
        "a task notice cannot authorize a user steering interrupt"
    );
    assert_eq!(task.status(), crate::task::TaskStatus::Running);
    assert_eq!(
        task.entry.as_ref().map(|entry| entry.delivery),
        Some(crate::task::TaskInputDelivery::Pending),
        "the entry was consumed before the turn it follows ended"
    );
    let history = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
    assert!(
        history
            .load_exchange(&running.id)?
            .is_some_and(|exchange| !exchange.is_finished() && exchange.collection.is_none()),
        "the goal change collected the running turn"
    );
    finish_turn_and_reach_successor(&fixture, &running, chat, &successor).await?;
    let task = fixture.task()?;
    assert_eq!(task.status(), crate::task::TaskStatus::Running);
    fixture
        .control(MockResponseCommand::Cancel { id: successor })
        .await?;
    fixture.finish().await
}

/// A plan started while a turn runs waits for the next turn, which runs under its own envelope.
///
/// A plan turn has its own prompt mode and tools, which a running chat turn cannot take on, so
/// the plan commits at once and its entry starts the next turn instead of being steered.
#[tokio::test]
async fn plan_started_during_a_turn_runs_in_the_next_turn() -> Result<()> {
    let (fixture, running, chat, successor) = start_task_during_a_turn(
        "session.active.command.apply",
        json!({"operation_id":"plan-during-turn","action":"plan","text":"Plan the startup fix"}),
    )
    .await?;
    let task = fixture.task()?;
    assert_eq!(task.kind(), crate::task::TaskKind::Plan);
    assert_eq!(
        task.entry.as_ref().map(|entry| entry.delivery),
        Some(crate::task::TaskInputDelivery::Pending)
    );
    let next = finish_turn_and_reach_successor(&fixture, &running, chat, &successor).await?;
    assert!(
        matches!(&next.opening, crate::exchange::ExchangeOpening::TaskStarted { start }
            if start.kind == crate::task::TaskKind::Plan),
        "{:?}",
        next.opening
    );
    fixture
        .control(MockResponseCommand::Cancel { id: successor })
        .await?;
    fixture.finish().await
}

/// Resuming a paused goal while a chat turn runs a check starts the goal's turn.
///
/// The resume collected the chat turn, whose check collection cancelled, and parked its
/// exchange. The cancelled check's result still named the parked exchange, so admitting the
/// goal's input failed with "the current exchange is waiting for check results" before it
/// closed the parked exchange. The task paused with a foreground failure, the command reported
/// that the provider did not confirm the input, and the parked exchange failed with "The turn was
/// stopped to apply a change that then failed".
#[tokio::test]
async fn resume_over_a_turn_with_cancelled_checks_starts_the_task() -> Result<()> {
    let fixture = Fixture::start().await?;
    let mut store = SqliteStore::open(&fixture.controller.data_root)?;
    fixture.controller.task_controller.change(
        &mut store,
        None,
        crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
            "Resume over the checked chat turn".into(),
            Default::default(),
            1,
        ))),
        1,
    )?;
    let installed = fixture.task()?;
    fixture.controller.task_controller.change(
        &mut store,
        Some(&installed.revision),
        crate::task::TaskChange::Pause,
        1,
    )?;
    drop(store);
    let chat = fixture.hold().await?;
    fixture.submit(2, "Inspect startup").await?;
    fixture.wait_hold(&chat).await?;
    let running = fixture.running_exchange().await?;
    let finish_check = crate::checks::hold_tool_check(
        fixture.controller.checks.clone(),
        &running,
        &running.turn[0].provider().scope,
        "chat-check",
    )?;
    let resumed = fixture.hold().await?;
    // The resume's collection cancels the chat turn's check and waits for it to end, which it
    // does as a real run does once its cancellation lands, leaving its result owed to the parked
    // exchange. The dispatch can wait on that collection, so the check ends concurrently.
    let resume = fixture.dispatch(
        10,
        "session.active.command.apply",
        json!({"operation_id":"resume-over-check","action":"resume"}),
    );
    let end_check = async {
        tokio::time::timeout(Duration::from_secs(2), async {
            while !fixture
                .controller
                .checks
                .exchange_owes_only_retired_checks(&running.id)?
            {
                tokio::task::yield_now().await;
            }
            Ok::<_, anyhow::Error>(())
        })
        .await
        .context("the resume never cancelled the chat turn's check")??;
        finish_check()
    };
    let (dispatched, ended) = tokio::join!(resume, end_check);
    dispatched?;
    ended?;
    let response = fixture.response(10).await?;
    assert!(
        response.get("error").is_none() && response["result"]["state"] != "failed",
        "the resume failed: {response}"
    );
    tokio::time::timeout(Duration::from_secs(4), fixture.wait_hold(&resumed))
        .await
        .context("the resumed goal never reached the provider")??;
    assert_eq!(fixture.task()?.status(), crate::task::TaskStatus::Running);
    let history = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
    let parked = history
        .load_exchange(&running.id)?
        .context("the chat exchange disappeared")?;
    assert_ne!(
        parked.state(),
        crate::exchange::ExchangeState::Failed,
        "the chat exchange failed: {:?}",
        parked.finalization_error
    );
    fixture
        .control(MockResponseCommand::Cancel { id: resumed })
        .await?;
    fixture.finish().await
}
