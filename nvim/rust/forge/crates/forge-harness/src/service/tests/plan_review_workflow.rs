//! Drive plan review decisions through the service and the mock provider.
//!
//! Each case reaches a submitted plan through the mock planner, then exercises one review
//! decision, revision outcome, or cleanup boundary that the editor relies on.

use super::super::{SessionController, SessionFixture};
use super::bootstrap::{initialize, service};
use super::output::Output;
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
    service: SessionFixture,
    controller: Arc<SessionController>,
    session_id: String,
    sink: forge_protocol::outbound::MessageSender,
    frame_list: Arc<Mutex<Vec<Value>>>,
    reader: tokio::task::JoinHandle<Result<()>>,
}

impl ReviewFixture {
    /// Author the report outside the revision-specific amendment.
    fn write_report(&self, text: &str) -> Result<()> {
        let task = self.task()?;
        let crate::task::WorkflowSnapshot::Implement { execution } = &task.workflow else {
            anyhow::bail!("expected implementation task");
        };
        let files = crate::plan::PlanFileStore::new(&self.controller.data_root, self.root.path())?;
        let directory = files.report_directory(&self.session_id, &execution.record.id);
        std::fs::write(directory.join("implementation.md"), text)?;
        Ok(())
    }

    /// Prepare the mock's reply for the declaration added to the accepted callable.
    fn helper_explanation(&self, plan_id: &str, revision: u32) -> Result<Value> {
        let files = crate::plan::PlanFileStore::new(&self.controller.data_root, self.root.path())?;
        let plan = files.read_submitted_document(&self.session_id, plan_id, 1)?;
        let path = "src/change.rs";
        let accepted = plan
            .design
            .as_ref()
            .unwrap()
            .parsed()?
            .proposed
            .get(path)
            .unwrap();
        let actual = forge_syntax::syntax::DeclarationOverview::extract(
            path,
            "pub fn requested_change() {}\nfn private_helper() {}\n",
        )
        .unwrap();
        let id = crate::plan::digest(&serde_json::to_vec(&(revision, path, accepted, actual))?);
        Ok(json!({"explanations":[{"ids":[&id[..16]],"reason":"Factor out the private helper."}]}))
    }

    /// Reopen the frozen comparison through the same document and viewed actions as PlanReview.
    async fn review_report(&self, exchange_id: &str) -> Result<()> {
        use crate::buffer::session::PresentationRequest;
        use forge_buffer::identity::{DocumentId, ViewId};
        use forge_buffer::patch::BufferSnapshot;
        let plan_id = format!("execution-report-{exchange_id}");
        self.dispatch(81, "session.plan.get", json!({"plan_id":plan_id}))
            .await?;
        let response = self.response(81).await?;
        let digest = response["result"]["review_digest"]
            .as_str()
            .with_context(|| format!("missing report digest {response}"))?;
        let file = format!("plan:design:file:{}", crate::plan::digest(b"src/change.rs"));
        for (name, action) in [("report", "viewed"), ("report-reopened", "unviewed")] {
            let opened = self
                .service
                .document(
                    Some(self.session_id.clone()),
                    PresentationRequest::PlanOpen {
                        document: DocumentId(name.into()),
                        view: ViewId("report".into()),
                        plan_id: plan_id.clone(),
                        digest: digest.into(),
                        revision: None,
                        width: Default::default(),
                        expanded_files: [file.clone()].into(),
                        focused_annotation: None,
                        saved_source_digest: None,
                    },
                    &self.sink,
                )
                .await?;
            let snapshot: BufferSnapshot = serde_json::from_value(opened["snapshot"].clone())?;
            let rows = snapshot
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .collect::<Vec<_>>()
                .join("\n");
            assert!(
                rows.contains("Plan deviations") && rows.contains("private_helper"),
                "{rows}"
            );
            assert!(!rows.contains("later_edit"));
            assert!(!rows.contains("requested_change"), "{rows}");
            assert!(
                opened["source_edit"]
                    .to_string()
                    .contains("Factor out the private helper.")
            );
            assert!(
                snapshot
                    .block
                    .iter()
                    .any(|block| block.id.0 == "plan:walkthrough:1")
            );
            let index = snapshot
                .block
                .iter()
                .position(|block| block.id.0 == file)
                .unwrap();
            let viewed = snapshot
                .block
                .iter()
                .position(|block| block.id.0 == "plan:section:changes:viewed")
                .unwrap();
            assert_eq!(index > viewed, action == "unviewed");
            if action == "viewed" {
                let feedback = PresentationRequest::PlanSaveAnnotations {
                    document: DocumentId(name.into()),
                    saved_source_digest: digest.into(),
                    annotation: serde_json::from_value(json!([{
                        "id":"report-note",
                        "source":{"start_line":1, "end_line":1, "body":"Explain the cache."}
                    }]))?,
                };
                self.service
                    .document(Some(self.session_id.clone()), feedback, &self.sink)
                    .await?;
            } else {
                assert_eq!(
                    opened["annotation"][0]["source"]["body"],
                    "Explain the cache."
                );
            }
            let heading = &snapshot.block[index];
            let target = &heading.metadata.target[0];
            let walk = serde_json::from_value(json!({
                "document":name, "view":"report", "revision":snapshot.revision,
                "sequence":1, "action":"walkthrough_next", "block":heading.id,
                "position":target.range.start, "target":target.id
            }))?;
            let jumped = self
                .service
                .document(
                    Some(self.session_id.clone()),
                    PresentationRequest::PlanAction {
                        input: walk,
                        selected_blocks: None,
                    },
                    &self.sink,
                )
                .await?;
            assert_eq!(jumped["jump"]["block"], "plan:walkthrough:1");
            let input = serde_json::from_value(json!({
                "document":name, "view":"report", "revision":snapshot.revision,
                "sequence":2, "action":action, "block":heading.id,
                "position":target.range.start, "target":target.id
            }))?;
            self.service
                .document(
                    Some(self.session_id.clone()),
                    PresentationRequest::PlanAction {
                        input,
                        selected_blocks: None,
                    },
                    &self.sink,
                )
                .await?;
        }
        Ok(())
    }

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
        let request = initialize(&root, "mock");
        Self::open_session(root, request).await
    }

    /// Start the mock host with the scenario's workspace and storage locations.
    async fn open_session(
        root: tempfile::TempDir,
        request: super::super::InitializeRequest,
    ) -> Result<Self> {
        let service = service();
        service.open_session(1, request).await?;
        let registry = service.registry().await?;
        let session_id = registry.initial_session_id().to_owned();
        let controller = registry.resolve(&session_id).await?;
        let (sink, output) = forge_protocol::outbound::channel();
        let Output {
            frames: frame_list,
            reader,
        } = Output::start(output);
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
        .with_context(|| self.timeout_diagnostics(what))?
    }

    /// Read the session state only when a wait expires.
    fn timeout_diagnostics(&self, what: &str) -> String {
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
            task.as_ref()
                .map(|task| (&task.turn, &task.observed_turn, task.status())),
            plan.as_ref().map(|plan| &plan.generation),
            plan.as_ref().map(|plan| plan.state),
            plan.as_ref().map(|plan| plan.model_revision),
            exchange.as_ref().map(|exchange| exchange.ordinal),
            exchange.as_ref().map(|exchange| exchange.state()),
        )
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

    fn task(&self) -> Result<crate::task::Task> {
        self.controller
            .task_controller
            .current()?
            .context("the task disappeared")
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

    fn store(&self) -> Result<SqliteStore> {
        SqliteStore::open(&self.controller.data_root)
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

impl ReviewFixture {
    /// Read the typed input of every turn the session submitted, in submission order.
    fn submitted_turns(&self) -> Result<Vec<Value>> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .submitted_inputs(&self.session_id)
            .into_iter()
            .map(|input| Ok(serde_json::to_value(&input.turn)?))
            .collect()
    }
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
    let explained = fixture.helper_explanation(&plan.id, 2)?;
    let complete = |arguments| TestPromptStep::ToolCall {
        name: "plan_complete".into(),
        arguments,
    };
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        complete(json!({})),
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("write-report")?,
                        },
                        complete(json!({})),
                        TestPromptStep::Barrier {
                            id: TestHoldId::new("after-mismatch")?,
                        },
                        complete(explained),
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
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Wait {
                id: "write-report".into(),
            },
        )
        .await?;
    fixture.write_report("Initial report")?;
    control
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Release {
                id: "write-report".into(),
            },
        )
        .await?;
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
    fixture.write_report("## Summary\n\nImplemented the requested change.")?;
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
    let report = fixture
        .store()?
        .execution_report(&fixture.session_id, &exchange.id)?;
    let review = report.review.context("no execution review")?;
    assert_eq!(
        review.markdown,
        "## Summary\n\nImplemented the requested change."
    );
    assert_eq!(review.deviations.len(), 1);
    assert_eq!(review.deviations[0].path, "src/change.rs");
    std::fs::write(&source, "pub fn later_edit() {}\n")?;
    fixture.review_report(&exchange.id).await?;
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

    for filter in forge_syntax::syntax::DeclarationFilter::modes() {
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

/// Keep the current amendment writable when saved directory settings refresh under Deny.
#[tokio::test]
async fn amendment_write_survives_settings_refresh_under_deny() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use crate::settings::{PortableSettings, SettingScope, SettingTarget, SettingsStore};
    use forge_provider_api::testing::{TestPromptScript, TestPromptStep, TestPromptTerminal};

    // A data root inside the workspace would grant the amendment ordinary repository access.
    let storage = tempfile::tempdir()?;
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let mut request = initialize(&root, "mock");
    request.data_root = storage.path().display().to_string();
    let fixture = ReviewFixture::open_session(root, request).await?;
    let plan = fixture.plan_in_review().await?;
    let session = fixture
        .store()?
        .load_session(&fixture.session_id)?
        .context("missing session")?;
    SettingsStore::open(&fixture.controller.data_root)?.patch(
        SettingTarget {
            scope: SettingScope::Session,
            workspace: &session.workspace,
            session: &fixture.session_id,
        },
        &PortableSettings {
            access: Some(session.access),
            ..Default::default()
        },
    )?;
    let source = fixture.root.path().join("src/change.rs");
    let amendment = crate::storage::state::directory(&fixture.controller.data_root)
        .join("plan-workspaces")
        .join(&fixture.session_id)
        .join("amendments/1")
        .join(&plan.id)
        .join("files/src/change.rs");
    let declaration = "/// Apply the requested behavior.\npub fn apply_change();\n";
    fixture
        .controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?
        .dispatch(
            &fixture.session_id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: Default::default(),
                    steps: vec![
                        TestPromptStep::FileWrite {
                            path: source.display().to_string(),
                            text: "pub fn apply_change() {}\n".into(),
                        },
                        TestPromptStep::FileWrite {
                            path: amendment.display().to_string(),
                            text: declaration.into(),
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
    fixture
        .dispatch(
            20,
            "session.active.plan.accept",
            json!({"plan_id":plan.id,"digest":plan.review_digest,
                   "approval_mode":"deny","plan_compact":false}),
        )
        .await?;
    let response = fixture.response(20).await?;
    assert!(response.get("error").is_none(), "{response}");
    fixture
        .settled_while_running("implementation write", |fixture| {
            let failed = fixture
                .store()?
                .latest_exchange(&fixture.session_id)?
                .is_some_and(|exchange| exchange.state() == crate::exchange::ExchangeState::Failed);
            let task = fixture.task()?;
            Ok(failed
                || (task.status() == crate::task::TaskStatus::Waiting
                    && task.kind() == crate::task::TaskKind::Implement))
        })
        .await?;
    assert_eq!(std::fs::read_to_string(amendment)?, declaration);
    assert_eq!(
        std::fs::read_to_string(source)?,
        "pub fn apply_change() {}\n"
    );
    let submitted = fixture
        .store()?
        .load_plan(&plan.id)?
        .context("missing plan")?;
    assert_eq!(submitted.model_revision, 2);
    fixture.finish().await
}
