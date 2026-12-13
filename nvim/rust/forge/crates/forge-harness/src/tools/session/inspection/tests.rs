use super::*;
use crate::exchange::{Exchange, ExchangeOutcome};
use crate::session::SessionStore;
use crate::storage::SqliteStore;

fn session(id: &str, workspace: &Path) -> HarnessSession {
    serde_json::from_value(json!({
        "id":id,"primary_agent_id":forge_thread_identity::primary_agent_id(id),"name":id,
        "workspace":workspace,"provider":"fixture-beta","model":"default","effort":"medium",
        "provider_fork_state":{"state":"ready"},"approval_mode":"ask",
        "created_at_ms":1,"updated_at_ms":1
    }))
    .unwrap()
}

fn exchange(session: &HarnessSession, id: &str, text: &str) -> Exchange {
    serde_json::from_value(json!({
        "id":id,"session_id":session.id,"agent_id":session.primary_agent_id,"ordinal":1,
        "prompt":text,"state":"running","created_at_ms":0,
        "attributed_matches_checkpoint":true,"node_list":[]
    }))
    .unwrap()
}

fn save_completed(
    store: &mut SqliteStore,
    exchange: &mut Exchange,
    completed_at_ms: i64,
) -> Result<()> {
    store.save_allocated_exchange_opening(exchange, None, None)?;
    exchange.finish(ExchangeOutcome::Complete, completed_at_ms)?;
    store.save_event_exchange_close(exchange)
}

struct Fixture {
    scope: Arc<HarnessInspectionScope>,
    _lease: InspectionLease,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    root: tempfile::TempDir,
    workspace: tempfile::TempDir,
}

impl Fixture {
    fn new() -> Result<Self> {
        let root = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let session = session("current", workspace.path());
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&session)?;
        save_completed(
            &mut store,
            &mut exchange(&session, "exchange", "Recover deletion labels"),
            1,
        )?;
        let settings = SettingsStore::open(root.path())?;
        settings.configure_catalog(workspace.path())?;
        let policy = Arc::new(CompiledPermissionDocument::compile(
            crate::permissions::document::default_permission_document(),
            workspace.path(),
        ));
        let (scope, lease) = HarnessInspectionScope::open(
            session,
            root.path().into(),
            "permissions.json".into(),
            policy,
            Arc::new(AtomicBool::new(false)),
            Arc::new(crate::trace::open(root.path())?),
        )?;
        Ok(Self {
            root,
            workspace,
            scope,
            _lease: lease,
        })
    }

    fn invoke(&self, name: &str, args: Value) -> Result<Value> {
        let arguments = Arc::new(args);
        crate::tools::validate_arguments(&crate::tools::ControlToolInvocation {
            item_id: None,
            call_id: None,
            task_permit: None,
            name: name.into(),
            arguments: Arc::clone(&arguments),
        })?;
        crate::codec::from_str(&self.scope.read(name, &arguments)?).map_err(Into::into)
    }
}

/// Find an exchange by prompt, then page its matching diagnostics across retained segments.
#[test]
fn session_log_filters_before_paging_and_keeps_the_captured_log() -> Result<()> {
    use std::io::Write;

    let fixture = Fixture::new()?;
    let search = fixture.invoke(
        "harness_session_search",
        json!({"query": "Recover deletion"}),
    )?;
    let exchange_id = search["items"][0]["exchange_id"]
        .as_str()
        .context("missing exchange")?;
    assert_eq!(exchange_id, "1");
    let log = PathBuf::from(fixture.scope.trace.session_status("current").path);
    std::fs::create_dir_all(log.parent().context("missing log directory")?)?;
    let record = |timestamp_ms: i64, event: &str, payload: Value| json!({"timestamp_ms":timestamp_ms,"session_id":"current","event":event,"payload":payload});
    let old = record(
        0,
        "provider.started",
        json!({"exchange_id":exchange_id,"turn_id":"one"}),
    );
    let newest = record(
        1,
        "provider.stopped",
        json!({"turn_id":"two","text":"private body"}),
    );
    std::fs::write(
        log.with_extension("jsonl.1"),
        format!("{}\n{old}\n", record(-1, "provider.started", json!({}))),
    )?;
    std::fs::write(
        &log,
        format!(
            "{newest}\n{}\n{}\n{}\n{}\n",
            record(
                1,
                "provider.started",
                json!({"data":{"exchange_id":"another"}})
            ),
            record(2, "provider.stopped", json!({})),
            record(1, "provider.stopped.detail", json!({})),
            record(-1, "provider.stopped", json!({})),
        ),
    )?;

    let mut args = json!({
        "exchange_id": exchange_id, "from_ms": -10, "to_ms": 10,
        "events": ["provider.started", "provider.stopped"], "limit": 1,
    });
    let first = fixture.invoke("harness_session_log", args.clone())?;
    assert_eq!(
        first["items"],
        json!([forge_trace::inspection_record(&newest)])
    );
    args["cursor"] = first["next_cursor"].clone();
    let mut changed = args.clone();
    changed["to_ms"] = json!(1);
    assert!(fixture.invoke("harness_session_log", changed).is_err());
    writeln!(
        std::fs::OpenOptions::new().append(true).open(&log)?,
        "{newest}"
    )?;
    let next = fixture.invoke("harness_session_log", args)?;
    assert_eq!(next["items"], json!([forge_trace::inspection_record(&old)]));
    assert!(next.get("next_cursor").is_none());

    // Explicit bounds also work without an exchange, and both bounds are inclusive.
    let instant = fixture.invoke("harness_session_log", json!({"from_ms": 2, "to_ms": 2}))?;
    assert_eq!(instant["items"].as_array().map(Vec::len), Some(1));
    assert_eq!(instant["items"][0]["timestamp_ms"], 2);
    Ok(())
}

/// Reject invalid queries even when the session has no retained diagnostics.
#[test]
fn session_log_rejects_invalid_filters_and_foreign_exchanges() -> Result<()> {
    let fixture = Fixture::new()?;
    let other = session("other", fixture.workspace.path());
    let mut store = SqliteStore::open(fixture.root.path())?;
    store.save_session(&other)?;
    save_completed(
        &mut store,
        &mut exchange(&other, "other-exchange", "Another session"),
        1,
    )?;
    for (args, message) in [
        (json!({"from_ms": 5, "to_ms": 2}), "from_ms"),
        (json!({"events": [" "]}), "event name"),
        (json!({"exchange_id": "2"}), "selected session"),
    ] {
        let error = fixture.invoke("harness_session_log", args).unwrap_err();
        assert!(format!("{error:#}").contains(message), "{error:#}");
    }
    Ok(())
}

#[test]
fn search_respects_workspace_read_boundary_and_explicit_denials() -> Result<()> {
    let mut fixture = Fixture::new()?;
    let outside = tempfile::tempdir()?;
    let other = session("outside", outside.path());
    let mut store = SqliteStore::open(fixture.root.path())?;
    store.save_session(&other)?;
    save_completed(
        &mut store,
        &mut exchange(&other, "outside-exchange", "Recover private work"),
        1,
    )?;
    let session = HarnessSession {
        access: crate::session::AccessPolicy {
            read_access: crate::session::DirectoryScope::Workspace,
            ..Default::default()
        },
        ..fixture.scope.session.clone()
    };
    let (scope, lease) = HarnessInspectionScope::open(
        session,
        fixture.root.path().into(),
        "permissions.json".into(),
        fixture.scope.policy.clone(),
        Arc::new(AtomicBool::new(false)),
        fixture.scope.trace.clone(),
    )?;
    fixture.scope = scope;
    fixture._lease = lease;
    assert_eq!(
        fixture.invoke("harness_session_search", json!({"query":"recover"}))?["items"]
            .as_array()
            .unwrap()
            .len(),
        1
    );
    assert!(
        fixture
            .invoke("harness_session_status", json!({"session_id":"outside"}))
            .is_err()
    );
    let denied = CompiledPermissionDocument::compile(
        crate::permissions::document::parse_permission_document(
            r#"{"permission":{"read":{"*":"deny"}}}"#,
        )?,
        fixture.workspace.path(),
    );
    let (scope, _lease) = HarnessInspectionScope::open(
        fixture.scope.session.clone(),
        fixture.root.path().into(),
        "permissions.json".into(),
        Arc::new(denied),
        Arc::new(AtomicBool::new(false)),
        fixture.scope.trace.clone(),
    )?;
    assert!(!scope.allowed(&fixture.scope.session.workspace)?);
    Ok(())
}

/// Show completed commentary while its turn still runs.
#[test]
fn running_exchange_reports_only_completed_commentary() -> Result<()> {
    use crate::{
        provider::events::HarnessEvent,
        turn::test_support::{message, message_completed},
    };
    let fixture = Fixture::new()?;
    let mut store = SqliteStore::open(fixture.root.path())?;
    let mut running = exchange(&fixture.scope.session, "running", "Fix the build");
    running.ordinal = 2;
    store.save_allocated_exchange_opening(&mut running, None, None)?;
    let address = persisted_fixture_address(&running, "1")?;
    let commentary_event = message(
        &address,
        "note",
        Some(forge_provider_api::AgentMessageRole::Commentary),
        "Reading the build log",
    );
    let turn_id = {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        let HarnessEvent::Native { event, .. } = &commentary_event else {
            anyhow::bail!("fixture commentary must be a native observation");
        };
        crate::storage::test::seed_event_turn_request(&store, &address.scope, 1)?;
        let scope = address.scope.clone().into();
        let start = crate::exchange::fixture::start(
            &mut running,
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(2)),
            },
        )?
        .context("missing native start")?;
        assert!(store.save_native_turn_start(&running, &start, &[])?);
        let commentary = crate::exchange::fixture::message(running.observe_provider_evidence(
            &scope,
            event,
            3,
            Vec::new(),
        )?)
        .context("missing commentary source")?;
        assert!(store.save_addressed_item_admission(&running, Some(&commentary), None)?);
        running
            .turn_by_address(&address)
            .context("missing live turn")?
            .id()
            .to_owned()
    };
    let commentary = |exchange_id: &str| -> Result<Vec<Value>> {
        Ok(fixture.invoke(
            "harness_session_exchange",
            json!({"exchange_id": exchange_id}),
        )?["items"]
            .as_array()
            .context("exchange items missing")?
            .iter()
            .filter(|item| item["kind"] == "commentary")
            .cloned()
            .collect())
    };
    assert!(commentary(&running.id)?.is_empty());
    let completion = message_completed(&address, "note", "Reading the build log");
    let HarnessEvent::Native { event, .. } = completion else {
        anyhow::bail!("fixture completion must be a native observation");
    };
    let observed =
        running.observe_provider_evidence(&address.scope.clone().into(), &event, 4, Vec::new())?;
    assert!(crate::storage::test::save_addressed_message_lifecycle(
        &mut store,
        &running,
        crate::exchange::fixture::message(observed).as_ref()
    )?);
    assert_eq!(
        commentary(&running.id)?,
        [json!({"kind":"commentary","turn_id":turn_id,"text":"Reading the build log"})]
    );
    // A finished exchange is summarized by its final answer instead.
    assert!(commentary("1")?.is_empty());
    Ok(())
}

/// The exchange list describes the conversation the session now holds: an exchange a rollback
/// removed is absent, a direct read marks it, and a task's Harness-authored opening is a notice,
/// not something the user said.
#[test]
fn exchange_list_reads_current_history() -> Result<()> {
    let fixture = Fixture::new()?;
    let mut store = SqliteStore::open(fixture.root.path())?;
    let mut goal = exchange(&fixture.scope.session, "goal", "Goal started");
    goal.ordinal = 2;
    goal.opening = crate::exchange::ExchangeOpening::TaskStarted {
        start: crate::exchange::TaskStart {
            kind: crate::task::TaskKind::Goal,
            title: "Port the parser".into(),
        },
    };
    save_completed(&mut store, &mut goal, 2)?;
    let mut rolled_back = exchange(
        &fixture.scope.session,
        "rolled-back",
        "Remember the code word zebra",
    );
    rolled_back.ordinal = 3;
    save_completed(&mut store, &mut rolled_back, 3)?;
    let owner = store.acquire_session_lease(&fixture.scope.session.id, "inspection-fixture")?;
    store.record_rollback(&owner, &[rolled_back.id.clone()])?;

    let listed = fixture.invoke("harness_session_exchange_list", json!({}))?["items"]
        .as_array()
        .context("exchange items missing")?
        .clone();
    assert_eq!(
        listed
            .iter()
            .map(|item| item["exchange_id"].clone())
            .collect::<Vec<_>>(),
        [json!("1"), json!(goal.id)]
    );
    assert_eq!(
        listed[1]["messages"][0],
        json!({"role":"harness","text":"Goal started: Port the parser"})
    );
    let direct = fixture.invoke(
        "harness_session_exchange",
        json!({"exchange_id": rolled_back.id}),
    )?["items"][0]
        .clone();
    assert_eq!(direct["history"], json!("rolled_back"));
    Ok(())
}

#[tokio::test]
async fn inspection_lists_and_searches_multiple_turns_under_one_exchange() -> Result<()> {
    use crate::exchange::TaskStart;
    use crate::provider::TurnAddress;
    use forge_provider_api::{InspectableArguments, ItemStart, ToolDescriptor};

    let fixture = Fixture::new()?;
    let mut store = SqliteStore::open(fixture.root.path())?;
    let mut source = exchange(&fixture.scope.session, "split", "Initial request");

    source.ordinal = 2;
    source.opening = ExchangeOpening::TaskStarted {
        start: TaskStart {
            kind: crate::task::TaskKind::Goal,
            title: "Initial parity".into(),
        },
    };
    store.save_allocated_exchange_opening(&mut source, None, None)?;
    let initial = persisted_fixture_address(&source, "1")?;
    crate::storage::test::seed_event_turn_request(&store, &initial.scope, 1)?;
    start_inspection_turn(&mut store, &mut source, &initial, 2)?;
    let record_turn = |store: &mut SqliteStore,
                       source: &mut Exchange,
                       address: &TurnAddress,
                       name: &str,
                       at|
     -> Result<()> {
        let output = format!("{name} parity output");
        let command = ItemStart::CommandExecution(ToolDescriptor {
            semantics: Default::default(),
            name: "shell".into(),
            title: "echo parity".into(),
            arguments: InspectableArguments::new(json!({})),
        });
        let reply = format!("{name} parity answer");
        record_indexed_inspection_turn(store, source, address, command, &output, &reply, at)
    };
    record_turn(&mut store, &mut source, &initial, "First", 5)?;
    let follow_up = admit_indexed_inspection_steer(&fixture, &mut store, &mut source)?;
    record_turn(&mut store, &mut source, &follow_up, "Second", 15)?;
    source.finish(ExchangeOutcome::Complete, 20)?;
    {
        store.save_event_exchange_close(&source)?;
    }

    let list = || fixture.invoke("harness_session_exchange_list", json!({}));
    let listed = list()?;
    let rows = listed["items"].as_array().context("listed rows")?;
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[1]["exchange_id"], source.id);
    assert_eq!(
        rows[1]["messages"]
            .as_array()
            .context("conversation messages")?
            .iter()
            .map(|message| (
                message["role"].as_str().unwrap(),
                message["text"].as_str().unwrap()
            ))
            .collect::<Vec<_>>(),
        [
            ("harness", "Goal started: Initial parity"),
            ("user", "Next parity prompt"),
            ("assistant", "Second parity answer")
        ]
    );
    for row in &rows[1..] {
        let selected = fixture.invoke(
            "harness_session_exchange",
            json!({"exchange_id":row["exchange_id"]}),
        )?;
        assert_eq!(&selected["items"][0], row);
    }

    let search = || {
        fixture.invoke(
            "harness_session_search",
            json!({"query":"parity","search_in":["messages"]}),
        )
    };
    let matches = search()?;
    let matches = matches["items"].as_array().context("search hits")?;
    assert_eq!(
        matches
            .iter()
            .map(|hit| hit["excerpt"].as_str().unwrap())
            .collect::<Vec<_>>(),
        [
            "Goal started: Initial parity",
            "Next parity prompt",
            "Second parity answer",
        ],
    );
    for address in [&initial, &follow_up] {
        let turn = source.turn_by_address(address).context("tool turn")?;
        let detail = fixture.invoke(
            "harness_session_tool",
            json!({"exchange_id":source.id,"turn_id":turn.id(),"tool_call_id":"tool"}),
        )?;
        assert_eq!(detail["items"][0]["name"], "echo parity");
        assert!(!detail.to_string().contains("parity output"));
    }

    let owner = store.acquire_session_lease(&fixture.scope.session.id, "inspection-fixture")?;
    store.record_rollback(&owner, std::slice::from_ref(&source.id))?;
    assert_eq!(
        list()?["items"]
            .as_array()
            .context("current history")?
            .len(),
        1
    );
    let retired = search()?;
    let retired = retired["items"].as_array().context("retired search hits")?;
    assert_eq!(retired.len(), matches.len());
    assert!(retired.iter().all(|hit| hit["history"] == "rolled_back"));
    Ok(())
}

fn start_inspection_turn(
    store: &mut SqliteStore,
    source: &mut Exchange,
    address: &crate::provider::TurnAddress,
    at: i64,
) -> Result<()> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(at)),
    };
    let start = crate::exchange::fixture::start(source, &address.scope.clone().into(), &event)?
        .context("missing native inspection turn start")?;
    assert!(store.save_native_turn_start(source, &start, &[])?);
    Ok(())
}

fn admit_indexed_inspection_steer(
    fixture: &Fixture,
    store: &mut SqliteStore,
    source: &mut Exchange,
) -> Result<crate::provider::TurnAddress> {
    use crate::{
        input::{
            InputAction, InputDraft, InputMessage, InputOperation, InputPurpose, SessionInputQueue,
        },
        provider::{
            ProviderCatalogRequest, ProviderInput, session_execution::AcceptedInputDelivery,
            submission::SubmissionStore,
        },
    };

    let root = fixture.root.path();
    let id = "next";
    let text = "Next parity prompt";
    let submissions = SubmissionStore::open(root, fixture.scope.trace.clone())?;
    let queue = SessionInputQueue::open(root, &source.session_id, &submissions, root)?;
    let admitted = queue.apply(InputOperation {
        id: "admit-follow-up".into(),
        control_revision: queue.snapshot()?.control_revision,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(InputDraft {
                id: id.into(),
                text: text.into(),
                purpose: InputPurpose::User,
                attachments: Vec::new(),
                config: None,
                intent: crate::input::InputIntent::Auto,
            })),
        },
    })?;
    assert!(admitted.error.is_none(), "{:?}", admitted.error);
    let message = queue
        .snapshot()?
        .messages
        .into_iter()
        .find(|message| message.id == id)
        .context("admitted steering prompt is missing")?;
    assert!(message.prompt_id().is_some());
    let receipt = submissions.prepare_input(
        &ProviderCatalogRequest {
            execution_owner: None,
            harness_session_id: source.session_id.clone(),
            workspace: fixture.workspace.path().to_string_lossy().into_owned(),
            provider_session_id: None,
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
        },
        ProviderInput::from_message(&message),
        forge_provider_fixtures::catalog()
            .nonselectable_id()
            .context("missing test provider")?,
        Some(id.into()),
    )?;
    let record = receipt.record()?;
    let mut request = record.request;
    request.submission = Some(receipt.clone());
    let scope = store.admit_provider_scope(
        &request,
        fixture.scope.session.provider.as_str(),
        source.id.as_str().into(),
        None,
        9,
    )?;
    let address = crate::provider::test_support::address(&scope);
    receipt.bind_steering_fallback(record.attempt_id, scope)?;
    receipt.sending(None)?;
    receipt.accepted(None)?;
    start_inspection_turn(store, source, &address, 10)?;
    let input = source.prepare_accepted_input(
        &address.scope,
        id.into(),
        receipt.receipt_id().clone(),
        InputIntent::user_text(text.into()),
        text.into(),
        AcceptedInputDelivery::TurnPrompt,
        10,
    )?;
    let edit = source
        .accepted_input_source_edit(&input)
        .context("missing follow-up source position")?;
    store.save_addressed_input_acceptance(
        source,
        &address.scope,
        receipt.receipt_id(),
        input.prompt(source),
        edit,
        10,
    )?;
    source.apply_prepared_input(input);
    Ok(address)
}

fn persisted_fixture_address(
    exchange: &Exchange,
    turn_id: &str,
) -> Result<crate::provider::TurnAddress> {
    let scope = forge_provider_api::InvocationScope {
        thread_id: crate::provider::ThreadOwner::root(&exchange.session_id).thread_id(),
        exchange_id: exchange.id.as_str().into(),
        turn_id: forge_provider_api::TurnId::new(turn_id)?,
    };
    Ok(crate::provider::test_support::address(&scope))
}

fn record_indexed_inspection_turn(
    store: &mut SqliteStore,
    source: &mut Exchange,
    address: &crate::provider::TurnAddress,
    command: forge_provider_api::ItemStart,
    output: &str,
    reply: &str,
    at: i64,
) -> Result<()> {
    use crate::{
        provider::events::HarnessEvent,
        turn::{TurnOutcome, test_support},
    };
    use forge_provider_api::{
        AgentMessageRole, ItemEvent, ItemId, ProviderEvent, TextUpdate, ToolItemEvent, TurnResult,
        turn::TurnCompletionReason,
    };

    let scope = address.scope.clone().into();
    let tool = ItemId::new("tool")?;
    let event = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: tool.clone(),
        event,
    };
    let admitted = source.observe_provider_evidence(
        &scope,
        &event(ItemEvent::Started(command)),
        at,
        Vec::new(),
    )?;
    assert!(store.save_addressed_item_admission(
        source,
        None,
        crate::exchange::fixture::lifecycle(admitted).as_ref()
    )?);
    let output = source.observe_provider_evidence(
        &scope,
        &event(ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append(output.into())),
        }),
        at,
        Vec::new(),
    )?;
    assert!(matches!(
        output,
        crate::exchange::ExchangeChange::Tool(crate::exchange::ToolEdit::Append(_))
    ));

    let response =
        test_support::message(address, "answer", Some(AgentMessageRole::Response), reply);
    let HarnessEvent::Native {
        event: response, ..
    } = response
    else {
        unreachable!("fixture response is native");
    };
    let admitted = source.observe_provider_evidence(&scope, &response, at + 1, Vec::new())?;
    assert!(store.save_addressed_item_admission(
        source,
        crate::exchange::fixture::message(admitted).as_ref(),
        None
    )?);
    let completed = test_support::message_completed(address, "answer", reply);
    let HarnessEvent::Native {
        event: completed, ..
    } = completed
    else {
        unreachable!("fixture completion is native");
    };
    let completed = source.observe_provider_evidence(&scope, &completed, at + 1, Vec::new())?;
    assert!(crate::storage::test::save_addressed_message_lifecycle(
        store,
        source,
        crate::exchange::fixture::message(completed).as_ref()
    )?);

    let result = TurnResult::new(
        TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        at + 2,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = source
        .prepare_terminal_turn(address, &receipt, at + 2)?
        .context("missing inspection turn result")?;
    store.save_terminal_turn(source, &terminal, &[])?;
    source.apply_terminal_turn(&terminal);
    Ok(())
}
