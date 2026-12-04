use super::*;
use crate::exchange::Exchange;
use crate::session::SessionStore;
use crate::storage::SqliteStore;

fn session(id: &str, workspace: &Path) -> HarnessSession {
    serde_json::from_value(json!({
        "id":id,"primary_agent_id":HarnessSession::primary_agent_id(id),"name":id,
        "workspace":workspace,"provider":"fixture-beta","model":"default","effort":"medium",
        "provider_fork_state":{"state":"ready"},"approval_mode":"ask",
        "created_at_ms":1,"updated_at_ms":1
    }))
    .unwrap()
}

fn exchange(session: &HarnessSession, id: &str, text: &str) -> Exchange {
    serde_json::from_value(json!({
        "id":id,"session_id":session.id,"agent_id":session.primary_agent_id,"ordinal":1,
        "prompt":text,"state":"complete","created_at_ms":0,"completed_at_ms":1,
        "attributed_matches_checkpoint":true,"node_list":[]
    }))
    .unwrap()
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
        store.save_exchange(&exchange(&session, "exchange", "Recover deletion labels"))?;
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
            Arc::new(crate::trace::TraceStore::open(root.path())?),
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
    assert_eq!(exchange_id, "exchange");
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
        json!([crate::trace::inspection_record(&newest)])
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
    assert_eq!(
        next["items"],
        json!([crate::trace::inspection_record(&old)])
    );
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
    store.save_exchange(&exchange(&other, "other-exchange", "Another session"))?;
    for (args, message) in [
        (json!({"from_ms": 5, "to_ms": 2}), "from_ms"),
        (json!({"events": [" "]}), "event name"),
        (json!({"exchange_id": "other-exchange"}), "selected session"),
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
    store.save_exchange(&exchange(
        &other,
        "outside-exchange",
        "Recover private work",
    ))?;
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

/// Report an unfinished exchange's commentary, the only account of a turn that is still running.
#[test]
fn unfinished_exchange_reports_its_commentary() -> Result<()> {
    use crate::turn::test_support::{TestTurn, address, message};
    let fixture = Fixture::new()?;
    let address = address(
        &exchange(&fixture.scope.session, "running", "Fix the build"),
        "turn",
    );
    let mut running = TestTurn::new("turn".into(), address.clone(), 2).into_exchange();
    running.ordinal = 2;
    running.observe_event(
        &message(
            &address,
            "note",
            Some(forge_provider_api::AgentMessageRole::Commentary),
            "Reading the build log",
        ),
        3,
    )?;
    SqliteStore::open(fixture.root.path())?.save_exchange(&running)?;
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
    assert_eq!(
        commentary("running")?,
        [json!({"kind":"commentary","turn_id":"turn","text":"Reading the build log"})]
    );
    // A finished exchange is summarized by its final answer instead.
    assert!(commentary("exchange")?.is_empty());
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
    store.save_exchange(&goal)?;
    let mut rolled_back: Exchange = serde_json::from_value(json!({
        "id":"rolled-back","session_id":fixture.scope.session.id,
        "agent_id":fixture.scope.session.primary_agent_id,"ordinal":3,
        "prompt":"Remember the code word zebra","state":"complete","disposition":"rolled_back",
        "created_at_ms":2,"completed_at_ms":3,"attributed_matches_checkpoint":true,"node_list":[]
    }))?;
    assert_eq!(
        rolled_back.disposition(),
        crate::exchange::HistoryDisposition::RolledBack
    );
    rolled_back.ordinal = 3;
    store.save_exchange(&rolled_back)?;

    let listed = fixture.invoke("harness_session_exchange_list", json!({}))?["items"]
        .as_array()
        .context("exchange items missing")?
        .clone();
    assert_eq!(
        listed
            .iter()
            .map(|item| item["exchange_id"].clone())
            .collect::<Vec<_>>(),
        [json!("exchange"), json!("goal")]
    );
    assert_eq!(
        listed[1]["messages"][0],
        json!({"role":"harness","text":"Goal started: Port the parser"})
    );
    let direct = fixture.invoke(
        "harness_session_exchange",
        json!({"exchange_id": "rolled-back"}),
    )?["items"][0]
        .clone();
    assert_eq!(direct["history"], json!("rolled_back"));
    Ok(())
}

#[test]
fn inspection_lists_and_searches_borrowed_follow_up_sections() -> Result<()> {
    use crate::exchange::{ExchangeOutcome, TaskStart};
    use crate::provider::TurnAddress;
    use crate::turn::{TurnOutcome, test_support};
    use forge_provider_api::turn::TurnCompletionReason;
    use forge_provider_api::{
        AgentMessageRole, InspectableArguments, ItemEvent, ItemStart, SubmissionId, TextUpdate,
        ToolDescriptor, ToolItemEvent,
    };

    let fixture = Fixture::new()?;
    let initial = test_support::address(
        &exchange(&fixture.scope.session, "split", "Initial request"),
        "initial",
    );
    let mut source = test_support::TestTurn::new("initial".into(), initial.clone(), 2)
        .into_exchange();
    source.ordinal = 2;
    source.opening = ExchangeOpening::TaskStarted {
        start: TaskStart { kind: crate::task::TaskKind::Goal, title: "Initial parity".into() },
    };
    let record_turn = |source: &mut Exchange, address: &TurnAddress, name: &str, at| -> Result<()> {
        let output = format!("{name} parity output");
        test_support::tool(
            source, address, "tool",
            ItemStart::CommandExecution(ToolDescriptor {
                semantics: Default::default(),
                name: "shell".into(),
                title: "echo parity".into(),
                arguments: InspectableArguments::new(json!({})),
            }),
            [ItemEvent::Tool { event: ToolItemEvent::Output(TextUpdate::Append(output)) }],
            at,
        )?;
        let reply = format!("{name} parity answer");
        source.observe_event(
            &test_support::message(address, "answer", Some(AgentMessageRole::Response), &reply),
            at + 1,
        )?;
        source.observe_event(&test_support::message_completed(address, "answer", &reply), at + 1)?;
        source.observe_event(
            &test_support::completed_event(
                address,
                TurnOutcome::Completed { stop_reason: TurnCompletionReason::Normal },
                at + 2,
            ),
            at + 2,
        )?;
        Ok(())
    };
    record_turn(&mut source, &initial, "First", 5)?;
    let follow_up = test_support::address(&source, "follow-up");
    source.start_turn(follow_up.clone(), 10)?;
    let input = source.append_dispatched_input(
        &follow_up.scope, Some("next".into()), Some(SubmissionId::try_from("next")?),
        InputIntent::user_text("Next parity prompt".into()), "Next parity prompt".into(), 10,
    )?;
    record_turn(&mut source, &follow_up, "Second", 15)?;
    source.finish(ExchangeOutcome::Complete, 20)?;
    let follow_up_id = format!("{}:follow-up:{}", source.id, input.id);
    let mut store = SqliteStore::open(fixture.root.path())?;
    store.save_exchange(&source)?;

    let list = || fixture.invoke("harness_session_exchange_list", json!({}));
    let listed = list()?;
    let rows = listed["items"].as_array().context("listed rows")?;
    assert_eq!(rows.len(), 3);
    assert_eq!(rows[1]["exchange_id"], "split");
    assert_eq!(rows[2]["exchange_id"], follow_up_id);
    assert_eq!(rows[1]["messages"], json!([
        {"role":"harness","text":"Goal started: Initial parity"},
        {"role":"assistant","text":"First parity answer"},
    ]));
    assert_eq!(rows[2]["messages"], json!([
        {"role":"user","text":"Next parity prompt"},
        {"role":"assistant","text":"Second parity answer"},
    ]));
    for row in &rows[1..] {
        let selected = fixture.invoke(
            "harness_session_exchange", json!({"exchange_id":row["exchange_id"]}),
        )?;
        assert_eq!(&selected["items"][0], row);
    }

    let search = || fixture.invoke(
        "harness_session_search", json!({"query":"parity","search_in":["messages","tool_outputs"]}),
    );
    let matches = search()?;
    let matches = matches["items"].as_array().context("search hits")?;
    assert_eq!(
        matches.iter().map(|hit| hit["excerpt"].as_str().unwrap()).collect::<Vec<_>>(),
        [
            "Goal started: Initial parity", "First parity answer", "First parity output",
            "Next parity prompt", "Second parity answer", "Second parity output",
        ],
    );
    for (hit, address, exchange_id) in [
        (&matches[2], &initial, source.id.as_str()),
        (&matches[5], &follow_up, follow_up_id.as_str()),
    ] {
        let turn = source.turn_by_address(address).context("tool turn")?;
        assert_eq!(hit["exchange_id"], exchange_id);
        assert_eq!(hit["turn_id"], turn.id());
        assert_eq!(hit["tool_call_id"], "tool");
    }

    source.set_disposition(HistoryDisposition::RolledBack)?;
    store.save_exchange(&source)?;
    assert_eq!(list()?["items"].as_array().context("current history")?.len(), 1);
    let retired = search()?;
    let retired = retired["items"].as_array().context("retired search hits")?;
    assert_eq!(retired.len(), matches.len());
    assert!(retired.iter().all(|hit| hit["history"] == "rolled_back"));
    Ok(())
}
