use super::*;
use crate::history::SqliteStore;
use crate::session::{Exchange, ExchangeOutcome};
use serde::Deserialize;

fn session(id: &str, workspace: &Path) -> HarnessSession {
    crate::history::test::session(id, workspace.to_str().unwrap())
}

fn exchange(session: &HarnessSession, id: &str, text: &str) -> Exchange {
    let mut exchange = crate::history::test::running_exchange(id);
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id.clone();
    exchange.prompt = text.into();
    exchange.opening = ExchangeOpening::user_text(text.into());
    exchange.created_at_ms = 0;
    exchange.clock = forge_exchange::ExchangeClock::Paused { elapsed_ms: 0 };
    exchange.attributed_matches_checkpoint = true;
    exchange
}

#[derive(Serialize)]
struct SelectExchange<'a> {
    exchange_id: &'a str,
}
#[derive(Serialize)]
struct SearchMessages {
    query: &'static str,
    search_in: [&'static str; 1],
}
#[derive(Serialize)]
struct SelectTool<'a> {
    exchange_id: &'a str,
    turn_id: &'a str,
    tool_call_id: &'a str,
}

#[derive(Serialize)]
struct ListExchanges {}

#[derive(Deserialize)]
struct Page<T> {
    items: T,
}

#[derive(Debug, Deserialize, PartialEq)]
struct ExchangeRow {
    session_id: String,
    exchange_id: String,
    messages: Vec<Message>,
    state: Option<ExchangeState>,
    final_answer_available: Option<bool>,
    history: Option<HistoryDisposition>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum ExchangeDetail {
    Summary(ExchangeRow),
    Activity { kind: String },
}

#[derive(Debug, Deserialize, PartialEq)]
struct Message {
    role: String,
    text: String,
    intent: Option<InputIntent>,
}

#[derive(Deserialize)]
struct SearchHit {
    excerpt: String,
    history: Option<HistoryDisposition>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ToolRow {
    name: String,
    session_id: String,
    exchange_id: String,
    turn_id: String,
    tool_call_id: String,
    status: String,
}

#[derive(Deserialize)]
#[serde(tag = "field", rename_all = "snake_case", deny_unknown_fields)]
enum ToolFieldRow {
    NormalizedChanges {
        value: forge_provider_api::ProviderChangeSet,
    },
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
        Self::with_locations(Default::default())
    }

    fn with_locations(locations: crate::session::state::SourceLocations) -> Result<Self> {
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
            crate::session::approvals::document::default_permission_document(),
            workspace.path(),
        ));
        let (scope, lease) = HarnessInspectionScope::open(
            session,
            root.path().into(),
            "permissions.toml".into(),
            policy,
            Arc::new(AtomicBool::new(false)),
            None,
            Arc::new(crate::trace::open(root.path())?),
            locations,
        )?;
        Ok(Self {
            root,
            workspace,
            scope,
            _lease: lease,
        })
    }

    fn invoke<T: serde::de::DeserializeOwned>(
        &self,
        name: &str,
        args: impl Serialize,
    ) -> Result<T> {
        use forge_provider_api::control::{ToolCall, ToolCallId};
        let call = ToolCall::new(ToolCallId::new("inspection")?, name, args)?;
        let tool = forge_tools::ToolRequest::from(call);
        tool.validate()?;
        let request = tool.decode()?;
        let page: Page<T> = crate::codec::from_str(&self.scope.read(name, request)?.message)?;
        Ok(page.items)
    }
}

#[tokio::test]
async fn inspection_uses_only_supplied_source_locations() -> Result<()> {
    #[derive(Deserialize)]
    struct Config {
        locations: serde_json::Value,
    }
    let installation = tempfile::tempdir()?;
    let supplied = crate::session::state::SourceLocations {
        editor_source: Some(installation.path().join("client")),
        forge_rust: Some(installation.path().join("engine")),
        documentation: Some(installation.path().join("guide.md")),
    };
    for locations in [crate::session::state::SourceLocations::default(), supplied] {
        let fixture = Fixture::with_locations(locations.clone())?;
        let rows: Vec<Config> = fixture.invoke("harness_config", ListExchanges {})?;
        let [config] = rows.as_slice() else {
            panic!("expected one configuration")
        };
        assert_eq!(
            config.locations["config_directory"],
            serde_json::json!(fixture.workspace.path())
        );
        for (name, expected) in serde_json::json!(locations).as_object().unwrap() {
            assert_eq!(config.locations.get(name), Some(expected));
        }
    }
    Ok(())
}

#[tokio::test]
async fn inspection_lists_and_searches_multiple_turns_under_one_exchange() -> Result<()> {
    use crate::session::TaskStart;
    use crate::session::provider::TurnAddress;
    use forge_provider_api::{InspectableArguments, ItemStart, ToolDescriptor};

    let fixture = Fixture::new()?;
    let mut store = SqliteStore::open(fixture.root.path())?;
    let mut source = exchange(&fixture.scope.session, "split", "Initial request");

    source.ordinal = 2;
    source.opening = ExchangeOpening::TaskStarted {
        start: TaskStart {
            kind: crate::session::tasks::TaskKind::Goal,
            title: "Initial parity".into(),
        },
    };
    store.save_allocated_exchange_opening(&mut source, None, None)?;
    let initial = persisted_fixture_address(&source, "1")?;
    crate::history::test::seed_event_turn_request(&store, &initial.scope, 1)?;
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
            arguments: InspectableArguments::empty(),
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

    let list =
        || fixture.invoke::<Vec<ExchangeRow>>("harness_session_exchange_list", ListExchanges {});
    let rows = list()?;
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[1].exchange_id, source.id);
    assert_eq!(
        rows[1]
            .messages
            .iter()
            .map(|message| (message.role.as_str(), message.text.as_str()))
            .collect::<Vec<_>>(),
        [
            ("harness", "Goal started: Initial parity"),
            ("user", "Next parity prompt"),
            ("assistant", "Second parity answer")
        ]
    );
    for row in &rows[1..] {
        let selected = fixture.invoke::<Vec<ExchangeDetail>>(
            "harness_session_exchange",
            SelectExchange {
                exchange_id: &row.exchange_id,
            },
        )?;
        let ExchangeDetail::Summary(summary) = &selected[0] else {
            crate::error::bail!("exchange detail must begin with its summary");
        };
        assert_eq!(summary, row);
        assert_eq!(
            selected
                .iter()
                .filter(|item| matches!(item, ExchangeDetail::Activity { kind } if kind == "tool"))
                .count(),
            2
        );
    }

    let search = || {
        fixture.invoke::<Vec<SearchHit>>(
            "harness_session_search",
            SearchMessages {
                query: "parity",
                search_in: ["messages"],
            },
        )
    };
    let matches = search()?;
    assert_eq!(
        matches
            .iter()
            .map(|hit| hit.excerpt.as_str())
            .collect::<Vec<_>>(),
        [
            "Goal started: Initial parity",
            "Next parity prompt",
            "Second parity answer",
        ],
    );
    for address in [&initial, &follow_up] {
        let turn = source.turn_by_address(address).context("tool turn")?;
        let (detail, ToolFieldRow::NormalizedChanges { value }) = fixture
            .invoke::<(ToolRow, ToolFieldRow)>(
                "harness_session_tool",
                SelectTool {
                    exchange_id: &source.id,
                    turn_id: turn.id(),
                    tool_call_id: "tool",
                },
            )?;
        assert_eq!(detail.name, "echo parity");
        assert_eq!(detail.session_id, source.session_id);
        assert_eq!(detail.exchange_id, source.id);
        assert_eq!(detail.turn_id, turn.id());
        assert_eq!(detail.tool_call_id, "tool");
        assert!(!detail.status.is_empty());
        assert!(value.is_empty());
    }

    let owner = store.acquire_session_lease(&fixture.scope.session.id, "inspection-fixture")?;
    store.record_rollback(&owner, std::slice::from_ref(&source.id))?;
    assert_eq!(list()?.len(), 1);
    let direct = fixture.invoke::<Vec<ExchangeDetail>>(
        "harness_session_exchange",
        SelectExchange {
            exchange_id: &source.id,
        },
    )?;
    let ExchangeDetail::Summary(summary) = &direct[0] else {
        crate::error::bail!("rolled-back exchange must begin with its summary");
    };
    assert_eq!(summary.history, Some(HistoryDisposition::RolledBack));
    let retired = search()?;
    assert_eq!(retired.len(), matches.len());
    assert!(
        retired
            .iter()
            .all(|hit| hit.history == Some(HistoryDisposition::RolledBack))
    );
    Ok(())
}

fn start_inspection_turn(
    store: &mut SqliteStore,
    source: &mut Exchange,
    address: &crate::session::provider::TurnAddress,
    at: i64,
) -> Result<()> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(at)),
    };
    let start = crate::session::fixture::start(source, &address.scope.clone().into(), &event)?
        .context("missing native inspection turn start")?;
    assert!(store.save_native_turn_start(source, &start, &[])?);
    Ok(())
}

fn admit_indexed_inspection_steer(
    fixture: &Fixture,
    store: &mut SqliteStore,
    source: &mut Exchange,
) -> Result<crate::session::provider::TurnAddress> {
    use crate::{
        session::input::{
            InputAction, InputDraft, InputMessage, InputOperation, InputPurpose, SessionInputQueue,
        },
        session::provider::{
            PromptMode, ProviderInput, ProviderRequest,
            session_execution::AcceptedInputDelivery,
            submission::{SubmissionPolicy, SubmissionStore},
        },
    };

    let root = fixture.root.path();
    let id = "next";
    let text = "Next parity prompt";
    let submissions = SubmissionStore::open(root)?;
    let queue = SessionInputQueue::open(root, &source.session_id, false, &submissions, root)?;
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
                intent: crate::session::input::InputIntent::Auto,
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
    let mut request = ProviderRequest {
        dispatch: Default::default(),
        execution_owner: None,
        harness_session_id: source.session_id.clone(),
        workspace: fixture.workspace.path().to_string_lossy().into_owned(),
        input: ProviderInput::from_message(&message),
        mode: PromptMode::Chat,
        model: "default".into(),
        effort: String::new(),
        context_window: None,
        service_tier: Default::default(),
        access: Default::default(),
        approval_mode: crate::session::ApprovalMode::Ask,
        provider_session_id: None,
        submission: None,
        pending_inputs: Default::default(),
        pending_message_ids: Vec::new(),
        control_context: None,
    };
    let receipt = submissions.prepare_input_request(
        &request,
        forge_test::provider::catalog()
            .nonselectable_id()
            .context("missing test provider")?,
        SubmissionPolicy::Editable(crate::session::command::InputId::new(id)?),
    )?;
    let record = receipt.record()?;
    request.submission = Some(receipt.clone());
    let scope = store.admit_provider_scope(
        &request,
        fixture.scope.session.provider.as_str(),
        source.id.as_str().into(),
        None,
        9,
    )?;
    let address = crate::session::provider::test_support::address(&scope);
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
) -> Result<crate::session::provider::TurnAddress> {
    let scope = forge_provider_api::InvocationScope {
        thread_id: crate::session::provider::ThreadOwner::root(&exchange.session_id).thread_id(),
        exchange_id: exchange.id.as_str().into(),
        turn_id: forge_provider_api::TurnId::new(turn_id)?,
    };
    Ok(crate::session::provider::test_support::address(&scope))
}

fn record_indexed_inspection_turn(
    store: &mut SqliteStore,
    source: &mut Exchange,
    address: &crate::session::provider::TurnAddress,
    command: forge_provider_api::ItemStart,
    output: &str,
    reply: &str,
    at: i64,
) -> Result<()> {
    use crate::{session::provider::events::HarnessEvent, session::turn_fixtures as test_support};
    use forge_exchange::turn::TurnOutcome;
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
        crate::session::fixture::lifecycle(admitted).as_ref()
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
        crate::session::ExchangeChange::Tool(crate::session::ToolEdit::Append(_))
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
        crate::session::fixture::message(admitted).as_ref(),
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
    assert!(crate::history::test::save_addressed_message_lifecycle(
        store,
        source,
        crate::session::fixture::message(completed).as_ref()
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
    let receipt =
        crate::session::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = source
        .prepare_terminal_turn(address, &receipt, at + 2)?
        .context("missing inspection turn result")?;
    store.save_terminal_turn(source, &terminal, &[])?;
    source.apply_terminal_turn(&terminal);
    Ok(())
}
