//! App-server wire frames emitted by the mock peer.
use serde::{Deserialize, Serialize};
use serde_json::Value;

pub const THREAD: &str = "compaction-thread";

#[derive(Serialize, Clone, Copy)]
pub struct Empty {}

#[derive(Serialize)]
pub struct Envelope<T> {
    pub id: u64,
    #[serde(flatten)]
    pub body: T,
}

/// The peer selects a parameter type after observing the requested method.
#[derive(Debug, Deserialize)]
pub struct Frame {
    pub id: Option<u64>,
    #[serde(default)]
    pub method: String,
    #[serde(default)]
    params: Value,
    pub error: Option<serde::de::IgnoredAny>,
    pub result: Option<Decision>,
}

impl Frame {
    pub fn parameters<'a, T: Deserialize<'a>>(&'a self) -> T {
        T::deserialize(&self.params).unwrap()
    }
}

#[derive(Debug, Deserialize)]
pub struct Decision {
    pub decision: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct StartTurn {
    pub thread_id: String,
    pub summary: Option<String>,
    pub approval_policy: String,
    pub sandbox_policy: Sandbox,
    pub input: Vec<Input>,
    pub runtime_workspace_roots: Option<Vec<String>>,
    pub client_user_message_id: Option<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Sandbox {
    pub r#type: String,
    pub writable_roots: Option<Vec<String>>,
}

#[derive(Deserialize, Debug, PartialEq)]
#[serde(tag = "type", rename_all = "lowercase")]
pub enum Input {
    Text { text: String },
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Injection {
    pub thread_id: String,
    pub items: Vec<DeveloperMessage>,
}

#[derive(Deserialize)]
pub struct DeveloperMessage {
    pub role: String,
    pub content: Vec<Content>,
}

#[derive(Deserialize)]
pub struct Content {
    pub text: String,
}

#[derive(Serialize, Clone, Copy)]
#[serde(rename_all = "lowercase")]
pub enum Reply<'a, T = Empty> {
    Result(T),
    Error { code: i32, message: Option<&'a str> },
}

pub const ACK: Reply<'static> = Reply::Result(Empty {});

pub fn error(code: i32, message: Option<&str>) -> Reply<'_> {
    Reply::Error { code, message }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Initialize<'a> {
    pub user_agent: Option<&'a str>,
}

#[derive(Serialize)]
pub struct NativeSettings {
    pub config: NativeResources,
}

#[derive(Serialize)]
pub struct NativeResources {
    pub agents: std::collections::BTreeMap<String, Role>,
    pub skills: NativeSkills,
    pub mcp_servers: std::collections::BTreeMap<&'static str, Server>,
    pub plugins: std::collections::BTreeMap<&'static str, Empty>,
}

#[derive(Serialize, Deserialize)]
pub struct Role {
    pub config_file: std::path::PathBuf,
}

#[derive(Serialize)]
pub struct NativeSkills {
    pub config: Vec<SkillChoice>,
}

#[derive(Serialize)]
pub struct Server {
    pub command: &'static str,
    pub enabled: bool,
}

pub fn native_settings() -> Reply<'static, NativeSettings> {
    Reply::Result(NativeSettings {
        config: NativeResources {
            agents: Default::default(),
            skills: NativeSkills {
                config: vec![SkillChoice {
                    name: "maps".into(),
                    enabled: false,
                }],
            },
            mcp_servers: ["weather", "tides", "charts"]
                .into_iter()
                .map(|name| {
                    (
                        name,
                        Server {
                            command: name,
                            enabled: name != "charts",
                        },
                    )
                })
                .collect(),
            plugins: [("calendar", Empty {})].into(),
        },
    })
}

#[derive(Deserialize)]
pub struct ThreadSettings {
    pub config: ResourceSettings,
}

#[derive(Deserialize)]
pub struct ResourceSettings {
    #[serde(default)]
    pub agents: std::collections::BTreeMap<String, Role>,
    #[serde(rename = "features.multi_agent_v2_dynamic_tools")]
    pub dynamic_tools: Option<bool>,
    #[serde(rename = "features.multi_agent_v2.disable_native_tools")]
    pub disable_native_tools: Option<bool>,
    pub mcp_servers: Option<std::collections::BTreeMap<String, Enablement>>,
    pub plugins: Option<std::collections::BTreeMap<String, Enablement>>,
    pub skills: Option<SkillSettings>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Enablement {
    pub enabled: bool,
}

#[derive(Deserialize)]
pub struct SkillSettings {
    pub bundled: Option<Enablement>,
    pub config: Vec<SkillChoice>,
}

#[derive(Serialize, Deserialize, PartialEq, Debug)]
pub struct SkillChoice {
    pub name: String,
    pub enabled: bool,
}

#[derive(Serialize)]
pub struct WorkspaceSkills {
    pub skills: Vec<SkillChoice>,
}

#[derive(Serialize)]
pub struct Page<T> {
    pub data: Vec<T>,
}

pub fn empty_page() -> Reply<'static, Page<Empty>> {
    Reply::Result(Page { data: Vec::new() })
}

#[derive(Serialize)]
pub struct Id<'a> {
    pub id: &'a str,
}

#[derive(Serialize)]
pub struct Thread<T> {
    pub thread: T,
}

pub fn opened(id: &str) -> Reply<'_, Thread<Id<'_>>> {
    Reply::Result(Thread { thread: Id { id } })
}

#[derive(Serialize)]
pub struct Admitted<'a> {
    pub turn: Id<'a>,
}

pub fn admitted(id: &str) -> Reply<'_, Admitted<'_>> {
    Reply::Result(Admitted { turn: Id { id } })
}

pub fn admitted_with_invalid_model(id: &str) -> Reply<'_, impl Serialize> {
    #[derive(Serialize)]
    struct Turn<'a> {
        id: &'a str,
        model: u64,
    }

    #[derive(Serialize)]
    struct Admission<'a> {
        turn: Turn<'a>,
    }

    Reply::Result(Admission {
        turn: Turn { id, model: 7 },
    })
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct TurnId<'a> {
    pub turn_id: &'a str,
}

#[derive(Serialize)]
pub struct Notification<P> {
    pub method: &'static str,
    pub params: P,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct UserInputRequest<'a> {
    thread_id: &'static str,
    turn_id: &'a str,
    item_id: &'static str,
    questions: [Question; 1],
}

#[derive(Serialize)]
struct Question {
    header: &'static str,
    id: &'static str,
    question: &'static str,
    options: Option<()>,
}

pub fn request_user_input(id: u64, turn_id: &str) -> Envelope<Notification<UserInputRequest<'_>>> {
    Envelope {
        id,
        body: Notification {
            method: "item/tool/requestUserInput",
            params: UserInputRequest {
                thread_id: THREAD,
                turn_id,
                item_id: "map-question",
                questions: [Question {
                    header: "Map",
                    id: "survey",
                    question: "Which inlet should we survey?",
                    options: None,
                }],
            },
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct McpElicitation {
    thread_id: &'static str,
    turn_id: &'static str,
    server_name: &'static str,
    message: &'static str,
    #[serde(flatten)]
    request: McpElicitationRequest,
}

#[derive(Serialize)]
#[serde(tag = "mode", rename_all = "camelCase", rename_all_fields = "camelCase")]
enum McpElicitationRequest {
    Form { requested_schema: ElicitationSchema },
    Url { elicitation_id: &'static str, url: &'static str },
}

#[derive(Serialize)]
struct ElicitationSchema {
    #[serde(rename = "type")]
    kind: &'static str,
    properties: std::collections::BTreeMap<&'static str, ElicitationField>,
}

#[derive(Serialize)]
struct ElicitationField {
    #[serde(rename = "type")]
    kind: &'static str,
}

pub fn mcp_form(id: u64, field: Option<&'static str>) -> Envelope<Notification<McpElicitation>> {
    mcp_elicitation(id, McpElicitationRequest::Form {
        requested_schema: ElicitationSchema {
            kind: "object",
            properties: field.into_iter().map(|field| (field, ElicitationField { kind: "string" })).collect(),
        },
    })
}

pub fn mcp_url(id: u64) -> Envelope<Notification<McpElicitation>> {
    mcp_elicitation(id, McpElicitationRequest::Url { elicitation_id: "chart", url: "https://example.test/chart" })
}

fn mcp_elicitation(
    id: u64,
    request: McpElicitationRequest,
) -> Envelope<Notification<McpElicitation>> {
    Envelope {
        id,
        body: Notification {
            method: "mcpServer/elicitation/request",
            params: McpElicitation {
                thread_id: THREAD,
                turn_id: "atlas",
                server_name: "chartroom",
                message: "Authorize the tide forecast.",
                request,
            },
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct GuardianReviewNotice {
    thread_id: &'static str,
    turn_id: &'static str,
    target_item_id: &'static str,
    review: GuardianReview,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct GuardianReview {
    status: &'static str,
    risk_level: &'static str,
    rationale: &'static str,
}

pub fn guardian_review(method: &'static str, status: &'static str) -> Notification<GuardianReviewNotice> {
    Notification {
        method,
        params: GuardianReviewNotice {
            thread_id: THREAD,
            turn_id: "native-turn",
            target_item_id: "waited-command",
            review: GuardianReview {
                status,
                risk_level: "high",
                rationale: "The survey would replace protected charts.",
            },
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct TerminalInput {
    thread_id: &'static str,
    turn_id: &'static str,
    item_id: &'static str,
    process_id: &'static str,
    stdin: &'static str,
}

pub fn terminal_input(stdin: &'static str) -> Notification<TerminalInput> {
    Notification {
        method: "item/commandExecution/terminalInteraction",
        params: TerminalInput {
            thread_id: THREAD,
            turn_id: "native-turn",
            item_id: "waited-command",
            process_id: "46",
            stdin,
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct TurnEvent<'a> {
    pub thread_id: &'static str,
    turn: Turn<'a>,
}

#[derive(Serialize)]
struct Turn<'a> {
    id: &'a str,
    status: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<Failure<'a>>,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Failure<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    codex_error_info: Option<&'a str>,
    message: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    additional_details: Option<&'a str>,
}

pub fn completed<'a>(id: &'a str, status: &'a str) -> Notification<TurnEvent<'a>> {
    Notification {
        method: "turn/completed",
        params: TurnEvent {
            thread_id: THREAD,
            turn: Turn {
                id,
                status,
                error: None,
            },
        },
    }
}

pub fn failed<'a>(
    code: &'a str,
    message: Option<&'a str>,
    details: Option<&'a str>,
) -> Notification<TurnEvent<'a>> {
    let mut frame = completed("failed-turn", "failed");
    frame.params.turn.error = Some(Failure {
        codex_error_info: Some(code),
        message,
        additional_details: details,
    });
    frame
}

pub fn quota_failure_with_invalid_message() -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct TurnEndEvent {
        thread_id: &'static str,
        turn: FailedTurn,
    }

    #[derive(Serialize)]
    struct FailedTurn {
        id: &'static str,
        status: &'static str,
        error: InvalidFailure,
    }

    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct InvalidFailure {
        codex_error_info: &'static str,
        message: u64,
    }

    Notification {
        method: "turn/completed",
        params: TurnEndEvent {
            thread_id: THREAD,
            turn: FailedTurn {
                id: "failed-turn",
                status: "failed",
                error: InvalidFailure {
                    codex_error_info: "usageLimitExceeded",
                    message: 7,
                },
            },
        },
    }
}

pub fn commentary_delta(turn_id: &str, delta: impl Serialize) -> impl Serialize {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Delta<'a, T> {
        thread_id: &'static str,
        turn_id: &'a str,
        item_id: &'static str,
        phase: &'static str,
        delta: T,
    }

    Notification {
        method: "item/agentMessage/delta",
        params: Delta {
            thread_id: THREAD,
            turn_id,
            item_id: "survey-note",
            phase: "commentary",
            delta,
        },
    }
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Model {
    multi_agent_version: &'static str,
    model: &'static str,
    is_default: bool,
    supported_reasoning_efforts: [Effort; 1],
    default_reasoning_effort: &'static str,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Effort {
    reasoning_effort: &'static str,
}

pub fn models() -> Reply<'static, Page<Model>> {
    Reply::Result(Page {
        data: vec![Model {
            multi_agent_version: "v2",
            model: "native-model",
            is_default: true,
            supported_reasoning_efforts: [Effort {
                reasoning_effort: "low",
            }],
            default_reasoning_effort: "low",
        }],
    })
}

#[derive(Serialize)]
#[serde(tag = "method", content = "params", rename_all_fields = "camelCase")]
pub enum Event<'a> {
    #[serde(rename = "turn/started")]
    Started(TurnEvent<'a>),
    #[serde(rename = "turn/diff/updated")]
    Diff {
        thread_id: &'a str,
        turn_id: &'a str,
        diff: &'a str,
    },
    #[serde(rename = "item/started")]
    Command {
        thread_id: &'a str,
        turn_id: &'a str,
        item: Running<'a>,
    },
    #[serde(rename = "turn/started")]
    Early {
        thread_id: &'a str,
        turn_id: &'a str,
    },
    #[serde(rename = "error")]
    Retry {
        thread_id: &'a str,
        turn_id: &'a str,
        will_retry: bool,
        error: Failure<'a>,
    },
    #[serde(rename = "turn/completed")]
    Completed(TurnEvent<'a>),
    #[serde(rename = "account/updated")]
    Account {},
    #[serde(rename = "thread/status/changed")]
    Status { thread_id: &'a str },
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "commandExecution", rename_all = "camelCase")]
pub struct Running<'a> {
    id: &'a str,
    command: &'a str,
    status: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    cwd: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    source: Option<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    process_id: Option<&'a str>,
}

pub fn started(turn: &str) -> Event<'_> {
    Event::Started(completed(turn, "inProgress").params)
}

pub fn command<'a>(turn_id: &'a str, id: &'a str, process: Option<&'a str>) -> Event<'a> {
    Event::Command {
        thread_id: THREAD,
        turn_id,
        item: Running {
            id,
            command: "check-project",
            status: "inProgress",
            cwd: process.is_none().then_some("."),
            source: process.map(|_| "unifiedExecStartup"),
            process_id: process,
        },
    }
}

pub fn retry(turn_id: &str) -> Event<'_> {
    Event::Retry {
        thread_id: THREAD,
        turn_id,
        will_retry: true,
        error: Failure {
            message: Some("superseded request"),
            codex_error_info: None,
            additional_details: None,
        },
    }
}

pub fn child_failure(turn_id: &str) -> Event<'_> {
    let mut frame = completed(turn_id, "failed").params;
    frame.thread_id = "child-thread";
    frame.turn.error = Some(Failure {
        message: Some("child failure"),
        codex_error_info: None,
        additional_details: None,
    });
    Event::Completed(frame)
}
