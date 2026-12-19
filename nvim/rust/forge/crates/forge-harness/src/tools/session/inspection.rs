#[cfg(test)]
mod tests;

use super::logs::{LogFilter, LogSnapshot};
use super::page::InspectionPage;
use crate::error::{Context, Result, ensure};
use crate::exchange::{
    ConversationSection, ExchangeNode, ExchangeOpening, ExchangeState, HistoryDisposition,
    InputIntent,
};
use crate::permissions::{
    directory::DirectoryPolicy,
    document::PermissionDecision,
    matcher::{CompiledPermissionDocument, PermissionRequest, PermissionTarget},
};
use crate::session::HarnessSession;
use crate::settings::SettingsStore;
use crate::storage::inspection::SessionReader;
use crate::tools::ControlToolResult;
use crate::turn::{MessageDelivery, MessageKind, MessageState};
use serde::Serialize;
use std::borrow::Cow;
use std::collections::HashMap;
use std::num::NonZeroUsize;
use std::path::{Path, PathBuf};
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicBool, Ordering},
};

#[derive(Serialize)]
struct SessionListing<'a> {
    session_id: &'a str,
    title: &'a str,
    workspace: &'a str,
    repository_id: Option<String>,
    updated_at_ms: i64,
}

#[derive(Serialize)]
#[serde(tag = "matched_field", rename_all = "snake_case")]
enum SearchMatch<'a> {
    Title {
        session_id: &'a str,
        workspace: &'a str,
        excerpt: String,
    },
    Messages {
        session_id: &'a str,
        workspace: &'a str,
        exchange_id: &'a str,
        excerpt: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        history: Option<HistoryDisposition>,
    },
}

#[derive(Serialize)]
struct Unavailable<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    session_id: Option<&'a str>,
    unavailable: &'static str,
    reason: &'static str,
}

#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum ExchangeActivity<'a> {
    Commentary {
        turn_id: &'a str,
        text: &'a str,
    },
    Tool {
        turn_id: &'a str,
        tool_call_id: &'a str,
        name: &'a str,
        status: &'a str,
    },
    Approval {
        event: &'a forge_exchange::approval::PermissionApprovalEvent,
    },
    Check {
        run_id: &'a str,
        state: &'a forge_checks::CheckState,
    },
    SessionEvent {
        id: &'a str,
        detail: &'a forge_exchange::timeline::SessionEventKind,
    },
    Agent {
        agent_id: &'a str,
        exchange_id: &'a str,
        task: &'a str,
    },
    Question {
        id: &'a str,
        question: &'a forge_plan::PlanQuestionSet,
        answer: Option<&'a str>,
    },
}

#[derive(Serialize)]
struct ToolDetail<'a> {
    session_id: &'a str,
    exchange_id: &'a str,
    turn_id: &'a str,
    tool_call_id: &'a str,
    name: &'a str,
    status: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    diagnostic: Option<&'a forge_provider_api::ToolDiagnostic>,
}

#[derive(Serialize)]
#[serde(tag = "field", rename_all = "snake_case")]
enum ToolField<'a> {
    Input {
        unavailable: bool,
        reason: &'static str,
    },
    NormalizedChanges {
        value: &'a forge_provider_api::ProviderChangeSet,
    },
}

#[derive(Serialize)]
struct InspectionStatus<'a> {
    session_id: &'a str,
    workspace: &'a str,
    approval_mode: crate::session::ApprovalMode,
    access: &'a crate::session::AccessPolicy,
    task: Option<TaskSummary<'a>>,
    observation: &'static str,
}

#[derive(Serialize)]
struct TaskSummary<'a> {
    revision: &'a crate::task::TaskRevision,
    kind: crate::task::TaskKind,
    status: crate::task::TaskStatus,
    title: &'a str,
}

#[derive(Serialize)]
struct SessionConfig<'a> {
    #[serde(flatten)]
    status: InspectionStatus<'a>,
    settings: crate::settings::PortableSettings,
    input_timeouts: InputTimeouts,
    permissions: &'a crate::permissions::document::PermissionDocument,
    locations: Locations<'a>,
}

#[derive(Serialize)]
struct InputTimeouts {
    approval_timeout: crate::session::InputTimeout,
    tool_timeout: crate::session::InputTimeout,
}

#[derive(Serialize)]
struct Locations<'a> {
    config_directory: Option<PathBuf>,
    forge_rust: Option<PathBuf>,
    forge_lua: Option<PathBuf>,
    documentation: Option<PathBuf>,
    permissions: &'a str,
    sessions_database: PathBuf,
    settings_database: PathBuf,
    project_checks: PathBuf,
    session_log: String,
}

#[derive(Serialize)]
struct ExchangeSummary<'a> {
    session_id: &'a str,
    exchange_id: Cow<'a, str>,
    messages: Vec<ConversationMessage<'a>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    state: Option<ExchangeState>,
    #[serde(skip_serializing_if = "Option::is_none")]
    final_answer_available: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    history: Option<HistoryDisposition>,
}

fn removed_history(disposition: HistoryDisposition) -> Option<HistoryDisposition> {
    (disposition != HistoryDisposition::Current).then_some(disposition)
}

/// Owns authenticated history reads and immutable continuation files for one root turn.
pub(crate) struct HarnessInspectionScope {
    session: HarnessSession,
    data_root: PathBuf,
    permission_path: String,
    policy: Arc<CompiledPermissionDocument>,
    cancelled: Arc<AtomicBool>,
    active: AtomicBool,
    authority: std::sync::RwLock<Option<crate::tools::TaskAuthority>>,
    pages: Mutex<HashMap<String, InspectionPage>>,
    presentation: Option<Arc<Mutex<crate::buffer::session::SessionPresentation>>>,
    trace: Arc<forge_trace::TraceStore>,
    enabled: bool,
}

pub(crate) struct InspectionLease(Arc<HarnessInspectionScope>);
impl InspectionLease {
    pub(crate) fn bind_authority(
        &self,
        authority: Option<crate::tools::TaskAuthority>,
    ) -> Result<()> {
        *self.0.authority.write().map_err(|_| {
            crate::error::HarnessError::Poisoned("inspection authority lock poisoned")
        })? = authority;
        Ok(())
    }
}
impl Drop for InspectionLease {
    fn drop(&mut self) {
        self.0.active.store(false, Ordering::Release);
        self.0
            .pages
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
    }
}

use forge_tools::session::Inspection;

impl HarnessInspectionScope {
    pub(crate) fn open(
        session: HarnessSession,
        data_root: PathBuf,
        permission_path: String,
        policy: Arc<CompiledPermissionDocument>,
        cancelled: Arc<AtomicBool>,
        presentation: Option<Arc<Mutex<crate::buffer::session::SessionPresentation>>>,
        trace: Arc<forge_trace::TraceStore>,
    ) -> Result<(Arc<Self>, InspectionLease)> {
        let enabled = Self::session_tools_enabled(&session, &data_root)?;
        let scope = Arc::new(Self {
            session,
            data_root,
            permission_path,
            policy,
            cancelled,
            presentation,
            trace,
            enabled,
            active: AtomicBool::new(true),
            authority: std::sync::RwLock::new(None),
            pages: Mutex::default(),
        });
        Ok((scope.clone(), InspectionLease(scope)))
    }

    fn live_exchange(&self, session_id: &str, exchange_id: &str) -> Option<crate::exchange::Exchange> {
        if session_id != self.session.id {
            return None;
        }
        let presentation = self.presentation.as_ref()?;
        let guard = presentation.lock().ok()?;
        guard.live_exchange(exchange_id).cloned()
    }

    pub(crate) fn enabled(&self) -> bool {
        self.enabled
    }

    /// Read whether the session-history tools are on for `session`.
    ///
    /// An aside exists to inspect its origin session, so its tools stay on whatever `/config`
    /// says. Every other session follows the setting.
    fn session_tools_enabled(session: &HarnessSession, data_root: &Path) -> Result<bool> {
        if session.aside.is_some() {
            return Ok(true);
        }
        Ok(SettingsStore::read_only(data_root)?
            .get(&session.workspace, &session.id, &session.provider)?
            .desired
            .session_tools
            .unwrap_or(true))
    }

    /// Reject work after cancellation or release of the owning interaction.
    fn check_active(&self) -> Result<()> {
        ensure!(
            self.active.load(Ordering::Acquire) && !self.cancelled.load(Ordering::Acquire),
            "Harness inspection belongs to an inactive interaction"
        );
        if let Some(authority) = self
            .authority
            .read()
            .map_err(|_| {
                crate::error::HarnessError::Poisoned("inspection authority lock poisoned")
            })?
            .clone()
        {
            authority.validate_scope()?;
        }
        Ok(())
    }

    /// Revalidate live settings before admitting a read or publishing its result.
    fn check(&self, name: &str) -> Result<()> {
        self.check_active()?;
        if name != "harness_config" {
            ensure!(
                Self::session_tools_enabled(&self.session, &self.data_root)?,
                "Harness session tools are disabled in /config"
            );
        }
        Ok(())
    }

    fn allowed(&self, workspace: &str) -> Result<bool> {
        let mut request = PermissionRequest {
            id: "harness-inspection".into(),
            provider: forge_provider_api::ProviderId::new("harness")
                .expect("static provider identity is valid"),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: None,
            target_list: vec![PermissionTarget::Read {
                path: workspace.into(),
            }],
        };
        let mut policy = DirectoryPolicy {
            amendment: None,
            root_write_scope: None,
            access: self.session.access.clone(),
            workspace: self.session.workspace.clone().into(),
            session_id: self.session.id.clone(),
            settings_root: None,
        };
        policy.access = policy.access_from(&SettingsStore::read_only(&self.data_root)?)?;
        Ok(policy.evaluate(&self.policy, &mut request)?.decision == PermissionDecision::Allow)
    }

    pub(crate) async fn invoke(
        self: &Arc<Self>,
        name: &str,
        invocation: &crate::tools::ControlToolInvocation,
    ) -> Result<ControlToolResult> {
        self.check(name)?;
        let input = invocation.request.decode()?;
        let scope = self.clone();
        let task_name = name.to_owned();
        let response = tokio::task::spawn_blocking(move || scope.read(&task_name, input)).await??;
        self.check(name)?;
        Ok(response)
    }

    fn read(&self, name: &str, mut input: Inspection) -> Result<ControlToolResult> {
        self.check(name)?;
        ensure!(
            name == "harness_session_log" || input.limit.is_none(),
            "limit is only supported for session logs"
        );
        ensure!(
            name == "harness_session_log"
                || (input.from_ms.is_none() && input.to_ms.is_none() && input.events.is_none()),
            "from_ms, to_ms and events are only supported for session logs"
        );
        if name == "harness_session_search" {
            ensure!(
                input
                    .query
                    .as_deref()
                    .is_some_and(|query| !query.trim().is_empty()),
                "search query must not be empty"
            );
            ensure!(
                input.search_in.as_ref().is_none_or(|fields| fields
                    .iter()
                    .all(|field| matches!(field.as_str(), "messages" | "tool_inputs"))),
                "search_in accepts messages and tool_inputs"
            );
        }
        // The cursor addresses a page and is not part of the query that created it.
        let cursor = input.cursor.take();
        if let Some(cursor) = cursor {
            let (id, offset) = cursor
                .rsplit_once(':')
                .context("invalid inspection cursor")?;
            let offset = offset.parse::<u64>().context("invalid inspection offset")?;
            let mut pages = self.pages.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("inspection snapshot lock poisoned")
            })?;
            let page = pages
                .get_mut(id)
                .context("cursor expired or belongs to another interaction")?;
            ensure!(
                page.tool == name && page.query == input,
                "cursor belongs to another query"
            );
            for workspace in &page.workspace {
                ensure!(
                    self.allowed(workspace)?,
                    "read authority for snapshot was revoked"
                );
            }
            self.check(name)?;
            let result = self.page_response(id, page, offset);
            if result.is_err() {
                pages.remove(id);
            }
            return result;
        }
        let mut page = InspectionPage::new(name, input.clone())?;
        let reader = SessionReader::open(&self.data_root)?;
        if matches!(name, "harness_session_list" | "harness_session_search") {
            if let Some(id) = &input.session_id {
                self.selected(&reader, Some(id))?;
            }
            let mut unavailable_inputs = false;
            reader.sessions(|session| {
                self.check(name)?;
                if !self.allowed(&session.workspace)? {
                    return Ok(());
                }
                if input
                    .session_id
                    .as_ref()
                    .is_some_and(|id| id != &session.id)
                    || input.workspace.as_ref().is_some_and(|workspace| {
                        !crate::workspace::same(workspace, &session.workspace)
                    })
                {
                    return Ok(());
                }
                let repository_id = repository_id(&session.workspace)?;
                if input
                    .repository_id
                    .as_ref()
                    .is_some_and(|id| Some(id) != repository_id.as_ref())
                {
                    return Ok(());
                }
                page.workspace.push(session.workspace.clone());
                if name == "harness_session_list" {
                    page.push(SessionListing {
                        session_id: &session.id,
                        title: &session.name,
                        workspace: &session.workspace,
                        repository_id,
                        updated_at_ms: session.updated_at_ms,
                    })?;
                } else {
                    let query = input.query.as_deref().context("search requires query")?;
                    ensure!(!query.trim().is_empty(), "search query must not be empty");
                    let search = input
                        .search_in
                        .clone()
                        .unwrap_or_else(|| vec!["messages".into()]);
                    unavailable_inputs |= search.iter().any(|field| field == "tool_inputs");
                    if search.iter().any(|field| field == "messages")
                        && let Some(excerpt) = excerpt(&session.name, query)
                    {
                        page.push(SearchMatch::Title {
                            session_id: &session.id,
                            workspace: &session.workspace,
                            excerpt,
                        })?;
                    }
                    reader.exchanges(&session, |section| {
                        self.check(name)?;
                        let section_id = section.id();
                        let disposition = section.exchange.disposition();
                        if search.iter().any(|field| field == "messages") {
                            let (messages, _) = conversation(&section);
                            for message in messages {
                                if let Some(excerpt) = excerpt(message.text(), query) {
                                    page.push(SearchMatch::Messages {
                                        session_id: &session.id,
                                        workspace: &session.workspace,
                                        exchange_id: &section_id,
                                        excerpt,
                                        history: removed_history(disposition),
                                    })?;
                                }
                            }
                        }
                        Ok(())
                    })?;
                }
                Ok(())
            })?;
            if unavailable_inputs {
                page.push(Unavailable{session_id:None,unavailable:"tool_inputs",reason:"Structured tool inputs are not retained in exchange storage. Use session logs for diagnostic metadata."})?;
            }
        } else {
            let session = self.selected(&reader, input.session_id.as_deref())?;
            page.workspace.push(session.workspace.clone());
            match name {
                "harness_config" => page.push(self.config(&session)?)?,
                "harness_session_status" => page.push(self.status(&session))?,
                // A rolled-back exchange left the conversation, so the list omits it; a direct
                // read or a search still finds it, marked with its history disposition.
                "harness_session_exchange_list" => reader.exchanges(&session, |section| {
                    self.check(name)?;
                    if section.exchange.disposition() != HistoryDisposition::Current {
                        return Ok(());
                    }
                    page.push(exchange_summary(&section))
                })?,
                "harness_session_exchange" => {
                    let exchange_id = input
                        .exchange_id
                        .as_deref()
                        .context("exchange_id is required")?;
                    let exchange = match self.live_exchange(&session.id, exchange_id) {
                        Some(live) => live,
                        None => reader.exchange(&session.id, exchange_id)?,
                    };
                    page.push(exchange_summary(&ConversationSection::whole(&exchange)))?;
                    let response = exchange.response().map(|(_, message)| message);
                    for turn in &exchange.turn {
                        for message in turn.messages() {
                            let earlier_answer = message.delivery() == MessageDelivery::Final
                                && message.state() == MessageState::Completed
                                && !response.is_some_and(|answer| std::ptr::eq(answer, message));
                            let live_commentary = !exchange.is_finished()
                                && message.delivery() != MessageDelivery::Final
                                && message.state() == MessageState::Completed;
                            if message.kind() == MessageKind::Assistant
                                && (earlier_answer || live_commentary)
                                && !message.text().trim().is_empty()
                            {
                                page.push(ExchangeActivity::Commentary {
                                    turn_id: turn.id(),
                                    text: message.text(),
                                })?;
                            }
                        }
                    }
                    for turn in &exchange.turn {
                        for tool in exchange.tools_for_turn(turn.id()) {
                            page.push(ExchangeActivity::Tool {
                                turn_id: turn.id(),
                                tool_call_id: &tool.id,
                                name: &tool.title,
                                status: &tool.status,
                            })?;
                        }
                    }
                    for decision in &exchange.approval_resolution {
                        page.push(ExchangeActivity::Approval { event: decision })?;
                    }
                    for run in exchange.checks() {
                        page.push(ExchangeActivity::Check {
                            run_id: &run.id,
                            state: &run.state,
                        })?;
                    }
                    for node in &exchange.node_list {
                        match node {
                            ExchangeNode::TimelineEvent { event } => match event.as_ref() {
                                crate::timeline::TimelineEvent::Check { .. } => {
                                    crate::error::bail!("exchange checks must belong to commentary")
                                }
                                crate::timeline::TimelineEvent::Session { event } => {
                                    page.push(ExchangeActivity::SessionEvent {
                                        id: &event.id,
                                        detail: &event.detail,
                                    })?
                                }
                            },
                            ExchangeNode::AgentReference { agent } => {
                                page.push(ExchangeActivity::Agent {
                                    agent_id: &agent.child_agent_id,
                                    exchange_id: &agent.child_exchange_id,
                                    task: &agent.task,
                                })?
                            }

                            ExchangeNode::QuestionPresented {
                                id,
                                question,
                                answer,
                            } => page.push(ExchangeActivity::Question {
                                id,
                                question,
                                answer: answer.as_deref(),
                            })?,
                            _ => {}
                        }
                    }
                }
                "harness_session_tool" => {
                    let exchange_id = input
                        .exchange_id
                        .as_deref()
                        .context("exchange_id is required")?;
                    let exchange = match self.live_exchange(&session.id, exchange_id) {
                        Some(live) => live,
                        None => reader.exchange(&session.id, exchange_id)?,
                    };
                    let tool_id = input
                        .tool_call_id
                        .as_deref()
                        .context("tool_call_id is required")?;
                    let candidates = exchange
                        .turn
                        .iter()
                        .filter(|turn| input.turn_id.as_deref().is_none_or(|id| id == turn.id()))
                        .flat_map(|turn| {
                            exchange
                                .tools_for_turn(turn.id())
                                .filter(move |tool| tool.id == tool_id)
                                .map(move |tool| (turn, tool))
                        })
                        .collect::<Vec<_>>();
                    ensure!(
                        candidates.len() == 1,
                        "tool occurrence is missing or ambiguous. Select its turn_id"
                    );
                    let (turn, tool) = candidates[0];
                    let mut detail = ToolDetail {
                        session_id: &session.id,
                        exchange_id: &exchange.id,
                        turn_id: turn.id(),
                        tool_call_id: &tool.id,
                        name: &tool.title,
                        status: &tool.status,
                        diagnostic: None,
                    };

                    if let Some(crate::provider::ToolOutcome::Failed { diagnostic }) = exchange
                        .tool_execution(turn.id(), &tool.id)
                        .and_then(|execution| execution.outcome.as_ref())
                    {
                        detail.diagnostic = Some(diagnostic);
                    }
                    page.push(detail)?;
                    for field in input
                        .fields
                        .clone()
                        .unwrap_or_else(|| vec!["normalized_changes".into()])
                    {
                        match field.as_str() {
                            "input" => page.push(ToolField::Input {
                                unavailable: true,
                                reason: "Structured input was not retained",
                            })?,
                            "normalized_changes" => page.push(ToolField::NormalizedChanges {
                                value: &tool.change,
                            })?,

                            _ => crate::error::bail!("unknown tool field"),
                        }
                    }
                }
                "harness_session_log" => self.logs(&reader, &session, &mut page, input)?,
                _ => crate::error::bail!("unknown Harness inspection tool"),
            }
        }
        self.check(name)?;
        for workspace in &page.workspace {
            ensure!(
                self.allowed(workspace)?,
                "read authority for snapshot was revoked"
            );
        }
        let id = uuid::Uuid::new_v4().to_string();
        let result = self.page_response(&id, &mut page, 0)?;
        let mut pages = self.pages.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("inspection snapshot lock poisoned")
        })?;
        self.check(name)?;
        pages.insert(id, page);
        Ok(result)
    }

    fn page_response(
        &self,
        id: &str,
        page: &mut InspectionPage,
        offset: u64,
    ) -> Result<ControlToolResult> {
        let response = page.read(id, offset, || self.check_active())?;
        self.check_active()?;
        Ok(response)
    }

    fn selected(&self, reader: &SessionReader, id: Option<&str>) -> Result<HarnessSession> {
        let id = id.unwrap_or(&self.session.id);
        let session = if id == self.session.id {
            self.session.clone()
        } else {
            reader.session(id)?
        };
        ensure!(
            self.allowed(&session.workspace)?,
            "current read policy does not authorize this session workspace"
        );
        Ok(session)
    }

    fn status<'a>(&self, session: &'a HarnessSession) -> InspectionStatus<'a> {
        InspectionStatus {
            session_id: &session.id,
            workspace: &session.workspace,
            approval_mode: session.approval_mode,
            access: &session.access,
            task: session.active_task.as_ref().map(|task| TaskSummary {
                revision: &task.revision,
                kind: task.kind(),
                status: task.status(),
                title: task.title(),
            }),
            observation: if session.id == self.session.id {
                "authenticated_turn_start"
            } else {
                "last_persisted"
            },
        }
    }

    fn config<'a>(&'a self, session: &'a HarnessSession) -> Result<SessionConfig<'a>> {
        let settings = SettingsStore::read_only(&self.data_root)?;
        let snapshot = settings.get(&session.workspace, &session.id, &session.provider)?;
        let root = settings.catalog_root()?;
        let source = root.as_ref().map(|root| root.join("nvim"));
        let mut settings = snapshot.desired;
        settings.session_tools.get_or_insert(true);
        settings.automatic_checks = Some(settings.automatic_checks_enabled());
        settings.check_timing.get_or_insert_default();
        settings.check_editing.get_or_insert(false);
        settings.lsp_tools.get_or_insert(false);
        settings.subagent_tools.get_or_insert(false);
        let input_timeouts = InputTimeouts {
            approval_timeout: session.approval_timeout,
            tool_timeout: settings.tool_timeout.unwrap_or(session.tool_timeout),
        };
        let locations = Locations {
            config_directory: root,
            forge_rust: source.as_ref().map(|root| root.join("rust/forge")),
            forge_lua: source.as_ref().map(|root| root.join("lua/forge")),
            documentation: source
                .as_ref()
                .map(|root| root.join("contributing/forge/README.md")),
            permissions: &self.permission_path,
            sessions_database: crate::storage::state::database(&self.data_root),
            settings_database: self.data_root.join("settings.db"),
            project_checks: Path::new(&session.workspace).join(crate::checks::CHECK_CONFIG_PATH),
            session_log: self.trace.session_status(&session.id).path,
        };
        Ok(SessionConfig {
            status: self.status(session),
            settings,
            input_timeouts,
            permissions: &self.policy.document,
            locations,
        })
    }

    /// Retain finite log segments for incremental reads of at most the requested entry count.
    fn logs(
        &self,
        reader: &SessionReader,
        session: &HarnessSession,
        page: &mut InspectionPage,
        input: Inspection,
    ) -> Result<()> {
        let exchange = input
            .exchange_id
            .as_deref()
            .map(|id| reader.exchange(&session.id, id))
            .transpose()?;
        let filter = LogFilter::new(input.from_ms, input.to_ms, input.events, exchange.as_ref())?;
        self.trace.flush()?;
        let current = PathBuf::from(self.trace.session_status(&session.id).path);
        if let Some(snapshot) = LogSnapshot::open(&current, filter)? {
            page.attach_log(
                snapshot,
                input
                    .limit
                    .unwrap_or(NonZeroUsize::new(1000).expect("default log page size is positive")),
            );
        } else {
            page.push(Unavailable {
                session_id: Some(&session.id),
                unavailable: "logs",
                reason: "No retained session log",
            })?;
        }
        Ok(())
    }
}

fn repository_id(workspace: &str) -> Result<Option<String>> {
    Ok(forge_git::discover_identity(Path::new(workspace))?
        .map(|identity| hex::encode(identity.common_directory.to_string_lossy().as_bytes())))
}

/// Borrow one message for a list row or search match.
#[derive(Serialize)]
#[serde(tag = "role", rename_all = "snake_case")]
enum ConversationMessage<'source> {
    Harness {
        text: Cow<'source, str>,
    },
    User {
        text: &'source str,
        #[serde(skip_serializing_if = "Option::is_none")]
        intent: Option<&'source InputIntent>,
    },
    Assistant {
        text: &'source str,
    },
}

impl ConversationMessage<'_> {
    fn text(&self) -> &str {
        match self {
            Self::Harness { text } => text,
            Self::User { text, .. } | Self::Assistant { text } => text,
        }
    }
}

/// Visit a conversation section's messages in order and report whether it has a response.
///
/// A task start or continuation opens with instructions Harness wrote, which the transcript shows
/// only as their notice, so the opening is that notice under the `harness` role rather than a
/// user message.
fn conversation<'source>(
    section: &'source ConversationSection<'source>,
) -> (impl Iterator<Item = ConversationMessage<'source>>, bool) {
    let exchange = section.exchange;
    let opening = match &exchange.opening {
        ExchangeOpening::TaskStarted { start } => ConversationMessage::Harness {
            text: Cow::Owned(start.heading()),
        },
        ExchangeOpening::TaskContinuation { reason } => ConversationMessage::Harness {
            text: Cow::Borrowed(reason.as_str()),
        },
        _ => ConversationMessage::User {
            text: section.prompt(),
            intent: None,
        },
    };
    let response = section.response();
    let messages = section.nodes().filter_map(move |node| {
        if let ExchangeNode::ExchangeInput { prompt } = node {
            Some(ConversationMessage::User {
                text: &prompt.text,
                intent: Some(&prompt.intent),
            })
        } else if let Some((answer, message)) = response
            && answer.id() == node.id()
        {
            Some(ConversationMessage::Assistant {
                text: message.text(),
            })
        } else {
            None
        }
    });
    (std::iter::once(opening).chain(messages), response.is_some())
}

fn exchange_summary<'source>(
    section: &'source ConversationSection<'source>,
) -> ExchangeSummary<'source> {
    let (messages, has_response) = conversation(section);
    ExchangeSummary {
        session_id: &section.exchange.session_id,
        exchange_id: section.id(),
        messages: messages.collect(),
        state: (section.state() != ExchangeState::Complete).then(|| section.state()),
        final_answer_available: (!has_response).then_some(false),
        history: removed_history(section.exchange.disposition()),
    }
}

fn excerpt(text: &str, query: &str) -> Option<String> {
    let characters = text.chars().collect::<Vec<_>>();
    // Find on folded text, then derive context using character positions rather than byte offsets.
    let folded = text.to_lowercase();
    let start = folded.find(&query.to_lowercase())?;
    let mut folded_bytes = 0;
    let position = text
        .chars()
        .take_while(|character| {
            let before = folded_bytes;
            folded_bytes += character.to_lowercase().map(char::len_utf8).sum::<usize>();
            before < start
        })
        .count();
    Some(
        characters
            .into_iter()
            .skip(position.saturating_sub(100))
            .take(query.chars().count() + 200)
            .collect(),
    )
}
