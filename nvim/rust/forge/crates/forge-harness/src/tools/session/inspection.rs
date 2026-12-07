#[cfg(test)]
mod tests;

use super::logs::{LogFilter, LogSnapshot};
use super::page::InspectionPage;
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
use crate::turn::{MessageDelivery, MessageKind, MessageState};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap};
use std::num::NonZeroUsize;
use std::path::{Path, PathBuf};
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicBool, Ordering},
};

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
    trace: Arc<crate::trace::TraceStore>,
    enabled: bool,
}

pub(crate) struct InspectionLease(Arc<HarnessInspectionScope>);
impl InspectionLease {
    pub(crate) fn bind_authority(
        &self,
        authority: Option<crate::tools::TaskAuthority>,
    ) -> Result<()> {
        *self
            .0
            .authority
            .write()
            .map_err(|_| anyhow::anyhow!("inspection authority lock poisoned"))? = authority;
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

#[derive(Default, Deserialize)]
#[serde(deny_unknown_fields)]
struct Inspection {
    session_id: Option<String>,
    repository_id: Option<String>,
    workspace: Option<String>,
    query: Option<String>,
    search_in: Option<Vec<String>>,
    exchange_id: Option<String>,
    tool_call_id: Option<String>,
    turn_id: Option<String>,
    fields: Option<Vec<String>>,
    cursor: Option<String>,
    limit: Option<NonZeroUsize>,
    from_ms: Option<i64>,
    to_ms: Option<i64>,
    events: Option<Vec<String>>,
}

impl HarnessInspectionScope {
    pub(crate) fn open(
        session: HarnessSession,
        data_root: PathBuf,
        permission_path: String,
        policy: Arc<CompiledPermissionDocument>,
        cancelled: Arc<AtomicBool>,
        trace: Arc<crate::trace::TraceStore>,
    ) -> Result<(Arc<Self>, InspectionLease)> {
        let enabled = Self::session_tools_enabled(&session, &data_root)?;
        let scope = Arc::new(Self {
            session,
            data_root,
            permission_path,
            policy,
            cancelled,
            trace,
            enabled,
            active: AtomicBool::new(true),
            authority: std::sync::RwLock::new(None),
            pages: Mutex::default(),
        });
        Ok((scope.clone(), InspectionLease(scope)))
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
            .map_err(|_| anyhow::anyhow!("inspection authority lock poisoned"))?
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
        arguments: Arc<Value>,
    ) -> Result<String> {
        self.check(name)?;
        let scope = self.clone();
        let task_name = name.to_owned();
        let response =
            tokio::task::spawn_blocking(move || scope.read(&task_name, &arguments)).await??;
        self.check(name)?;
        Ok(response)
    }

    fn read(&self, name: &str, arguments: &Value) -> Result<String> {
        self.check(name)?;
        let input = Inspection::deserialize(arguments)?;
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
        }
        let query = arguments
            .as_object()
            .context("arguments must be an object")?
            .iter()
            .filter(|(field, _)| *field != "cursor")
            .collect::<BTreeMap<_, _>>();
        let identity = format!("{name}:{}", serde_json::to_string(&query)?);
        if let Some(cursor) = &input.cursor {
            let (id, offset) = cursor
                .rsplit_once(':')
                .context("invalid inspection cursor")?;
            let offset = offset.parse::<u64>().context("invalid inspection offset")?;
            let mut pages = self
                .pages
                .lock()
                .map_err(|_| anyhow::anyhow!("inspection snapshot lock poisoned"))?;
            let page = pages
                .get_mut(id)
                .context("cursor expired or belongs to another interaction")?;
            ensure!(page.identity == identity, "cursor belongs to another query");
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
        let mut page = InspectionPage::new(identity)?;
        let reader = SessionReader::open(&self.data_root)?;
        if matches!(name, "harness_session_list" | "harness_session_search") {
            if let Some(id) = &input.session_id {
                self.selected(&reader, Some(id))?;
            }
            let mut unavailable_inputs = false;
            reader.sessions(|session| {
                self.check(name)?;
                if !self.allowed(&session.workspace)? { return Ok(()); }
                if input.session_id.as_ref().is_some_and(|id| id!=&session.id)
                    || input.workspace.as_ref().is_some_and(|workspace|!crate::workspace::same(workspace,&session.workspace)) {
                    return Ok(());
                }
                let repository_id=repository_id(&session.workspace)?;
                if input.repository_id.as_ref().is_some_and(|id|Some(id)!=repository_id.as_ref()) { return Ok(()); }
                page.workspace.push(session.workspace.clone());
                if name=="harness_session_list" {
                    page.push(json!({"session_id":session.id,"title":session.name,
                        "workspace":session.workspace,"repository_id":repository_id,"updated_at_ms":session.updated_at_ms}))?;
                } else {
                    let query=input.query.as_deref().context("search requires query")?;
                    ensure!(!query.trim().is_empty(),"search query must not be empty");
                    let search=input.search_in.clone().unwrap_or_else(||vec!["messages".into()]);
                    unavailable_inputs|=search.iter().any(|field|field=="tool_inputs");
                    if search.iter().any(|field|field=="messages")
                        && let Some(excerpt)=excerpt(&session.name,query) {
                        page.push(json!({"session_id":session.id,"workspace":session.workspace,
                            "matched_field":"title","excerpt":excerpt}))?;
                    }
                    reader.exchanges(&session, |section| {
                        self.check(name)?;
                        let section_id = section.id();
                        let disposition = section.exchange.disposition();
                        if search.iter().any(|field|field=="messages") {
                            let (messages, _) = conversation(&section);
                            for message in messages {
                                if let Some(excerpt)=excerpt(message.text(),query) {
                                    let mut hit=json!({"session_id":session.id,"exchange_id":section_id,
                                        "workspace":session.workspace,"matched_field":"messages","excerpt":excerpt});
                                    mark_history(&mut hit, disposition);
                                    page.push(hit)?;
                                }
                            }
                        }
                        if search.iter().any(|field|field=="tool_outputs") {
                            let execution_id = section.exchange.execution_exchange_id();
                            section.visit_tools_in_history_order(|turn, tool| {
                                let mut tail=String::new();
                                reader.output(&session.id,execution_id,turn.id(),&tool.id,|text| {
                                    self.check(name)?;
                                    let combined=format!("{tail}{text}");
                                    if let Some(excerpt)=excerpt(&combined,query) {
                                        let mut hit=json!({"session_id":session.id,"exchange_id":section_id,
                                            "workspace":session.workspace,"turn_id":turn.id(),"tool_call_id":tool.id,
                                            "matched_field":"tool_outputs","excerpt":excerpt});
                                        mark_history(&mut hit, disposition);
                                        page.push(hit)?;
                                    }
                                    tail=combined.chars().rev().take(query.chars().count()).collect::<String>().chars().rev().collect();
                                    Ok(())
                                })
                            })?;
                        }
                        Ok(())
                    })?;
                }
                Ok(())
            })?;
            if unavailable_inputs {
                page.push(json!({"unavailable":"tool_inputs","reason":"Structured tool inputs are not retained in exchange storage. Use session logs for diagnostic metadata."}))?;
            }
        } else {
            let session = self.selected(&reader, input.session_id.as_deref())?;
            page.workspace.push(session.workspace.clone());
            match name {
                "harness_config" => page.push(self.config(&reader, &session)?)?,
                "harness_session_status" => page.push(self.status(&reader, &session)?)?,
                // A rolled-back exchange left the conversation, so the list omits it; a direct
                // read or a search still finds it, marked with its history disposition.
                "harness_session_exchange_list" => reader.exchanges(&session, |section| {
                    self.check(name)?;
                    if section.exchange.disposition() != HistoryDisposition::Current {
                        return Ok(());
                    }
                    page.push(exchange_summary(section))
                })?,
                "harness_session_exchange" => {
                    let exchange = reader.exchange(
                        &session.id,
                        input
                            .exchange_id
                            .as_deref()
                            .context("exchange_id is required")?,
                    )?;
                    page.push(exchange_summary(ConversationSection::whole(&exchange)))?;
                    let response = exchange.response().map(|(_, message)| message);
                    for turn in &exchange.turn {
                        for message in turn.messages() {
                            let earlier_answer = message.delivery() == MessageDelivery::Final
                                && message.state() != MessageState::Interrupted
                                && !response.is_some_and(|answer| std::ptr::eq(answer, message));
                            let live_commentary = !exchange.is_finished()
                                && message.delivery() != MessageDelivery::Final;
                            if message.kind() == MessageKind::Assistant
                                && (earlier_answer || live_commentary)
                                && !message.text().trim().is_empty()
                            {
                                page.push(json!({"kind":"commentary","turn_id":turn.id(),
                                    "text":message.text()}))?;
                            }
                        }
                    }
                    for turn in &exchange.turn {
                        for tool in exchange.tools_for_turn(turn.id()) {
                            page.push(
                                json!({"kind":"tool","turn_id":turn.id(),"tool_call_id":tool.id,
                            "name":tool.title,"status":tool.status}),
                            )?;
                        }
                    }
                    for decision in &exchange.approval_resolution {
                        page.push(json!({"kind":"approval","event":decision}))?;
                    }
                    for run in exchange.checks() {
                        page.push(json!({"kind":"check","run_id":run.id,"state":run.state}))?;
                    }
                    for node in &exchange.node_list {
                        match node {
                            ExchangeNode::TimelineEvent { event } => match event.as_ref() {
                                crate::timeline::TimelineEvent::Check { .. } =>
                                    anyhow::bail!("exchange checks must belong to commentary"),
                                crate::timeline::TimelineEvent::Session { event } =>
                                    page.push(json!({"kind":"session_event","id":event.id,"detail":event.detail}))?,
                            },
                            ExchangeNode::AgentReference { agent } =>
                                page.push(json!({"kind":"agent","agent_id":agent.child_agent_id,
                                    "exchange_id":agent.child_exchange_id,"task":agent.task}))?,
                            ExchangeNode::QuestionPresented { id,question,answer } =>
                                page.push(json!({"kind":"question","id":id,"question":question,"answer":answer}))?,
                            _=>{}
                        }
                    }
                }
                "harness_session_tool" => {
                    let exchange = reader.exchange(
                        &session.id,
                        input
                            .exchange_id
                            .as_deref()
                            .context("exchange_id is required")?,
                    )?;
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
                    let mut detail = json!({"session_id":session.id,"exchange_id":exchange.id,
                        "turn_id":turn.id(),"tool_call_id":tool.id,"name":tool.title,"status":tool.status});
                    if let Some(crate::provider::ToolOutcome::Failed { diagnostic }) = exchange
                        .tool_execution(turn.id(), &tool.id)
                        .and_then(|execution| execution.outcome.as_ref())
                    {
                        detail["diagnostic"] = serde_json::to_value(diagnostic)?;
                    }
                    page.push(detail)?;
                    for field in input
                        .fields
                        .clone()
                        .unwrap_or_else(|| vec!["output".into()])
                    {
                        match field.as_str() {
                            "input" => page.push(json!({"field":"input","unavailable":true,"reason":"Structured input was not retained"}))?,
                            "normalized_changes" => page.push(json!({"field":"normalized_changes","value":tool.change}))?,
                            "output" => {
                                let mut offset=0usize;
                                reader.output(&session.id,exchange.execution_exchange_id(),turn.id(),&tool.id,|text| {
                                    self.check(name)?;
                                    page.push(json!({"field":"output","offset":offset,"text":text}))?;
                                    offset+=text.chars().count(); Ok(())
                                })?;
                                if offset==0 { page.push(json!({"field":"output","offset":0,"text":""}))?; }
                            }
                            _ => anyhow::bail!("unknown tool field"),
                        }
                    }
                }
                "harness_session_log" => self.logs(&reader, &session, &mut page, input)?,
                _ => anyhow::bail!("unknown Harness inspection tool"),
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
        let mut pages = self
            .pages
            .lock()
            .map_err(|_| anyhow::anyhow!("inspection snapshot lock poisoned"))?;
        self.check(name)?;
        pages.insert(id, page);
        Ok(result)
    }

    fn page_response(&self, id: &str, page: &mut InspectionPage, offset: u64) -> Result<String> {
        let mut value = page.read(offset, || self.check_active())?;
        self.check_active()?;
        let next = value
            .as_object_mut()
            .unwrap()
            .remove("next_offset")
            .and_then(|offset| offset.as_u64());
        if let Some(offset) = next {
            value["next_cursor"] = json!(format!("{id}:{offset}"));
        }
        Ok(serde_json::to_string(&value)?)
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

    fn status(&self, reader: &SessionReader, session: &HarnessSession) -> Result<Value> {
        Ok(
            json!({"session_id":session.id,"workspace":session.workspace,
            "approval_mode":session.approval_mode,"access":session.access,
            "task":reader.task(session)?,"observation":if session.id==self.session.id {"authenticated_turn_start"} else {"last_persisted"}}),
        )
    }

    fn config(&self, reader: &SessionReader, session: &HarnessSession) -> Result<Value> {
        let settings = SettingsStore::read_only(&self.data_root)?;
        let snapshot = settings.get(&session.workspace, &session.id, &session.provider)?;
        let root = settings.catalog_root()?;
        let source = root.as_ref().map(|root| root.join("nvim"));
        let mut result = self.status(reader, session)?;
        result["settings"] = serde_json::to_value(&snapshot.desired)?;
        result["settings"]["session_tools"] = json!(snapshot.desired.session_tools.unwrap_or(true));
        result["settings"]["automatic_checks"] = json!(snapshot.desired.automatic_checks_enabled());
        result["settings"]["check_timing"] =
            json!(snapshot.desired.check_timing.unwrap_or_default());
        result["settings"]["check_editing"] =
            json!(snapshot.desired.check_editing.unwrap_or(false));
        result["settings"]["lsp_tools"] = json!(snapshot.desired.lsp_tools.unwrap_or(false));
        result["settings"]["subagent_tools"] =
            json!(snapshot.desired.subagent_tools.unwrap_or(false));
        result["settings"]["subagent_limit"] =
            json!(snapshot.desired.subagent_limit.unwrap_or_default());
        result["input_timeouts"] = json!({"approval_timeout":session.approval_timeout,"tool_timeout":snapshot.desired.tool_timeout.unwrap_or(session.tool_timeout)});
        result["permissions"] = serde_json::to_value(&self.policy.document)?;
        result["locations"] = json!({"config_directory":root,"forge_rust":source.as_ref().map(|root|root.join("rust/forge")),
            "forge_lua":source.as_ref().map(|root|root.join("lua/forge")),
            "documentation":source.as_ref().map(|root|root.join("contributing/forge/README.md")),
            "permissions":self.permission_path,"sessions_database":crate::storage::state::database(&self.data_root),
            "settings_database":self.data_root.join("settings.db"),"project_checks":Path::new(&session.workspace).join(crate::checks::CHECK_CONFIG_PATH),
            "session_log":self.trace.session_status(&session.id).path});
        Ok(result)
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
            page.push(json!({"session_id":session.id,"unavailable":"logs","reason":"No retained session log"}))?;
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
    let opening = match (&exchange.opening, section.is_first()) {
        (ExchangeOpening::TaskStarted { start }, true) => ConversationMessage::Harness {
            text: Cow::Owned(start.heading()),
        },
        (ExchangeOpening::TaskContinuation { reason }, true) => ConversationMessage::Harness {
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

fn exchange_summary(section: ConversationSection<'_>) -> Value {
    let (messages, has_response) = conversation(&section);
    let mut value = json!({
        "session_id": section.exchange.session_id,
        "exchange_id": section.id(),
        "messages": messages.collect::<Vec<_>>(),
    });
    mark_history(&mut value, section.exchange.disposition());
    if section.state() != ExchangeState::Complete {
        value["state"] = json!(section.state());
    }
    if !has_response {
        value["final_answer_available"] = json!(false);
    }
    value
}

/// Mark a result that describes an exchange a rollback removed from the conversation.
fn mark_history(value: &mut Value, disposition: HistoryDisposition) {
    match disposition {
        HistoryDisposition::Current => {}
        HistoryDisposition::RolledBack => value["history"] = json!("rolled_back"),
        HistoryDisposition::Superseded => value["history"] = json!("superseded"),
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
