use std::collections::{BTreeSet, HashMap};
use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use crate::history::session_cache::TaskNoticeGroup;
use crate::session::Exchange;
use crate::session::agents::{Agent, ChildHistoryKey};
use forge_exchange::agent::ChildSummary;
use forge_transcript::update::{EntryChange, TimelineOperation, TimelineView, TranscriptEntryUpdate};

use super::change::StatusNotification;
use super::{TimelineChange, TimelineEntry};

mod live_exchange;

/// Edits for the open transcript. Only the resulting change leaves the timeline.
#[derive(Debug)]
pub(super) struct EntryEdits {
    pub(super) base_revision: u64,
    pub(super) operation: Vec<TimelineOperation>,
    pub(super) change: TimelineChange,
}

/// Live records and their indexes. Rendering only borrows these for one revision.
pub(super) struct Records {
    pub(super) session_id: String,
    revision: u64,
    entry_list: Vec<TimelineEntry>,
    entry_index: HashMap<String, usize>,
    root_exchanges: BTreeSet<usize>,
    root_responses: BTreeSet<usize>,
    pub(super) live_children: HashMap<ChildHistoryKey, Arc<Agent>>,
    pub(super) saved_child: Option<Box<Agent>>,
    status: Option<super::StatusState>,
    removed_exchange: std::collections::HashSet<String>,
}

impl Records {
    pub(in crate::session) fn exchange_mut(&mut self, id: &str) -> Option<&mut Arc<crate::session::Exchange>> {
        let index = self.exchange_position(id)?;
        match &mut self.entry_list[index] {
            TimelineEntry::Exchange { exchange, .. } => Some(exchange),
            _ => None,
        }
    }

    /// Append activity rows to their original root or managed exchange.
    pub(super) fn append_activity_rows(
        &mut self,
        source: &crate::session::Exchange,
        source_start: usize,
        status: &crate::session::phase::SessionPhase,
    ) -> Result<Option<EntryEdits>> {
        let Some(index) = self.exchange_position(&source.id) else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let mut operation = Vec::new();
        if source_start != source.source_node_count() {
            operation.push(self.replace_entry(index, EntryChange::Content));
        }
        let status_update = self.update_live_status(status);
        Ok(Some(self.patch(operation, status_update)))
    }

    /// Apply the committed native user item and its exact steering transition.
    pub(super) fn update_root_native_input(
        &mut self,
        source: &crate::session::Exchange,
        edit: &forge_exchange::MessageChange,
        status: &crate::session::phase::SessionPhase,
    ) -> Result<Option<EntryEdits>> {
        let Some(index) = self.exchange_position(&source.id) else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let ids: Vec<_> = edit.consumed_inputs().map(str::to_owned).collect();
        let transcript_changed = edit.moved_input().is_some() || !edit.restarted.is_empty()
            || edit.visible_input(source);
        let mut operation = Vec::new();
        if transcript_changed || !ids.is_empty() {
            let change = EntryChange::Consumed { ids, transcript_changed };
            operation.push(self.replace_entry(index, change));
        }
        let status_update = self.update_live_status(status);
        Ok(Some(self.patch(operation, status_update)))
    }

    /// Refresh diagnostic rows after a turn metadata change.
    pub(super) fn update_turn_metadata(
        &mut self,
        exchange_id: &str,
        change: &forge_exchange::turn::TurnMetadataChange,
    ) -> Result<Option<EntryEdits>> {
        let Some(index) = self.exchange_position(exchange_id) else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let mut operation = Vec::new();
        if matches!(change, forge_exchange::turn::TurnMetadataChange::Diagnostic) {
            operation.push(self.replace_entry(index, EntryChange::Content));
        }
        Ok(Some(self.patch(operation, None)))
    }

    pub(super) fn update_terminal_turn(
        &mut self,
        exchange_id: &str,
        terminal: &crate::session::TerminalTurn,
        status: &crate::session::phase::SessionPhase,
    ) -> Result<Option<EntryEdits>> {
        let Some(index) = self.exchange_position(exchange_id) else {
            if self.removed_exchange.contains(exchange_id) {
                return self.document_change(false).map(Some);
            }
            return Ok(None);
        };
        let Some(exchange) = self.entry_list[index].exchange() else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let requires_layout = terminal.turn.changes_message_layout()
            || !terminal.compactions.is_empty()
            || terminal.previous_activity != exchange.activity()
            || matches!(
                terminal.turn.completed.result().outcome(),
                forge_exchange::turn::TurnOutcome::Completed { stop_reason }
                    if stop_reason != forge_provider_api::turn::TurnEndReason::Normal
            );
        let heading_changed = terminal.previous_usage != exchange.usage()
            || terminal.previous_throughput != exchange.model_throughput_measurement()
            || !terminal.tool_blockers.is_empty()
            || !terminal.tool_finishes.is_empty();
        self.refresh_response_membership(index);

        let operation = if requires_layout {
            vec![self.replace_entry(index, EntryChange::Content)]
        } else if heading_changed {
            let mut operation = vec![TimelineOperation::ExchangeUsage {
                exchange_id: exchange_id.into(),
            }];
            operation.extend(terminal.tool_finishes.iter().map(|finish| {
                TimelineOperation::ToolLifecycle {
                    exchange_id: exchange_id.into(),
                    call: finish.call.clone(),
                }
            }));
            operation
        } else {
            Vec::new()
        };
        let status_update = self.update_live_status(status);
        Ok(Some(self.patch(operation, status_update)))
    }

    /// Build the redraw for the newest edit result and report whether the plan diff changed.
    pub(super) fn reported_edits_patch(
        &mut self,
        exchange_id: &str,
        revision: usize,
        edits: &std::sync::Arc<forge_exchange::change::replay::ReportedEdits>,
    ) -> Result<Option<(EntryEdits, bool)>> {
        let Some(index) = self.entry_position(exchange_id) else {
            return Ok(None);
        };
        let Some(live) = self.entry_list[index]
            .exchange()
            .filter(|exchange| exchange.id == exchange_id && !exchange.is_finished())
            .and_then(|exchange| exchange.metrics.live_edits.as_ref())
        else {
            return Ok(None);
        };
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let Some(plan_changed) = live.take_change(revision, edits) else {
            return Ok(None);
        };
        let patch = self.patch(vec![self.replace_entry(index, EntryChange::Content)], None);
        Ok(Some((patch, plan_changed)))
    }

    pub(super) fn update_exchange_usage(
        &mut self,
        exchange_id: &str,
        changed: bool,
    ) -> Result<Option<EntryEdits>> {
        if self.exchange_position(exchange_id).is_none() {
            return Ok(None);
        }
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let operation = if changed {
            vec![TimelineOperation::ExchangeUsage {
                exchange_id: exchange_id.into(),
            }]
        } else {
            Vec::new()
        };
        Ok(Some(self.patch(operation, None)))
    }

    /// Append a newly admitted turn to the retained root exchange.
    pub(super) fn start_exchange_turn(
        &mut self,
        source: &crate::session::Exchange,
        status: &crate::session::phase::SessionPhase,
    ) -> Result<Option<EntryEdits>> {
        let Some(index) = self.exchange_position(&source.id) else {
            return Ok(None);
        };
        let Some((started, preceding)) = source.turn.split_last() else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let access_label_changed = preceding.is_empty()
            && started.access_label() != source.opening_access_label.as_deref();
        let mut operation = Vec::new();
        if access_label_changed {
            operation.push(self.replace_entry(index, EntryChange::Full));
        } else {
            operation.push(TimelineOperation::AgentWait {
                exchange_id: source.id.as_str().into(),
            });
        }
        let status_update = self.update_live_status(status);
        Ok(Some(self.patch(operation, status_update)))
    }

    fn has_live_status(&self, status_thoughts: bool) -> bool {
        self.status
            .as_ref()
            .is_some_and(|state| state.status_thoughts == status_thoughts)
    }

    fn update_live_status(
        &mut self,
        status: &crate::session::phase::SessionPhase,
    ) -> Option<StatusNotification> {
        let state = self.status.as_mut()?;
        if &state.status != status {
            state.status.clone_from(status);
            Some(StatusNotification::from(&*state))
        } else {
            None
        }
    }

    pub(super) fn update_tool(
        &mut self,
        source: &crate::session::Exchange,
        change: crate::session::ToolEdit,
    ) -> Result<Option<EntryEdits>> {
        use crate::session::ToolEdit;
        use forge_exchange::turn::ToolLifecycle;

        let Some(index) = self.exchange_position(&source.id) else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let exchange_id = source.id.as_str().into();
        let operation = match change {
            ToolEdit::Append(output) => Some(TimelineOperation::ToolOutput {
                exchange_id, output,
            }),
            ToolEdit::Replace(call) => {
                let (_, tool, _) = source.tool_history_record(&call).context("missing tool output")?;
                if tool.kind == "file_change" {
                    Some(self.replace_entry(index, EntryChange::Content))
                } else {
                    Some(TimelineOperation::ToolOutputReplaced { exchange_id, call })
                }
            }
            ToolEdit::Lifecycle(update) if matches!(update.lifecycle, ToolLifecycle::Backgrounded) => None,
            ToolEdit::Input => None,
            ToolEdit::FileChanges(call)
                if !source.tool_history_record(&call).is_some_and(|(_, tool, _)| tool.kind == "file_change") =>
            {
                Some(self.replace_entry(index, EntryChange::Content))
            }
            ToolEdit::FileChanges(call) | ToolEdit::Details(call) => Some(TimelineOperation::ToolLifecycle {
                exchange_id, call,
            }),
            ToolEdit::Lifecycle(update) => Some(TimelineOperation::ToolLifecycle {
                exchange_id, call: update.call,
            }),
        };
        let status = match &operation {
            Some(TimelineOperation::ToolLifecycle { .. } | TimelineOperation::Replace { .. }) =>
                self.refresh_tool_status(source),
            _ => None,
        };
        Ok(Some(self.patch(operation.into_iter().collect(), status)))
    }

    fn refresh_tool_status(
        &mut self,
        source: &crate::session::Exchange,
    ) -> Option<StatusNotification> {
        let state = self.status.as_mut()?;
        let crate::session::phase::SessionPhase::Working { running_tool, .. } =
            &mut state.status
        else {
            return None;
        };
        let label = source.running_tool_label();
        if *running_tool != label {
            *running_tool = label;
            Some(StatusNotification::from(&*state))
        } else {
            None
        }
    }

    /// Redraw an already committed exchange when input ownership or row order changed.
    pub(super) fn refresh_exchange(
        &mut self,
        id: &str,
        status: Option<&crate::session::phase::SessionPhase>,
    ) -> Result<Option<EntryEdits>> {
        let Some(index) = self.exchange_position(id) else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        self.refresh_response_membership(index);
        let mut operation = Vec::new();
        operation.push(self.replace_entry(index, EntryChange::Full));
        let status = status.and_then(|phase| self.update_live_status(phase));
        Ok(Some(self.patch(operation, status)))
    }

    pub(super) fn update_message(
        &mut self,
        exchange: &crate::session::Exchange,
        change: crate::session::MessageChange,
    ) -> Result<Option<EntryEdits>> {
        let Some(message) = change.message(exchange) else {
            return Ok(None);
        };
        let exchange_id = exchange.id.as_str();
        if message.kind() == forge_exchange::turn::MessageKind::User {
            return self.refresh_exchange(exchange_id, None);
        }
        let Some(index) = self.exchange_position(exchange_id) else {
            return Ok(None);
        };
        ensure!(self.revision < forge_buffer::MAX_COUNTER, "timeline revision exhausted");
        let summary = (message.kind() == forge_exchange::turn::MessageKind::ReasoningSummary)
            .then(|| exchange.latest_reasoning_summary().map(str::to_owned));
        self.refresh_response_membership(index);
        let mut operation = Vec::new();
        if change.text_changed {
            operation.push(TimelineOperation::Message {
                exchange_id: exchange_id.into(), change,
            });
        }
        let mut status_update = None;
        if let Some(summary) = summary
            && let Some(state) = self.status.as_mut()
            && let crate::session::phase::SessionPhase::Working {
                reasoning_summary, ..
            } = &mut state.status
            && *reasoning_summary != summary
        {
            *reasoning_summary = summary;
            if state.status_thoughts {
                status_update = Some(StatusNotification::from(&*state));
            }
        }
        Ok(Some(self.patch(operation, status_update)))
    }

    /// Create an empty revision stream for one durable Harness session.
    pub(super) fn new(session_id: String) -> Self {
        Self {
            session_id,
            revision: 0,
            entry_list: Vec::new(),
            entry_index: HashMap::new(),
            root_exchanges: BTreeSet::new(),
            root_responses: BTreeSet::new(),
            live_children: HashMap::new(),
            saved_child: None,
            status: None,
            removed_exchange: Default::default(),
        }
    }

    /// Initialize the stream and its separately owned live session status.
    pub(super) fn initialize_with_status(
        &mut self,
        entry_list: Vec<TimelineEntry>,
        status: Option<super::StatusState>,
    ) -> Result<()> {
        ensure!(self.revision == 0, "timeline stream is already initialized");
        self.entry_list = entry_list;
        self.status = status;
        self.reindex();
        self.revision = 1;
        Ok(())
    }

    /// Borrow the live session status stored alongside the ordered transcript.
    pub(super) fn status(&self) -> Option<&super::StatusState> {
        self.status.as_ref()
    }

    /// Borrow the active declaration comparison derived from live status.
    pub(super) fn active_comparison(
        &self,
    ) -> Option<(&str, &crate::session::phase::ExecutionStatus)> {
        let state = self.status.as_ref()?;
        state
            .active_comparison()
            .map(|execution| (state.id.as_str(), execution))
    }

    /// Return the current session-local timeline revision.
    pub(super) fn revision(&self) -> u64 {
        self.revision
    }

    /// Borrow the current entries in chronological order.
    pub(super) fn entry_list(&self) -> &[TimelineEntry] {
        &self.entry_list
    }

    pub(super) fn entry(&self, id: &str) -> Option<&TimelineEntry> {
        self.entry_position(id).map(|index| &self.entry_list[index])
    }

    /// Resolve the current timeline order of an entry without walking its neighbors.
    pub(super) fn entry_position(&self, id: &str) -> Option<usize> {
        self.entry_index.get(id).copied()
    }

    fn exchange_position(&self, id: &str) -> Option<usize> {
        self.entry_position(id)
            .filter(|&index| self.entry_list[index].exchange().is_some())
    }

    pub(super) fn latest_root_exchange(&self) -> Option<&crate::session::Exchange> {
        self.root_exchanges().next_back().map(Arc::as_ref)
    }

    pub(super) fn latest_executed_root_exchange(&self) -> Option<&crate::session::Exchange> {
        self.root_exchanges()
            .rev()
            .find(|exchange| !exchange.turn.is_empty())
            .map(Arc::as_ref)
    }

    /// Borrow an unfinished exchange by ID.
    pub(super) fn live_exchange(&self, id: &str) -> Option<&Arc<Exchange>> {
        let TimelineEntry::Exchange { exchange, .. } = self.entry(id)? else {
            return None;
        };
        (exchange.id == id && !exchange.is_finished()).then_some(exchange)
    }

    /// Borrow a record by its session exchange ID.
    pub(super) fn exchange(&self, id: &str) -> Option<&crate::session::Exchange> {
        self.entry(id)?.exchange().filter(|exchange| exchange.id == id)
    }

    pub(super) fn root_exchanges(
        &self,
    ) -> impl DoubleEndedIterator<Item = &Arc<Exchange>> {
        self.root_exchanges
            .iter()
            .map(|&index| match &self.entry_list[index] {
                TimelineEntry::Exchange { exchange, .. } => exchange,
                _ => unreachable!("indexed root exchange"),
            })
    }

    /// Keep the newest exchange and the two preceding exchanges that admitted final prose.
    pub(super) fn recent_response_exchanges(&self) -> Vec<String> {
        let Some(&latest) = self.root_exchanges.last() else {
            return Vec::new();
        };
        std::iter::once(latest)
            .chain(self.root_responses.range(..latest).rev().take(2).copied())
            .map(|index| self.entry_list[index].id())
            .collect()
    }

    fn refresh_response_membership(&mut self, index: usize) {
        if self.entry_list[index].exchange().is_some_and(Exchange::has_final_assistant) {
            self.root_responses.insert(index);
        } else {
            self.root_responses.remove(&index);
        }
    }

    pub(super) fn selected_child(&self, child: &forge_transcript::agent::SelectedChild) -> Option<&Agent> {
        self.live_child(&child.parent_id, &child.key).or(self.saved_child.as_deref())
    }

    /// Look up one live child by its delegating exchange and history key.
    pub(super) fn live_child(
        &self,
        exchange_id: &forge_provider_api::ExchangeId,
        key: &ChildHistoryKey,
    ) -> Option<&crate::session::agents::Agent> {
        self.live_children
            .get(key)
            .map(Arc::as_ref)
            .filter(|agent| &agent.parent_scope().exchange_id == exchange_id)
    }

    /// Collect sorted summaries for one delegating root exchange.
    fn summaries_for_exchange(
        &self,
        exchange_id: &str,
    ) -> Vec<ChildSummary> {
        let mut summaries = self
            .live_children
            .values()
            .filter(|agent| agent.parent_scope().exchange_id.as_str() == exchange_id)
            .map(|agent| agent.summary())
            .collect::<Vec<_>>();
        summaries
            .sort_by(|left, right| (left.started, &left.key).cmp(&(right.started, &right.key)));
        summaries
    }

    /// Borrow the records for one render without transferring ownership.
    pub(super) fn view(
        &self,
        heading_display: forge_transcript::heading::HeadingDisplay,
        now_ms: i64,
    ) -> TimelineView<'_> {
        let comparison = self.active_comparison().map(|(id, execution)| {
            forge_transcript::render::EntrySource::Comparison {
                id,
                execution_id: &execution.id,
                progress: execution.progress.as_deref().expect("active comparison"),
            }
        });
        TimelineView {
            session_id: &self.session_id,
            revision: self.revision(),
            entries: &self.entry_list,
            positions: &self.entry_index,
            comparison,
            heading_display,
            now_ms,
        }
    }

    /// Apply committed workflow notices to the attached exchanges and session status.
    pub(super) fn reconcile_task_notices(
        &mut self,
        mut by_exchange: HashMap<String, TaskNoticeGroup>,
        standalone: Vec<super::SessionEventRecord>,
        status: crate::session::phase::SessionPhase,
        checks: Option<crate::session::checks::CheckStatus>,
        status_thoughts: bool,
        document_changed: bool,
    ) -> Result<EntryEdits> {
        let mut entries: Vec<_> = self
            .entry_list
            .iter()
            .filter(|entry| {
                !matches!(
                    entry,
                    TimelineEntry::SessionEvent {
                        event: super::SessionEventRecord {
                            detail: super::SessionEventKind::TaskFinished {
                                outcome: crate::session::tasks::TaskOutcome {
                                    state: crate::session::tasks::TaskOutcomeState::Cancelled,
                                    ..
                                }
                            },
                            ..
                        },
                        ..
                    }
                )
            })
            .cloned()
            .collect();
        entries.extend(standalone.into_iter().map(|event| TimelineEntry::SessionEvent {
            id: event.id.clone(),
            created_at_ms: event.created_at_ms,
            event,
        }));
        let terminal_prefix = format!("{}:terminal:", self.session_id);
        for entry in &mut entries {
            let Some(current) = entry.exchange().filter(|exchange| !exchange.is_finished()) else {
                continue;
            };
            let notices = by_exchange.remove(&current.id).unwrap_or_default();
            refresh_exchange_task_notices(entry, notices, &terminal_prefix)?;
        }
        entries.sort_by(|left, right| left.order_key().cmp(&right.order_key()));
        let agents = super::running_agents(
            self.live_children.values().map(Arc::as_ref),
            status_thoughts,
        );
        let next_status = super::StatusState {
            id: format!("{}:status", self.session_id),
            status,
            status_thoughts,
            agents,
            checks,
        };
        self.reconcile_entries(entries, Some(next_status), document_changed)
    }

    /// Apply committed task notices to addressed completed exchanges still on the live timeline.
    pub(super) fn refresh_settled_task_notices(
        &mut self,
        live_notices: Vec<(&str, Vec<super::SessionEventRecord>)>,
        indexed_changed: bool,
    ) -> Result<EntryEdits> {
        let terminal_prefix = format!("{}:terminal:", self.session_id);
        let mut operation = Vec::new();
        for (id, notices) in live_notices {
            let Some(index) = self.entry_position(id) else {
                continue;
            };
            let Some(exchange) = self.entry_list[index].exchange_mut() else {
                continue;
            };
            ensure!(
                exchange.is_finished(),
                "task notice refresh belongs to a settled exchange"
            );
            let tail = super::TimelinePlacement::exchange(exchange);
            let mut notices = notices
                .into_iter()
                .filter(|event| {
                    !matches!(event.detail, super::SessionEventKind::TaskStarted { .. })
                })
                .map(|mut event| {
                    event.placement = tail.clone();
                    (event.id.clone(), event)
                })
                .collect::<HashMap<_, _>>();
            let previous_len = exchange.node_list.len();
            exchange.node_list.retain(|node| {
                let crate::session::ExchangeNode::TimelineEvent { event } = node else {
                    return true;
                };
                if let Some(updated) = notices.get_mut(event.id()) {
                    updated.placement = event.placement().clone();
                    return true;
                }
                !event.id().starts_with(&terminal_prefix)
            });
            let removed = previous_len != exchange.node_list.len();
            if removed {
                exchange.reanchor_content();
            }
            if removed || !notices.is_empty() {
                super::events::insert_session_events(
                    exchange,
                    notices.into_values().map(super::events::session_event),
                )?;
                operation.push(self.replace_entry(index, EntryChange::Full));
            }
        }
        if indexed_changed || !operation.is_empty() {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
        }
        Ok(self.entry_edits(operation, None, indexed_changed))
    }

    /// Emit summary and status changes for an updated child without replacing its parent exchange.
    pub(super) fn publish_child(
        &mut self,
        key: &ChildHistoryKey,
        force_revision: bool,
    ) -> Result<EntryEdits> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let record = self
            .live_children
            .get(key)
            .context("native child record missing")?;
        let parent_id = record.parent_scope().exchange_id.as_str();
        let summary = record.summary();
        let mut operation = Vec::new();
        if let Some(parent_index) = self.exchange_position(parent_id)
            && let TimelineEntry::Exchange {
                agent_summaries, ..
            } = &mut self.entry_list[parent_index]
        {
            let mut activity_changed = !summary.profile_pending;
            let changed = match agent_summaries
                .iter_mut()
                .find(|existing| existing.key == summary.key)
            {
                Some(existing) if *existing == summary => false,
                Some(existing) => {
                    let started_changed = existing.started != summary.started;
                    activity_changed = existing.profile_pending != summary.profile_pending
                        || (!summary.profile_pending
                            && (started_changed
                                || existing.name != summary.name
                                || existing.profile != summary.profile
                                || existing.model != summary.model));
                    *existing = summary;
                    if started_changed {
                        agent_summaries.sort_by(|left, right| {
                            (left.started, &left.key).cmp(&(right.started, &right.key))
                        });
                    }
                    true
                }
                None => {
                    agent_summaries.push(summary);
                    agent_summaries.sort_by(|left, right| {
                        (left.started, &left.key).cmp(&(right.started, &right.key))
                    });
                    true
                }
            };
            if changed {
                operation.push(TimelineOperation::AgentSummaries {
                    activity_changed,
                    exchange_id: record.parent_scope().exchange_id.clone(),
                });
            }
        }
        let mut status_update = None;
        if let Some(status_thoughts) = self.status.as_ref().map(|state| state.status_thoughts) {
            let fresh = super::running_agents(
                self.live_children.values().map(Arc::as_ref),
                status_thoughts,
            );
            if let Some(state) = self.status.as_mut()
                && state.agents != fresh
            {
                state.agents = fresh;
                status_update = Some(StatusNotification::from(&*state));
            }
        }
        Ok(self.entry_edits(operation, status_update, force_revision))
    }

    pub(super) fn document_change(&mut self, changed: bool) -> Result<EntryEdits> {
        if changed {
            ensure!(
                self.revision < forge_buffer::MAX_COUNTER,
                "timeline revision exhausted"
            );
        }
        Ok(self.entry_edits(Vec::new(), None, changed))
    }

    pub(super) fn update_live_with_questions(
        &mut self,
        interaction: Option<&mut Arc<Exchange>>,
        status: crate::session::phase::SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::session::questions::QuestionRows>,
    ) -> Result<EntryEdits> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let mut operation = Vec::new();
        if let Some(interaction) = interaction {
            if let Some(index) = self.exchange_position(&interaction.id) {
                if replace_exchange(&mut self.entry_list[index], interaction, questions)?
                {
                    self.refresh_response_membership(index);
                    operation.push(self.replace_entry(index, EntryChange::Full));
                }
            } else {
                if let Some(questions) = questions {
                    questions.apply_shared(interaction);
                }
                let agent_summaries = self.summaries_for_exchange(&interaction.id);
                let entry = TimelineEntry::Exchange {
                    id: interaction.id.clone(),
                    created_at_ms: interaction.created_at_ms,
                    exchange: Arc::clone(interaction),
                    agent_summaries,
                };
                let insertion = self.insertion_index(&entry);
                self.upsert(entry, insertion, &mut operation);
            }
        }
        let status = self.refresh_status(status, status_thoughts);
        Ok(self.patch(operation, status))
    }

    fn refresh_status(
        &mut self,
        status: crate::session::phase::SessionPhase,
        status_thoughts: bool,
    ) -> Option<StatusNotification> {
        if self.has_live_status(status_thoughts) {
            return self.update_live_status(&status);
        }
        let next_status = super::StatusState {
            id: format!("{}:status", self.session_id),
            checks: self.status.take().and_then(|state| state.checks),
            agents: super::running_agents(
                self.live_children.values().map(Arc::as_ref),
                status_thoughts,
            ),
            status_thoughts,
            status,
        };
        let notification = StatusNotification::from(&next_status);
        self.status = Some(next_status);
        Some(notification)
    }

    fn replace_entry(&self, index: usize, change: EntryChange) -> TimelineOperation {
        let mut entry = TranscriptEntryUpdate::from(&self.entry_list[index]);
        entry.change = change;
        TimelineOperation::Replace { index, entry }
    }

    fn insertion_index(&self, entry: &TimelineEntry) -> usize {
        let entries = self.entry_list.as_slice();
        let key = entry.order_key();
        if entries.last().is_none_or(|last| last.order_key() <= key) {
            return entries.len();
        }
        entries.partition_point(|current| current.order_key() <= key)
    }

    fn upsert(
        &mut self,
        entry: TimelineEntry,
        insertion: usize,
        operation: &mut Vec<TimelineOperation>,
    ) {
        if let Some(index) = self.entry_index.get(entry.id_ref()).copied() {
            if self.entry_list[index] != entry {
                let publication = (&entry).into();
                self.entry_list[index] = entry;
                operation.push(TimelineOperation::Replace {
                    index,
                    entry: publication,
                });
                self.refresh_response_membership(index);
            }
        } else {
            let publication = (&entry).into();
            self.entry_list.insert(insertion, entry);
            operation.push(TimelineOperation::Insert {
                index: insertion,
                entry: publication,
            });
            let shifted = self.root_exchanges.split_off(&insertion);
            self.root_exchanges
                .extend(shifted.into_iter().map(|index| index + 1));
            let shifted = self.root_responses.split_off(&insertion);
            self.root_responses
                .extend(shifted.into_iter().map(|index| index + 1));
            if matches!(self.entry_list[insertion], TimelineEntry::Exchange { .. }) {
                self.root_exchanges.insert(insertion);
            }
            for (offset, entry) in self.entry_list[insertion..].iter().enumerate() {
                let index = insertion + offset;
                self.entry_index.insert(entry.id(), index);
            }
            self.refresh_response_membership(insertion);
        }
    }

    fn reindex(&mut self) {
        self.entry_index = self
            .entry_list
            .iter()
            .enumerate()
            .map(|(index, entry)| (entry.id(), index))
            .collect();
        self.root_exchanges.clear();
        self.root_responses.clear();
        for (index, entry) in self.entry_list.iter().enumerate() {
            if entry.exchange().is_some() {
                self.root_exchanges.insert(index);
            }
        }
        for index in 0..self.entry_list.len() {
            self.refresh_response_membership(index);
        }
    }

    pub(super) fn update_check_activity(
        &mut self,
        run: &crate::session::checks::CheckRun,
        activity: Option<crate::session::checks::CheckStatus>,
        indexed_exchange: bool,
    ) -> Result<EntryEdits> {
        ensure!(
            run.placement.session_id() == self.session_id,
            "check event crosses timeline sessions"
        );
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        let mut operation = Vec::new();
        if run.state != crate::session::checks::CheckState::Running {
            if let Some(exchange_id) = run.placement.exchange_id() {
                if let Some(index) = self.exchange_position(exchange_id) {
                    if let Some(exchange) = self.entry_list[index].exchange_mut()
                        && exchange.record_check(run.clone())?
                    {
                        operation.push(self.replace_entry(index, EntryChange::Content));
                    }
                } else if !indexed_exchange && !self.removed_exchange.contains(exchange_id) {
                    crate::error::bail!(
                        "check event's exchange is absent from the timeline: {}",
                        run.id
                    );
                }
            } else {
                let entry = TimelineEntry::Checks {
                    id: run.id.clone(),

                    created_at_ms: run.started_at_ms,
                    run: (run.clone()).into(),
                };
                let insertion = self.insertion_index(&entry);
                self.upsert(entry, insertion, &mut operation);
            }
        }
        let status_update = self.append_check_status(activity);
        Ok(self.patch(operation, status_update))
    }

    fn append_check_status(
        &mut self,
        activity: Option<crate::session::checks::CheckStatus>,
    ) -> Option<StatusNotification> {
        if self.status.is_none() && activity.is_none() {
            return None;
        }
        let mut next = self
            .status
            .clone()
            .unwrap_or_else(|| super::StatusState::idle(&self.session_id, true));
        if let Some(run) = activity
            .as_ref()
            .and_then(crate::session::checks::CheckStatus::first_running)
            && let crate::session::phase::SessionPhase::Working {
                activity:
                    phase_activity @ (crate::session::phase::WorkflowActivity::Checking
                    | crate::session::phase::WorkflowActivity::ChecksStarting),
                duration_ms,
                started_at_ms,
                ..
            } = &mut next.status
        {
            *phase_activity = crate::session::phase::WorkflowActivity::Checking;
            *duration_ms = run.duration_ms;
            *started_at_ms = run.started_at_ms;
        }
        next.checks = activity;
        self.retain_check_progress(&mut next);
        if self.status.as_ref() != Some(&next) {
            let notification = StatusNotification::from(&next);
            self.status = Some(next);
            Some(notification)
        } else {
            None
        }
    }

    fn patch(
        &mut self,
        operation: Vec<TimelineOperation>,
        status: Option<StatusNotification>,
    ) -> EntryEdits {
        self.entry_edits(operation, status, false)
    }

    /// Advance the revision once, including edits already made directly to a saved page.
    fn entry_edits(
        &mut self,
        operation: Vec<TimelineOperation>,
        status: Option<StatusNotification>,
        document_changed: bool,
    ) -> EntryEdits {
        let base_revision = self.revision;
        let changed = document_changed || !operation.is_empty() || status.is_some();
        if changed {
            self.revision += 1;
        }
        EntryEdits {
            base_revision,
            operation,
            change: TimelineChange {
                session_id: self.session_id.clone(),
                revision: self.revision,
                status,
                changed,
            },
        }
    }

    /// Keep the last visible check command while its replacement starts.
    fn retain_check_progress(&self, next: &mut super::StatusState) {
        if let Some(current) = &mut next.checks
            && let Some(previous) = self.status.as_ref().and_then(|state| state.checks.as_ref())
        {
            current.retain_progress(previous);
        }
    }

    pub(super) fn reconcile_entries(
        &mut self,
        next_entry_list: Vec<TimelineEntry>,
        mut next_status: Option<super::StatusState>,
        document_changed: bool,
    ) -> Result<EntryEdits> {
        ensure!(
            self.revision < forge_buffer::MAX_COUNTER,
            "timeline revision exhausted"
        );
        if let Some(state) = next_status.as_mut() {
            self.retain_check_progress(state);
        }
        let mut seen = std::collections::HashSet::with_capacity(next_entry_list.len());
        let mut previous_position = Vec::with_capacity(next_entry_list.len());
        let mut pending = vec![false; self.entry_list.len()];
        for entry in &next_entry_list {
            let id = entry.id_ref();
            ensure!(seen.insert(id), "duplicate timeline entry {id}");
            let previous = self.entry_index.get(id).copied();
            if let Some(previous) = previous {
                pending[previous] = true;
            }
            previous_position.push(previous);
        }

        // A retained entry stays in place if it is the first unconsumed source entry.
        // Remove moved and retired entries in descending order before inserting their replacements.
        let mut retained = vec![false; self.entry_list.len()];
        let mut cursor = 0;
        for &previous in previous_position.iter().flatten() {
            while cursor < pending.len() && !pending[cursor] {
                cursor += 1;
            }
            retained[previous] = previous == cursor;
            pending[previous] = false;
        }

        let mut operation = Vec::new();
        for (index, keep) in retained.iter().copied().enumerate().rev() {
            if !keep {
                operation.push(TimelineOperation::Remove {
                    index,
                    id: self.entry_list[index].id(),
                });
            }
        }

        for (index, next_entry) in next_entry_list.iter().enumerate() {
            if let Some(previous) = previous_position[index].filter(|&previous| retained[previous])
            {
                let current = &self.entry_list[previous];
                if current != next_entry {
                    operation.push(TimelineOperation::Replace {
                        index,
                        entry: next_entry.into(),
                    });
                }
            } else {
                operation.push(TimelineOperation::Insert {
                    index,
                    entry: next_entry.into(),
                });
            }
        }

        // Install the recovered runtime state even when the visible revision is unchanged.
        let status_update = if next_status.is_some() && next_status != self.status {
            let notification = next_status.as_ref().map(StatusNotification::from);
            self.status = next_status;
            notification
        } else {
            None
        };
        let previous = std::mem::replace(&mut self.entry_list, next_entry_list);
        if !operation.is_empty() {
            self.reindex();
            for entry in previous {
                if let TimelineEntry::Exchange { id, .. } = entry
                    && self.exchange_position(&id).is_none()
                {
                    self.removed_exchange.insert(id);
                }
            }
        }
        Ok(self.entry_edits(operation, status_update, document_changed))
    }
}

fn refresh_exchange_task_notices(
    entry: &mut TimelineEntry,
    mut notices: TaskNoticeGroup,
    terminal_prefix: &str,
) -> Result<()> {
    use super::events::{insert_session_events, session_event};
    use crate::session::ExchangeNode;

    let TimelineEntry::Exchange { exchange, .. } = entry else { return Ok(()) };
    let mut retired = std::collections::HashSet::new();
    for node in &exchange.node_list {
        let ExchangeNode::TimelineEvent { event } = node else { continue };
        match notices.get(event.id()) {
            Some(incoming) if matches!(
                event.as_ref(), super::TimelineEvent::Session { event } if event.as_ref() == incoming
            ) => {
                notices.remove(event.id());
            }
            None if event.id().starts_with(terminal_prefix) => {
                retired.insert(event.id().to_owned());
            }
            _ => {}
        }
    }
    if notices.is_empty() && retired.is_empty() {
        return Ok(());
    }
    let exchange = Arc::make_mut(exchange);
    if !retired.is_empty() {
        exchange.node_list.retain(|node| {
            !matches!(node, ExchangeNode::TimelineEvent { event } if retired.contains(event.id()))
        });
        exchange.reanchor_content();
    }
    insert_session_events(exchange, notices.into_values().map(session_event))
}

fn replace_exchange(
    entry: &mut TimelineEntry,
    replacement: &mut Arc<Exchange>,
    questions: Option<crate::session::questions::QuestionRows>,
) -> Result<bool> {
    let TimelineEntry::Exchange { exchange, .. } = entry else {
        crate::error::bail!("timeline lost its exchange");
    };
    ensure!(exchange.id == replacement.id, "timeline exchange ID changed");
    if Arc::ptr_eq(exchange, replacement) {
        let Some(questions) = questions else {
            return Ok(false);
        };
        if !questions.apply_shared(replacement) {
            return Ok(false);
        }
        *exchange = Arc::clone(replacement);
        return Ok(true);
    }
    super::events::merge_rows(exchange, Arc::make_mut(replacement), questions)?;
    let changed = exchange != replacement;
    // Equality omits live accounting state, which must still update without a redraw.
    *exchange = Arc::clone(replacement);
    Ok(changed)
}

