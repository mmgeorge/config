//! Keep indexed tool lookup, updates, and settlement with the commentary that stores each tool.

use super::{
    Commentary, CommentarySource, CommentaryTools, EntryPosition, ExchangeEntry, RunningToolPosition,
    ToolCounter, ToolPosition, ToolSettlement, is_question_call,
};
use crate::{
    Exchange,
    error::{Result, ensure},
    tool_duration::{ToolDurationIndex, ToolInterval},
    turn::{ToolCall, ToolStore},
};
use std::collections::HashMap;

impl Exchange {
    /// Borrow the identified tool in its original turn without searching commentary groups.
    pub fn tool(&self, turn_id: &str, item: &forge_provider_api::ItemId) -> Option<&ToolCall> {
        self.tool_store(turn_id, item.as_str())?.get_item(item)
    }

    /// Resolve a rendered call's original execution evidence by its local turn and item.
    pub fn tool_execution(&self, turn_id: &str, item: &str) -> Option<&crate::turn::ToolExecution> {
        self.tool_store(turn_id, item)?.execution(item)
    }

    /// Borrow one durable tool record under its full provider address.
    pub fn tool_history_record(
        &self,
        address: &crate::turn::ToolAddress,
    ) -> Option<(&str, &ToolCall, &crate::turn::ToolExecution)> {
        let turn_id = self.turn_by_address(&address.turn)?.id();
        let item = &address.item_id;
        let store = self.tool_store(turn_id, item.as_str())?;
        Some((
            turn_id,
            store.get_item(item)?,
            store.execution(item.as_str())?,
        ))
    }

    /// Get a tool's original commentary owner and group position.
    pub fn tool_history_location(
        &self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
    ) -> Option<(&str, usize, usize)> {
        let position = self.tool_position(turn_id, item.as_str())?;
        Some((
            self.entry.ordered[&position.entry].id(),
            position.group,
            position.item,
        ))
    }

    /// Resolve the tool and its ordered commentary owner without cloning either.
    pub(crate) fn tool_content(
        &self,
        turn_id: &str,
        item: &str,
    ) -> Option<(&EntryPosition, &ExchangeEntry, (usize, usize), &ToolCall)> {
        let position = self.content_index.tools.get(turn_id)?.get(item)?;
        let entry = self.entry.ordered.get(&position.entry)?;
        let ExchangeEntry::Commentary { commentary } = entry else {
            unreachable!("indexed tool commentary");
        };
        let tool = commentary.tool[position.group].store.get(item)?;
        Some((
            &position.entry,
            entry,
            (position.group, position.item),
            tool,
        ))
    }

    /// Resolve the previous call in this tool's admitted commentary store.
    pub fn tool_predecessor_in_group(
        &self,
        address: &crate::turn::ToolAddress,
    ) -> Option<crate::turn::ToolAddress> {
        let turn_id = self.turn_by_address(&address.turn)?.id();
        let item = address.item_id.as_str();
        let position = self.tool_position(turn_id, item)?.item.checked_sub(1)?;
        let previous = self.tool_store(turn_id, item)?.item_order().get(position)?;
        Some(crate::turn::ToolAddress {
            turn: address.turn.clone(),
            item_id: previous.clone(),
        })
    }

    fn tool_store(&self, turn_id: &str, tool_id: &str) -> Option<&crate::turn::ToolStore> {
        let ToolPosition { entry, group, .. } = self.tool_position(turn_id, tool_id)?;
        let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[&entry] else {
            unreachable!("indexed tool commentary");
        };
        Some(&commentary.tool[group].store)
    }

    /// Settle tools whose turns already ended.
    pub fn settle_tools(&mut self, now_ms: i64) {
        self.settle_running_tools(now_ms, |_, _| {});
    }

    /// Settle active tools under their terminal turns for a checkpoint write.
    pub(crate) fn stage_tool_settlement(&mut self, now_ms: i64) -> ToolSettlement {
        let mut undo = Vec::new();
        self.settle_running_tools(now_ms, |position, previous| undo.push((position, previous)));
        ToolSettlement(undo)
    }

    /// Restore the tool states and their indexed activity after a failed write.
    pub(crate) fn restore_tool_settlement(&mut self, undo: ToolSettlement) {
        for (position, previous) in undo.0.into_iter().rev() {
            self.update_settling_tool(&position, |store, item| {
                store.restore_finish(item, previous);
            });
        }
    }

    fn settle_running_tools(
        &mut self,
        now_ms: i64,
        mut retain: impl FnMut(ToolPosition, crate::turn::ToolFinishUndo),
    ) {
        let now = self.tool_instant(now_ms);
        let finishing: Vec<_> = self
            .content_index
            .running_tools
            .iter()
            .filter_map(|running| {
                let (turn_id, _, _) = self.running_tool_at(&running.position);
                match self.turn_by_id(turn_id)?.state() {
                    crate::turn::TurnState::Finished { outcome } => {
                        Some((running.position.clone(), outcome))
                    }
                    crate::turn::TurnState::Running => None,
                }
            })
            .collect();
        for (position, outcome) in finishing {
            if let Some(previous) = self.update_settling_tool(&position, |store, item| {
                store.stage_finish(item, outcome, now)
            }) {
                retain(position, previous);
            }
        }
    }

    pub fn tools(&self) -> impl Iterator<Item = (&crate::turn::Turn, &ToolCall)> {
        self.tool_groups()
            .flat_map(|tools| {
                let turn = self.turn_by_id(&tools.turn_id);
                tools
                    .store
                    .iter()
                    .filter_map(move |tool| turn.map(|turn| (turn, tool)))
            })
    }

    /// Return the occupied duration of the exchange's tools without revisiting past calls.
    pub fn tool_duration(&self, now_ms: i64) -> Option<u64> {
        self.tool_duration_index()
            .elapsed(self.tool_instant(now_ms))
    }

    pub fn tool_duration_index(&self) -> &ToolDurationIndex {
        &self.content_index.tool_duration
    }

    /// Rebuild tool totals and duration after loading or replacing retained history.
    pub fn rebuild_tool_counter(&mut self) {
        self.content_index.running_tools.clear();
        self.content_index.tool_duration = ToolDurationIndex::default();
        let mut counter = ToolCounter::default();
        for (entry, content) in &self.entry.ordered {
            if let ExchangeEntry::Commentary { commentary } = content {
                for (group, tools) in commentary.tool.iter().enumerate() {
                    for (item, tool) in tools.store.iter().enumerate() {
                        counter.add(ToolCounter::contribution(tool));
                        self.content_index
                            .tool_duration
                            .replace(None, ToolInterval::of(tool));
                        self.content_index
                            .running_tools
                            .extend(RunningToolPosition::for_tool(
                                &ToolPosition {
                                    entry: entry.clone(),
                                    group,
                                    item,
                                },
                                tool,
                            ));
                    }
                }
            }
        }
        self.tool_counter = counter;
    }

    /// Visit only tools with a live execution record and retain their native address.
    pub fn running_tools(
        &self,
    ) -> impl Iterator<Item = (&crate::turn::Turn, &forge_provider_api::ItemId, &ToolCall)> {
        self.content_index
            .running_tools
            .iter()
            .filter_map(|running| {
                let (turn, item, tool) = self.running_tool_at(&running.position);
                Some((self.turn_by_id(turn)?, item, tool))
            })
    }

    /// Describe the newest running tool and the number of other calls still running.
    pub fn running_tool_label(&self) -> Option<String> {
        let running = self.content_index.running_tools.len();
        let (_, _, tool) = self.running_tool_at(&self.content_index.running_tools.last()?.position);
        let title = if tool.title.trim().is_empty() {
            &tool.kind
        } else {
            &tool.title
        };
        Some(if running == 1 {
            title.clone()
        } else {
            format!("{title} (+{})", running - 1)
        })
    }

    fn running_tool_at(
        &self,
        ToolPosition { entry, group, item }: &ToolPosition,
    ) -> (&str, &forge_provider_api::ItemId, &ToolCall) {
        let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[entry] else {
            unreachable!("indexed tool commentary");
        };
        let tools = &commentary.tool[*group];
        let item = &tools.store.item_order()[*item];
        let tool = tools.store.get_item(item).expect("indexed running tool");
        (&tools.turn_id, item, tool)
    }

    pub fn tools_for_turn<'exchange>(
        &'exchange self,
        turn_id: &'exchange str,
    ) -> impl Iterator<Item = &'exchange ToolCall> {
        self.tool_groups()
            .filter(move |tools| tools.turn_id == turn_id)
            .flat_map(|tools| tools.store.iter())
    }

    fn tool_groups(&self) -> impl Iterator<Item = &CommentaryTools> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(commentary),
                _ => None,
            })
            .flat_map(|commentary| &commentary.tool)
    }

    /// Install a validated tool at the newly admitted node's source position.
    pub(crate) fn install_tool(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        prepared: ToolStore,
    ) {
        let anchor = format!("{turn_id}:content:{item}");
        let order = self
            .node_list
            .position(self.content_index.nodes[&anchor])
            .order;
        let commentary_position = self.tool_commentary_position().unwrap_or_else(|| {
            self.insert_entry(
                Some(order),
                ExchangeEntry::Commentary {
                    commentary: Commentary {
                        id: format!("{anchor}:initial"),
                        source: CommentarySource::Initial { anchor },
                        tool: Vec::new(),
                        tool_group_by_turn: HashMap::new(),
                        check: Vec::new(),
                    },
                },
            )
        });
        let contribution =
            ToolCounter::contribution(prepared.get_item(item).expect("prepared admission"));
        let ExchangeEntry::Commentary { commentary } =
            self.entry.ordered.get_mut(&commentary_position).expect("tool commentary")
        else {
            unreachable!("tool owner is commentary");
        };
        let group = if let Some(&group) = commentary.tool_group_by_turn.get(turn_id) {
            commentary.tool[group].store.install(prepared);
            group
        } else {
            let group = commentary.tool.len();
            commentary
                .tool_group_by_turn
                .insert(turn_id.to_owned(), group);
            commentary.tool.push(CommentaryTools {
                turn_id: turn_id.to_owned(),
                store: prepared,
            });
            group
        };
        let store = &commentary.tool[group].store;
        let position = ToolPosition {
            entry: commentary_position,
            group,
            item: store.item_order().len() - 1,
        };
        let tool = store.get_item(item).expect("admitted tool");
        if is_question_call(tool) {
            self.content_index
                .set_question_call(&self.node_list, turn_id, item.as_str(), true);
        }
        self.content_index
            .tools
            .entry(turn_id.to_owned())
            .or_default()
            .insert(item.as_str().to_owned(), position.clone());
        self.content_index
            .running_tools
            .extend(RunningToolPosition::for_tool(&position, tool));
        self.content_index
            .tool_duration
            .replace(None, ToolInterval::of(tool));
        self.tool_counter.add(contribution);
    }

    fn tool_commentary_position(&self) -> Option<EntryPosition> {
        self.content_index.boundaries.last().cloned().filter(|position| {
            matches!(&self.entry.ordered[position], ExchangeEntry::Commentary { commentary } if self.commentary_is_eligible(commentary))
        })
    }

    pub(crate) fn refresh_tool_timing(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        elapsed_ms: u64,
    ) {
        use crate::turn::ToolState;
        let tool = self.tool(turn_id, item).expect("recorded tool");
        let running = tool.state() == ToolState::Running && tool.started_at_ms.is_some();
        if tool.state() != ToolState::Running && tool.started_at_ms.is_none() {
            self.metrics.timing_complete = false;
        }
        self.metrics.block(
            crate::ExchangeMetrics::tool_blocker_id(turn_id, item.as_str()),
            running,
            elapsed_ms,
        );
    }

    /// Admit late native updates only for a positively certified background command.
    pub fn accepts_settled_tool_update(
        &self,
        address: &forge_provider_api::TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
    ) -> bool {
        let Some(turn) = self.turn_by_address(address) else {
            return false;
        };
        let Some(store) = self.tool_store(turn.id(), item_id.as_str()) else {
            return false;
        };
        store.execution(item_id.as_str()).is_some_and(|execution| {
            execution.address == *address
                && store
                    .get_item(item_id)
                    .is_some_and(|tool| execution.accepts_event_after_turn(tool, event))
        })
    }

    /// Check the native lifetime of the addressed tool without inspecting another item.
    pub fn has_running_background_tool(
        &self,
        address: &forge_provider_api::TurnAddress,
        item_id: &forge_provider_api::ItemId,
    ) -> bool {
        self.turn_by_address(address)
            .and_then(|turn| self.tool_store(turn.id(), item_id.as_str()))
            .is_some_and(|store| store.accepts_background_result(address, item_id))
    }

    /// Check whether this exchange still owns a native background terminal.
    pub fn has_running_background_terminals(&self) -> bool {
        self.running_tools()
            .any(|(turn, item, _)| self.has_running_background_tool(turn.provider(), item))
    }

    /// Address native interruption after the latest turn ended with a terminal still running.
    pub fn background_interrupt_scope(&self) -> Option<&forge_provider_api::InvocationScope> {
        self.turn
            .last()
            .filter(|turn| {
                turn.completed_at_ms().is_some() && self.has_running_background_terminals()
            })
            .map(|turn| &turn.provider().scope)
    }

    /// Update an admitted tool and refresh its occupancy indexes.
    pub(crate) fn record_tool_event(
        &mut self,
        turn_id: &str,
        address: &forge_provider_api::TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
    ) -> Result<bool> {
        ensure!(
            self.turn_by_address(address)
                .is_some_and(|turn| turn.id() == turn_id
                    && (turn.state() == crate::turn::TurnState::Running
                        || self.accepts_settled_tool_update(address, item_id, event))),
            "completed turn rejects tool events"
        );
        let tool_id = item_id.as_str();
        let now = self.tool_instant(now_ms);
        if let Some(
            ref position @ ToolPosition {
                ref entry, group, ..
            },
        ) = self.tool_position(turn_id, tool_id)
        {
            let ExchangeEntry::Commentary { commentary } = self
                .entry
                .ordered
                .get_mut(entry)
                .expect("indexed tool owner")
            else {
                unreachable!("indexed tool commentary");
            };
            let store = &mut commentary.tool[group].store;
            if matches!(
                event,
                forge_provider_api::ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::Output(_),
                }
            ) {
                return Ok(store.record_item(address, item_id, event, now)?);
            }
            let previous = store.get_item(item_id).expect("indexed tool");
            let previous_position = RunningToolPosition::for_tool(position, previous);
            let previous_interval = ToolInterval::of(previous);
            let previous_asks = is_question_call(previous);
            let previous = ToolCounter::contribution(previous);
            if !store.record_item(address, item_id, event, now)? {
                return Ok(false);
            }
            let current = store.get_item(item_id).expect("updated tool");
            let current_position = RunningToolPosition::for_tool(position, current);
            let current_interval = ToolInterval::of(current);
            let current_asks = is_question_call(current);
            let current = ToolCounter::contribution(current);
            self.tool_counter.replace(previous, current);
            self.content_index
                .tool_duration
                .replace(previous_interval, current_interval);
            self.replace_running_tool(previous_position, current_position);
            if previous_asks != current_asks {
                self.content_index.set_question_call(
                    &self.node_list,
                    turn_id,
                    tool_id,
                    current_asks,
                );
            }
            return Ok(true);
        }
        crate::error::bail!("tool has no owned commentary")
    }

    pub(crate) fn prepare_turn_tool_finishes(
        &self,
        turn_id: &str,
        outcome: crate::turn::TurnOutcome,
        now_ms: i64,
    ) -> Vec<crate::turn::ToolTurnFinish> {
        let now = self.tool_instant(now_ms);
        self.running_tools_for_turn(turn_id)
            .filter_map(|(tool, execution)| {
                crate::turn::ToolTurnFinish::prepare(tool, execution, outcome, now)
            })
            .collect()
    }

    pub(crate) fn can_apply_turn_tool_finishes(
        &self,
        turn_id: &str,
        outcome: crate::turn::TurnOutcome,
        finishes: &[crate::turn::ToolTurnFinish],
    ) -> bool {
        let mut required = self
            .running_tools_for_turn(turn_id)
            .filter(|(tool, execution)| {
                crate::turn::ToolTurnFinish::is_required(tool, execution, outcome)
            });
        finishes.iter().all(|finish| {
            required
                .next()
                .is_some_and(|(tool, execution)| finish.can_apply(tool, execution))
        }) && required.next().is_none()
    }

    fn running_tools_for_turn<'a>(
        &'a self,
        turn_id: &'a str,
    ) -> impl Iterator<Item = (&'a ToolCall, &'a crate::turn::ToolExecution)> + 'a {
        self.content_index
            .running_tools
            .iter()
            .filter_map(move |running| {
                let (tool_turn, item, tool) = self.running_tool_at(&running.position);
                (tool_turn == turn_id).then(|| {
                    let store = self
                        .tool_store(tool_turn, item.as_str())
                        .expect("indexed owner");
                    (
                        tool,
                        store.execution(item.as_str()).expect("indexed execution"),
                    )
                })
            })
    }

    pub(crate) fn apply_turn_tool_finishes(
        &mut self,
        turn_id: &str,
        finishes: &[crate::turn::ToolTurnFinish],
    ) {
        for finish in finishes {
            let position = self
                .tool_position(turn_id, finish.call.item_id.as_str())
                .expect("prepared terminal tool owner");
            self.update_settling_tool(&position, |store, _| {
                store.apply_turn_finish(finish);
            });
        }
    }

    fn update_settling_tool<T>(
        &mut self,
        position: &ToolPosition,
        update: impl FnOnce(&mut ToolStore, &forge_provider_api::ItemId) -> T,
    ) -> T {
        let ToolPosition { entry, group, item } = position;
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(entry)
            .expect("indexed tool owner")
        else {
            unreachable!("tool owner is commentary");
        };
        let tools = &mut commentary.tool[*group];
        let store = &mut tools.store;
        let item = store.item_order()[*item].clone();
        let previous = store.get_item(&item).expect("indexed tool");
        let previous_running = RunningToolPosition::for_tool(position, previous);
        let previous_interval = ToolInterval::of(previous);
        let previous_counter = ToolCounter::contribution(previous);
        let previous_asks = is_question_call(previous);
        let result = update(store, &item);
        let current = store.get_item(&item).expect("updated tool");
        let current_running = RunningToolPosition::for_tool(position, current);
        self.tool_counter
            .replace(previous_counter, ToolCounter::contribution(current));
        self.content_index
            .tool_duration
            .replace(previous_interval, ToolInterval::of(current));
        let current_asks = is_question_call(current);
        if previous_asks != current_asks {
            self.content_index.set_question_call(
                &self.node_list,
                &tools.turn_id,
                &current.id,
                current_asks,
            );
        }
        self.replace_running_tool(previous_running, current_running);
        result
    }

    fn replace_running_tool(
        &mut self,
        previous: Option<RunningToolPosition>,
        current: Option<RunningToolPosition>,
    ) {
        if previous != current {
            if let Some(previous) = previous {
                self.content_index.running_tools.remove(&previous);
            }
            self.content_index.running_tools.extend(current);
        }
    }

    fn tool_position(&self, turn_id: &str, tool_id: &str) -> Option<ToolPosition> {
        self.content_index.tools.get(turn_id)?.get(tool_id).cloned()
    }
}
