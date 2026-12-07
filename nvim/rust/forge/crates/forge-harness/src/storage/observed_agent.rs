//! Store observed native-child history separately from managed task scheduling.
use crate::provider::ScopeOwner;

use super::SqliteStore;
use crate::agent::{
    ObservedAgent, ObservedAgentError, ObservedAgentHead, ObservedAgentHistory, ObservedAgentKey,
    ObservedNativeEvent, ObservedPendingFileEdit,
};
use crate::provider::events::NativeEventSource;
use crate::provider::{EventScope, ObservedAgentAssociation, TurnAddress};
use anyhow::{Context, Result, ensure};
use forge_provider_api::agent::{AgentEvent, AgentId};
use forge_provider_api::{BindingId, ProviderEvent};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};

mod activity;
mod exchange;
mod host;
mod ledger;
mod message;
mod pending;
mod read;
mod source;
mod start;
mod stream;
mod terminal;
mod thread;
mod tool;
mod turn_header;
mod user;

pub(crate) use user::{UserMessage as ObservedUserMessage, UserSource as ObservedUserSource};

/// Publication resulting from a committed binding-qualified native observation.
pub(crate) enum ObservedAgentCommit {
    Replay,
    Reconcile,
    Content {
        previous: ObservedAgentHead,
        head: ObservedAgentHead,
        change: ObservedAgentContent,
    },
}

/// The single observed child exchange or native item changed by a commit.
pub(crate) enum ObservedAgentContent {
    Heading,
    Thread(crate::agent::ObservedThreadEvent),
    Boundary {
        exchange_id: String,
    },
    Message {
        exchange_id: String,
        elapsed_ms: u64,
        update: crate::exchange::MessageUpdate,
        message: Box<crate::turn::Message>,
    },
    MessageAdmission {
        exchange_id: String,
        elapsed_ms: u64,
        source_predecessor: Option<String>,
        source_count: usize,
        item_count: usize,
        update: crate::exchange::MessageUpdate,
        message: Box<crate::turn::Message>,
    },
    UserMessage(Box<ObservedUserMessage>),
    ToolAdmission {
        exchange_id: String,
        elapsed_ms: u64,
        source_predecessor: Option<String>,
        source_count: usize,
        item_count: usize,
        turn_id: String,
        call: crate::turn::ToolAddress,
        commentary_anchor: Option<String>,
        tool: crate::turn::ToolStore,
    },
    ToolChange {
        exchange_id: String,
        record: Box<crate::exchange::CommittedObservedTool>,
        visible: bool,
        unrelated_diff: bool,
    },
    ToolOutput {
        exchange_id: String,
        elapsed_ms: u64,
        output: crate::exchange::ToolOutputAppend,
    },
    ToolReplacement {
        exchange_id: String,
        elapsed_ms: u64,
        call: crate::turn::ToolAddress,
        previous_bytes: usize,
        previous_digest: String,
        output: crate::turn::ToolOutputText,
    },
    Terminal {
        exchange_id: String,
        terminal: Box<crate::exchange::TerminalTurn>,
        item_count: usize,
        prior_elapsed_ms: u64,
    },
    Read {
        address: crate::provider::TurnAddress,
        edit: super::CommittedReadRows,
    },
    TurnMetadata {
        exchange_id: String,
        edit: Box<crate::turn::TurnMetadataEdit>,
    },
    Usage {
        exchange_id: String,
        elapsed_ms: u64,
        mutation: Box<crate::exchange::UsageMutation>,
    },
    Host {
        history: ObservedHostHistoryEdit,
        effect: Box<ObservedAgentContent>,
    },
    Approval {
        exchange_id: String,
        edit: Box<crate::exchange::CommittedObservedApproval>,
    },
    Retry {
        exchange_id: String,
        address: TurnAddress,
        previous: Option<crate::provider::retry::ProviderRetry>,
        retry: Option<crate::provider::retry::ProviderRetry>,
        elapsed_ms: u64,
    },
    FileChanges {
        exchange_id: String,
        prior_count: usize,
        changes: Vec<crate::tools::lsp::HostFileChange>,
    },
    Elapsed {
        exchange_id: String,
        elapsed_ms: u64,
    },
    Exchange(Box<crate::exchange::Exchange>),
}

pub(crate) enum ObservedHostHistoryEdit {
    Pending(Vec<ObservedPendingFileEdit>),
    Policy {
        ordinal: usize,
        event: Box<crate::agent::ObservedHostEvent>,
    },
}

impl ObservedHostHistoryEdit {
    /// Report a pending change that alters the child's visible file records.
    pub(crate) fn pending_files_changed(&self) -> bool {
        matches!(self, Self::Pending(edits) if edits.iter().any(|edit|
            matches!(edit, ObservedPendingFileEdit::Append(_) | ObservedPendingFileEdit::Commit(_))))
    }

    /// Check the predecessors of the addressed changes against the retained child.
    pub(crate) fn can_project(&self, agent: &ObservedAgent) -> bool {
        match self {
            Self::Pending(edits) => edits.iter().all(|edit| edit.can_project(agent)),
            Self::Policy { ordinal, .. } => agent.host_event_count() == *ordinal,
        }
    }

    /// Apply the accepted history change after its exchange edit projects.
    pub(crate) fn project(self, agent: &mut ObservedAgent) {
        match self {
            Self::Pending(edits) => {
                for edit in edits {
                    edit.project(agent);
                }
            }
            Self::Policy { event, .. } => agent.project_host_event(*event),
        }
    }
}

#[derive(Clone, Copy)]
enum HostObservation<'event> {
    Policy(&'event crate::provider::HostEvent),
    Files(&'event crate::tools::lsp::HostFileChange),
}

impl SqliteStore {
    /// Persist a registry-proven summary without creating managed agent/task records.
    pub(crate) fn observe_native_agent(
        &mut self,
        association: &ObservedAgentAssociation,
        source: &NativeEventSource,
        event: &AgentEvent,
        now_ms: i64,
    ) -> Result<ObservedAgentCommit> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let PreparedHead {
            mut head,
            previous,
            stored,
            availability_changed,
        } = prepare_head(&transaction, association, now_ms)?;
        if !head.observe_agent(association, source, event, now_ms)? {
            transaction.commit()?;
            return Ok(if availability_changed {
                ObservedAgentCommit::Reconcile
            } else {
                ObservedAgentCommit::Replay
            });
        }
        let structural = ancestry_changed(&previous, &head, stored.is_some());
        if structural {
            validate_hierarchy(&transaction, &head)?;
        }
        write_head(&transaction, &head, stored.as_deref())?;
        transaction.commit()?;
        Ok(if structural || availability_changed {
            ObservedAgentCommit::Reconcile
        } else {
            ObservedAgentCommit::Content {
                previous,
                head,
                change: ObservedAgentContent::Heading,
            }
        })
    }

    /// Commit one native observation and its exact replay boundary in the same transaction.
    pub(crate) fn observe_addressed_native_agent_event(
        &mut self,
        association: &ObservedAgentAssociation,
        source: &NativeEventSource,
        scope: &EventScope,
        event: &ProviderEvent,
        now_ms: i64,
    ) -> Result<ObservedAgentCommit> {
        self.observe_addressed_native_agent_event_with_usage(
            association,
            source,
            scope,
            event,
            now_ms,
            None,
        )
    }

    pub(crate) fn observe_addressed_native_agent_event_with_usage(
        &mut self,
        association: &ObservedAgentAssociation,
        source: &NativeEventSource,
        scope: &EventScope,
        event: &ProviderEvent,
        now_ms: i64,
        prepared_usage: Option<crate::exchange::RetainedUsage>,
    ) -> Result<ObservedAgentCommit> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let PreparedHead {
            mut head,
            previous,
            stored,
            availability_changed,
        } = prepare_head(&transaction, association, now_ms)?;
        let existed = stored.is_some();
        let accepted = head.admit_native_event(association, source, scope, event, now_ms)?;
        if matches!(accepted, ObservedNativeEvent::Replay) {
            transaction.commit()?;
            return Ok(if availability_changed {
                ObservedAgentCommit::Reconcile
            } else {
                ObservedAgentCommit::Replay
            });
        }
        let ancestry_changed = ancestry_changed(&previous, &head, existed);
        if ancestry_changed {
            validate_hierarchy(&transaction, &head)?;
        }
        if !existed {
            write_head(&transaction, &head, None)?;
        }
        let change = match accepted {
            ObservedNativeEvent::Thread(event) => {
                thread::append(&transaction, head.key(), &event)?;
                Some(ObservedAgentContent::Thread(event))
            }
            ObservedNativeEvent::Turn(target) => {
                let owner = exchange::owner(&transaction, head.key(), &target.id, &target.address)?;
                let incremental = match &owner {
                    Some(owner) => apply_addressed_turn_event(
                        &transaction,
                        head.key(),
                        owner,
                        &target.address,
                        event,
                        now_ms,
                        prepared_usage,
                    )?,
                    None => None,
                };
                if let Some(change) = incremental {
                    Some(change)
                } else {
                    let pending =
                        pending::load(&transaction, head.key(), Some(&target.address.scope))?;
                    let mut exchange = match &owner {
                        Some(_) => exchange::load(&transaction, head.key(), &target.id)?,
                        None => target.admit(
                            exchange::next_ordinal(&transaction, head.key())?,
                            &head,
                            &host::load_events(
                                &transaction,
                                head.key(),
                                Some(&target.address.scope),
                            )?,
                            event,
                        )?,
                    };
                    let (changed, committed) =
                        target.reduce(&mut exchange, pending, event, now_ms)?;
                    if changed || owner.is_none() {
                        let items = match event {
                            ProviderEvent::Item { item_id, .. } => exchange::Items::One(item_id),
                            ProviderEvent::Turn {
                                event: forge_provider_api::TurnEvent::Completed(_),
                                ..
                            } => exchange::Items::All,
                            _ => exchange::Items::Unchanged,
                        };
                        exchange::write(&transaction, head.key(), &exchange, items)?;
                    }
                    let edits = committed
                        .into_iter()
                        .map(|effect| pending::remove(&transaction, head.key(), effect))
                        .collect::<Result<Vec<_>>>()?;
                    if !edits.is_empty() {
                        pending::advance(&transaction, &mut head)?;
                    }
                    owner.is_some().then(|| {
                        let effect = if changed {
                            ObservedAgentContent::Exchange(Box::new(exchange))
                        } else {
                            ObservedAgentContent::Boundary {
                                exchange_id: exchange.id,
                            }
                        };
                        if !edits.is_empty() {
                            ObservedAgentContent::Host {
                                history: ObservedHostHistoryEdit::Pending(edits),
                                effect: Box::new(effect),
                            }
                        } else {
                            effect
                        }
                    })
                }
            }
            ObservedNativeEvent::Replay => unreachable!("handled native sequence replay"),
        };
        if existed {
            write_head(&transaction, &head, stored.as_deref())?;
        }
        transaction.commit()?;
        Ok(match change {
            Some(change) if !ancestry_changed && !availability_changed => {
                ObservedAgentCommit::Content {
                    previous,
                    head,
                    change,
                }
            }
            _ => ObservedAgentCommit::Reconcile,
        })
    }

    /// Persist host policy and waiting state for the exact registered native child.
    pub(crate) fn observe_native_agent_host_event(
        &mut self,
        association: &ObservedAgentAssociation,
        scope: &EventScope,
        event: &crate::provider::HostEvent,
        now_ms: i64,
    ) -> Result<ObservedAgentCommit> {
        self.commit_host_observation(association, scope, HostObservation::Policy(event), now_ms)
    }

    /// Persist committed native-child host mutations independently of provider-native item snapshots.
    pub(crate) fn observe_native_agent_file_change(
        &mut self,
        association: &ObservedAgentAssociation,
        effect: &crate::tools::lsp::HostFileChange,
        now_ms: i64,
    ) -> Result<ObservedAgentCommit> {
        self.commit_host_observation(
            association,
            &EventScope::Invocation {
                invocation: effect.scope.clone(),
            },
            HostObservation::Files(effect),
            now_ms,
        )
    }

    fn commit_host_observation(
        &mut self,
        association: &ObservedAgentAssociation,
        scope: &EventScope,
        observation: HostObservation<'_>,
        now_ms: i64,
    ) -> Result<ObservedAgentCommit> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let PreparedHead {
            mut head,
            previous,
            stored,
            availability_changed,
        } = prepare_head(&transaction, association, now_ms)?;
        head.admit_host_scope(association, scope, now_ms)?;
        let structural = ancestry_changed(&previous, &head, stored.is_some());
        if structural {
            validate_hierarchy(&transaction, &head)?;
        }
        let owner = if let Some(invocation) = scope.invocation() {
            let address = TurnAddress {
                scope: invocation.clone(),
                thread_id: invocation.owner().thread_id(),
                turn_id: invocation.turn_id()?,
            };
            let id = head.exchange_id(&address.turn_id);
            if let Some(owner) = exchange::owner(&transaction, head.key(), &id, &address)? {
                Some((owner, address))
            } else {
                let occupied: bool = transaction.query_row(
                    "SELECT EXISTS(SELECT 1 FROM observed_exchange_record WHERE id=?1)",
                    [&id],
                    |row| row.get(0),
                )?;
                if occupied {
                    return Err(ObservedAgentError::Ownership.into());
                }
                None
            }
        } else {
            None
        };
        write_head(&transaction, &head, stored.as_deref())?;
        let (history, change) = match observation {
            HostObservation::Policy(event) => {
                let change = if let Some((owner, address)) = &owner {
                    host::policy(&transaction, owner, address, scope, event, now_ms)?
                } else {
                    ObservedAgentContent::Heading
                };
                let event = crate::agent::ObservedHostEvent {
                    scope: scope.clone(),
                    event: event.clone(),
                    observed_at_ms: now_ms,
                };
                let ordinal = host::append_event(&transaction, head.key(), &event)?;
                (
                    ObservedHostHistoryEdit::Policy {
                        ordinal,
                        event: Box::new(event),
                    },
                    change,
                )
            }
            HostObservation::Files(effect) => {
                let previous = pending::predecessor(&transaction, head.key(), effect)?;
                let admitted = previous
                    .as_ref()
                    .filter(|retained| retained.native_item_id.is_some())
                    .unwrap_or(effect);
                let (edit, change) = if let Some((owner, _)) = &owner
                    && host::admits_file(&transaction, owner, admitted)?
                {
                    let change = host::file(&transaction, owner, admitted)?;
                    let edit = previous
                        .map(|effect| pending::remove(&transaction, head.key(), effect))
                        .transpose()?;
                    (edit, change)
                } else {
                    let edit = pending::retain(&transaction, head.key(), previous, effect)?;
                    (edit, ObservedAgentContent::Heading)
                };
                if edit.is_some() {
                    pending::advance(&transaction, &mut head)?;
                }
                (
                    ObservedHostHistoryEdit::Pending(edit.into_iter().collect()),
                    change,
                )
            }
        };
        transaction.commit()?;
        Ok(if structural || availability_changed {
            ObservedAgentCommit::Reconcile
        } else {
            ObservedAgentCommit::Content {
                previous,
                head,
                change: ObservedAgentContent::Host {
                    history,
                    effect: Box::new(change),
                },
            }
        })
    }

    /// End observation for one original binding without replacing native outcomes.
    pub(crate) fn mark_observed_binding_unavailable(
        &mut self,
        binding: &BindingId,
    ) -> Result<Vec<ObservedAgent>> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        transaction.execute(
            "INSERT OR IGNORE INTO observed_binding_unavailable(binding_id) VALUES(?1)",
            [binding.as_str()],
        )?;
        let mut records = select(
            &transaction,
            "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record WHERE binding_id=?1 ORDER BY rowid",
            [binding.as_str()],
        )?;
        for record in &mut records {
            if record.mark_unavailable() {
                write(&transaction, record, exchange::Items::Unchanged)?;
            }
        }
        transaction.commit()?;
        Ok(records)
    }

    /// End observation for one child whose later native evidence the host could not place, and
    /// leave its siblings on the same binding observed.
    pub(crate) fn mark_observed_agent_unavailable(
        &mut self,
        binding: &BindingId,
        agent: &AgentId,
    ) -> Result<Option<ObservedAgent>> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(mut record) = load(&transaction, binding, agent)? else {
            return Ok(None);
        };
        if record.mark_unavailable() {
            write(&transaction, &record, exchange::Items::Unchanged)?;
        }
        transaction.commit()?;
        Ok(Some(record))
    }

    /// End one live child whose delegating exchange the user cancelled, and report whether its
    /// stored state changed.
    pub(crate) fn interrupt_observed_agent(
        &mut self,
        binding: &BindingId,
        agent: &AgentId,
        now_ms: i64,
    ) -> Result<bool> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(record) = load(&transaction, binding, agent)? else {
            return Ok(false);
        };
        let interrupted = record.interrupt_for_cancelled_parent(now_ms)?;
        if let Some(record) = &interrupted {
            write(&transaction, record, exchange::Items::All)?;
        }
        transaction.commit()?;
        Ok(interrupted.is_some())
    }

    /// Load observed children in first-association order for one retained host session.
    pub(crate) fn list_observed_agents(&self, session_id: &str) -> Result<Vec<ObservedAgent>> {
        if self.uses_event_history() {
            return Ok(Vec::new());
        }
        self.read_snapshot(|| select(
            &self.connection,
            "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record WHERE session_id=?1 ORDER BY rowid",
            [session_id],
        ))
    }

    /// Resolve observed identities without loading any native exchanges or host effects.
    pub(crate) fn list_observed_agent_heads(
        &self,
        session_id: &str,
    ) -> Result<Vec<ObservedAgentHead>> {
        if self.uses_event_history() {
            return Ok(Vec::new());
        }
        select_heads(&self.connection,
            "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record WHERE session_id=?1 ORDER BY rowid",
            [session_id],
        ).map(|rows| rows.into_iter().map(|(head, _)| head).collect())
    }
}

fn apply_addressed_turn_event(
    connection: &Connection,
    key: &ObservedAgentKey,
    owner: &exchange::TurnOwner,
    address: &crate::provider::TurnAddress,
    event: &ProviderEvent,
    now_ms: i64,
    prepared_usage: Option<crate::exchange::RetainedUsage>,
) -> Result<Option<ObservedAgentContent>> {
    use forge_provider_api::{
        ItemCompletion, ItemEvent, MessageItemEvent, ToolItemEvent, TurnEvent,
    };
    match event {
        ProviderEvent::Turn {
            event: TurnEvent::Completed(_),
            ..
        } => terminal::apply(connection, owner, address, event, now_ms),
        ProviderEvent::Turn {
            event: TurnEvent::InstructionRead(_),
            ..
        } => read::apply(connection, owner, address, event, now_ms),
        ProviderEvent::Turn {
            event:
                TurnEvent::Started(_)
                | TurnEvent::ModelResolved(_)
                | TurnEvent::Error { .. }
                | TurnEvent::ChecklistUpdated(_)
                | TurnEvent::Usage(_),
            ..
        } => turn_header::apply(connection, owner, address, event, now_ms, prepared_usage),
        ProviderEvent::Item {
            event: ItemEvent::Started(_),
            ..
        } => start::apply(connection, key, owner, address, event, now_ms),
        ProviderEvent::Item {
            event:
                ItemEvent::Message {
                    event: MessageItemEvent::Delta(_),
                }
                | ItemEvent::Tool {
                    event: ToolItemEvent::Output(_),
                },
            ..
        } => stream::apply(connection, owner, address, event, now_ms),
        ProviderEvent::Item {
            event:
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(_),
                }
                | ItemEvent::Completed(
                    ItemCompletion::UserMessage(_)
                    | ItemCompletion::AgentMessage(_)
                    | ItemCompletion::Reasoning(_),
                ),
            ..
        } => message::apply(connection, owner, address, event, now_ms),
        ProviderEvent::Item {
            event: ItemEvent::Tool { .. } | ItemEvent::Completed(_),
            ..
        } => tool::apply(connection, owner, address, event, now_ms),
        _ => Ok(None),
    }
}

/// Decode one record through both its checked domain and immutable SQL ownership columns.
fn select(
    connection: &Connection,
    query: &str,
    parameters: impl rusqlite::Params,
) -> Result<Vec<ObservedAgent>> {
    select_heads(connection, query, parameters)?
        .into_iter()
        .map(|(head, _)| {
            let exchanges = exchange::list(connection, head.key())?;
            let mut history = ObservedAgentHistory::default();
            history.pending_file_changes = pending::load(connection, head.key(), None)?;
            thread::hydrate(connection, head.key(), &mut history)?;
            for event in host::load_events(connection, head.key(), None)? {
                history.push_host_event(event);
            }
            Ok(ObservedAgent::from_parts(head, exchanges, history)?)
        })
        .collect()
}

fn select_heads(
    connection: &Connection,
    query: &str,
    parameters: impl rusqlite::Params,
) -> Result<Vec<(ObservedAgentHead, String)>> {
    let mut statement = connection.prepare(query)?;
    let rows = statement
        .query_map(parameters, |row| {
            Ok((
                row.get::<_, String>(0)?,
                row.get::<_, String>(1)?,
                row.get::<_, String>(2)?,
                row.get::<_, String>(3)?,
                read_count::<u64>(row, 4)?,
            ))
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    rows.into_iter()
        .map(|(binding, agent, session, payload, pending_revision)| {
            let mut record: ObservedAgentHead =
                super::decode(&payload).context("decode observed native child")?;
            record.set_pending_file_revision(pending_revision);
            record.validate()?;
            anyhow::ensure!(
                record.key().binding_id().as_str() == binding
                    && record.key().agent_id().as_str() == agent
                    && record.parent_scope().owner().session_id().as_str() == session,
                "stored native child disagrees with its immutable row ownership"
            );
            Ok((record, payload))
        })
        .collect()
}

/// Select one original-generation child by its composite checked identity.
fn load(
    connection: &rusqlite::Connection,
    binding: &BindingId,
    agent: &AgentId,
) -> Result<Option<ObservedAgent>> {
    let mut records = select(
        connection,
        "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record WHERE binding_id=?1 AND agent_id=?2",
        params![binding.as_str(), agent.as_str()],
    )?;
    Ok(records.pop())
}

struct PreparedHead {
    head: ObservedAgentHead,
    previous: ObservedAgentHead,
    stored: Option<String>,
    availability_changed: bool,
}

fn prepare_head(
    connection: &Connection,
    association: &ObservedAgentAssociation,
    now_ms: i64,
) -> Result<PreparedHead> {
    let saved = load_head(connection, association.binding_id(), association.agent_id())?;
    let (mut head, mut stored) = match saved {
        Some((head, payload)) => (head, Some(payload)),
        None => (ObservedAgentHead::registered(association, now_ms)?, None),
    };
    let previous = head.clone();
    let unavailable: bool = connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM observed_binding_unavailable WHERE binding_id=?1)",
        [association.binding_id().as_str()],
        |row| row.get(0),
    )?;
    let availability_changed = if unavailable {
        let unfinished: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM observed_exchange_record
             WHERE binding_id=?1 AND agent_id=?2 AND json_extract(clock,'$.completed_at_ms') IS NULL)",
            params![head.key().binding_id().as_str(), head.key().agent_id().as_str()],
            |row| row.get(0),
        )?;
        head.mark_unavailable(unfinished)
    } else {
        false
    };
    if availability_changed && let Some(prior) = stored.as_deref() {
        exchange::freeze_clocks(connection, head.key(), head.observation_boundary_ms())?;
        write_head(connection, &head, Some(prior))?;
        stored = Some(super::encode(&head)?);
    }
    Ok(PreparedHead {
        head,
        previous,
        stored,
        availability_changed,
    })
}

fn ancestry_changed(previous: &ObservedAgentHead, head: &ObservedAgentHead, existed: bool) -> bool {
    !existed
        || previous.parent_agent_id() != head.parent_agent_id()
        || previous.owner() != head.owner()
}

fn load_head(
    connection: &Connection,
    binding: &BindingId,
    agent: &AgentId,
) -> Result<Option<(ObservedAgentHead, String)>> {
    let mut records = select_heads(
        connection,
        "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record WHERE binding_id=?1 AND agent_id=?2",
        params![binding.as_str(), agent.as_str()],
    )?;
    Ok(records.pop())
}

/// Check ancestry when a child first joins the generation or learns a new relation.
fn validate_hierarchy(
    transaction: &rusqlite::Transaction<'_>,
    observed: &ObservedAgentHead,
) -> Result<()> {
    let siblings = select_heads(
        transaction,
        "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record \
         WHERE session_id=?1 AND binding_id=?2 AND agent_id<>?3",
        params![
            observed.parent_scope().owner().session_id().as_str(),
            observed.key().binding_id().as_str(),
            observed.key().agent_id().as_str(),
        ],
    )?;
    ObservedAgentHead::hierarchy(
        siblings
            .iter()
            .map(|(head, _)| head)
            .chain(std::iter::once(observed)),
    )?;
    Ok(())
}

/// Commit a child replay boundary with its exact preceding durable head.
fn write_head(
    connection: &Connection,
    head: &ObservedAgentHead,
    previous: Option<&str>,
) -> Result<()> {
    let owner = head.parent_scope().owner();
    let payload = super::encode(head)?;
    let changed = match previous {
        Some(previous) => connection.execute(
            "UPDATE observed_agent_record SET payload=?4
             WHERE binding_id=?1 AND agent_id=?2 AND session_id=?3 AND payload=?5",
            params![head.key().binding_id().as_str(), head.key().agent_id().as_str(),
                owner.session_id().as_str(), payload, previous],
        )?,
        None => connection.execute(
            "INSERT INTO observed_agent_record(binding_id,agent_id,session_id,payload) VALUES(?1,?2,?3,?4)",
            params![head.key().binding_id().as_str(), head.key().agent_id().as_str(), owner.session_id().as_str(), payload],
        )?,
    };
    ensure!(
        changed == 1,
        "observed native child changed its durable replay predecessor"
    );
    Ok(())
}

fn read_count<T>(row: &rusqlite::Row<'_>, column: usize) -> rusqlite::Result<T>
where
    T: TryFrom<i64>,
{
    let value = row.get::<_, i64>(column)?;
    T::try_from(value).map_err(|_| rusqlite::Error::IntegralValueOutOfRange(column, value))
}

/// Commit structural availability or host history using the same normalized records.
fn write(
    transaction: &Connection,
    observed: &ObservedAgent,
    items: exchange::Items<'_>,
) -> Result<()> {
    write_observed_history(transaction, observed)?;
    for retained in observed.exchanges() {
        exchange::write(transaction, observed.key(), retained, items)?;
    }
    Ok(())
}

fn write_observed_history(transaction: &Connection, observed: &ObservedAgent) -> Result<()> {
    let key = observed.key();
    let previous: Option<String> = transaction
        .query_row(
            "SELECT payload FROM observed_agent_record WHERE binding_id=?1 AND agent_id=?2",
            params![key.binding_id().as_str(), key.agent_id().as_str()],
            |row| row.get(0),
        )
        .optional()?;
    write_head(transaction, observed.head(), previous.as_deref())?;
    Ok(())
}

/// Recover observation only while the caller holds exclusive session recovery authority.
pub(super) fn recover_observed_agents(
    transaction: &rusqlite::Transaction<'_>,
    session_id: &str,
) -> Result<()> {
    let mut records = select(
        transaction,
        "SELECT binding_id,agent_id,session_id,payload,pending_file_revision FROM observed_agent_record WHERE session_id=?1",
        [session_id],
    )?;
    for record in &records {
        transaction.execute(
            "INSERT OR IGNORE INTO observed_binding_unavailable(binding_id) VALUES(?1)",
            [record.key().binding_id().as_str()],
        )?;
    }
    for record in &mut records {
        if record.mark_unavailable() {
            write(transaction, record, exchange::Items::Unchanged)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::ObservedAgentState;
    use crate::provider::{InvocationScope, ThreadOwner};
    use crate::session::SessionStore;
    use forge_provider_api::EventSequence;
    use forge_provider_api::agent::{
        AgentActiveState, AgentDelegation, AgentDescription, AgentLifecycleEvent, AgentOutcome,
    };

    #[test]
    fn observed_child_updates_commit_only_the_addressed_record() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        if store.uses_event_history() {
            // Addressed native-child rows belong to the legacy observation store.
            return Ok(());
        }
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let parent = InvocationScope::new(ThreadOwner::root("session"), "exchange");
        let binding = BindingId::new("binding")?;
        let child = AgentId::new("child")?;
        let description = AgentDescription {
            parent_agent_id: Some(parent.owner().agent_id().clone()),
            delegation: Some(AgentDelegation {
                parent_thread_id: parent.owner().thread_id(),
                parent_turn_id: parent.turn_id()?,
                parent_item_id: None,
            }),
            thread_id: None,
            definition: None,
            nickname: None,
            task: None,
        };
        let association = crate::provider::test_support::observed_agent_fixture(
            binding.clone(),
            parent,
            vec![(child.clone(), description.clone(), None)],
            child.clone(),
            None,
        )?;
        let source = |sequence| NativeEventSource {
            binding_id: binding.clone(),
            sequence: EventSequence::new(sequence),
        };
        let active = AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Started {
                agent: description.clone().into(),
                state: AgentActiveState::Running,
            },
        };
        let finished = AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Finished {
                agent: description.into(),
                outcome: AgentOutcome::Completed,
            },
        };
        store.observe_native_agent(&association, &source(1), &active, 10)?;
        store.observe_native_agent(&association, &source(2), &finished, 20)?;

        assert!(matches!(
            store
                .observe_native_agent(&association, &source(3), &active, 30)
                .err()
                .context("finished agent accepted a new running state")?
                .downcast_ref::<ObservedAgentError>(),
            Some(ObservedAgentError::Lifecycle)
        ));
        let changes = |store: &SqliteStore| {
            store
                .connection()
                .query_row("SELECT total_changes()", [], |row| row.get::<_, i64>(0))
        };
        let previous_changes = changes(&store)?;
        let replay = store.observe_native_agent(&association, &source(2), &finished, 100)?;
        assert_eq!(changes(&store)?, previous_changes);
        assert!(matches!(replay, ObservedAgentCommit::Replay));
        let replayed =
            load(store.connection(), &binding, &child)?.context("missing replayed child")?;
        assert_eq!(replayed.updated_at_ms(), 20);
        assert_eq!(replayed.observation_boundary_ms(), 20);

        // A malformed unrelated row would fail decoding if this write loaded its history.
        store.connection().execute(
            "INSERT INTO observed_agent_record(binding_id,agent_id,session_id,payload) \
             VALUES(?1,'sibling','session','invalid test payload')",
            [binding.as_str()],
        )?;
        let ObservedAgentCommit::Content {
            head: accepted,
            change: ObservedAgentContent::Heading,
            ..
        } = store.observe_native_agent(&association, &source(3), &finished, 30)?
        else {
            anyhow::bail!("expected addressed lifecycle heading");
        };
        assert_eq!(
            accepted.state(),
            ObservedAgentState::Finished(AgentOutcome::Completed)
        );
        assert_eq!(accepted.updated_at_ms(), 30);
        let committed =
            load(store.connection(), &binding, &child)?.context("missing observed child")?;
        assert_eq!(committed.updated_at_ms(), 30);
        assert_eq!(committed.observation_boundary_ms(), 30);
        Ok(())
    }

    #[test]
    fn observed_child_streams_into_its_existing_timeline_entry() -> Result<()> {
        use crate::timeline::stream::{TimelineOperation, TimelineStream};
        use crate::timeline::{TimelineEntry, TimelineProjector};
        use forge_provider_api::turn::TurnStarted;
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent,
            ItemId, ItemStart, MessageClassification, MessageCompletion, MessageItemEvent,
            MessageOutcome, TextUpdate, ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
            TurnEvent,
        };
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        if store.uses_event_history() {
            // Native-child timeline streaming belongs to the legacy observation store.
            return Ok(());
        }
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let parent = InvocationScope::new(ThreadOwner::root("session"), "exchange");
        let child = AgentId::new("child")?;
        let scope = InvocationScope::new(
            ThreadOwner::new("session".into(), child.clone())?,
            "exchange",
        );
        let address = forge_provider_api::TurnAddress {
            thread_id: scope.owner().thread_id(),
            turn_id: scope.turn_id()?,
            scope: scope.clone(),
        };
        let description = AgentDescription {
            parent_agent_id: Some(parent.owner().agent_id().clone()),
            delegation: Some(AgentDelegation {
                parent_thread_id: parent.owner().thread_id(),
                parent_turn_id: parent.turn_id()?,
                parent_item_id: None,
            }),
            thread_id: Some(address.thread_id.clone()),
            definition: None,
            nickname: None,
            task: None,
        };
        let binding = BindingId::new("binding")?;
        let association = crate::provider::test_support::observed_agent_fixture(
            binding.clone(),
            parent,
            vec![(child.clone(), description, Some(address.clone()))],
            child,
            Some(address.turn_id.clone()),
        )?;
        let scope = scope.into();
        let apply = |store: &mut SqliteStore, sequence, event| {
            store.observe_addressed_native_agent_event(
                &association,
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(sequence),
                },
                &scope,
                &event,
                sequence as i64,
            )
        };
        let item = |id: &str, event| -> Result<ProviderEvent> {
            Ok(ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new(id)?,
                event,
            })
        };
        apply(
            &mut store,
            1,
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(1)),
            },
        )?;
        let pending = crate::tools::lsp::HostFileChange {
            reservation: None,
            scope: address.scope.clone(),
            call_id: forge_provider_api::control::ToolCallId::new("waiting-effect")?,
            native_item_id: Some(ItemId::new("not-admitted")?),
            changes: Default::default(),
        };
        store.observe_native_agent_file_change(&association, &pending, 1)?;
        let admitted = load(store.connection(), &binding, association.agent_id())?
            .context("original turn owner")?;
        let owner_id = admitted.exchanges()[0].id.clone();
        let mut admission_stream = TimelineStream::new("session".into());
        admission_stream.initialize(TimelineProjector::with_observed_agents(
            vec![TimelineEntry::Exchange {
                id: "exchange".into(),
                created_at_ms: 0,
                exchange: Box::new(super::super::test::running_exchange("exchange")),
                agent_by_id: Default::default(),
            }],
            vec![admitted],
            &Default::default(),
        )?)?;
        let prior_header: String = store.connection().query_row(
            "SELECT payload FROM observed_exchange_record WHERE id=?1",
            [&owner_id],
            |row| row.get(0),
        )?;
        store.connection().execute(
            "UPDATE observed_exchange_record SET payload='{}' WHERE id=?1",
            [&owner_id],
        )?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            2,
            item(
                "message",
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: "prefix".to_owned().into(),
                    classification: MessageClassification::Unclassified,
                })),
            )?,
        )?
        else {
            anyhow::bail!("expected addressed message admission");
        };
        assert!(matches!(
            &change,
            ObservedAgentContent::MessageAdmission {
                item_count: 0,
                source_count: 0,
                ..
            }
        ));
        let patch = admission_stream
            .update_observed_content(&previous, &head, change)?
            .context("message admission did not project")?;
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::Message { exchange_id, .. }] if exchange_id == &owner_id)
        );
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_observed_classification_body_write BEFORE DELETE ON observed_item_chunk
             BEGIN SELECT RAISE(ABORT,'classification rewrote a native body'); END;",
        )?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            3,
            item(
                "message",
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(
                        AgentMessageRole::Commentary,
                    )),
                },
            )?,
        )?
        else {
            anyhow::bail!("expected addressed message classification");
        };
        assert!(matches!(&change, ObservedAgentContent::Message {
            update: crate::exchange::MessageUpdate::Classified(_), message, ..
        } if message.text().is_empty()));
        let patch = admission_stream
            .update_observed_content(&previous, &head, change)?
            .context("message classification did not project")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Message {
                layout_changed: true,
                ..
            }]
        ));
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_observed_classification_body_write")?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            4,
            item(
                "tool",
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: "view".into(),
                    title: "Read".into(),
                    arguments: InspectableArguments::new(serde_json::json!({})),
                })),
            )?,
        )?
        else {
            anyhow::bail!("expected addressed tool admission");
        };
        assert!(matches!(&change, ObservedAgentContent::ToolAdmission {
            item_count: 1, source_count: 1, source_predecessor: Some(prior), commentary_anchor: Some(owner), ..
        } if prior == owner));
        let patch = admission_stream
            .update_observed_content(&previous, &head, change)?
            .context("tool admission did not project")?;
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::ToolLifecycle { exchange_id, .. }] if exchange_id == &owner_id)
        );
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            5,
            item(
                "tool",
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            )?,
        )?
        else {
            anyhow::bail!("expected addressed tool execution start");
        };
        assert!(matches!(
            &change,
            ObservedAgentContent::ToolChange { record, .. } if record.prior_bytes == 0 && !record.was_settled
        ));
        let patch = admission_stream
            .update_observed_content(&previous, &head, change)?
            .context("tool execution start did not project")?;
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::ToolLifecycle { exchange_id, .. }] if exchange_id == &owner_id)
        );
        store.connection().execute(
            "UPDATE observed_exchange_record SET payload=?2 WHERE id=?1",
            params![owner_id, prior_header],
        )?;
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_observed_item_rewrite BEFORE UPDATE ON observed_item_record
             BEGIN SELECT RAISE(ABORT,'host change rewrote a native item'); END;
             CREATE TEMP TRIGGER reject_observed_body_rewrite BEFORE DELETE ON observed_item_chunk
             BEGIN SELECT RAISE(ABORT,'host change rewrote a native body'); END;",
        )?;
        store.observe_native_agent_file_change(&association, &pending, 5)?;
        store.connection().execute("UPDATE observed_item_chunk SET byte_offset=1 WHERE exchange_id=?1 AND item_id='message'", [&owner_id])?;
        let pending_payload: String = store.connection().query_row(
            "SELECT payload FROM observed_pending_file WHERE binding_id=?1 AND agent_id=?2 AND call_id=?3",
            params![binding.as_str(), association.agent_id().as_str(), pending.call_id.as_str()],
            |row| row.get(0),
        )?;
        store.connection().execute(
            "UPDATE observed_pending_file SET payload='{}' WHERE binding_id=?1 AND agent_id=?2 AND call_id=?3",
            params![binding.as_str(), association.agent_id().as_str(), pending.call_id.as_str()],
        )?;
        assert!(load(store.connection(), &binding, association.agent_id()).is_err());
        let mut applied_file = pending.clone();
        applied_file.call_id = forge_provider_api::control::ToolCallId::new("applied-effect")?;
        applied_file.native_item_id = Some(ItemId::new("tool")?);
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = store.observe_native_agent_file_change(&association, &applied_file, 5)?
        else {
            anyhow::bail!("expected addressed observed file receipt");
        };
        assert!(matches!(&change, ObservedAgentContent::Host { effect, .. }
            if matches!(effect.as_ref(), ObservedAgentContent::FileChanges { prior_count: 0, changes, .. } if changes == &[applied_file.clone()])));
        assert!(
            admission_stream
                .update_observed_content(&previous, &head, change)?
                .is_some()
        );
        store.connection().execute(
            "UPDATE observed_pending_file SET payload=?4 WHERE binding_id=?1 AND agent_id=?2 AND call_id=?3",
            params![binding.as_str(), association.agent_id().as_str(), pending.call_id.as_str(), pending_payload],
        )?;
        let retry = crate::provider::retry::ProviderRetry {
            attempt: 1,
            max_attempts: 2,
            retry_at_ms: Some(50),
        };
        let retry_event = crate::provider::HostEvent::RetryUpdated {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: crate::provider::RetryEvent::Scheduled(retry.clone()),
        };
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = store.observe_native_agent_host_event(&association, &scope, &retry_event, 5)?
        else {
            anyhow::bail!("expected addressed observed retry receipt");
        };
        assert!(matches!(&change, ObservedAgentContent::Host { effect, .. }
            if matches!(effect.as_ref(), ObservedAgentContent::Retry { retry: Some(value), .. } if value == &retry)));
        assert!(
            admission_stream
                .update_observed_content(&previous, &head, change)?
                .is_some()
        );
        store.connection().execute("UPDATE observed_item_chunk SET byte_offset=0 WHERE exchange_id=?1 AND item_id='message'", [&owner_id])?;
        store.connection().execute_batch(
            "DROP TRIGGER reject_observed_item_rewrite;
             DROP TRIGGER reject_observed_body_rewrite;",
        )?;
        let agent = load(store.connection(), &binding, association.agent_id())?
            .context("original child")?;
        assert_eq!(agent.pending_file_changes(), std::slice::from_ref(&pending));
        assert_eq!(
            agent.exchanges()[0].host_file_changes,
            std::slice::from_ref(&applied_file)
        );
        assert_eq!(agent.exchanges()[0].provider_retry.as_ref(), Some(&retry));
        let metrics = &agent.exchanges()[0].metrics;
        assert_eq!(metrics.activity_counts(), (1, 1));
        assert_eq!(metrics.tool_started_ms, Some(4));
        assert_eq!(metrics.blocked_started_ms, Some(4));
        let exchange_id = agent.exchanges()[0].id.clone();
        let agent_id = agent.storage_id();
        let mut stream = TimelineStream::new("session".into());
        stream.initialize(TimelineProjector::with_observed_agents(
            vec![TimelineEntry::Exchange {
                id: "exchange".into(),
                created_at_ms: 0,
                exchange: Box::new(super::super::test::running_exchange("exchange")),
                agent_by_id: Default::default(),
            }],
            vec![agent],
            &Default::default(),
        )?)?;
        let message_append = || {
            item(
                "message",
                ItemEvent::Message {
                    event: MessageItemEvent::Delta(" and suffix".into()),
                },
            )
        };
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_observed_publication BEFORE UPDATE ON observed_agent_record
             BEGIN SELECT RAISE(ABORT,'observed publication unavailable'); END;",
        )?;
        assert!(
            format!(
                "{:#}",
                apply(&mut store, 6, message_append()?)
                    .err()
                    .context("the cursor write unexpectedly committed")?
            )
            .contains("observed publication unavailable")
        );
        let rejected =
            load(store.connection(), &binding, association.agent_id())?.context("prior child")?;
        assert_eq!(rejected.observation_boundary_ms(), 5);
        assert_eq!(
            rejected.exchanges()[0].turn[0]
                .provider_message(&ItemId::new("message")?)
                .context("prior message")?
                .text(),
            "prefix"
        );
        let saved_header: String = store.connection().query_row(
            "SELECT payload FROM observed_exchange_record WHERE id=?1",
            [&exchange_id],
            |row| row.get(0),
        )?;
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_observed_publication")?;
        store.connection().execute(
            "UPDATE observed_exchange_record SET payload='{}' WHERE id=?1",
            [&exchange_id],
        )?;
        assert!(load(store.connection(), &binding, association.agent_id()).is_err());
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(&mut store, 6, message_append()?)?
        else {
            anyhow::bail!("expected original content receipt");
        };
        let patch = stream
            .update_observed_content(&previous, &head, change)?
            .context("native message update")?;
        assert!(matches!(patch.operation.as_slice(), [
            TimelineOperation::Message { exchange_id: owner, layout_changed: false, .. }
        ] if owner == &exchange_id));
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            7,
            item(
                "tool",
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append("output λ".into())),
                },
            )?,
        )?
        else {
            anyhow::bail!("expected original tool receipt");
        };
        let patch = stream
            .update_observed_content(&previous, &head, change)?
            .context("native tool output")?;
        assert!(matches!(patch.operation.as_slice(), [
            TimelineOperation::ToolOutput { exchange_id: owner, offset: 0, delta, .. }
        ] if owner == &exchange_id && delta == "output λ"));

        let Some(TimelineEntry::Exchange { agent_by_id, .. }) = stream.entry("exchange") else {
            anyhow::bail!("delegating timeline entry disappeared");
        };
        let TimelineEntry::ObservedAgent {
            agent: projected, ..
        } = &agent_by_id[&agent_id]
        else {
            anyhow::bail!("native owner changed");
        };
        assert_eq!(projected.observation_boundary_ms(), 7);
        let exchange = &projected.exchanges()[0];
        let turn = exchange
            .turn_by_address(&address)
            .context("native turn disappeared")?;
        assert_eq!(
            turn.provider_message(&ItemId::new("message")?)
                .context("message missing")?
                .text(),
            "prefix and suffix"
        );
        assert_eq!(
            exchange
                .tool(turn.id(), &ItemId::new("tool")?)
                .context("tool missing")?
                .output
                .as_ref(),
            "output λ"
        );
        let turn_id = turn.id().to_owned();
        let complete_message = |text: &str| {
            item(
                "message",
                ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
                    outcome: MessageOutcome::Completed,
                    text: text.to_owned().into(),
                })),
            )
        };
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(&mut store, 8, complete_message("authoritative λ")?)?
        else {
            anyhow::bail!("expected addressed message completion");
        };
        assert!(matches!(&change, ObservedAgentContent::Message {
            update: crate::exchange::MessageUpdate::Completed(_), message, ..
        } if message.text() == "authoritative λ" && message.append_sequence == 1));
        let patch = stream
            .update_observed_content(&previous, &head, change)?
            .context("message completion did not project")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Message {
                layout_changed: false,
                ..
            }]
        ));
        assert!(matches!(
            apply(&mut store, 9, complete_message("authoritative λ")?)?,
            ObservedAgentCommit::Content {
                change: ObservedAgentContent::Boundary { .. },
                ..
            }
        ));
        assert!(apply(&mut store, 10, complete_message("contradictory")?).is_err());
        let append = |text: &str| {
            item(
                "tool",
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append(text.into())),
                },
            )
        };
        apply(&mut store, 10, append(" ignored by projection")?)?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(&mut store, 11, append(" later")?)?
        else {
            anyhow::bail!("expected second output receipt");
        };
        assert!(
            stream
                .update_observed_content(&previous, &head, change)?
                .is_none()
        );
        assert!(matches!(
            apply(&mut store, 11, append(" later")?)?,
            ObservedAgentCommit::Replay
        ));
        assert!(apply(&mut store, 11, append(" conflicting")?).is_err());
        store.connection().execute(
            "UPDATE observed_exchange_record SET payload=?2 WHERE id=?1",
            params![exchange_id, saved_header],
        )?;
        let reopened = SqliteStore::read_only(root.path())?;
        let mut retained = reopened.list_observed_agents("session")?;
        let retained = retained.pop().context("reopened child")?;
        let tool = ItemId::new("tool")?;
        assert_eq!(
            retained.exchanges()[0]
                .tool(&turn_id, &tool)
                .context("reopened tool")?
                .output,
            "output λ ignored by projection later"
        );
        assert_eq!(retained.observation_boundary_ms(), 11);
        let message = retained.exchanges()[0].turn[0]
            .provider_message(&ItemId::new("message")?)
            .context("reopened message")?;
        assert_eq!(message.text(), "authoritative λ");
        assert_eq!(message.append_sequence, 1);
        assert_eq!(
            retained.pending_file_changes(),
            std::slice::from_ref(&pending)
        );

        apply(
            &mut store,
            12,
            item(
                "tool",
                ItemEvent::Tool {
                    event: ToolItemEvent::Backgrounded,
                },
            )?,
        )?;
        let foreground = |id: &str| {
            item(
                id,
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: id.into(),
                    title: id.into(),
                    arguments: InspectableArguments::new(serde_json::json!({})),
                })),
            )
        };
        let prose = |id: &str, text: &str, classification| {
            item(
                id,
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: text.to_owned().into(),
                    classification,
                })),
            )
        };
        apply(&mut store, 13, foreground("foreground-first")?)?;
        apply(
            &mut store,
            14,
            prose(
                "first-streaming",
                "unfinished commentary",
                MessageClassification::Unclassified,
            )?,
        )?;
        apply(
            &mut store,
            15,
            prose(
                "new-commentary",
                "independent commentary",
                MessageClassification::Known(AgentMessageRole::Commentary),
            )?,
        )?;
        apply(&mut store, 16, foreground("foreground-second")?)?;
        apply(
            &mut store,
            17,
            prose(
                "last-streaming",
                "unfinished response",
                MessageClassification::Unclassified,
            )?,
        )?;
        for (sequence, id) in [(18, "foreground-second"), (19, "foreground-first")] {
            apply(
                &mut store,
                sequence,
                item(
                    id,
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                )?,
            )?;
        }
        let before_terminal = load(store.connection(), &binding, association.agent_id())?
            .context("preterminal child")?;
        let mut terminal_stream = TimelineStream::new("session".into());
        terminal_stream.initialize(TimelineProjector::with_observed_agents(
            vec![TimelineEntry::Exchange {
                id: "exchange".into(),
                created_at_ms: 0,
                exchange: Box::new(super::super::test::running_exchange("exchange")),
                agent_by_id: Default::default(),
            }],
            vec![before_terminal],
            &Default::default(),
        )?)?;
        let final_usage = forge_provider_api::TurnUsageReport::timing(
            forge_provider_api::UsageReportId::new("final")?,
            20,
            7,
        );
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            20,
            Some(7),
            Vec::new(),
            vec![final_usage.clone()],
            None,
        )?;
        let completion = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Completed(crate::provider::test_support::completed_turn(
                address.scope.clone(),
                result,
            )?),
        };
        store.connection().execute("UPDATE observed_item_chunk SET byte_offset=1 WHERE exchange_id=?1 AND item_id='message'", [&exchange_id])?;
        assert!(load(store.connection(), &binding, association.agent_id()).is_err());
        let turn_event = |event| ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event,
        };
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(&mut store, 20, turn_event(TurnEvent::Usage(final_usage)))?
        else {
            anyhow::bail!("expected addressed observed usage");
        };
        assert!(
            matches!(&change, ObservedAgentContent::Usage { exchange_id: owner, .. } if owner == &exchange_id)
        );
        assert!(
            terminal_stream
                .update_observed_content(&previous, &head, change)?
                .is_some()
        );
        let model = forge_provider_api::ResolvedModel {
            model_id: forge_provider_api::ModelId::new("native-child-model")?,
            observed_at_ms: 21,
        };
        let diagnostic = forge_provider_api::ProviderFailure::new(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderFailureKind::Rejected,
        );
        for (sequence, event) in [
            (21, TurnEvent::ModelResolved(model.clone())),
            (
                22,
                TurnEvent::Error {
                    error: diagnostic.clone(),
                },
            ),
        ] {
            let ObservedAgentCommit::Content {
                previous,
                head,
                change,
            } = apply(&mut store, sequence, turn_event(event))?
            else {
                anyhow::bail!("expected addressed observed turn metadata");
            };
            assert!(
                matches!(&change, ObservedAgentContent::TurnMetadata { exchange_id: owner, .. } if owner == &exchange_id)
            );
            assert!(
                terminal_stream
                    .update_observed_content(&previous, &head, change)?
                    .is_some()
            );
        }
        let read = turn_event(TurnEvent::InstructionRead(
            forge_provider_api::InstructionRead {
                path: "workspace/AGENTS.md".into(),
                file_name: "AGENTS.md".into(),
            },
        ));
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(&mut store, 23, read.clone())?
        else {
            anyhow::bail!("expected addressed observed instruction read");
        };
        assert!(matches!(&change, ObservedAgentContent::Read { edit, .. }
            if edit.exchange_id == exchange_id && edit.rows.len() == 1));
        assert!(
            terminal_stream
                .update_observed_content(&previous, &head, change)?
                .is_some()
        );
        assert!(matches!(
            apply(&mut store, 23, read)?,
            ObservedAgentCommit::Replay
        ));
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_terminal_chunk_deletion BEFORE DELETE ON observed_item_chunk
             BEGIN SELECT RAISE(ABORT,'terminal rewrote a retained body'); END;
             CREATE TEMP TRIGGER reject_terminal_chunk_insertion BEFORE INSERT ON observed_item_chunk
             BEGIN SELECT RAISE(ABORT,'terminal rewrote a retained body'); END;
             CREATE TEMP TRIGGER reject_terminal_head BEFORE UPDATE ON observed_agent_record
             BEGIN SELECT RAISE(ABORT,'terminal head unavailable'); END;",
        )?;
        assert!(
            format!(
                "{:#}",
                apply(&mut store, 24, completion.clone())
                    .err()
                    .context("terminal cursor must roll back")?
            )
            .contains("terminal head unavailable")
        );
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_terminal_head")?;
        let still_running: bool = store.connection().query_row(
            "SELECT turn_running FROM observed_exchange_record WHERE id=?1",
            [&exchange_id],
            |row| row.get(0),
        )?;
        assert!(still_running);
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(&mut store, 24, completion.clone())?
        else {
            anyhow::bail!("expected addressed observed terminal publication");
        };
        assert!(matches!(
            &change,
            ObservedAgentContent::Terminal { terminal, .. }
                if terminal.turn.previous_state == crate::turn::TurnState::Running
                && terminal.tool_finishes.iter().map(|finish| finish.call.item_id.as_str()).eq(["foreground-second", "foreground-first"])
        ));
        let patch = terminal_stream
            .update_observed_content(&previous, &head, change)?
            .context("terminal did not project")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::Replace { .. }]
        ));
        assert!(matches!(
            apply(&mut store, 25, completion)?,
            ObservedAgentCommit::Content {
                change: ObservedAgentContent::Boundary { .. },
                ..
            }
        ));
        store.connection().execute("UPDATE observed_item_chunk SET byte_offset=0 WHERE exchange_id=?1 AND item_id='message'", [&exchange_id])?;
        store.connection().execute_batch("DROP TRIGGER reject_terminal_chunk_deletion; DROP TRIGGER reject_terminal_chunk_insertion;")?;
        let finished = load(store.connection(), &binding, association.agent_id())?
            .context("postterminal child")?;
        let finished = &finished.exchanges()[0];
        assert_eq!(finished.completed_at_ms(), Some(20));
        assert_eq!(finished.metrics.observed_elapsed_ms, 23);
        assert_eq!(finished.turn[0].duration_ms(), Some(7));
        assert_eq!(finished.turn[0].resolved_model(), Some(&model));
        assert_eq!(finished.turn[0].errors(), std::slice::from_ref(&diagnostic));
        assert!(finished.node_list.iter().any(|node| matches!(node,
            crate::exchange::ExchangeNode::InstructionRead { read, .. }
                if read.path == "workspace/AGENTS.md")));
        assert_eq!(
            finished.turn[0]
                .provider_message(&ItemId::new("first-streaming")?)
                .context("first streaming message")?
                .role(),
            Some(AgentMessageRole::Commentary)
        );
        assert_eq!(
            finished.turn[0]
                .provider_message(&ItemId::new("last-streaming")?)
                .context("last streaming message")?
                .role(),
            Some(AgentMessageRole::Response)
        );
        let independent = BindingId::new("independent")?;
        let independent_child = association.agent_id().clone();
        let independent_association = crate::provider::test_support::observed_agent_fixture(
            independent.clone(),
            association.parent().clone(),
            vec![(
                independent_child.clone(),
                AgentDescription {
                    parent_agent_id: Some(association.parent().owner().agent_id().clone()),
                    delegation: Some(AgentDelegation {
                        parent_thread_id: association.parent().owner().thread_id(),
                        parent_turn_id: association.parent().turn_id()?,
                        parent_item_id: None,
                    }),
                    thread_id: Some(address.thread_id.clone()),
                    definition: None,
                    nickname: None,
                    task: None,
                },
                Some(address.clone()),
            )],
            independent_child.clone(),
            Some(address.turn_id.clone()),
        )?;
        store.observe_native_agent_host_event(&independent_association, &scope, &retry_event, 1)?;
        let unrelated =
            InvocationScope::new(address.thread_id.clone(), address.scope.exchange_id.clone());
        let unrelated_event = crate::agent::ObservedHostEvent {
            scope: EventScope::Invocation {
                invocation: unrelated.clone(),
            },
            event: retry_event.clone(),
            observed_at_ms: 1,
        };
        store.connection().execute(
            "INSERT INTO observed_host_event(binding_id,agent_id,ordinal,invocation,payload) VALUES(?1,?2,1,?3,'{}')",
            params![independent.as_str(), independent_child.as_str(), super::super::encode(&unrelated)?],
        )?;
        store.observe_addressed_native_agent_event(
            &independent_association,
            &NativeEventSource {
                binding_id: independent.clone(),
                sequence: EventSequence::new(1),
            },
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(1)),
            },
            1,
        )?;
        store.connection().execute(
            "UPDATE observed_host_event SET payload=?3 WHERE binding_id=?1 AND agent_id=?2 AND ordinal=1",
            params![independent.as_str(), independent_child.as_str(), super::super::encode(&unrelated_event)?],
        )?;
        let apply_independent = |store: &mut SqliteStore, sequence, event| {
            store.observe_addressed_native_agent_event(
                &independent_association,
                &NativeEventSource {
                    binding_id: independent.clone(),
                    sequence: EventSequence::new(sequence),
                },
                &scope,
                &event,
                sequence as i64,
            )
        };
        apply_independent(
            &mut store,
            2,
            item(
                "tool",
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: "independent".into(),
                    title: "Independent".into(),
                    arguments: InspectableArguments::new(serde_json::json!({})),
                })),
            )?,
        )?;
        apply_independent(&mut store, 3, append("independent output")?)?;
        assert!(
            matches!(apply(&mut store, 26, append(" background")?)?, ObservedAgentCommit::Content {
            change: ObservedAgentContent::ToolOutput { exchange_id: owner, .. }, ..
        } if owner == exchange_id)
        );
        let independent_owner = load(store.connection(), &independent, &independent_child)?
            .context("independent generation")?;
        assert_ne!(independent_owner.exchanges()[0].id, exchange_id);
        assert_eq!(
            independent_owner.exchanges()[0].provider_retry.as_ref(),
            Some(&retry)
        );
        assert_eq!(independent_owner.observation_boundary_ms(), 3);
        let independent_exchange = &independent_owner.exchanges()[0];
        assert_eq!(
            independent_exchange
                .tool(independent_exchange.turn[0].id(), &tool)
                .context("independent tool")?
                .output,
            "independent output"
        );
        let independent_id = independent_exchange.id.clone();
        let independent_key = independent_owner.key().clone();
        let accounting = |name: &str, at_ms: i64| -> Result<forge_provider_api::TurnUsageReport> {
            Ok(forge_provider_api::TurnUsageReport::timing(
                forge_provider_api::UsageReportId::new(name)?,
                at_ms,
                2,
            ))
        };
        apply_independent(
            &mut store,
            4,
            turn_event(TurnEvent::Usage(accounting("first", 4)?)),
        )?;
        apply_independent(
            &mut store,
            5,
            turn_event(TurnEvent::Usage(accounting("second", 5)?)),
        )?;
        let retained_ledger = load(store.connection(), &independent, &independent_child)?
            .context("independent accounting owner")?;
        let mut accounting_stream = TimelineStream::new("session".into());
        accounting_stream.initialize(TimelineProjector::with_observed_agents(
            vec![TimelineEntry::Exchange {
                id: "exchange".into(),
                created_at_ms: 0,
                exchange: Box::new(super::super::test::running_exchange("exchange")),
                agent_by_id: Default::default(),
            }],
            vec![retained_ledger],
            &Default::default(),
        )?)?;
        let first_report: (String, String) = store.connection().query_row(
            "SELECT report_id,payload FROM observed_usage_report WHERE exchange_id=?1 AND position=0", [&independent_id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        store.connection().execute(
            "DELETE FROM observed_usage_report WHERE exchange_id=?1 AND position=0",
            [&independent_id],
        )?;
        store.connection().execute(
            "UPDATE observed_item_chunk SET byte_offset=1 WHERE exchange_id=?1 AND item_id='tool'",
            [&independent_id],
        )?;
        let previous_ledger = ledger::fingerprint(store.connection(), &independent_id)?;
        let third = accounting("third", 6)?;
        let accept_third = |store: &mut SqliteStore| {
            let candidate = accounting_stream
                .prepare_observed_usage(&independent_key, &address, &third)
                .context("retained accounting receipt")?;
            store.observe_addressed_native_agent_event_with_usage(
                &independent_association,
                &NativeEventSource {
                    binding_id: independent.clone(),
                    sequence: EventSequence::new(6),
                },
                &scope,
                &turn_event(TurnEvent::Usage(third.clone())),
                6,
                Some(candidate),
            )
        };
        store.connection().execute_batch(
            "CREATE TEMP TRIGGER reject_observed_accounting_head BEFORE UPDATE ON observed_agent_record
             BEGIN SELECT RAISE(ABORT,'accounting head unavailable'); END;",
        )?;
        assert!(
            format!(
                "{:#}",
                accept_third(&mut store)
                    .err()
                    .context("observed usage must roll back")?
            )
            .contains("accounting head unavailable")
        );
        assert_eq!(
            ledger::fingerprint(store.connection(), &independent_id)?,
            previous_ledger
        );
        let inserted: bool = store.connection().query_row("SELECT EXISTS(SELECT 1 FROM observed_usage_report WHERE exchange_id=?1 AND report_id='third')",
            [&independent_id], |row| row.get(0),
        )?;
        assert!(!inserted);
        store
            .connection()
            .execute_batch("DROP TRIGGER reject_observed_accounting_head")?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = accept_third(&mut store)?
        else {
            anyhow::bail!("expected confined accounting mutation");
        };
        assert!(
            matches!(&change, ObservedAgentContent::Usage { exchange_id, .. } if exchange_id == &independent_id)
        );
        assert!(
            accounting_stream
                .update_observed_content(&previous, &head, change)?
                .is_some()
        );
        store.connection().execute("INSERT INTO observed_usage_report(exchange_id,position,report_id,payload) VALUES(?1,0,?2,?3)",
            params![independent_id, first_report.0, first_report.1])?;
        store.connection().execute(
            "UPDATE observed_item_chunk SET byte_offset=0 WHERE exchange_id=?1 AND item_id='tool'",
            [&independent_id],
        )?;
        let reopened_accounting = load(store.connection(), &independent, &independent_child)?
            .context("reopened independent accounting")?;
        assert_eq!(
            reopened_accounting.exchanges()[0]
                .metrics
                .history_reports()
                .count(),
            3
        );
        assert_eq!(reopened_accounting.observation_boundary_ms(), 6);
        store.connection().execute(
            "UPDATE observed_item_chunk SET byte_offset=1 WHERE exchange_id=?1 AND item_id='tool'",
            [&independent_exchange.id],
        )?;
        assert!(load(store.connection(), &independent, &independent_child).is_err());
        let replay_start =
            |started_at_ms| turn_event(TurnEvent::Started(TurnStarted::new(started_at_ms)));
        let conflict = apply_independent(&mut store, 7, replay_start(2))
            .err()
            .context("changed observed start timestamp must fail")?;
        assert_eq!(conflict.to_string(), "native start timestamp cannot change");
        assert!(matches!(apply_independent(&mut store, 7, replay_start(1))?,
            ObservedAgentCommit::Content { change: ObservedAgentContent::Boundary { exchange_id }, .. }
                if exchange_id == independent_exchange.id));
        let checklist = turn_event(TurnEvent::ChecklistUpdated(
            forge_provider_api::ProviderChecklistUpdate {
                scope_id: "observed-checklist".into(),
                name: None,
                complete: false,
                replace_entries: true,
                entry_list: Vec::new(),
            },
        ));
        assert!(matches!(apply_independent(&mut store, 8, checklist)?,
            ObservedAgentCommit::Content { change: ObservedAgentContent::Elapsed { exchange_id, .. }, .. }
                if exchange_id == independent_exchange.id));
        store.connection().execute(
            "UPDATE observed_item_chunk SET byte_offset=0 WHERE exchange_id=?1 AND item_id='tool'",
            [&independent_exchange.id],
        )?;
        let original = load(store.connection(), &binding, association.agent_id())?
            .context("original generation")?;
        assert_eq!(
            original.exchanges()[0]
                .tool(&turn_id, &tool)
                .context("late tool")?
                .output,
            "output λ ignored by projection later background"
        );
        let settled_metrics = &original.exchanges()[0].metrics;
        assert_eq!(settled_metrics.activity_counts(), (0, 0));
        assert_eq!(settled_metrics.tool_duration_ms, 19);
        let mut late_stream = TimelineStream::new("session".into());
        late_stream.initialize(TimelineProjector::with_observed_agents(
            vec![TimelineEntry::Exchange {
                id: "exchange".into(),
                created_at_ms: 0,
                exchange: Box::new(super::super::test::running_exchange("exchange")),
                agent_by_id: Default::default(),
            }],
            vec![original],
            &Default::default(),
        )?)?;
        let settled_header: String = store.connection().query_row(
            "SELECT payload FROM observed_exchange_record WHERE id=?1",
            [&exchange_id],
            |row| row.get(0),
        )?;
        store.connection().execute(
            "UPDATE observed_exchange_record SET payload='{}' WHERE id=?1",
            [&exchange_id],
        )?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            27,
            item(
                "tool",
                ItemEvent::Tool {
                    event: ToolItemEvent::TitleChanged("Renamed background command".into()),
                },
            )?,
        )?
        else {
            anyhow::bail!("expected addressed settled metadata");
        };
        assert!(matches!(
            &change,
            ObservedAgentContent::ToolChange { record, .. } if record.was_settled && !record.replace_output
        ));
        let patch = late_stream
            .update_observed_content(&previous, &head, change)?
            .context("settled title did not project")?;
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::ToolLifecycle { exchange_id: owner, .. }] if owner == &exchange_id)
        );
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = apply(
            &mut store,
            28,
            item(
                "tool",
                ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: Some("authoritative tool output".into()),
                    changes: Default::default(),
                })),
            )?,
        )?
        else {
            anyhow::bail!("expected addressed settled completion");
        };
        assert!(matches!(
            &change,
            ObservedAgentContent::ToolChange { record, .. } if record.was_settled && record.replace_output
        ));
        let patch = late_stream
            .update_observed_content(&previous, &head, change)?
            .context("settled completion did not project")?;
        assert!(
            matches!(patch.operation.as_slice(), [TimelineOperation::ToolLifecycle { exchange_id: owner, .. }] if owner == &exchange_id)
        );
        store.connection().execute(
            "UPDATE observed_exchange_record SET payload=?2 WHERE id=?1",
            params![exchange_id, settled_header],
        )?;
        let settled = load(store.connection(), &binding, association.agent_id())?
            .context("settled original child")?;
        let exchange = &settled.exchanges()[0];
        let tool = exchange
            .tool(&turn_id, &tool)
            .context("completed background tool")?;
        assert_eq!(tool.output, "authoritative tool output");
        assert_eq!(tool.title, "Renamed background command");
        assert_eq!(tool.completed_active_ms, Some(27));
        assert_eq!(exchange.metrics.activity_counts(), (0, 0));
        use crate::provider::{
            ApprovalCancellationReason, ApprovalExecutionKind, ApprovalRequestId, ApprovalScope,
            HostEvent, PermissionApprovalCancellation, PermissionApprovalEvent,
            PermissionApprovalRequest,
        };
        let request_id = ApprovalRequestId::new("same-ms-observed-approval")?;
        let approval_scope = ApprovalScope::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
        };
        let requested = PermissionApprovalEvent::Requested(PermissionApprovalRequest {
            request_id: request_id.clone(),
            scope: approval_scope.clone(),
            reason: None,
            targets: Vec::new(),
            deadline: None,
        });
        let cancelled = PermissionApprovalEvent::Cancelled(PermissionApprovalCancellation {
            request_id,
            scope: approval_scope,
            reason: ApprovalCancellationReason::UserCancelled,
            cancelled_at_ms: 28,
        });
        store.connection().execute("UPDATE observed_item_chunk SET byte_offset=1 WHERE exchange_id=?1 AND item_id='message'", [&exchange_id])?;
        let saved_host_event: String = store.connection().query_row(
            "SELECT payload FROM observed_host_event WHERE binding_id=?1 AND agent_id=?2 AND ordinal=0",
            params![binding.as_str(), association.agent_id().as_str()], |row| row.get(0),
        )?;
        store.connection().execute(
            "UPDATE observed_host_event SET payload='{}' WHERE binding_id=?1 AND agent_id=?2 AND ordinal=0",
            params![binding.as_str(), association.agent_id().as_str()],
        )?;
        for (ordinal, event) in (1..).zip([requested, cancelled]) {
            let ObservedAgentCommit::Content {
                previous,
                head,
                change,
            } = store.observe_native_agent_host_event(
                &association,
                &scope,
                &HostEvent::PermissionApproval {
                    execution_kind: ApprovalExecutionKind::NativeObserved,
                    event,
                },
                28,
            )?
            else {
                anyhow::bail!("expected addressed observed approval receipt");
            };
            assert!(
                matches!(&change, ObservedAgentContent::Host { history: ObservedHostHistoryEdit::Policy { ordinal: position, .. }, effect }
                if *position == ordinal && matches!(effect.as_ref(), ObservedAgentContent::Approval { .. }))
            );
            assert!(
                late_stream
                    .update_observed_content(&previous, &head, change)?
                    .is_some()
            );
        }
        store.connection().execute(
            "UPDATE observed_host_event SET payload=?3 WHERE binding_id=?1 AND agent_id=?2 AND ordinal=0",
            params![binding.as_str(), association.agent_id().as_str(), saved_host_event],
        )?;
        store.connection().execute("UPDATE observed_item_chunk SET byte_offset=0 WHERE exchange_id=?1 AND item_id='message'", [&exchange_id])?;
        let closed_approval = load(store.connection(), &binding, association.agent_id())?
            .context("closed observed approval")?;
        assert!(!closed_approval.exchanges()[0].metrics.awaiting_approval());
        assert_eq!(closed_approval.exchanges()[0].approval_resolution.len(), 1);
        assert_eq!(closed_approval.host_event_count(), 3);
        let pending_file: String = store.connection().query_row(
            "SELECT payload FROM observed_pending_file WHERE binding_id=?1 AND agent_id=?2 AND call_id=?3",
            params![binding.as_str(), association.agent_id().as_str(), pending.call_id.as_str()],
            |row| row.get(0),
        )?;
        assert_eq!(
            super::super::decode::<crate::tools::lsp::HostFileChange>(&pending_file)?,
            pending
        );
        store.connection().execute(
            "UPDATE observed_pending_file SET payload='{}' WHERE binding_id=?1 AND agent_id=?2 AND call_id=?3",
            params![binding.as_str(), association.agent_id().as_str(), pending.call_id.as_str()],
        )?;
        assert!(load(store.connection(), &binding, association.agent_id()).is_err());
        let thread_scope = EventScope::Binding {
            thread_id: address.thread_id.clone(),
        };
        let thread_event = ProviderEvent::Thread {
            thread_id: address.thread_id.clone(),
            event: forge_provider_api::ThreadEvent::Error { error: diagnostic },
        };
        for (sequence, now_ms) in [(29, 29), (u64::MAX - 1, 30)] {
            let source = NativeEventSource {
                binding_id: binding.clone(),
                sequence: EventSequence::new(sequence),
            };
            let ObservedAgentCommit::Content {
                previous,
                head,
                change,
            } = store.observe_addressed_native_agent_event(
                &association,
                &source,
                &thread_scope,
                &thread_event,
                now_ms,
            )?
            else {
                anyhow::bail!("expected addressed thread receipt");
            };
            assert!(
                matches!(&change, ObservedAgentContent::Thread(event) if event.sequence().get() == sequence)
            );
            let patch = late_stream
                .update_observed_content(&previous, &head, change)?
                .context("observed thread did not project")?;
            assert!(patch.operation.is_empty());
        }
        store.connection().execute(
            "UPDATE observed_pending_file SET payload=?3 WHERE binding_id=?1 AND agent_id=?2 AND call_id=?4",
            params![
                binding.as_str(),
                association.agent_id().as_str(),
                pending_file,
                pending.call_id.as_str()
            ],
        )?;
        let reopened_thread = load(store.connection(), &binding, association.agent_id())?
            .context("reopened observed thread history")?;
        let snapshot = crate::codec::to_value(&reopened_thread)?;
        assert_eq!(snapshot["thread_events"][0]["sequence"].as_u64(), Some(29));
        assert_eq!(
            snapshot["thread_events"][1]["sequence"].as_u64(),
            Some(u64::MAX - 1)
        );

        // The retained projection intentionally misses a callback at the same wall-clock time.
        let mut missed = pending.clone();
        missed.call_id = forge_provider_api::control::ToolCallId::new("missed-pending-effect")?;
        store.observe_native_agent_file_change(&association, &missed, 30)?;
        let mut next = pending;
        next.call_id = forge_provider_api::control::ToolCallId::new("later-pending-effect")?;
        let ObservedAgentCommit::Content {
            previous,
            head,
            change,
        } = store.observe_native_agent_file_change(&association, &next, 30)?
        else {
            anyhow::bail!("expected addressed pending file receipt");
        };
        assert_eq!(previous.updated_at_ms(), head.updated_at_ms());
        assert!(
            late_stream
                .update_observed_content(&previous, &head, change)?
                .is_none()
        );
        Ok(())
    }
}
