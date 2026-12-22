//! Track background commands and collect only the requested terminal identities.

use super::CodexProvider;
use super::session::CodexBinding;
use super::turn::publish_event;
use crate::error::failure;
use crate::transport::requests;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_api::{AdapterActivity, ProviderError, ProviderFailure};
use serde::Deserialize;
use std::collections::HashMap;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CodexProvider {
    pub(super) async fn terminate_binding_terminal(
        &self,
        binding: &BindingId,
        terminal: &forge_provider_api::terminal::TerminalId,
    ) -> Result<(), ProviderError> {
        let identity: Option<[String; 2]> = serde_json::from_str(terminal.as_str()).ok();
        let Some([terminal_binding, terminal_id]) = identity else {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            ));
        };
        if terminal_binding != binding.as_str() {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            ));
        }
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        crate::operation::check()?;
        if session.is_fenced() {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::BindingClosed,
            ));
        }
        let thread_id = session.history_id();
        let result = session
            .rpc
            .lock()
            .await
            .request::<TerminalTermination>(
                "thread/backgroundTerminals/terminate",
                requests::Terminate {
                    thread_id: thread_id.as_str(),
                    process_id: &terminal_id,
                },
                ProviderOperation::TerminalTerminate,
            )
            .await?;
        if !matches!(result, Ok(TerminalTermination { terminated: true })) {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderFailureKind::Rejected,
            ));
        }
        Ok(())
    }

    /// Observe the exact binding's shells under a retained read lease and bounded operation context.
    pub(super) async fn read_terminals(
        &self,
        binding: &BindingId,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let session = self.binding(binding).await?;
        read_binding_terminals(&session).await
    }
}

#[derive(Deserialize)]
struct TerminalTermination {
    terminated: bool,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct TerminalPage {
    data: Vec<TerminalEntry>,
    #[serde(default, deserialize_with = "terminal_field")]
    next_cursor: Option<String>,
}

// A malformed entry still occupies its place in the inventory. Display reports its
// missing identity, while cleanup only acts on rows with a known tool item.
#[derive(Deserialize)]
#[serde(transparent)]
struct TerminalEntry(#[serde(deserialize_with = "terminal_field")] Option<CodexTerminal>);

#[derive(Default, Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(super) struct CodexTerminal {
    #[serde(deserialize_with = "terminal_field")]
    item_id: Option<String>,
    #[serde(deserialize_with = "terminal_field")]
    process_id: Option<String>,
    #[serde(deserialize_with = "terminal_field")]
    command: Option<String>,
}

// The RPC response is an in-memory value, so one invalid field cannot consume a sibling.
fn terminal_field<'de, D: serde::Deserializer<'de>, T: Deserialize<'de>>(
    input: D,
) -> Result<Option<T>, D::Error> {
    Ok(T::deserialize(input).ok())
}

impl TerminalPage {
    fn rows(self) -> impl Iterator<Item = CodexTerminal> {
        self.data
            .into_iter()
            .map(|entry| entry.0.unwrap_or_default())
    }
}

/// Read one binding inventory under the same admission guard used by configuration changes.
async fn read_binding_terminals(
    session: &Arc<CodexBinding>,
) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
    // Rollback fences are provisional while the lifecycle owner holds admission.
    // Observe the resulting binding, never that intermediate fenced state.
    let _admission = session.admission.lock().await;
    crate::operation::check()?;
    if session.is_fenced() {
        return Err(failure(
            ProviderOperation::TerminalList,
            ProviderFailureKind::BindingClosed,
        ));
    }
    let observation = session.observations.clone().read_owned().await;
    if *observation {
        return Err(failure(
            ProviderOperation::TerminalList,
            ProviderFailureKind::SessionMissing,
        ));
    }
    let waited = session
        .normalization
        .lock()
        .await
        .thread_foreground_command_items(session.history_id().as_str());
    async {
        let _observation = observation;
        let thread_id = session.history_id();
        let mut cursor = None::<String>;
        let mut seen = std::collections::HashSet::new();
        let mut terminal = Vec::new();
        loop {
            let page = session
                .rpc
                .lock()
                .await
                .request::<TerminalPage>(
                    "thread/backgroundTerminals/list",
                    requests::Terminals {
                        thread_id: thread_id.as_str(),
                        limit: 100,
                        cursor: cursor.as_deref(),
                    },
                    ProviderOperation::TerminalList,
                )
                .await?;
            let page = page.map_err(|source| {
                ProviderError::from_failure(
                    forge_provider_api::ProviderFailure::terminal_inventory(
                        ProviderOperation::TerminalList,
                        forge_provider_api::terminal::TerminalInventoryError::MissingInventory,
                    ),
                    None,
                )
                .with_source(source)
            })?;
            let rows = page.data.iter().filter_map(|entry| {
                let row = entry.0.as_ref();
                if row
                    .and_then(|row| row.item_id.as_ref())
                    .is_some_and(|item| waited.contains(item))
                {
                    return None;
                }
                Some(forge_provider_runtime::terminal::TerminalRow {
                    id: row.and_then(|row| row.process_id.as_deref()),
                    command: row.and_then(|row| row.command.as_deref()),
                })
            });
            let parsed =
                forge_provider_runtime::terminal::parse_snapshot(rows).map_err(|error| {
                    forge_provider_api::ProviderFailure::terminal_inventory(
                        ProviderOperation::TerminalList,
                        error,
                    )
                })?;
            for mut row in parsed.terminal {
                row.id = forge_provider_api::terminal::TerminalId::new(
                    serde_json::to_string(&[session.binding.id.as_str(), row.id.as_str()])
                        .map_err(|source| {
                            failure(
                                ProviderOperation::TerminalList,
                                ProviderFailureKind::Protocol,
                            )
                            .with_source(source)
                        })?,
                )?;
                terminal.push(row);
            }
            let Some(next) = page.next_cursor.as_deref() else {
                break;
            };
            if !seen.insert(next.to_owned()) {
                return Err(failure(
                    ProviderOperation::TerminalList,
                    ProviderFailureKind::Protocol,
                ));
            }
            cursor = Some(next.to_owned());
        }
        Ok(forge_provider_api::terminal::TerminalInventory::observed(
            terminal,
        ))
    }
    .await
}

/// Retain event-driven terminal observation independently of foreground consumption.
pub(super) fn start_terminal_observer(session: &Arc<CodexBinding>) -> tokio::task::JoinHandle<()> {
    let weak = Arc::downgrade(session);
    let rpc = session.rpc.clone();
    tokio::spawn(async move {
        let mut replacements = rpc.replacements();
        let mut changes = rpc.lock().await.terminal_changes();
        let mut previous = None;
        loop {
            changes.borrow_and_update();
            let Some(session) = weak.upgrade() else {
                return;
            };
            if session.closing.load(Ordering::Acquire) {
                return;
            }
            match read_binding_terminals(&session).await {
                Ok(snapshot) => {
                    if previous.as_ref() != Some(&snapshot) {
                        if session
                            .sink
                            .activity_writer()
                            .send_wait(AdapterActivity::Thread {
                                thread_id: session.owner.clone(),
                                event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(
                                    snapshot.clone(),
                                )),
                            })
                            .await
                            .is_err()
                        {
                            return;
                        }
                        previous = Some(snapshot);
                    }
                }
                Err(error) => {
                    if session.closing.load(Ordering::Acquire) {
                        return;
                    }
                    previous = None;
                    let failure = match error {
                        ProviderError::Failure { failure, .. } => failure,
                        _ => ProviderFailure::new(
                            ProviderOperation::TerminalList,
                            ProviderFailureKind::Runtime,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::Observation,
                            forge_provider_api::FailureDisposition::Unchanged,
                        ),
                    };
                    if session
                        .sink
                        .activity_writer()
                        .send_wait(AdapterActivity::Thread {
                            thread_id: session.owner.clone(),
                            event: forge_provider_api::ThreadEvent::TerminalsUpdated(Err(failure)),
                        })
                        .await
                        .is_err()
                    {
                        return;
                    }
                }
            }
            drop(session);
            tokio::select! {
                result = changes.changed() => if result.is_err() { return; },
                result = replacements.changed() => {
                    if result.is_err() { return; }
                    changes = rpc.lock().await.terminal_changes();
                }
            }
        }
    })
}

/// Terminate only the exact Codex background commands admitted by this session.
pub(super) async fn stop_background_commands(session: &CodexBinding) -> Result<(), ProviderError> {
    let rpc = session.rpc.lock().await.shared();
    stop_background_commands_using(session, &rpc).await
}

/// Collect a binding's terminals through an initialized socket on the same server.
pub(super) async fn stop_background_commands_using(
    session: &CodexBinding,
    rpc: &crate::transport::rpc::NativeRpc,
) -> Result<(), ProviderError> {
    let addresses = session
        .normalization
        .lock()
        .await
        .pending_background_addresses();
    let mut owned = HashMap::<String, std::collections::HashSet<String>>::new();
    for address in &addresses {
        let (thread, item) = session
            .normalization
            .lock()
            .await
            .native_tool(address)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::WrongInvocation,
                )
            })?;
        owned.entry(thread).or_default().insert(item);
    }
    for (thread_id, item_ids) in &owned {
        let rows = terminal_inventory_rpc(rpc, thread_id).await?;
        for row in rows.into_iter().filter(|row| {
            row.item_id
                .as_deref()
                .is_some_and(|id| item_ids.contains(id))
        }) {
            let process_id = row.process_id.as_deref().ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Protocol,
                )
            })?;
            let result = rpc
                .request::<TerminalTermination>(
                    "thread/backgroundTerminals/terminate",
                    requests::Terminate {
                        thread_id,
                        process_id,
                    },
                    ProviderOperation::ThreadClose,
                )
                .await?;
            if result.is_err() {
                return Err(failure(
                    ProviderOperation::ThreadClose,
                    ProviderFailureKind::Protocol,
                ));
            }
        }
        let remaining = terminal_inventory_rpc(rpc, thread_id).await?;
        if remaining.iter().any(|row| {
            row.item_id
                .as_deref()
                .is_some_and(|id| item_ids.contains(id))
        }) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Runtime,
            ));
        }
    }
    // Losing the binding socket has already closed its observation stream.
    if session.rpc.lock().await.transport_lost() {
        return Ok(());
    }
    for address in addresses {
        if let Some(event) = session
            .normalization
            .lock()
            .await
            .interrupt_background(&address)
        {
            publish_event(session, event).await?;
        }
    }
    Ok(())
}

pub(super) async fn terminal_inventory(
    session: &CodexBinding,
    thread_id: &str,
) -> Result<Vec<CodexTerminal>, ProviderError> {
    let rpc = session.rpc.lock().await.shared();
    terminal_inventory_rpc(&rpc, thread_id).await
}

async fn terminal_inventory_rpc(
    rpc: &crate::transport::rpc::NativeRpc,
    thread_id: &str,
) -> Result<Vec<CodexTerminal>, ProviderError> {
    let mut cursor = None::<String>;
    let mut seen = std::collections::HashSet::new();
    let mut rows = Vec::new();
    loop {
        let page = rpc
            .request::<TerminalPage>(
                "thread/backgroundTerminals/list",
                requests::Terminals {
                    thread_id,
                    limit: 100,
                    cursor: cursor.as_deref(),
                },
                ProviderOperation::ThreadClose,
            )
            .await?;
        let mut page = page.map_err(|source| {
            failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Protocol,
            )
            .with_source(source)
        })?;
        let next = page.next_cursor.take();
        rows.extend(page.rows());
        let Some(next) = next else {
            break;
        };
        if !seen.insert(next.to_owned()) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderFailureKind::Protocol,
            ));
        }
        cursor = Some(next);
    }
    Ok(rows)
}
