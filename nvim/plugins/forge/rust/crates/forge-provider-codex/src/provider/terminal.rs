//! Track background commands and collect only the requested terminal identities.

use super::CodexProvider;
use super::session::{CodexBinding, Revocation};
use super::turn::publish_event;
use crate::error::failure;
use crate::transport::requests;
use crate::transport::rpc::NativeRpc;
use forge_provider_api::error::{ProviderErrorKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_api::terminal::{TerminalId, TerminalInventory, TerminalInventoryError};
use forge_provider_api::{AdapterActivity, ProviderError, ProviderOperationError};
use forge_provider_runtime::running_operation;
use forge_provider_runtime::terminal::{TerminalRow, parse_snapshot};
use serde::Deserialize;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

impl CodexProvider {
    pub(super) async fn terminate_binding_terminal(
        &self,
        binding: &BindingId,
        terminal: &TerminalId,
    ) -> Result<(), ProviderError> {
        let identity: Option<[String; 2]> = serde_json::from_str(terminal.as_str()).ok();
        let Some([terminal_binding, terminal_id]) = identity else {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderErrorKind::Rejected,
            ));
        };
        if terminal_binding != binding.as_str() {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderErrorKind::Rejected,
            ));
        }
        let session = self.binding(binding).await?;
        let _admission = session.admission.lock().await;
        running_operation::check()?;
        if session.is_fenced() {
            return Err(failure(
                ProviderOperation::TerminalTerminate,
                ProviderErrorKind::BindingClosed,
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
                ProviderErrorKind::Rejected,
            ));
        }
        Ok(())
    }

    /// Observe the exact binding's shells under a retained read lease and bounded operation context.
    pub(super) async fn read_terminals(
        &self,
        binding: &BindingId,
    ) -> Result<TerminalInventory, ProviderError> {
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

/// Read one binding inventory under the same admission guard used by configuration changes.
async fn read_binding_terminals(
    session: &Arc<CodexBinding>,
) -> Result<TerminalInventory, ProviderError> {
    // A lifecycle change holds admission until it settles the binding, so this reads its result.
    let _admission = session.admission.lock().await;
    running_operation::check()?;
    if session.is_fenced() {
        return Err(failure(
            ProviderOperation::TerminalList,
            ProviderErrorKind::BindingClosed,
        ));
    }
    let thread_id = session.history_id();
    let waited = session
        .normalization
        .lock()
        .await
        .thread_foreground_command_items(thread_id.as_str());
    let rpc = session.rpc.lock().await.shared();
    let rows = read_terminal_rows(
        &rpc,
        thread_id.as_str(),
        ProviderOperation::TerminalList,
        |source| {
            let missing = ProviderOperationError::terminal_inventory(
                ProviderOperation::TerminalList,
                TerminalInventoryError::MissingInventory,
            );
            ProviderError::from(missing).with_source(source)
        },
    )
    .await?;
    let background = rows
        .iter()
        .filter(|row| {
            !row.item_id
                .as_ref()
                .is_some_and(|item| waited.contains(item))
        })
        .map(|row| TerminalRow {
            id: row.process_id.as_deref(),
            command: row.command.as_deref(),
        });
    let mut inventory = parse_snapshot(background).map_err(|error| {
        ProviderOperationError::terminal_inventory(ProviderOperation::TerminalList, error)
    })?;
    for row in &mut inventory.terminal {
        let identity = serde_json::to_string(&[session.binding.id.as_str(), row.id.as_str()])
            .map_err(|source| {
                failure(ProviderOperation::TerminalList, ProviderErrorKind::Protocol)
                    .with_source(source)
            })?;
        row.id = TerminalId::new(identity)?;
    }
    Ok(inventory)
}

/// Retain the terminal monitor independently of the turn reader.
pub(super) fn start_terminal_monitor(session: &Arc<CodexBinding>) -> tokio::task::JoinHandle<()> {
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
            if session.reached(Revocation::Closing) {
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
                    if session.reached(Revocation::Closing) {
                        return;
                    }
                    previous = None;
                    let failure = match error {
                        ProviderError::Failure { failure, .. } => failure,
                        _ => ProviderOperationError::new(
                            ProviderOperation::TerminalList,
                            ProviderErrorKind::Runtime,
                        )
                        .at_phase(
                            forge_provider_api::ProviderPhase::ReadingResult,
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
    rpc: &NativeRpc,
) -> Result<(), ProviderError> {
    let addresses = session
        .normalization
        .lock()
        .await
        .pending_background_addresses();
    let mut owned = HashMap::<String, HashSet<String>>::new();
    for address in &addresses {
        let (thread, item) = session
            .normalization
            .lock()
            .await
            .native_tool(address)
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::WrongInvocation,
                )
            })?;
        owned.entry(thread).or_default().insert(item);
    }
    for (thread_id, item_ids) in &owned {
        let rows = terminal_inventory(rpc, thread_id).await?;
        for row in rows.into_iter().filter(|row| {
            row.item_id
                .as_deref()
                .is_some_and(|id| item_ids.contains(id))
        }) {
            let process_id = row.process_id.as_deref().ok_or_else(|| {
                failure(ProviderOperation::ThreadClose, ProviderErrorKind::Protocol)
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
                    ProviderErrorKind::Protocol,
                ));
            }
        }
        let remaining = terminal_inventory(rpc, thread_id).await?;
        if remaining.iter().any(|row| {
            row.item_id
                .as_deref()
                .is_some_and(|id| item_ids.contains(id))
        }) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::Runtime,
            ));
        }
    }
    // Losing the binding socket has already closed its event stream.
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

/// List a thread's terminals before a close or configuration change releases them.
pub(super) async fn terminal_inventory(
    rpc: &NativeRpc,
    thread_id: &str,
) -> Result<Vec<CodexTerminal>, ProviderError> {
    let operation = ProviderOperation::ThreadClose;
    read_terminal_rows(rpc, thread_id, operation, |source| {
        failure(operation, ProviderErrorKind::Protocol).with_source(source)
    })
    .await
}

/// Collect every page of a thread's terminal list, using `malformed` to report an unreadable page.
async fn read_terminal_rows(
    rpc: &NativeRpc,
    thread_id: &str,
    operation: ProviderOperation,
    malformed: impl Fn(serde_json::Error) -> ProviderError,
) -> Result<Vec<CodexTerminal>, ProviderError> {
    let mut cursor = None::<String>;
    let mut seen = HashSet::new();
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
                operation,
            )
            .await?
            .map_err(&malformed)?;
        rows.extend(
            page.data
                .into_iter()
                .map(|entry| entry.0.unwrap_or_default()),
        );
        let Some(next) = page.next_cursor else {
            return Ok(rows);
        };
        if !seen.insert(next.clone()) {
            return Err(failure(operation, ProviderErrorKind::Protocol));
        }
        cursor = Some(next);
    }
}
