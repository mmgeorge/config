//! Keep a root turn's todo list live only while its foreground owns the binding.

use super::{ForegroundTransaction, HarnessBroker, OwnerObservation, native_turn_address};
use crate::buffer::session::SessionPresentation;
use crate::provider::{HarnessEvent, NativeBindingStatus, Provider, ProviderError, ScopeOwner};
use anyhow::Result;
use forge_provider_api::{BindingId, ProviderEvent, Todo, TurnAddress, TurnEvent};
use futures_util::future::{BoxFuture, MaybeDone, maybe_done};
use std::pin::Pin;
use std::sync::{Arc, Mutex};

type Read = BoxFuture<'static, Result<Vec<Todo>, ProviderError>>;

#[derive(Default)]
enum RefreshState {
    #[default]
    Idle,
    Reading(MaybeDone<Read>),
    ReadAgain(MaybeDone<Read>),
}

impl RefreshState {
    fn signal(&mut self, start: impl FnOnce() -> Read) {
        *self = match std::mem::take(self) {
            Self::Idle => Self::Reading(maybe_done(start())),
            Self::Reading(read) | Self::ReadAgain(read) => Self::ReadAgain(read),
        };
    }

    async fn read(&mut self) {
        match self {
            Self::Idle => std::future::pending().await,
            Self::Reading(read) | Self::ReadAgain(read) => read.await,
        }
    }

    fn complete(
        &mut self,
        start: impl FnOnce() -> Read,
    ) -> Option<Result<Vec<Todo>, ProviderError>> {
        // A queued wake can outlive its turn. Only the original future owns the result.
        let result = match self {
            Self::Idle => return None,
            Self::Reading(read) | Self::ReadAgain(read) => Pin::new(read).take_output()?,
        };
        if matches!(std::mem::take(self), Self::ReadAgain(_)) {
            self.signal(start);
            return None;
        }
        Some(result)
    }
}

/// Own the pending provider future and the rows it published across foreground polls.
pub(super) struct TodoRefresh {
    turn: TurnAddress,
    binding: BindingId,
    state: RefreshState,
    todos: Vec<Todo>,
    presentation: Arc<Mutex<SessionPresentation>>,
}

impl TodoRefresh {
    fn apply(&mut self, result: Result<Vec<Todo>, ProviderError>) -> Result<bool> {
        let todos = result.unwrap_or_else(|error| {
            tracing::warn!(%error, turn_id = %self.turn.turn_id, "failed to read foreground todos");
            Vec::new()
        });
        if todos == self.todos {
            return Ok(false);
        }
        self.publish(&todos)?;
        self.todos = todos;
        Ok(true)
    }

    fn publish(&self, todos: &[Todo]) -> Result<()> {
        self.presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
            .set_todos(todos)
    }
}

impl Drop for TodoRefresh {
    fn drop(&mut self) {
        if !self.todos.is_empty()
            && let Err(error) = self.publish(&[])
        {
            tracing::warn!(%error, "failed to clear foreground todos");
        }
    }
}

/// Consume todo signals before ordinary observation delivery, including stale and child signals.
pub(super) fn observe(
    broker: &HarnessBroker,
    transaction: &mut ForegroundTransaction,
    observation: &OwnerObservation,
) -> bool {
    let OwnerObservation::Event(native @ HarnessEvent::Native { source, event, .. }) = observation
    else {
        return false;
    };
    if !matches!(
        event.as_ref(),
        ProviderEvent::Turn {
            event: TurnEvent::TodosChanged,
            ..
        }
    ) {
        return false;
    }
    let Some(turn) = native_turn_address(native) else {
        return true;
    };
    let binding = &source.binding_id;
    if !current(transaction, &turn, binding, &broker.provider) {
        return true;
    }
    if transaction
        .todos
        .as_ref()
        .is_some_and(|refresh| refresh.turn != turn || &refresh.binding != binding)
    {
        transaction.todos = None;
    }
    let refresh = transaction.todos.get_or_insert_with(|| TodoRefresh {
        turn,
        binding: binding.clone(),
        state: RefreshState::Idle,
        todos: Vec::new(),
        presentation: broker.presentation.clone(),
    });
    refresh
        .state
        .signal(|| start(&broker.provider, &refresh.turn, binding));
    true
}

/// Poll the retained future without a broker or presentation lock.
pub(super) async fn read(refresh: &mut Option<TodoRefresh>) {
    match refresh {
        Some(refresh) => refresh.state.read().await,
        None => std::future::pending().await,
    }
}

/// Reject late replies and collapse changes during one read into one replacement read.
pub(super) fn complete(
    broker: &HarnessBroker,
    transaction: &mut ForegroundTransaction,
) -> Result<bool> {
    retain_current(broker, transaction);
    let Some(refresh) = transaction.todos.as_mut() else {
        return Ok(false);
    };
    let Some(result) = refresh
        .state
        .complete(|| start(&broker.provider, &refresh.turn, &refresh.binding))
    else {
        return Ok(false);
    };
    refresh.apply(result)
}

/// Cancel an obsolete read and remove its rows at the same foreground transition.
pub(super) fn retain_current(broker: &HarnessBroker, transaction: &mut ForegroundTransaction) {
    if transaction.todos.as_ref().is_some_and(|refresh| {
        !current(
            transaction,
            &refresh.turn,
            &refresh.binding,
            &broker.provider,
        )
    }) {
        transaction.todos = None;
    }
}

fn current(
    transaction: &ForegroundTransaction,
    turn: &TurnAddress,
    binding: &BindingId,
    provider: &Provider,
) -> bool {
    let owner = turn.scope.owner();
    owner.is_root()
        && turn.scope == transaction.state.scope
        && transaction.collection.is_none()
        && !transaction.failure_cleanup_active
        && transaction.finalization.is_none()
        && !transaction
            .native
            .cancellation
            .requested
            .load(std::sync::atomic::Ordering::Acquire)
        && transaction
            .state
            .interaction
            .record()
            .turn
            .last()
            .is_some_and(|active| active.provider() == turn && active.completed().is_none())
        && matches!(
            provider.binding_source_status(binding, &owner, Some(&turn.thread_id)),
            Ok(NativeBindingStatus::Active)
        )
}

fn start(provider: &Arc<Provider>, turn: &TurnAddress, binding: &BindingId) -> Read {
    let provider = provider.clone();
    let binding = binding.clone();
    let owner = turn.scope.owner();
    Box::pin(async move { provider.get_todos(&owner, &binding).await })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::mock_response::MockResponseCommand;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_provider_api::TodoStatus;
    use forge_provider_api::testing::{
        TestHoldId, TestMessageContent, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    use serde_json::json;

    #[tokio::test]
    async fn failed_read_and_owner_retirement_remove_rows_and_cancel_unfinished_reads() -> Result<()>
    {
        let presentation = Arc::new(Mutex::new(SessionPresentation::new("todos".into())));
        presentation.lock().unwrap().initialize(Vec::new())?;
        let status = presentation
            .lock()
            .unwrap()
            .open(
                DocumentId("todo-test".into()),
                ViewId("todo-view".into()),
                Default::default(),
            )?
            .status
            .document;
        let visible = || -> Result<bool> {
            Ok(presentation
                .lock()
                .unwrap()
                .snapshot(&status)?
                .block
                .iter()
                .any(|block| block.id.0 == "harness:todos"))
        };
        let turn = crate::provider::test_support::address(&crate::provider::InvocationScope {
            thread_id: crate::provider::ThreadOwner::root("todos").thread_id(),
            exchange_id: "1".into(),
            turn_id: forge_provider_api::TurnId::new("1")?,
        });
        let mut refresh = TodoRefresh {
            turn,
            binding: BindingId::new("todo-binding")?,
            state: RefreshState::Idle,
            todos: Vec::new(),
            presentation: presentation.clone(),
        };
        let rows = vec![Todo {
            text: "Review".into(),
            status: TodoStatus::Pending,
        }];
        refresh.apply(Ok(rows.clone()))?;
        assert!(visible()?);
        refresh.apply(Err(ProviderError::Cancelled))?;
        assert!(!visible()?);
        assert!(refresh.todos.is_empty());
        refresh.apply(Ok(rows))?;
        assert!(visible()?);
        let (reply, response) = tokio::sync::oneshot::channel();
        refresh
            .state
            .signal(|| Box::pin(async { response.await.unwrap() }));
        assert!(futures_util::poll!(std::pin::pin!(refresh.state.read())).is_pending());
        drop(refresh);
        assert!(reply.send(Ok(Vec::new())).is_err());
        assert!(!visible()?);
        Ok(())
    }

    #[tokio::test]
    async fn repeated_signals_discard_one_read_and_schedule_one_replacement() {
        let mut state = RefreshState::Idle;
        state.signal(|| Box::pin(async { Err(ProviderError::Cancelled) }));
        state.signal(|| panic!("started a concurrent read"));
        state.signal(|| panic!("started a third read"));
        state.read().await;
        assert!(
            state
                .complete(|| Box::pin(async { Ok(Vec::new()) }))
                .is_none()
        );
        assert!(state.complete(|| panic!("accepted a stale wake")).is_none());
        state.read().await;
        assert!(
            state
                .complete(|| panic!("started a redundant read"))
                .unwrap()
                .unwrap()
                .is_empty()
        );
        assert!(futures_util::poll!(std::pin::pin!(state.read())).is_pending());
    }

    #[tokio::test]
    async fn mock_todos_replace_clear_and_retire_with_the_foreground() -> Result<()> {
        let workspace = super::super::test::repository();
        crate::checks::configure_fixture(workspace.path());
        let data = tempfile::tempdir()?;
        let mut broker = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            serde_json::from_value(json!({
                "workspace":workspace.path(), "data_root":data.path(), "client_id":"todo-test",
                "provider":{"kind":"mock","command":["mock"]},
            }))?,
        )?;
        let session = broker.session.id.clone();
        let control = broker.provider.mock_response_control().unwrap();
        let presentation = broker.presentation.clone();
        let status = presentation
            .lock()
            .unwrap()
            .open(
                DocumentId("todo-test".into()),
                ViewId("todo-view".into()),
                Default::default(),
            )?
            .status
            .document;
        let current = || -> Result<Option<String>> {
            let snapshot = presentation.lock().unwrap().snapshot(&status)?;
            Ok(snapshot
                .block
                .iter()
                .find(|block| block.id.0 == "harness:todos")
                .map(|block| block.text.rows().collect::<Vec<_>>().join("\n")))
        };

        let expected = [Some("alpha"), Some("beta"), None, Some("gamma")];
        let mut steps = Vec::new();
        for (index, text) in expected.into_iter().enumerate() {
            steps.push(TestPromptStep::Todos {
                todos: text
                    .into_iter()
                    .map(|text| Todo {
                        text: text.into(),
                        status: TodoStatus::Pending,
                    })
                    .collect(),
            });
            steps.push(TestPromptStep::Barrier {
                id: TestHoldId::new(format!("todo-{index}"))?,
            });
        }
        steps.push(TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: "Finished".into(),
        });
        control
            .dispatch(
                &session,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: Default::default(),
                        steps,
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;

        let prompt = broker.submit_prompt(json!({"text":"Show progress"}));
        tokio::pin!(prompt);
        let observe = async {
            for (index, text) in expected.into_iter().enumerate() {
                let id = format!("todo-{index}");
                control
                    .dispatch(&session, MockResponseCommand::Wait { id: id.clone() })
                    .await?;
                loop {
                    let rows = current()?;
                    if rows.as_ref().map(|rows| rows.lines().count()) == text.map(|_| 2)
                        && text.is_none_or(|text| rows.unwrap().contains(text))
                    {
                        break;
                    }
                    tokio::task::yield_now().await;
                }
                control
                    .dispatch(&session, MockResponseCommand::Release { id })
                    .await?;
            }
            Ok::<(), anyhow::Error>(())
        };
        tokio::select! {
            result = &mut prompt => {
                result?;
                anyhow::bail!("foreground settled before the last todo read");
            }
            result = observe => result?,
        }
        prompt.await?;
        assert!(current()?.is_none());
        Ok(())
    }
}
