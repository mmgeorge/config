//! Keep a root turn's todo list live only while its foreground owns the binding.

use super::{RunningTurn, QueueItem, Session};
use crate::error::Result;
use crate::session::timeline::{SessionTimeline, TimelineChange};
use crate::session::provider::{
    HarnessEvent, NativeBindingStatus, Provider, ProviderError, ThreadScope,
};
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

/// Coalesce provider reads for the current turn. The timeline owns the visible rows.
pub(super) struct TodoRefresh {
    turn: TurnAddress,
    binding: BindingId,
    state: RefreshState,
    timeline: Arc<Mutex<SessionTimeline>>,
}

impl TodoRefresh {
    fn apply(&self, result: Result<Vec<Todo>, ProviderError>) -> Result<Option<TimelineChange>> {
        // Failed reads clear stale progress from the previous provider update.
        SessionTimeline::lock(&self.timeline)?.set_todos(result.unwrap_or_default())
    }
}

impl Drop for TodoRefresh {
    fn drop(&mut self) {
        if let Ok(mut timeline) = SessionTimeline::lock(&self.timeline) {
            let _ = timeline.set_todos(Vec::new());
        }
    }
}

/// Consume todo signals before ordinary observation delivery, including stale and child signals.
pub(super) fn observe(
    live: &Session,
    transaction: &mut RunningTurn,
    observation: &QueueItem,
) -> bool {
    let QueueItem::Event(native @ HarnessEvent::Native { source, event, .. }) = observation else {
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
    let Some(turn) = native.turn() else {
        return true;
    };
    let binding = &source.binding_id;
    if !current(
        transaction,
        &turn,
        binding,
        &live.provider_runtime.provider,
    ) {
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
        timeline: live.observer.timeline.clone(),
    });
    refresh.state.signal(|| {
        start(
            &live.provider_runtime.provider,
            &refresh.turn,
            binding,
        )
    });
    true
}

/// Poll the retained future without a session state or timeline lock.
pub(super) async fn read(refresh: &mut Option<TodoRefresh>) {
    match refresh {
        Some(refresh) => refresh.state.read().await,
        None => std::future::pending().await,
    }
}

/// Reject late replies and collapse changes during one read into one replacement read.
pub(super) fn complete(
    live: &Session,
    transaction: &mut RunningTurn,
) -> Result<Option<TimelineChange>> {
    retain_current(live, transaction);
    let Some(refresh) = transaction.todos.as_mut() else {
        return Ok(None);
    };
    let Some(result) = refresh.state.complete(|| {
        start(
            &live.provider_runtime.provider,
            &refresh.turn,
            &refresh.binding,
        )
    }) else {
        return Ok(None);
    };
    refresh.apply(result)
}

/// Cancel an obsolete read and remove its rows at the same foreground transition.
pub(super) fn retain_current(
    live: &Session,
    transaction: &mut RunningTurn,
) {
    if transaction.todos.as_ref().is_some_and(|refresh| {
        !current(
            transaction,
            &refresh.turn,
            &refresh.binding,
            &live.provider_runtime.provider,
        )
    }) {
        transaction.todos = None;
    }
}

fn current(
    transaction: &RunningTurn,
    turn: &TurnAddress,
    binding: &BindingId,
    provider: &Provider,
) -> bool {
    let thread = turn.scope.thread();
    thread.is_root()
        && turn.scope == transaction.context.scope
        && transaction.collection.is_none()
        && !transaction.failure_cleanup_active
        && transaction.finalization.is_none()
        && !transaction.native.cancellation.is_requested()
        && transaction
            .context
            .exchange
            .record()
            .turn
            .last()
            .is_some_and(|active| active.provider() == turn && active.completed().is_none())
        && matches!(
            provider.binding_source_status(binding, &thread, Some(&turn.thread_id)),
            Ok(NativeBindingStatus::Active)
        )
}

fn start(provider: &Arc<Provider>, turn: &TurnAddress, binding: &BindingId) -> Read {
    let provider = provider.clone();
    let binding = binding.clone();
    let thread = turn.scope.thread();
    Box::pin(async move { provider.get_todos(&thread, &binding).await })
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::identity::{DocumentId, ViewId};
    use forge_provider_api::TodoStatus;
    #[tokio::test]
    async fn failed_read_and_end_of_turn_remove_rows_and_cancel_unfinished_reads() -> Result<()>
    {
        let timeline = Arc::new(Mutex::new(SessionTimeline::new("todos".into())));
        timeline.lock().unwrap().initialize(Vec::new())?;
        let status = timeline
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
            Ok(timeline
                .lock()
                .unwrap()
                .snapshot(&status)?
                .block
                .iter()
                .any(|block| block.id.0 == "harness:todos"))
        };
        let turn = crate::session::provider::test_support::address(
            &crate::session::provider::InvocationScope {
                thread_id: crate::session::provider::ThreadIdentity::root("todos").thread_id(),
                exchange_id: "1".into(),
                turn_id: forge_provider_api::TurnId::new("1")?,
            },
        );
        let mut refresh = TodoRefresh {
            turn,
            binding: BindingId::new("todo-binding")?,
            state: RefreshState::Idle,
            timeline: timeline.clone(),
        };
        let rows = vec![Todo {
            text: "Review".into(),
            status: TodoStatus::Pending,
        }];
        assert!(refresh.apply(Ok(rows.clone()))?.is_some());
        assert!(refresh.apply(Ok(rows.clone()))?.is_none());
        assert!(visible()?);
        refresh.apply(Err(ProviderError::Cancelled))?;
        assert!(!visible()?);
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
}
