//! Keep a root turn's todo list live only while its request owns the binding.

use super::{QueueItem, RunningTurn};
use crate::error::Result;
use crate::session::provider::{
    HarnessEvent, NativeBindingStatus, Provider, ProviderError, ThreadScope,
};
use crate::session::timeline::{SessionTimeline, TimelineChange};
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

/// Consume todo events here, including stale and child events.
pub(super) fn apply_change(
    provider: &Arc<Provider>,
    timeline: &Arc<Mutex<SessionTimeline>>,
    exchange: &crate::session::Exchange,
    running: &mut RunningTurn,
    event_item: &QueueItem,
) -> bool {
    let QueueItem::Event(native @ HarnessEvent::Native { source, event, .. }) = event_item else {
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
    if !current(exchange, running, &turn, binding, provider) {
        return true;
    }
    if running
        .todos
        .as_ref()
        .is_some_and(|refresh| refresh.turn != turn || &refresh.binding != binding)
    {
        running.todos = None;
    }
    let refresh = running.todos.get_or_insert_with(|| TodoRefresh {
        turn,
        binding: binding.clone(),
        state: RefreshState::Idle,
        timeline: Arc::clone(timeline),
    });
    refresh
        .state
        .signal(|| start(provider, &refresh.turn, binding));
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
    provider: &Arc<Provider>,
    exchange: &crate::session::Exchange,
    running: &mut RunningTurn,
) -> Result<Option<TimelineChange>> {
    retain_current(provider, exchange, running);
    let Some(refresh) = running.todos.as_mut() else {
        return Ok(None);
    };
    let Some(result) = refresh
        .state
        .complete(|| start(provider, &refresh.turn, &refresh.binding))
    else {
        return Ok(None);
    };
    refresh.apply(result)
}

/// Cancel an obsolete read and remove its rows at the same request transition.
pub(super) fn retain_current(
    provider: &Provider,
    exchange: &crate::session::Exchange,
    running: &mut RunningTurn,
) {
    if running.todos.as_ref().is_some_and(|refresh| {
        !current(exchange, running, &refresh.turn, &refresh.binding, provider)
    }) {
        running.todos = None;
    }
}

fn current(
    exchange: &crate::session::Exchange,
    running: &RunningTurn,
    turn: &TurnAddress,
    binding: &BindingId,
    provider: &Provider,
) -> bool {
    let thread = turn.scope.thread();
    thread.is_root()
        && turn.scope == *running.turn.scope()
        && !running.turn.stopping()
        && !running.turn.failing()
        && !running.turn.answered()
        && !running.turn.cancel_requested()
        && exchange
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
    async fn failed_read_and_end_of_turn_remove_rows_and_cancel_unfinished_reads() -> Result<()> {
        let timeline = Arc::new(Mutex::new(SessionTimeline::new("todos".into())));
        timeline
            .lock()
            .unwrap()
            .initialize_with_status(Vec::new(), None)?;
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
