//! Hand the committed native fork boundary to the provider owner.

use super::{
    MessageSender, ProviderForkGate, ProviderForkState, SessionController,
    SessionControllerRegistry, complete_fork_gate, run_provider_fork,
};
use anyhow::{Context, Result, ensure};
use forge_protocol::message::SessionEvent;
use serde_json::json;
use std::sync::Arc;
use std::time::Duration;
use tokio::{
    sync::{oneshot, watch},
    task::JoinSet,
};
use tokio_util::sync::CancellationToken;

/// Advance the current durable fork record for one child by its stored local turn pin.
///
/// The implementation advances the saved fork record and returns the committed
/// projected state. Its arguments identify the child, source session, and selected local turn.
pub(super) type Advance = dyn Fn(&str, &str, &str) -> Result<ProviderForkState> + Send + Sync;

/// One admitted or reopened child, with the writer subscription that wakes its durable probe.
pub(super) struct WaitingFork {
    pub(super) source_session: String,
    pub(super) turn: String,
    writer: crate::storage::writer::HistoryWriter,
    advance: Arc<Advance>,
}

/// Subscribe before probing a child owned by this registry.
pub(super) fn waiting(
    registry: &SessionControllerRegistry,
    child: Arc<SessionController>,
    source_session: String,
    turn: String,
) -> Result<WaitingFork> {
    let root = std::path::Path::new(&registry.initialize.data_root);
    let writer = crate::storage::writer::HistoryWriter::for_root(root)?;
    let advance = Arc::new(move |_: &str, source: &str, turn: &str| {
        child
            .broker
            .blocking_lock()
            .advance_event_fork(source, turn)
    });
    Ok(WaitingFork {
        source_session,
        turn,
        writer,
        advance,
    })
}

/// Restart a pinned wait for a reopened child, sharing one running gate across callers.
pub(super) async fn resume_waiting(
    registry: &Arc<SessionControllerRegistry>,
    child: &Arc<SessionController>,
    sink: &MessageSender,
) -> Result<Option<Arc<ProviderForkGate>>> {
    let child_id = child.observer.session_id();
    let mut tasks = registry.fork_task.lock().await;
    ensure!(
        !child
            .input_stopping
            .load(std::sync::atomic::Ordering::Acquire),
        "Harness session is closing"
    );
    if let Some(gate) = registry
        .provider_fork_by_id
        .read()
        .await
        .get(child_id)
        .cloned()
    {
        return Ok(Some(gate));
    }
    let broker = child.broker.lock().await;
    let ProviderForkState::WaitingForTurn {
        source_session_id,
        turn_id,
    } = broker.provider_fork_state()
    else {
        return Ok(None);
    };
    drop(broker);
    let waiting = waiting(registry, Arc::clone(child), source_session_id, turn_id)?;
    let gate = ProviderForkGate::new();
    registry
        .provider_fork_by_id
        .write()
        .await
        .insert(child_id.to_owned(), Arc::clone(&gate));
    spawn_waiting(
        registry,
        &mut tasks,
        Arc::clone(child),
        Arc::clone(&gate),
        waiting,
        None,
        sink.clone(),
    );
    Ok(Some(gate))
}

/// Run the waiting phase under the existing fork gate, then hand it to native preparation.
///
/// The event-backed admission route registers the gate before opening the child and supplies
/// a commit subscription before the first probe. A resumed child may omit the announcement
/// fence because its creation is already visible.
pub(super) fn spawn_waiting(
    registry: &Arc<SessionControllerRegistry>,
    tasks: &mut JoinSet<()>,
    child: Arc<SessionController>,
    gate: Arc<ProviderForkGate>,
    waiting: WaitingFork,
    announcement: Option<oneshot::Receiver<()>>,
    sink: MessageSender,
) {
    let registry = Arc::clone(registry);
    tasks.spawn(async move {
        let child_id = child.observer.session_id().to_owned();
        let shutdown = registry.fork_wait_shutdown.subscribe();
        let host_running = !*shutdown.borrow();
        if host_running
            && announcement.is_none()
            && !registry
                .controller_by_id
                .read()
                .await
                .contains_key(&waiting.source_session)
        {
            // A previous host may have left the selected turn executing. Reopening the source
            // applies detached-owner recovery. A source leased elsewhere can still settle there.
            if let Err(error) = registry.resolve(&waiting.source_session).await {
                child.trace.record(
                    &child_id,
                    "service.fork.source_reopen_failed",
                    json!({"error": format!("{error:#}")}),
                );
            }
        }
        let boundary = wait_for_boundary(
            &child_id,
            &waiting.source_session,
            &waiting.turn,
            waiting.writer.commits(),
            shutdown,
            &gate.cancellation,
            waiting.advance,
        )
        .await;
        drop(waiting.writer);
        if let Some(announcement) = announcement {
            let _ = announcement.await;
        }
        let request = match boundary {
            Ok(state) => {
                install(&child, &sink, &waiting.source_session, &waiting.turn, state).await
            }
            Err(error) => Err(error),
        };
        match request {
            Ok(request) => {
                run_provider_fork(registry, child, gate, request, None, Ok(None), sink).await
            }
            Err(error) => {
                complete_fork_gate(&registry, &child_id, &gate, Err(format!("{error:#}"))).await
            }
        }
    });
}

async fn wait_for_boundary(
    child: &str,
    source: &str,
    turn: &str,
    mut commits: watch::Receiver<u64>,
    mut shutdown: watch::Receiver<bool>,
    cancellation: &CancellationToken,
    advance: Arc<Advance>,
) -> Result<ProviderForkState> {
    loop {
        ensure!(
            !*shutdown.borrow_and_update(),
            "host closed while awaiting source turn {turn}"
        );
        ensure!(
            !cancellation.is_cancelled(),
            "session stopped while awaiting source turn {turn}"
        );
        // Mark the observed revision before querying. A commit during or after the query keeps
        // changed() ready even when it lands before this task starts waiting.
        commits.borrow_and_update();
        let advance = Arc::clone(&advance);
        let identity = (child.to_owned(), source.to_owned(), turn.to_owned());
        let state = tokio::task::spawn_blocking(move || {
            let (child, source, turn) = identity;
            advance(&child, &source, &turn)
        })
        .await
        .context("fork boundary worker failed")??;
        match &state {
            ProviderForkState::WaitingForTurn {
                source_session_id,
                turn_id,
            } if source_session_id == source && turn_id == turn => {}
            ProviderForkState::Preparing {
                source_session_id, ..
            } if source_session_id == source => return Ok(state),
            ProviderForkState::BoundaryUnavailable {
                source_session_id,
                turn_id,
                ..
            } if source_session_id == source && turn_id == turn => return Ok(state),
            _ => anyhow::bail!("durable fork state changed while awaiting source turn {turn}"),
        }
        tokio::select! {
            () = cancellation.cancelled() => {},
            update = shutdown.changed() => {
                update.context("fork shutdown signal closed")?;
            }
            update = commits.changed() => {
                update.context("history writer stopped before the fork boundary settled")?;
            }
            // SQLite changes made by another host cannot notify this process's watch sender.
            _ = tokio::time::sleep(Duration::from_secs(1)) => {}
        }
    }
}

async fn install(
    child: &SessionController,
    sink: &MessageSender,
    source: &str,
    turn: &str,
    state: ProviderForkState,
) -> Result<crate::provider::ProviderForkRequest> {
    child
        .exchange_owner
        .attach_publications(sink.clone())
        .await?;
    let failure = match &state {
        ProviderForkState::BoundaryUnavailable { message, .. } => Some(message.clone()),
        _ => None,
    };
    let (request, events) = {
        let mut broker = child.broker.lock().await;
        let request = broker.install_committed_fork_boundary(source, turn, state)?;
        let changes = broker.provider_fork_status_events();
        let mut events = changes.unwrap_or_else(|error| {
            child.trace.record(
                child.observer.session_id(),
                "service.fork.status_failed",
                json!({"error": format!("{error:#}")}),
            );
            Vec::new()
        });
        if failure.is_some() {
            events.push(SessionEvent {
                session_id: child.observer.session_id().to_owned(),
                event: "session_fork_failed".into(),
                payload: json!({"snapshot": broker.snapshot()?, "timing": []}),
            });
        }
        (request, events)
    };
    for event in events {
        if let Err(error) = child.publish_request_event(event, sink).await {
            child.trace.record(
                child.observer.session_id(),
                "service.fork.status_failed",
                json!({"error": format!("{error:#}")}),
            );
            break;
        }
    }
    request.with_context(|| {
        failure.unwrap_or_else(|| "fork boundary produced no provider request".into())
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::ProviderForkPoint;
    use std::sync::atomic::{AtomicUsize, Ordering};

    #[tokio::test]
    async fn commit_between_probe_and_wait_still_advances_exact_boundary() -> Result<()> {
        let (committed, commits) = watch::channel(0);
        let (_stop, shutdown) = watch::channel(false);
        let attempts = Arc::new(AtomicUsize::new(0));
        let advance = {
            let attempts = Arc::clone(&attempts);
            Arc::new(move |child: &str, source: &str, turn: &str| {
                assert_eq!(child, "child");
                assert_eq!(source, "source");
                assert_eq!(turn, "selected");
                if attempts.fetch_add(1, Ordering::Relaxed) == 0 {
                    committed.send_replace(1);
                    return Ok(ProviderForkState::WaitingForTurn {
                        source_session_id: "source".into(),
                        turn_id: "selected".into(),
                    });
                }
                Ok(ProviderForkState::Preparing {
                    source_session_id: "source".into(),
                    point: ProviderForkPoint {
                        provider_session_id: Some("native-source".into()),
                        checkpoint_id: Some("selected-checkpoint".into()),
                    },
                })
            })
        };
        let state = wait_for_boundary(
            "child",
            "source",
            "selected",
            commits,
            shutdown,
            &CancellationToken::new(),
            advance,
        )
        .await?;
        assert!(matches!(state, ProviderForkState::Preparing { point, .. }
            if point.checkpoint_id.as_deref() == Some("selected-checkpoint")));
        assert_eq!(attempts.load(Ordering::Relaxed), 2);
        Ok(())
    }

    #[tokio::test]
    async fn stopped_session_leaves_its_waiting_fork_for_resume() {
        let (_committed, commits) = watch::channel(0);
        let (_stop, shutdown) = watch::channel(false);
        let cancellation = CancellationToken::new();
        cancellation.cancel();
        let result = wait_for_boundary(
            "child",
            "source",
            "selected",
            commits,
            shutdown,
            &cancellation,
            Arc::new(|_, _, _| anyhow::bail!("cancelled fork probed history")),
        )
        .await;
        assert_eq!(
            result.unwrap_err().to_string(),
            "session stopped while awaiting source turn selected"
        );
    }

    #[tokio::test]
    async fn reopened_fork_observes_a_finish_before_any_new_notification() -> Result<()> {
        let (_committed, commits) = watch::channel(0);
        let (_stop, shutdown) = watch::channel(false);
        let state = wait_for_boundary(
            "child",
            "source",
            "selected",
            commits,
            shutdown,
            &CancellationToken::new(),
            Arc::new(|_, _, _| {
                Ok(ProviderForkState::BoundaryUnavailable {
                    source_session_id: "source".into(),
                    turn_id: "selected".into(),
                    message: "missing checkpoint".into(),
                })
            }),
        )
        .await?;
        assert!(
            matches!(state, ProviderForkState::BoundaryUnavailable { turn_id, .. } if turn_id == "selected")
        );
        Ok(())
    }

    #[tokio::test]
    async fn a_replaced_pin_never_enters_native_preparation() {
        let (_committed, commits) = watch::channel(0);
        let (_stop, shutdown) = watch::channel(false);
        let result = wait_for_boundary(
            "child",
            "source",
            "selected",
            commits,
            shutdown,
            &CancellationToken::new(),
            Arc::new(|_, _, _| {
                Ok(ProviderForkState::WaitingForTurn {
                    source_session_id: "source".into(),
                    turn_id: "other-turn".into(),
                })
            }),
        )
        .await;
        assert!(
            result
                .unwrap_err()
                .to_string()
                .contains("awaiting source turn selected")
        );
    }

    #[tokio::test(start_paused = true)]
    async fn external_commit_does_not_need_a_local_writer_wakeup() -> Result<()> {
        let (_committed, commits) = watch::channel(0);
        let (_stop, shutdown) = watch::channel(false);
        let attempts = Arc::new(AtomicUsize::new(0));
        let advance = {
            let attempts = Arc::clone(&attempts);
            Arc::new(move |_: &str, _: &str, _: &str| {
                if attempts.fetch_add(1, Ordering::Relaxed) == 0 {
                    return Ok(ProviderForkState::WaitingForTurn {
                        source_session_id: "source".into(),
                        turn_id: "selected".into(),
                    });
                }
                Ok(ProviderForkState::Preparing {
                    source_session_id: "source".into(),
                    point: ProviderForkPoint {
                        provider_session_id: Some("native-source".into()),
                        checkpoint_id: Some("selected-checkpoint".into()),
                    },
                })
            })
        };
        let state = wait_for_boundary(
            "child",
            "source",
            "selected",
            commits,
            shutdown,
            &CancellationToken::new(),
            advance,
        )
        .await?;
        assert!(matches!(state, ProviderForkState::Preparing { .. }));
        assert_eq!(attempts.load(Ordering::Relaxed), 2);
        Ok(())
    }
}
