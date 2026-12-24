use super::*;

/// Reserve the selected fork, letting attached callers see its pinned history during the copy.
pub(super) async fn start_session_fork(
    registry: Arc<SessionRegistry>,
    session_id: String,
    params: crate::protocol::session::ForkSession,
    response_id: Option<u64>,
    attachment: Option<&Value>,
    target: crate::session::ForkTarget,
    message_sink: &MessageSender,
) -> Result<()> {
    let started = Instant::now();
    let source_session_id = params.session_id.as_deref().unwrap_or(&session_id);
    let mut timing = Vec::new();
    let source = registry.get(source_session_id).await;
    let provider = source
        .as_ref()
        .map(|handle| handle.provider_handle());
    let mut descriptor = match &provider {
        Some(provider) => provider.descriptor().clone(),
        None => {
            let saved = registry.saved_root(source_session_id)?;
            let kind = registry.runtime.providers.select(&saved.provider)?;
            registry.runtime.providers.resolve(&kind)?.descriptor()
        }
    };
    record_fork_timing(&mut timing, source_session_id, "service.source", started);
    descriptor.capability.live_fork = match &provider {
        Some(provider) => {
            provider
                .supports_live_fork(&crate::session::provider::ThreadIdentity::root(
                    source_session_id,
                ))
                .await
        }
        None => false,
    };
    let data_root = Path::new(&registry.initialize.data_root);
    let live_source = source
        .as_ref()
        .and_then(|source| source.session.try_lock().ok()?.live_fork_source());
    let pending = {
        let lease_started = Instant::now();
        let store = crate::history::writer::HistoryWriter::lease_for(data_root)?;
        record_fork_timing(
            &mut timing,
            source_session_id,
            "storage.select_lease_wait",
            lease_started,
        );
        let select_started = Instant::now();
        let pending = Session::select_fork(
            &store,
            &registry.runtime.settings_cache,
            &descriptor,
            &session_id,
            &params,
            target,
            live_source,
        )?;
        record_fork_timing(
            &mut timing,
            source_session_id,
            "storage.select_fork_boundary",
            select_started,
        );
        pending
    };
    // Capture the immutable rendering before native work. A cache miss leaves the normal read path.
    let fork_prefix = source
        .as_ref()
        .zip(pending.record.rendered_boundary())
        .and_then(|(source, (exchange_id, keep_inherited_prefix))| {
            let lock_started = Instant::now();
            let timeline = source.services.observer.timeline.lock().ok()?;
            record_fork_timing(
                &mut timing,
                source_session_id,
                "presentation.source_lock_wait",
                lock_started,
            );
            let capture_started = Instant::now();
            let prefix =
                timeline.capture_fork_prefix(&exchange_id.to_string(), keep_inherited_prefix);
            drop(timeline);
            record_fork_timing(
                &mut timing,
                source_session_id,
                "presentation.capture_prefix",
                capture_started,
            );
            prefix
        });

    let fork_notice = fork_prefix.as_ref().and(pending.notice.as_ref()).cloned();
    if provider.is_none()
        && let Some(request) = &pending.provider_request
    {
        ensure!(
            request.checkpoint_id.is_some(),
            "a saved conversation needs a native checkpoint to fork"
        );
    }
    let native_fork = pending.provider_request.is_some();
    let handle = if native_fork {
        // Editor attachments and fork callers share the same session handle.
        let child_started = Instant::now();
        let initialize = registry.initialize.clone();
        let runtime = registry.runtime.clone();
        let live = tokio::task::spawn_blocking(move || {
            Session::initialize_native_fork(initialize, runtime, pending, provider)
        })
        .await
        .context("fork reservation worker failed")??;
        let handle = SessionHandle::start(live)?;
        let child_id = handle.services.observer.session_id().to_owned();
        registry
            .sessions
            .write()
            .await
            .handles
            .insert(child_id.clone(), handle.clone());
        record_fork_timing(
            &mut timing,
            &child_id,
            "service.reserve_child",
            child_started,
        );
        handle
    } else {
        // A discussion with no native source can commit its standalone reservation immediately.
        let child_id = {
            let lease_started = Instant::now();
            let mut store = crate::history::writer::HistoryWriter::lease_for(data_root)?;
            record_fork_timing(
                &mut timing,
                source_session_id,
                "storage.commit_lease_wait",
                lease_started,
            );
            let commit_started = Instant::now();
            let child_id = store.commit_session_fork(pending.record, pending.creation, None)?;
            record_fork_timing(
                &mut timing,
                source_session_id,
                "storage.commit_child",
                commit_started,
            );
            child_id
        };
        let child_started = Instant::now();
        let handle = registry
            .resolve(&child_id)
            .await
            .context("open forked session")?;
        record_fork_timing(
            &mut timing,
            &child_id,
            "service.resolve_child",
            child_started,
        );
        handle
    };
    let child_id = handle.services.observer.session_id().to_owned();
    if let Some(prefix) = fork_prefix {
        let lock_started = Instant::now();
        let mut timeline = handle
            .services.observer.timeline
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session timeline lock poisoned"))?;
        record_fork_timing(
            &mut timing,
            &child_id,
            "presentation.child_lock_wait",
            lock_started,
        );
        let stage_started = Instant::now();
        timeline.stage_fork_prefix(prefix, fork_notice.as_ref())?;
        drop(timeline);
        record_fork_timing(
            &mut timing,
            &child_id,
            "presentation.stage_prefix",
            stage_started,
        );
    }
    if native_fork && attachment.is_none() {
        if response_id.is_some() {
            *handle
                .fork_timing
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(Vec::new());
        }
        let wait_started = Instant::now();
        if let Err(error) = handle.wait_for_provider(message_sink).await {
            let error = error.context("copy the selected native checkpoint");
            let cleanup = handle.stop_failed_session(true).await;
            registry.remove_if_current(&child_id, &handle).await;
            return Err(match cleanup {
                Ok(()) => error,
                Err(cleanup) => error.with_secondary(cleanup),
            });
        }
        if let Some(records) = handle
            .fork_timing
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
        {
            timing.extend(records);
        }
        record_fork_timing(
            &mut timing,
            &child_id,
            "service.await_provider",
            wait_started,
        );
    }
    let snapshot_started = Instant::now();
    let publication = handle.services.publications.live_boundary();
    let snapshot = handle.attachment_snapshot()?;
    let child = snapshot.session.clone();
    if let Some(response_id) = response_id {
        record_fork_timing(&mut timing, &child_id, "service.snapshot", snapshot_started);
        let result = crate::protocol::session::ForkSnapshot {
            snapshot,
            fork_performance: crate::protocol::session::ForkPerformance {
                total_ms: started.elapsed().as_secs_f64() * 1000.0,
                timing,
                provider_pending: native_fork && attachment.is_some(),
            },
        };
        handle
            .send_attached(response_id, publication, result, attachment, message_sink)
            .await?;
    }
    message_sink
        .send_event(SessionEvent::new(
            child_id,
            forge_protocol::contract::SessionEventName::SessionCreated,
            child,
        )?)
        .await?;
    if !native_fork && attachment.is_none() {
        handle.start_provider(message_sink).await;
    }
    Ok(())
}

/// Record individual stages as they finish, including lock wait apart from their owned work.
pub(super) fn record_fork_timing(
    records: &mut Vec<crate::session::provider::ProviderTimingRecord>,
    session_id: &str,
    phase: &'static str,
    started: Instant,
) {
    let duration_ms = started.elapsed().as_secs_f64() * 1000.0;
    tracing::info!(event_name = "startup.fork", session_id, phase, duration_ms);
    records.push(crate::session::provider::ProviderTimingRecord {
        phase: phase.into(),
        duration_ms,
    });
}
