//! Rewind the provider thread to the last retained exchange before rolling back history.
//! Providers that cannot rewind their own thread cannot support rollback.
use super::*;

/// Native request and checkpoint to restore.
#[derive(Clone)]
pub(crate) struct NativeRewind {
    pub(in crate::session) request: ProviderRequest,
    pub(in crate::session) after: Option<String>,
}

/// The provider thread, task and history selection captured before rollback.
pub(crate) struct ThreadRewind {
    session_id: String,
    expected_latest: String,
    exchanges: Vec<String>,
    expected_task: Option<crate::task::Task>,
    provider: Arc<Provider>,
    provider_events: Arc<crate::session::provider::threads::EventQueue>,
    tasks: Arc<crate::session::tasks::SessionTasks>,
    native: Option<NativeRewind>,
}

impl ThreadRewind {
    /// Rewind the provider thread before changing local history.
    ///
    /// The native request is idempotent, so a failed or uncertain attempt leaves the rollback
    /// uncommitted and a later attempt repeats the same rewind.
    pub(crate) async fn run(&mut self) -> Result<()> {
        crate::error::ensure!(
            crate::task::Task::matches_snapshot(
                self.tasks.current()?.as_ref(),
                self.expected_task.as_ref()
            ),
            "task changed before conversation rewind"
        );
        if let Some(native) = &self.native {
            self.provider
                .thread_rewind(native.request.clone(), native.after.clone())
                .await
                .context("provider conversation rewind failed")?;
        }
        Ok(())
    }
}

/// Describe which checkpoints the session can restore.
pub(in crate::session) fn rewind_provider(
    session: &Session,
) -> Result<crate::session::rollback::RewindProvider<'_>> {
    Ok(crate::session::rollback::RewindProvider {
        label: &session.info.provider_label,
        capability: &session.capability,
        native_history: session.info.provider_session_id.is_some(),
        newest_session_compaction_ms: crate::history::compaction::newest_session(&session.store, &session.info.id)?,
    })
}

/// Select the last checkpoint in retained provider history.
///
/// Retained exchanges without provider turns never reached native history and are skipped.
/// A retained exchange with provider turns but no reported checkpoint has no safe boundary,
/// so rollback rejects it rather than discarding that exchange's native turns.
fn native_rewind(
    session: &Session,
    exchanges: &[Exchange],
    first_removed: usize,
) -> Result<Option<NativeRewind>> {
    let Some(after) = crate::session::rollback::rewind_target(
        exchanges,
        first_removed,
        &rewind_provider(session)?,
    )?
    else {
        return Ok(None);
    };
    Ok(Some(NativeRewind {
        request: crate::session::provider_request::provider_request(session, ProviderInput::from_user_text(""), PromptMode::Chat)?,
        after,
    }))
}

/// Validate the selection and capture its native rewind before any history or file change.
pub(in crate::session) fn prepare_thread_rewind(
    session: &mut Session,
    requested: &str,
    expected_latest: &str,
    recovering: bool,
) -> Result<ThreadRewind> {
    if !recovering {
        crate::session::rollback_job::require_restore_recovered(session)?;
    }
    let target = crate::history::rollback::checkpoint_owner(&session.store, &session.info.id, requested)?;
    let exchanges = session.store.list_exchange(&session.info.id)?;
    crate::error::ensure!(
        exchanges
            .last()
            .is_some_and(|exchange| exchange.id == expected_latest),
        "conversation changed; select the rollback interaction again"
    );
    let position = exchanges
        .iter()
        .position(|exchange| exchange.id == target)
        .context("rollback interaction disappeared")?;
    crate::error::ensure!(
        exchanges[position].disposition() == crate::session::HistoryDisposition::Current,
        "selected interaction has already been rolled back"
    );
    crate::error::ensure!(
        exchanges.iter().all(|exchange| exchange.is_finished()),
        "cancel or finish active work before conversation rollback"
    );
    let ids = exchanges[position..]
        .iter()
        .map(|exchange| exchange.id.clone())
        .collect::<Vec<_>>();
    crate::history::rollback::require_settled_exchange_tree(&session.store, &session.info.id, &ids)
        .context("rollback requires settled child work")?;
    let native = native_rewind(session, &exchanges, position)?;
    Ok(ThreadRewind {
        session_id: session.info.id.clone(),
        expected_latest: expected_latest.to_owned(),
        exchanges: ids,
        expected_task: session.tasks.current()?,
        provider: session.provider_runtime.provider.clone(),
        provider_events: session.provider_events.current(),
        tasks: session.tasks.clone(),
        native,
    })
}

/// Apply the rollback if the provider, task and history still match the selection.
pub(in crate::session) fn apply_thread_rewind(
    live: &mut Session,
    rewind: ThreadRewind,
) -> Result<Vec<SessionUpdate>> {
    crate::error::ensure!(
        live.info.id == rewind.session_id
            && Arc::ptr_eq(&live.provider_runtime.provider, &rewind.provider)
            && Arc::ptr_eq(&live.provider_events.current(), &rewind.provider_events)
            && crate::task::Task::matches_snapshot(
                live.tasks.current()?.as_ref(),
                rewind.expected_task.as_ref()
            ),
        "rollback owner changed during conversation rewind"
    );
    let exchanges = live.store.list_exchange(&live.info.id)?;
    crate::error::ensure!(
        exchanges
            .last()
            .is_some_and(|exchange| exchange.id == rewind.expected_latest)
            && exchanges.iter().all(|exchange| exchange.is_finished()),
        "conversation changed during conversation rewind"
    );
    crate::history::rollback::require_settled_exchange_tree(&live.store, &live.info.id, &rewind.exchanges)
        .context("rollback requires settled child work")?;
    let mut session = live.info.clone();
    if let Some(native) = rewind.native {
        session.provider_checkpoint_id = native.after;
    }
    session.context_usage = None;
    session.acquire_lease(&live.client_id)?;
    session.updated_at_ms = live.clock.now_ms();
    live.tasks.commit_rollback(
        &mut live.store,
        rewind.expected_task.as_ref().map(|task| &task.revision),
        &session,
        &exchanges,
        &rewind.exchanges,
        live.clock.now_ms(),
    )?;
    live.info = session;
    live.view
        .record_context_usage(&live.info.id, live.info.context_usage.as_ref())?;
    // The provider no longer has the context measured on the discarded turn.
    live.context_growth.invalidate();
    if let Some(first) = rewind.exchanges.first()
        && !live.store.has_current_root_exchange(&live.info.id)?
    {
        live.release_automatic_session_name(first)?;
    }
    crate::session::rollback_job::rolled_back_events(live, &rewind.exchanges)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::provider::{Compaction, CompactionState};
    use crate::session::timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement};

    #[test]
    fn rewind_uses_the_latest_session_compaction_that_may_have_replaced_history() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let mut live = crate::session::test::fixture_state(workspace.path(), data.path());
        let session_id = live.info.id.clone();
        let thread_id = crate::session::provider::ThreadIdentity::root(&session_id)
            .thread_id()
            .to_string();
        let event = |id: &str, created_at_ms, started_at_ms, state| SessionEventRecord {
            id: id.to_owned(),
            session_id: session_id.clone(),
            placement: TimelinePlacement::session(&session_id),
            created_at_ms,
            detail: SessionEventKind::Compaction {
                compaction: Box::new(Compaction {
                    id: id.to_owned(),
                    thread_id: thread_id.clone(),
                    state,
                    manual: true,
                    started_at_ms,
                    completed_at_ms: None,
                    result: Default::default(),
                }),
            },
        };

        live.store.save_session_event(&event(
            "completed",
            20,
            Some(10),
            CompactionState::Running,
        ))?;
        live.store.save_session_event(&event(
            "completed",
            20,
            Some(10),
            CompactionState::Completed,
        ))?;
        live.store.save_session_event(&event(
            "uncertain",
            30,
            None,
            CompactionState::Unconfirmed,
        ))?;
        live.store
            .save_session_event(&event("running", 40, Some(40), CompactionState::Running))?;
        assert_eq!(
            rewind_provider(&live)?.newest_session_compaction_ms,
            Some(30)
        );

        live.store
            .save_session_event(&event("uncertain", 30, None, CompactionState::Failed))?;
        assert_eq!(
            rewind_provider(&live)?.newest_session_compaction_ms,
            Some(10)
        );
        Ok(())
    }
}
