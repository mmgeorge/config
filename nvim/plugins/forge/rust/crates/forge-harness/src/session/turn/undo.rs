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
    expected_task: Option<crate::session::tasks::Task>,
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
            crate::session::tasks::Task::matches_snapshot(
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

impl Session {
    /// Describe which checkpoints the session can restore.
    pub(in crate::session) fn rewind_provider(
        &self,
    ) -> Result<crate::session::rollback::RewindProvider<'_>> {
        Ok(crate::session::rollback::RewindProvider {
            label: &self.info.provider_label,
            capability: &self.capability,
            native_history: self.info.provider_session_id.is_some(),
            newest_session_compaction_ms: self.store.newest_session_compaction(&self.info.id)?,
        })
    }

    /// Select the last checkpoint in retained provider history.
    ///
    /// Retained exchanges without provider turns never reached native history and are skipped.
    /// A retained exchange with provider turns but no reported checkpoint has no safe boundary,
    /// so rollback rejects it rather than discarding that exchange's native turns.
    pub(in crate::session) fn native_rewind(
        &self,
        exchanges: &[Exchange],
        first_removed: usize,
    ) -> Result<Option<NativeRewind>> {
        let Some(after) = crate::session::rollback::rewind_target(
            exchanges,
            first_removed,
            &self.rewind_provider()?,
        )?
        else {
            return Ok(None);
        };
        Ok(Some(NativeRewind {
            request: self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
            after,
        }))
    }

    /// Validate the selection and capture its native rewind before any history or file change.
    pub(in crate::session) fn prepare_thread_rewind(
        &mut self,
        requested: &str,
        expected_latest: &str,
        recovering: bool,
    ) -> Result<ThreadRewind> {
        if !recovering {
            self.require_restore_recovered()?;
        }
        let target = self.store.checkpoint_exchange_id(&self.info.id, requested)?;
        let exchanges = self.store.list_exchange(&self.info.id)?;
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
        self.store
            .require_settled_exchange_tree(&self.info.id, &ids)
            .context("rollback requires settled child work")?;
        let native = self.native_rewind(&exchanges, position)?;
        Ok(ThreadRewind {
            session_id: self.info.id.clone(),
            expected_latest: expected_latest.to_owned(),
            exchanges: ids,
            expected_task: self.tasks.current()?,
            provider: self.provider_runtime.provider.clone(),
            provider_events: self.observer.session_events(),
            tasks: self.tasks.clone(),
            native,
        })
    }

    /// Apply the rollback if the provider, task and history still match the selection.
    pub(crate) fn apply_thread_rewind(
        &mut self,
        rewind: ThreadRewind,
    ) -> Result<Vec<SessionEvent>> {
        crate::error::ensure!(
            self.info.id == rewind.session_id
                && Arc::ptr_eq(&self.provider_runtime.provider, &rewind.provider)
                && Arc::ptr_eq(&self.observer.session_events(), &rewind.provider_events)
                && crate::session::tasks::Task::matches_snapshot(
                    self.tasks.current()?.as_ref(),
                    rewind.expected_task.as_ref()
                ),
            "rollback owner changed during conversation rewind"
        );
        let exchanges = self.store.list_exchange(&self.info.id)?;
        crate::error::ensure!(
            exchanges
                .last()
                .is_some_and(|exchange| exchange.id == rewind.expected_latest)
                && exchanges.iter().all(|exchange| exchange.is_finished()),
            "conversation changed during conversation rewind"
        );
        self.store
            .require_settled_exchange_tree(&self.info.id, &rewind.exchanges)
            .context("rollback requires settled child work")?;
        let mut session = self.info.clone();
        if let Some(native) = rewind.native {
            session.provider_checkpoint_id = native.after;
        }
        session.context_usage = None;
        session.acquire_lease(&self.client_id)?;
        session.updated_at_ms = self.clock.now_ms();
        self.tasks.commit_rollback(
            &mut self.store,
            rewind.expected_task.as_ref().map(|task| &task.revision),
            &session,
            &exchanges,
            &rewind.exchanges,
            self.clock.now_ms(),
        )?;
        self.info = session;
        self.observer
            .record_context_usage(&self.info.id, self.info.context_usage.as_ref())?;
        // The provider no longer has the context measured on the discarded turn.
        self.context_growth.invalidate();
        if let Some(first) = rewind.exchanges.first()
            && !self.store.has_current_root_exchange(&self.info.id)?
        {
            self.release_automatic_session_name(first)?;
        }
        self.rolled_back_events(&rewind.exchanges)
    }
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
        let mut live =
            crate::session::test::fixture_state(workspace.path(), data.path());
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
        live.store.save_session_event(&event(
            "running",
            40,
            Some(40),
            CompactionState::Running,
        ))?;
        assert_eq!(
            live
                .rewind_provider()?
                .newest_session_compaction_ms,
            Some(30)
        );

        live.store.save_session_event(&event(
            "uncertain",
            30,
            None,
            CompactionState::Failed,
        ))?;
        assert_eq!(
            live
                .rewind_provider()?
                .newest_session_compaction_ms,
            Some(10)
        );
        Ok(())
    }
}
