//! Own conversation rollback's native rewind outside broker ownership.
//!
//! Rollback keeps the provider conversation and rewinds it natively to the checkpoint of the last
//! retained exchange. A provider without native rewind makes conversation rollback unsupported;
//! Harness never reconstructs a conversation by replaying retained history into a new prompt.
use super::*;

/// Retain one native rewind request built while the broker still owns the session.
#[derive(Clone)]
pub(crate) struct NativeRewind {
    pub(super) request: ProviderRequest,
    pub(super) after: Option<String>,
}

/// Retain the native rewind and the owner identity its commit must still match.
pub(crate) struct ConversationRewind {
    session_id: String,
    expected_latest: String,
    exchanges: Vec<String>,
    expected_task: Option<crate::task::Task>,
    provider: Arc<Provider>,
    inbox: Arc<crate::provider::session_execution::SessionObservationInbox>,
    goal_controller: Arc<crate::task::SessionTaskController>,
    native: Option<NativeRewind>,
}

pub(crate) struct StoppedOpeningRewind {
    conversation: ConversationRewind,
    binding: forge_provider_api::BindingId,
    inputs: Vec<String>,
}

impl StoppedOpeningRewind {
    pub(crate) async fn run(&mut self) -> Result<()> {
        self.conversation.run_on_binding(Some(&self.binding)).await
    }
}

impl ConversationRewind {
    /// Rewind the provider conversation before host history records the rollback.
    ///
    /// The native request is idempotent, so a failed or uncertain attempt leaves the rollback
    /// uncommitted and a later attempt repeats the same rewind.
    pub(crate) async fn run(&mut self) -> Result<()> {
        self.run_on_binding(None).await
    }

    async fn run_on_binding(
        &mut self,
        stopped: Option<&forge_provider_api::BindingId>,
    ) -> Result<()> {
        anyhow::ensure!(
            foreground_failure::same_retraction_task(
                self.goal_controller.current()?.as_ref(),
                self.expected_task.as_ref()
            ),
            "task changed before conversation rewind"
        );
        if let Some(native) = &self.native {
            let result = if let Some(binding) = stopped {
                self.provider
                    .rewind_live_thread(
                        native.request.owner()?,
                        binding.clone(),
                        native.after.clone(),
                    )
                    .await
            } else {
                self.provider
                    .thread_rewind(native.request.clone(), native.after.clone())
                    .await
            };
            result.context("provider conversation rewind failed")?;
        }
        Ok(())
    }
}

impl HarnessBroker {
    /// Describe this session's provider for the shared conversation rewind rule.
    pub(super) fn rewind_provider(&self) -> Result<crate::exchange::rollback::RewindProvider<'_>> {
        Ok(crate::exchange::rollback::RewindProvider {
            label: &self.session.provider_label,
            capability: &self.capability,
            native_history: self.session.provider_session_id.is_some(),
            newest_session_compaction_ms: self.store.newest_session_compaction(&self.session.id)?,
        })
    }

    /// Select the checkpoint that ends the retained native conversation.
    ///
    /// Retained exchanges without provider turns never reached native history and are skipped.
    /// A retained exchange with provider turns but no reported checkpoint has no safe boundary,
    /// so rollback rejects it rather than discarding that exchange's native turns.
    pub(super) fn native_rewind(
        &self,
        exchanges: &[Exchange],
        first_removed: usize,
    ) -> Result<Option<NativeRewind>> {
        let Some(after) = crate::exchange::rollback::rewind_target(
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
    pub(super) fn prepare_conversation_rewind(
        &mut self,
        action: &Value,
        recovering: bool,
    ) -> Result<ConversationRewind> {
        anyhow::ensure!(
            self.agent_coordinator.active_count() == 0,
            "child execution must settle before conversation rollback"
        );
        if !recovering {
            self.require_restore_recovered()?;
        }
        let rollback = action
            .get("rollback")
            .context("undo requires rollback selection")?;
        anyhow::ensure!(
            rollback["scope"] == "conversation",
            "undo requires conversation rollback scope"
        );
        let requested = required_text(rollback, "exchange_id")?;
        let target = self.store.checkpoint_owner(&self.session.id, &requested)?;
        let expected_latest = required_text(rollback, "latest_exchange_id")?;
        let exchanges = self.store.list_exchange(&self.session.id)?;
        anyhow::ensure!(
            exchanges
                .last()
                .is_some_and(|exchange| exchange.id == expected_latest),
            "conversation changed; select the rollback interaction again"
        );
        let position = exchanges
            .iter()
            .position(|exchange| exchange.id == target)
            .context("rollback interaction disappeared")?;
        anyhow::ensure!(
            exchanges[position].disposition() == crate::exchange::HistoryDisposition::Current,
            "selected interaction has already been rolled back"
        );
        anyhow::ensure!(
            exchanges.iter().all(|exchange| exchange.is_finished()),
            "cancel or finish active work before conversation rollback"
        );
        let ids = exchanges[position..]
            .iter()
            .map(|exchange| exchange.id.clone())
            .collect::<Vec<_>>();
        self.store
            .require_settled_exchange_tree(&self.session.id, &ids)
            .context("rollback requires settled child work")?;
        let native = self.native_rewind(&exchanges, position)?;
        Ok(ConversationRewind {
            session_id: self.session.id.clone(),
            expected_latest,
            exchanges: ids,
            expected_task: self.task_controller.current()?,
            provider: self.provider.clone(),
            inbox: self.observer.session_events(),
            goal_controller: self.task_controller.clone(),
            native,
        })
    }

    /// Commit rollback only if the rewound provider and conversation still own the session.
    pub(crate) fn commit_conversation_rewind(
        &mut self,
        rewind: ConversationRewind,
    ) -> Result<Vec<SessionEvent>> {
        self.commit_conversation_rewind_with_task(rewind, true)
    }

    /// An early Stop removes provider history without changing the paused task.
    pub(crate) fn commit_stopped_opening_rewind(
        &mut self,
        stopped: StoppedOpeningRewind,
        operation: &str,
    ) -> Result<Vec<SessionEvent>> {
        let mut events = self.commit_conversation_rewind_with_task(stopped.conversation, false)?;
        let inputs = stopped
            .inputs
            .iter()
            .map(String::as_str)
            .collect::<Vec<_>>();
        let [opening, ..] = inputs.as_slice() else {
            anyhow::bail!("early Stop rewind lost its opening input");
        };
        if let Some(update) = self
            .observer
            .input
            .return_rewound_opening(operation, opening, &inputs)?
        {
            events.push(self.event("input_changed", serde_json::to_value(update)?)?);
        }
        Ok(events)
    }

    pub(super) fn prepare_stopped_opening_rewind(
        &mut self,
        exchange: &Exchange,
        scope: &crate::provider::InvocationScope,
        unread: &[&str],
    ) -> Result<Option<StoppedOpeningRewind>> {
        let [opening] = exchange.turn.as_slice() else {
            return Ok(None);
        };
        if !self.capability.native_conversation_rewind
            || exchange.state() != ExchangeState::Cancelled
            || !matches!(
                exchange.opening,
                crate::exchange::ExchangeOpening::User { .. }
            )
            || &opening.provider().scope != scope
            || exchange.tools().next().is_some()
            || opening.messages().iter().any(|message| {
                matches!(
                    message.kind(),
                    crate::turn::MessageKind::Assistant | crate::turn::MessageKind::Unknown
                ) && !message.text.is_empty()
            })
        {
            return Ok(None);
        }
        let Some(opening_id) = &exchange.input_message_id else {
            return Ok(None);
        };
        let Some(binding) = self.provider.ready_binding(&scope.owner()) else {
            return Ok(None);
        };
        let conversation = self.prepare_conversation_rewind(&json!({"rollback": {
            "scope": "conversation", "exchange_id": exchange.id, "latest_exchange_id": exchange.id,
        }}), false)?;
        if conversation.native.is_none() {
            return Ok(None);
        }
        let mut inputs = vec![opening_id.clone()];
        inputs.extend(
            exchange
                .input_nodes()
                .filter(|input| {
                    input.id != *opening_id
                        && input.consumption.is_consumed()
                        && input.submission_id.is_some()
                        && matches!(
                            &input.intent,
                            crate::exchange::InputIntent::User {
                                content: crate::input::UserInputContent::UserText { .. },
                            }
                        )
                })
                .map(|input| input.id.clone()),
        );
        inputs.extend(unread.iter().map(|id| (*id).to_owned()));
        Ok(Some(StoppedOpeningRewind {
            conversation,
            binding,
            inputs,
        }))
    }

    fn commit_conversation_rewind_with_task(
        &mut self,
        rewind: ConversationRewind,
        restore_task: bool,
    ) -> Result<Vec<SessionEvent>> {
        anyhow::ensure!(
            self.session.id == rewind.session_id
                && Arc::ptr_eq(&self.provider, &rewind.provider)
                && Arc::ptr_eq(&self.observer.session_events(), &rewind.inbox)
                && foreground_failure::same_retraction_task(
                    self.task_controller.current()?.as_ref(),
                    rewind.expected_task.as_ref()
                ),
            "rollback owner changed during conversation rewind"
        );
        let exchanges = self.store.list_exchange(&self.session.id)?;
        anyhow::ensure!(
            exchanges
                .last()
                .is_some_and(|exchange| exchange.id == rewind.expected_latest)
                && exchanges.iter().all(|exchange| exchange.is_finished()),
            "conversation changed during conversation rewind"
        );
        self.store
            .require_settled_exchange_tree(&self.session.id, &rewind.exchanges)
            .context("rollback requires settled child work")?;
        let mut session = self.session.clone();
        self.apply_rewound_conversation(&mut session, rewind.native.as_ref())?;
        if restore_task {
            self.task_controller.commit_rollback(
                &mut self.store,
                rewind.expected_task.as_ref().map(|task| &task.revision),
                &session,
                &exchanges,
                &rewind.exchanges,
                self.clock.now_ms(),
            )?;
        } else {
            self.task_controller.with_task_snapshot(|task| {
                anyhow::ensure!(
                    foreground_failure::same_retraction_task(
                        task.as_ref(),
                        rewind.expected_task.as_ref()
                    ),
                    "task changed during early Stop rewind"
                );
                self.store.record_rollback(&session, &rewind.exchanges)
            })?;
        }
        session.active_task = self.task_controller.current()?;
        self.session = session;
        self.context_usage_fresh = false;
        // The session's first exchange named it; with no exchange left current, neither is that name.
        if let Some(first) = exchanges.first() {
            self.release_automatic_session_name(&first.prompt)?;
        }
        self.rolled_back_events(&rewind.exchanges)
    }

    /// Record that native history now ends at the rewind checkpoint.
    ///
    /// Context usage and the compaction marker describe the discarded history, so the next
    /// provider report replaces them.
    pub(super) fn apply_rewound_conversation(
        &self,
        session: &mut crate::session::HarnessSession,
        native: Option<&NativeRewind>,
    ) -> Result<()> {
        if let Some(native) = native {
            session.provider_checkpoint_id = native.after.clone();
        }
        session.context_usage = None;
        session.last_compaction_turn = None;
        session.acquire_lease(&self.client_id)?;
        session.updated_at_ms = self.clock.now_ms();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::{Compaction, CompactionState};
    use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};

    #[test]
    fn rewind_uses_the_latest_session_compaction_that_may_have_replaced_history() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let mut broker =
            crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
        let session_id = broker.session.id.clone();
        let thread_id = crate::provider::ThreadOwner::root(&session_id)
            .thread_id()
            .to_string();
        let event = |id: &str, created_at_ms, started_at_ms, state| SessionEventRecord {
            id: id.to_owned(),
            session_id: session_id.clone(),
            owner: TimelineOwner::session(&session_id),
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

        broker.store.save_session_event(&event(
            "completed",
            20,
            Some(10),
            CompactionState::Running,
        ))?;
        broker.store.save_session_event(&event(
            "completed",
            20,
            Some(10),
            CompactionState::Completed,
        ))?;
        broker.store.save_session_event(&event(
            "uncertain",
            30,
            None,
            CompactionState::Unconfirmed,
        ))?;
        broker.store.save_session_event(&event(
            "running",
            40,
            Some(40),
            CompactionState::Running,
        ))?;
        assert_eq!(
            broker.rewind_provider()?.newest_session_compaction_ms,
            Some(30)
        );

        broker
            .store
            .save_session_event(&event("uncertain", 30, None, CompactionState::Failed))?;
        assert_eq!(
            broker.rewind_provider()?.newest_session_compaction_ms,
            Some(10)
        );
        Ok(())
    }
}
