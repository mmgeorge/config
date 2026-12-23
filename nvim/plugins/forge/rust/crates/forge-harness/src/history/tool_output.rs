use crate::error::Result;
#[cfg(test)]
use crate::error::ensure;

use super::SqliteStore;
use crate::session::{Exchange, ToolEdit};

impl SqliteStore {
    /// Stage a tool lifecycle boundary in memory during a live exchange without SQLite I/O.
    ///
    /// Tool rows and final details are written in the single batched settlement transaction.
    /// Confirmed pending inputs tied to a succeeded tool are released from the in-memory inbox.
    pub(crate) fn stage_tool_in_memory(
        &mut self,
        source: &Exchange,
        edit: &ToolEdit,
        pending: Option<&super::pending_messages::PendingInbox>,
    ) -> Result<()> {
        let ToolEdit::Lifecycle(update) = edit else {
            return Ok(());
        };
        if let Some(inbox) = pending
            && let Some((_, _, execution)) = source.tool_history_record(&update.call)
            && matches!(
                execution.outcome.as_ref(),
                Some(forge_provider_api::ToolOutcome::Succeeded)
            )
        {
            let turn_id = update.call.turn.scope.turn_id.as_str();
            let item_id = update.call.item_id.as_str();
            for id in inbox.tool_confirmation_ids(turn_id, item_id) {
                inbox.remove(&id);
            }
            inbox.release_tool_confirmation(turn_id, item_id);
        }
        Ok(())
    }

    /// Retain a timeout notice when an approval observation ends its resident wait.
    #[cfg(test)]
    pub(crate) fn save_approval_observation(
        &mut self,
        exchange: &Exchange,
        event: &crate::session::provider::PermissionApprovalEvent,
        _previous: &crate::session::ApprovalObservationEdit,
    ) -> Result<()> {
        self.save_event_approval_wait(exchange, event)
    }

    /// Write one tool lifecycle boundary and retain intermediate metadata and output in memory.
    #[cfg(test)]
    pub(crate) fn save_tool(&mut self, source: &Exchange, edit: &ToolEdit) -> Result<()> {
        match edit {
            ToolEdit::Lifecycle(update) if update.updates_existing_tool() => {
                self.save_tool_lifecycle(source, update)
            }
            ToolEdit::Lifecycle(update) => {
                ensure!(
                    self.save_addressed_item_admission(source, None, Some(update))?,
                    "tool admission lost its original owner"
                );
                Ok(())
            }
            ToolEdit::Metadata(_) | ToolEdit::Append(_) | ToolEdit::Replace(_) => Ok(()),
        }
    }

    /// Commit one existing tool and its occupancy without rewriting the exchange header.
    #[cfg(test)]
    pub(crate) fn save_tool_lifecycle(
        &mut self,
        exchange: &Exchange,
        update: &crate::session::ToolLifecycleUpdate,
    ) -> Result<()> {
        ensure!(
            update.updates_existing_tool(),
            "tool lifecycle requires an existing tool owner"
        );
        if let Some(failure) = self.history_write_failure(&exchange.session_id) {
            return Err(failure.into());
        }
        self.event_save_existing_tool(exchange, update)
    }

    /// Load saved display metadata.
    pub(crate) fn list_exchange_metadata(&self, session: &str) -> Result<Vec<Exchange>> {
        self.list_exchange(session)
    }

    /// Read saved timeline metadata.
    pub(crate) fn load_exchange_metadata(&self, id: &str) -> Result<Option<Exchange>> {
        self.load_event_exchange_metadata(id)
    }

    /// Find a root exchange by its opening input without loading tool output or unrelated exchanges.
    pub(crate) fn load_input_exchange(
        &self,
        session: &str,
        input: &str,
    ) -> Result<Option<Exchange>> {
        self.load_event_input_exchange(session, input)
    }
}

#[cfg(test)]
mod tests {
    use crate::error::Context;
    use std::collections::BTreeSet;

    use super::*;
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent,
        TextUpdate, ToolCompletion, ToolDescriptor, ToolInputUpdate, ToolItemEvent, ToolOutcome,
        TurnEvent, turn::TurnStarted,
    };

    /// Give each fixture a real owned turn before the operation under test.
    fn open_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
    ) -> Result<crate::session::provider::TurnAddress> {
        store.save_allocated_exchange_opening(exchange, None, None)?;
        let address = crate::history::test::next_indexed_turn_address(store, exchange)?;
        {
            start_indexed_fixture_turn(store, exchange, &address)?;
        }
        Ok(address)
    }

    fn start_indexed_fixture_turn(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::session::provider::TurnAddress,
    ) -> Result<()> {
        super::super::test::seed_event_turn_request(store, &address.scope, 20)?;
        let event = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(30)),
        };
        let start =
            crate::session::fixture::start(exchange, &address.scope.clone().into(), &event)?
                .context("fixture native turn start")?;
        assert!(store.save_native_turn_start(exchange, &start, &[])?);
        Ok(())
    }

    /// Commit the same native tool admission and activity observations as the foreground.
    fn open_indexed_fixture_tool(
        store: &mut SqliteStore,
        exchange: &mut Exchange,
        address: &crate::session::provider::TurnAddress,
        item: &ItemId,
        title: &str,
        at: i64,
    ) -> Result<()> {
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item.clone(),
            event,
        };
        let scope = address.scope.clone().into();
        let opened = crate::session::fixture::lifecycle(exchange.observe_provider_evidence(
            &scope,
            &event(ItemEvent::Started(ItemStart::CommandExecution(
                ToolDescriptor {
                    name: "exec".into(),
                    title: title.into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::absent(),
                },
            ))),
            at,
            Vec::new(),
        )?)
        .context("fixture tool opening")?;
        assert!(store.save_addressed_item_admission(exchange, None, Some(&opened))?);
        let started = crate::session::fixture::lifecycle(exchange.observe_provider_evidence(
            &scope,
            &event(ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            }),
            at,
            Vec::new(),
        )?)
        .context("fixture tool activity")?;
        store.save_tool_lifecycle(exchange, &started)
    }

    #[test]
    fn approval_wait_keeps_overlapping_resident_questions_without_reloading_state() -> Result<()> {
        use crate::session::provider::{
            ApprovalRequestId, ApprovalScope, PermissionApprovalEvent, PermissionApprovalRequest,
            PermissionApprovalResolution,
        };

        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("approval-wait");
        let address = open_fixture_turn(&mut store, &mut exchange)?;
        let owner = crate::session::provider::EventScope::from(address.scope.clone());
        let scope = ApprovalScope::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
        };

        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};
        store
            .connection()
            .authorizer(Some(|request: AuthContext<'_>| match request.action {
                AuthAction::Select | AuthAction::Insert { .. } | AuthAction::Update { .. } => {
                    Authorization::Deny
                }
                _ => Authorization::Allow,
            }))?;
        {
            let writer = store.writer()?.connection()?;
            writer.flush_prepared_statement_cache();
            writer.authorizer(Some(|request: AuthContext<'_>| match request.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        }
        let requested = |id: &str| -> Result<_> {
            Ok(PermissionApprovalEvent::Requested(
                PermissionApprovalRequest {
                    request_id: ApprovalRequestId::new(id)?,
                    scope: scope.clone(),
                    reason: None,
                    targets: Vec::new(),
                    deadline: None,
                },
            ))
        };
        let resolved = |id: &str, resolved_at_ms| -> Result<_> {
            Ok(PermissionApprovalEvent::Resolved(
                PermissionApprovalResolution {
                    request_id: ApprovalRequestId::new(id)?,
                    scope: scope.clone(),
                    targets: Vec::new(),
                    resolved_at_ms,
                },
            ))
        };
        let apply = |exchange: &mut Exchange,
                     store: &mut SqliteStore,
                     event: &PermissionApprovalEvent,
                     now_ms| {
            exchange.commit_approval_observation(&owner, event, now_ms, |staged, previous| {
                store.save_approval_observation(staged, event, previous)
            })
        };
        assert!(apply(&mut exchange, &mut store, &requested("first")?, 40)?.is_some());
        assert!(exchange.execution_started_at_ms().is_none());
        let question = BTreeSet::from(["question".to_owned()]);
        assert!(
            exchange
                .commit_question_waits(&question, 41, |_, _, _, _| Ok::<_, crate::HarnessError>(
                    ()
                ))?
        );
        assert!(apply(&mut exchange, &mut store, &requested("second")?, 42)?.is_some());
        assert!(apply(&mut exchange, &mut store, &resolved("first", 43)?, 43)?.is_some());
        assert!(exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());

        let resolution = resolved("second", 44)?;
        assert!(apply(&mut exchange, &mut store, &resolution, 44)?.is_some());
        assert!(!exchange.metrics.awaiting_approval());
        assert!(exchange.metrics.awaiting_answer());
        assert!(exchange.execution_started_at_ms().is_none());
        assert!(apply(&mut exchange, &mut store, &resolution, 45)?.is_none());
        assert!(
            exchange.commit_question_waits(&BTreeSet::new(), 50, |_, _, _, _| Ok::<
                _,
                crate::HarnessError,
            >(()),)?
        );
        assert_eq!(exchange.execution_started_at_ms(), Some(50));
        assert!(!exchange.metrics.awaiting_user());
        assert_eq!(
            exchange.approval_resolution[0].request_id().as_str(),
            "first"
        );
        assert_eq!(
            exchange.approval_resolution[1].request_id().as_str(),
            "second"
        );
        store
            .connection()
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        store
            .writer()?
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        let saved = store
            .load_exchange(&exchange.id)?
            .context("saved approval owner")?;
        assert_eq!(saved.approval_resolution.len(), 2);
        for (event, (id, at)) in saved
            .approval_resolution
            .iter()
            .zip([("first", 43), ("second", 44)])
        {
            let PermissionApprovalEvent::Resolved(resolution) = event else {
                crate::error::bail!("saved approval was not resolved")
            };
            assert_eq!(resolution.request_id.as_str(), id);
            assert_eq!(resolution.resolved_at_ms, at);
            assert!(resolution.targets.is_empty());
            assert!(
                matches!(&resolution.scope, ApprovalScope::Turn{thread_id,turn_id}
                if thread_id == &address.thread_id && turn_id == &address.turn_id)
            );
        }
        Ok(())
    }

    #[test]
    fn tool_lifecycle_preserves_owned_timing_without_writing_the_exchange_clock() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&super::super::test::session("session", "D:/work"))?;
        let mut exchange = super::super::test::running_exchange("active");
        let address = open_fixture_turn(&mut store, &mut exchange)?;

        let first = ItemId::new("first")?;
        let second = ItemId::new("second")?;
        open_indexed_fixture_tool(&mut store, &mut exchange, &address, &first, "before", 40)?;
        open_indexed_fixture_tool(&mut store, &mut exchange, &address, &second, "second", 50)?;
        let call = forge_exchange::turn::ToolAddress {
            turn: address.clone(),
            item_id: first,
        };
        let exchange_id = exchange.id.clone();
        let saved_header = |store: &SqliteStore| -> Result<(i64, i64, u64)> {
            Ok(store.connection().query_row(
                "SELECT state, opened_at_ms, observed_elapsed_ms FROM exchange WHERE id = ?1",
                [exchange_id.as_str()],
                |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
            )?)
        };
        let header = saved_header(&store)?;
        for event in [
            ToolItemEvent::Output(TextUpdate::Append("raw-tool-prefix".into())),
            ToolItemEvent::Backgrounded,
        ] {
            exchange.edit(&address.scope)?.apply_tool(
                &call,
                &ItemEvent::Tool { event },
                52,
                |source, edit| store.save_tool(source, edit),
            )?;
        }
        let loaded = store
            .load_exchange_metadata(&exchange.id)?
            .context("owner")?;
        let (_, tool, execution) = loaded.tool_history_record(&call).context("first tool")?;
        assert!(execution.is_running_background(tool));
        assert!(tool.output.is_empty());
        assert_eq!(saved_header(&store)?, header);

        for event in [
            ToolItemEvent::TitleChanged("after".into()),
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append("λ".into()))),
            ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(
                " trailing".into(),
            ))),
        ] {
            exchange.edit(&address.scope)?.apply_tool(
                &call,
                &ItemEvent::Tool { event },
                55,
                |source, edit| store.save_tool(source, edit),
            )?;
        }
        exchange.edit(&address.scope)?.apply_tool(
            &call,
            &ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: Some("raw-tool-final".into()),
                changes: Default::default(),
            })),
            65,
            |source, edit| store.save_tool(source, edit),
        )?;
        assert_eq!(saved_header(&store)?, header);

        let reader = SqliteStore::read_only(root.path())?;
        let loaded = reader.load_exchange(&exchange.id)?.context("owner")?;
        let (_, tool, execution) = loaded
            .tool_history_record(&call)
            .context("completed tool")?;
        assert_eq!(tool.title, "after");
        assert_eq!(execution.input, "λ trailing");
        assert!(tool.output.is_empty());
        assert_eq!(tool.state(), forge_exchange::turn::ToolState::Completed);
        assert_eq!(
            loaded
                .tool(loaded.turn[0].id(), &second)
                .context("second tool")?
                .state(),
            forge_exchange::turn::ToolState::Running
        );
        let json: String = reader.connection().query_row(
            "SELECT execution_json FROM tool_call WHERE item_id = 'first'",
            [],
            |row| row.get(0),
        )?;
        assert!(!json.contains("raw-tool-"));
        Ok(())
    }
}
