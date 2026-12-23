use super::*;

impl HarnessBroker {
    /// Commit foreground evidence, then publish session effects and the accepted change in order.
    pub(in crate::session::state) fn apply_exchange_content(
        &mut self,
        runtime: &mut ExchangeRuntime,
        interaction: &mut Exchange,
        observation: HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &[String],
    ) -> Result<AppliedProviderEvent> {
        // The provider may retry before the first answer establishes native turn start.
        if let HarnessEvent::Native { scope, event, .. } = &observation
            && let ProviderEvent::Turn {
                event: TurnEvent::Status(message),
                ..
            } = event.as_ref()
            && let Some(invocation) = scope.invocation()
            && invocation.exchange_id.as_str() == interaction.id
            && !interaction.has_invocation(invocation)
        {
            return Ok(AppliedProviderEvent::Update(SessionUpdate::TurnStatus {
                message: message.clone(),
            }));
        }
        if let Some(address) =
            native_turn_address(&observation).or_else(|| Self::read_row_turn(&observation))
            && !interaction.has_turn(&address)
        {
            let is_starting_root_turn = address.scope.exchange_id.as_str() == interaction.id
                && matches!(
                    &observation,
                    HarnessEvent::Native { event, .. }
                        if matches!(
                            event.as_ref(),
                            ProviderEvent::Turn {
                                event: forge_provider_api::TurnEvent::Started(_),
                                ..
                            }
                        )
                );
            if !is_starting_root_turn {
                tracing::debug!(
                    session_id = %self.session.id,
                    exchange_id = %address.scope.exchange_id.as_str(),
                    turn_id = %address.scope.turn_id.as_str(),
                    "dropping late native event outside active root turn"
                );
                return Ok(AppliedProviderEvent::None);
            }
        }
        let previous_source_count = interaction.source_node_count();
        let change = self.ingest_root(
            interaction,
            &observation,
            receipt,
            pending_message_ids,
            runtime.access_label,
        )?;
        self.observe_edit(interaction, &change);
        let notification = runtime
            .update_turn_status(interaction, &observation)
            .or_else(|| SessionUpdate::from_observation(&observation));
        if matches!(change, ExchangeChange::Terminal(_)) {
            self.record_automatic_compaction_source(interaction);
            if interaction.source_node_count() != previous_source_count {
                let timeline = AppliedProviderEvent::Timeline(
                    self.reconcile_committed_live_interaction(interaction)?,
                );
                return Ok(match notification {
                    Some(update) => AppliedProviderEvent::Effects(vec![
                        AppliedProviderEvent::Update(update),
                        timeline,
                    ]),
                    None => timeline,
                });
            }
        }
        if matches!(change, ExchangeChange::Unchanged) {
            return Ok(
                notification.map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update)
            );
        }
        if let HarnessEvent::Native { scope, event, .. } = &observation
            && let ProviderEvent::Item { item_id, event, .. } = event.as_ref()
        {
            runtime.observe_native_item(scope, item_id, event);
        }
        if matches!(change, ExchangeChange::Started { .. }) {
            self.context_growth
                .start_exchange_turn(&interaction.id, &interaction.turn);
        }
        let runtime_update = if let HarnessEvent::Native { scope, event, .. } = &observation
            && let ProviderEvent::Turn {
                thread_id,
                turn_id,
                event:
                    forge_provider_api::TurnEvent::Started(_)
                    | forge_provider_api::TurnEvent::ModelResolved(_),
            } = event.as_ref()
            && scope.owner().is_root()
            && interaction.turn.last().is_some_and(|turn| {
                &turn.provider().thread_id == thread_id && &turn.provider().turn_id == turn_id
            }) {
            // A started turn reports its model later; keep the last confirmed model until then.
            // Configuration changes that select another model clear the confirmation themselves.
            let model = interaction
                .turn
                .last()
                .and_then(|turn| turn.resolved_model())
                .map(|model| model.model_id.as_str().to_owned())
                .or_else(|| self.session.resolved_model.clone());
            Some(SessionUpdate::Runtime {
                session_id: self.session.id.clone(),
                runtime: crate::session::provider::ProviderRuntime {
                    provider: self.session.provider.clone(),
                    model,
                },
            })
        } else {
            None
        };
        if let Some(SessionUpdate::Runtime { runtime, .. }) = &runtime_update {
            self.retain_resolved_model(runtime.model.clone())?;
        }
        let content = publication::publish_change(self, interaction, change, notification)?;
        Ok(match runtime_update {
            Some(update) => {
                AppliedProviderEvent::Effects(vec![AppliedProviderEvent::Update(update), content])
            }
            None => content,
        })
    }

    /// Snapshot work owed to this parent before its prose can enter the answer slot.
    fn response_dependencies(
        &self,
        exchange: &Exchange,
        event: &ProviderEvent,
    ) -> Result<forge_exchange::ResponseDependencies> {
        use forge_provider_api::{
            AgentMessageRole, ItemEvent, ItemStart, MessageClassification, MessageItemEvent,
        };
        if !matches!(
            event,
            ProviderEvent::Item {
                event: ItemEvent::Started(ItemStart::AgentMessage(_))
                    | ItemEvent::Message {
                        event: MessageItemEvent::Classified(MessageClassification::Known(
                            AgentMessageRole::Response
                        ))
                    },
                ..
            }
        ) {
            return Ok(forge_exchange::ResponseDependencies::default());
        }
        Ok(forge_exchange::ResponseDependencies {
            checks: self.check_runner.pending_exchange_checks(exchange)?,
            awaiting_child: false,
        })
    }

    pub(in crate::session::state) fn ingest_root(
        &mut self,
        interaction: &mut Exchange,
        observation: &HarnessEvent,
        receipt: Option<&forge_provider_api::SubmissionId>,
        pending_message_ids: &[String],
        access_label: Option<&str>,
    ) -> Result<ExchangeChange> {
        let dependencies = match observation {
            HarnessEvent::Native { event, .. } => self.response_dependencies(interaction, event)?,
            HarnessEvent::Host { .. } => forge_exchange::ResponseDependencies::default(),
        };
        let submission = if matches!(observation, HarnessEvent::Native { event, .. }
            if matches!(event.as_ref(), ProviderEvent::Turn { event: TurnEvent::Started(_), .. }))
        {
            receipt
                .map(|id| self.submission_store.submission(id.as_str()))
                .transpose()?
        } else {
            None
        };
        let Some(invocation) = observation.scope().invocation() else {
            return Ok(ExchangeChange::Unchanged);
        };
        ingest(
            interaction.edit(invocation)?,
            IngestionContext {
                terminal_policy: self.terminal_policy(observation),
                writer: &self.history_writer,
                store: &mut self.store,
                start: TurnStartInputs::Root {
                    submission: submission.as_deref(),
                    pending: &self.pending,
                },
                pending_message_ids,
                access_label,
                dependencies,
                observed_at_ms: self.clock.now_ms(),
                activity_at: std::time::Instant::now(),
            },
            observation,
        )
    }
}
