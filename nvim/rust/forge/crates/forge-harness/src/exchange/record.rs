use super::*;

pub(crate) trait ExchangeObservation {
    /// Apply fixture observations through the same original-owner reducers.
    #[cfg(test)]
    fn observe_event(
        &mut self,
        event: &crate::provider::HarnessEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool>;
    /// Keep host policy transitions separate from native turn lifecycle evidence.
    fn observe_host_event(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &crate::provider::HostEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool>;
}

impl ExchangeObservation for Exchange {
    #[cfg(test)]
    fn observe_event(
        &mut self,
        event: &crate::provider::HarnessEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool> {
        match event {
            crate::provider::HarnessEvent::Native { scope, event, .. } => {
                let event = event.as_ref();
                self.observe_provider_event(scope, event, now_ms)
            }
            crate::provider::HarnessEvent::Host { scope, event } => {
                self.observe_host_event(scope, event, now_ms)
            }
        }
    }

    fn observe_host_event(
        &mut self,
        scope: &crate::provider::EventScope,
        event: &crate::provider::HostEvent,
        now_ms: i64,
    ) -> anyhow::Result<bool> {
        use crate::provider::{HostEvent, PermissionApprovalEvent, RetryEvent};
        if !self.owns_scope(scope) {
            return Ok(false);
        }
        match event {
            HostEvent::RetryUpdated {
                thread_id,
                turn_id,
                event,
            } => {
                let address = crate::provider::TurnAddress {
                    scope: scope.invocation().expect("validated scope").clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                if self.state() != ExchangeState::Running || !self.has_turn(&address) {
                    return Ok(false);
                }
                self.provider_retry = match event {
                    RetryEvent::Scheduled(retry) => Some(retry.clone()),
                    RetryEvent::Cleared => None,
                };
            }
            HostEvent::PermissionApproval {
                event:
                    event @ (PermissionApprovalEvent::Resolved(_)
                    | PermissionApprovalEvent::Cancelled(_)),
                ..
            } => {
                if !self.retain_approval_terminal(event)? {
                    return Ok(false);
                }
            }
            HostEvent::SkillRead {
                thread_id,
                turn_id,
                read,
                ..
            } => {
                let address = crate::provider::TurnAddress {
                    scope: scope.invocation().expect("validated scope").clone(),
                    thread_id: thread_id.clone(),
                    turn_id: turn_id.clone(),
                };
                return Ok(matches!(
                    self.edit(&address.scope)?.apply_read(
                        &address,
                        forge_exchange::ReadEvidence::Skills(read),
                        now_ms,
                        |_, _| Ok(true),
                    )?,
                    ExchangeChange::Read { .. }
                ));
            }
            // The broker owns pending approvals, grants, child waits, capability adoption, and
            // host failure presentation; none of them changes persisted exchange content.
            HostEvent::PermissionApproval {
                event: PermissionApprovalEvent::Requested(_),
                ..
            }
            | HostEvent::DirectoryAccessGranted(_)
            | HostEvent::ChildWait { .. }
            | HostEvent::CapabilitiesNegotiated { .. }
            | HostEvent::Failure { .. } => return Ok(false),
        }
        self.metrics.observe_elapsed(self.elapsed(now_ms));
        Ok(true)
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn provider_turn_identity_survives_steering_and_rejects_late_tools() {
        use crate::turn::test_support::{item_event, turn_event};
        use crate::turn::{TurnOutcome, TurnState};
        use forge_provider_api::{
            AgentMessageRole, InspectableArguments, ItemCompletion, ItemEvent, ItemStart,
            ToolCompletion, ToolDescriptor, ToolItemEvent, TurnEvent,
        };
        let mut exchange = collected_exchange();
        let address = crate::turn::test_support::address(&exchange, "first");
        let mut event = turn_event(
            &address.clone(),
            TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(10)),
        );
        assert!(exchange.observe_event(&event, 10).unwrap());
        event = crate::turn::test_support::message(
            &address,
            "message-one",
            Some(AgentMessageRole::Commentary),
            "Before steering",
        );
        assert!(exchange.observe_event(&event, 10).unwrap());
        exchange
            .append_input(
                InputIntent::user_text("include enterprise URLs".into()),
                "include enterprise URLs".into(),
                11,
            )
            .unwrap();
        event = crate::turn::test_support::message(
            &address,
            "message-two",
            Some(AgentMessageRole::Response),
            "After steering",
        );
        assert!(exchange.observe_event(&event, 11).unwrap());
        assert_eq!(exchange.turn[0].messages().len(), 2);
        assert_eq!(
            exchange.turn[0].messages()[0].provider_id(),
            &forge_provider_api::ItemId::new("message-one").unwrap()
        );
        assert_eq!(
            exchange.turn[0].messages()[0].delivery(),
            crate::turn::MessageDelivery::Commentary
        );
        assert_eq!(exchange.turn[0].messages()[1].text(), "After steering");
        assert_eq!(
            exchange.turn[0].messages()[1].provider_id(),
            &forge_provider_api::ItemId::new("message-two").unwrap()
        );
        assert_eq!(
            exchange.turn[0].messages()[1].delivery(),
            crate::turn::MessageDelivery::Final
        );
        assert_eq!(exchange.turn.len(), 1);
        let first_id = exchange.turn[0].id().to_owned();
        crate::turn::test_support::tool(
            &mut exchange,
            &address,
            "change",
            ItemStart::FileChange(ToolDescriptor {
                name: "edit".into(),
                title: "edit".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::json!({})),
            }),
            [
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
                ItemEvent::Tool {
                    event: ToolItemEvent::Changes(forge_provider_api::ProviderChangeSet::from(
                        vec![forge_provider_api::ProviderFileChange {
                            path: "owned.rs".into(),
                            move_path: None,
                            kind: forge_provider_api::ProviderChangeKind::Add,
                            diff: "+owned".into(),
                        }],
                    )),
                },
                ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
                    outcome: forge_provider_api::ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
            ],
            12,
        )
        .unwrap();
        let mut changes = ProviderChangeIndex::default();
        changes.record(&exchange);
        assert!(
            changes.paths().contains("owned.rs"),
            "attribution depended on presentation segments"
        );
        assert_eq!(exchange.tools_for_turn(exchange.turn[0].id()).count(), 1);
        event = crate::turn::test_support::completed_event(
            &address.clone(),
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            20,
        );
        assert!(exchange.observe_event(&event, 20).unwrap());
        event = item_event(
            &address,
            "late",
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
        );
        assert!(!exchange.observe_event(&event, 30).unwrap());
        assert_eq!(
            exchange.turn[0].state(),
            TurnState::Finished {
                outcome: TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal
                }
            }
        );
        assert!(exchange.start_turn(address, 40).is_err());
        exchange
            .start_turn(crate::turn::test_support::address(&exchange, "second"), 50)
            .unwrap();
        assert_eq!(exchange.turn.len(), 2);
        assert_ne!(exchange.turn[1].id(), first_id);
        assert!(exchange.finish(ExchangeOutcome::Complete, 60).is_err());
        exchange.finish(ExchangeOutcome::Cancelled, 60).unwrap();
        assert_eq!(
            exchange.turn[1].state(),
            TurnState::Finished {
                outcome: TurnOutcome::Interrupted
            }
        );
    }

    /// A failed broker commit must leave the collected record reusable for a retry.
    #[test]
    fn collected_finish_restores_changed_state_on_commit_failure() -> anyhow::Result<()> {
        let address = crate::turn::test_support::address(&collected_exchange(), "first");
        let event = crate::turn::test_support::completed_event(
            &address,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
        );
        let collected = || -> anyhow::Result<(Exchange, String)> {
            let mut exchange = collected_exchange();
            exchange.resume(1)?;
            let address = crate::turn::test_support::address(&exchange, "first");
            let started = crate::turn::test_support::turn_event(
                &address,
                forge_provider_api::TurnEvent::Started(forge_provider_api::turn::TurnStarted::new(
                    1,
                )),
            );
            assert!(exchange.observe_event(&started, 1)?);
            let prompt = exchange.append_acknowledged_input(
                &address.scope,
                Some("input:steer".into()),
                Some(forge_provider_api::SubmissionId::try_from(
                    "steer".to_owned(),
                )?),
                InputIntent::user_text("prefer the short form".into()),
                "prefer the short form".into(),
                2,
            )?;
            assert!(exchange.observe_event(&event, 3)?);
            exchange.collection = Some(ExchangeCollection::Settling);
            exchange.observe_blocker("agent_wait".into(), true, 4);
            exchange.metrics.user_wait_resume = true;
            exchange.set_awaiting_input(true);
            Ok((exchange, prompt.id))
        };
        let (exchange, id) = collected()?;
        let initial = crate::codec::to_value(&exchange)?;
        let original_prompt = exchange.prompt.as_ptr();
        let mut exchange = crate::broker::ActiveExchange::new(exchange);
        let failure = exchange
            .commit_finish(ExchangeOutcome::Complete, 10, |staged, _| {
                assert!(staged.is_finished());
                assert_eq!(consumption(staged, &id), InputConsumption::Unconfirmed);
                Err::<(), _>(anyhow::anyhow!("checkpoint write refused"))
            })
            .expect_err("writer refused close");
        assert_eq!(failure.to_string(), "checkpoint write refused");
        assert!(exchange.record().metrics.user_wait_resume);
        assert!(
            exchange
                .record()
                .awaiting_inputs()
                .any(|input| input.id == id)
        );
        assert_eq!(crate::codec::to_value(exchange.record())?, initial);
        let (mut expected, _) = collected()?;
        expected.finish(ExchangeOutcome::Complete, 10)?;
        exchange.commit_finish(ExchangeOutcome::Complete, 10, |_, _| Ok(()))?;
        assert!(exchange.record().awaiting_inputs().next().is_none());
        assert_eq!(
            crate::codec::to_value(exchange.record())?,
            crate::codec::to_value(&expected)?
        );
        assert_eq!(exchange.record().prompt.as_ptr(), original_prompt);
        Ok(())
    }

    fn collected_exchange() -> Exchange {
        let mut exchange = forge_exchange::test_support::running_exchange("interaction-one");
        exchange.created_at_ms = 1;
        exchange.clock = ExchangeClock::Paused { elapsed_ms: 0 };
        exchange
    }

    fn consumption(exchange: &Exchange, id: &str) -> InputConsumption {
        exchange
            .node_list
            .iter()
            .find_map(|node| match node {
                ExchangeNode::ExchangeInput { prompt } if prompt.id == id => {
                    Some(prompt.consumption.clone())
                }
                _ => None,
            })
            .expect("input node")
    }
}
