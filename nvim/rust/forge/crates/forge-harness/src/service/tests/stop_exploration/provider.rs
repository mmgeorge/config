//! Script a provider that holds each turn at a named delivery boundary and logs every delivery.

use crate::provider::test_support::EventFixtureProvider;
use anyhow::Result;
use forge_provider_api::input::PromptInput;
use std::collections::HashMap;
use std::sync::Arc;

/// Order the delivery boundaries a prompt crosses on its way through the provider.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum Stage {
    /// The host prepared the prompt and the provider has not taken it.
    BeforeDispatch,
    /// The provider is taking the prompt and has not acknowledged it.
    Sending,
    /// The provider acknowledged the prompt and its turn runs without output.
    Accepted,
    /// The running turn has emitted a reply.
    Output,
    /// The turn completed.
    Finished,
}

/// Record one delivery the provider saw: a prompt attempt or an accepted steering message.
#[derive(Clone, Debug, PartialEq)]
pub(super) struct Delivery {
    /// The user's words, which identify the input across queue identities.
    pub(super) text: String,
    /// Whether the input joined a running turn instead of starting one.
    pub(super) steering: bool,
    /// The furthest boundary the delivery reached.
    pub(super) reached: Stage,
    /// The boundary a prompt attempt holds at until the scenario moves it.
    target: Stage,
    /// Whether a prompt attempt still runs inside the provider.
    pub(super) live: bool,
    /// Steering the provider accepted into this turn.
    steered: Vec<forge_provider_api::CoveredInput>,
}

/// Copy the provider's deliveries, in arrival order, for the invariant checks.
#[derive(Clone, Debug, Default, PartialEq)]
pub(super) struct DeliveryLog {
    pub(super) deliveries: Vec<Delivery>,
}

impl DeliveryLog {
    /// Get the prompt attempt that still runs inside the provider.
    pub(super) fn live_turn(&self) -> Option<&Delivery> {
        self.deliveries.iter().rev().find(|delivery| delivery.live)
    }

    /// Count the deliveries of `text` the provider acknowledged, as a prompt or as steering.
    pub(super) fn accepted_count(&self, text: &str) -> usize {
        self.sends(text)
            .into_iter()
            .filter(|reached| *reached >= Stage::Accepted)
            .count()
    }

    /// List, in arrival order, the furthest boundary of every delivery of `text` that left
    /// the host.
    pub(super) fn sends(&self, text: &str) -> Vec<Stage> {
        self.deliveries
            .iter()
            .filter(|delivery| delivery.text == text && delivery.reached >= Stage::Sending)
            .map(|delivery| delivery.reached)
            .collect()
    }
}

#[derive(Default)]
struct ProviderState {
    log: DeliveryLog,
    attempts: HashMap<String, usize>,
    /// Run every turn to completion without holding it.
    released: bool,
}

/// Hold provider turns at scripted boundaries and keep the delivery log across host restarts.
pub(super) struct ScriptedProvider {
    state: std::sync::Mutex<ProviderState>,
    /// Wakes held turns to read their boundary again.
    moved: tokio::sync::watch::Sender<u64>,
}

/// Mark an attempt ended when the provider drops or finishes the future that ran it.
struct LiveTurn {
    provider: Arc<ScriptedProvider>,
    index: usize,
    /// Whether a later boundary takes over the attempt.
    continues: bool,
}

impl Drop for LiveTurn {
    fn drop(&mut self) {
        if !self.continues {
            self.provider.state().log.deliveries[self.index].live = false;
        }
    }
}

impl ScriptedProvider {
    pub(super) fn new() -> Arc<Self> {
        Arc::new(Self {
            state: Default::default(),
            moved: tokio::sync::watch::channel(0).0,
        })
    }

    fn state(&self) -> std::sync::MutexGuard<'_, ProviderState> {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Copy the delivery log.
    pub(super) fn log(&self) -> DeliveryLog {
        self.state().log.clone()
    }

    /// Let the live turn proceed to `stage` and hold there.
    pub(super) fn advance(&self, stage: Stage) {
        {
            let mut state = self.state();
            if let Some(turn) = state
                .log
                .deliveries
                .iter_mut()
                .rev()
                .find(|delivery| delivery.live)
            {
                turn.target = turn.target.max(stage);
            }
        }
        self.moved.send_modify(|version| *version += 1);
    }

    /// Run the live turn and every later turn to completion.
    pub(super) fn release(&self) {
        self.state().released = true;
        self.moved.send_modify(|version| *version += 1);
    }

    /// Find or register the delivery attempt a provider request belongs to.
    fn attempt(&self, request: &forge_provider_api::PromptRequest) -> usize {
        let key = format!(
            "{}:{}",
            request.submission_id.as_str(),
            request.attempt_id.as_str()
        );
        let mut state = self.state();
        if let Some(index) = state.attempts.get(&key) {
            return *index;
        }
        // The provider runs one turn at a time, so an earlier attempt has ended.
        for delivery in &mut state.log.deliveries {
            delivery.live = false;
        }
        let index = state.log.deliveries.len();
        state.log.deliveries.push(Delivery {
            text: user_text(&request.input),
            steering: false,
            reached: Stage::BeforeDispatch,
            target: Stage::BeforeDispatch,
            live: true,
            steered: Vec::new(),
        });
        state.attempts.insert(key, index);
        index
    }

    /// Record that an attempt reached `stage`, and get the boundary it may proceed to.
    fn reach(&self, index: usize, stage: Stage) -> Stage {
        let mut state = self.state();
        let released = state.released;
        let turn = &mut state.log.deliveries[index];
        turn.reached = turn.reached.max(stage);
        if released {
            Stage::Finished
        } else {
            turn.target
        }
    }

    /// Hold an attempt at `stage` until the scenario lets it proceed.
    async fn hold(&self, index: usize, stage: Stage) {
        let mut moved = self.moved.subscribe();
        while self.reach(index, stage) <= stage {
            if moved.changed().await.is_err() {
                std::future::pending::<()>().await;
            }
        }
    }

    /// Build the native provider whose hooks this script drives.
    pub(super) fn native(self: &Arc<Self>) -> Result<Arc<EventFixtureProvider>> {
        let descriptor = forge_provider_fixtures::catalog().descriptor(
            &forge_provider_fixtures::catalog()
                .nonselectable_id()
                .expect("registry has a test provider"),
        )?;
        let script = self.clone();
        let native =
            EventFixtureProvider::new(descriptor, move |request, sink, start, mut cancelled| {
                let script = script.clone();
                async move {
                    let index = script.attempt(&request);
                    let _live = LiveTurn {
                        provider: script.clone(),
                        index,
                        continues: false,
                    };
                    script.reach(index, Stage::Accepted);
                    start.observed(1).await?;
                    let address = crate::provider::TurnAddress {
                        scope: request.scope.clone(),
                        thread_id: request.thread_id.clone(),
                        turn_id: request.turn_id.clone(),
                    };
                    let mut moved = script.moved.subscribe();
                    let mut replied = false;
                    let outcome = loop {
                        if *cancelled.borrow() {
                            break forge_provider_api::turn::TurnOutcome::Interrupted;
                        }
                        let target = script.reach(index, Stage::Accepted);
                        if target >= Stage::Output && !replied {
                            for event in crate::provider::test_support::message(
                                &address,
                                format!("reply-{index}"),
                                Some(crate::provider::TestMessageContent::Response),
                                format!("reply {index}"),
                            ) {
                                sink.send_wait(crate::provider::test_support::activity(event)?)
                                    .await?;
                            }
                            replied = true;
                            script.reach(index, Stage::Output);
                            continue;
                        }
                        if target >= Stage::Finished {
                            script.reach(index, Stage::Finished);
                            break forge_provider_api::turn::TurnOutcome::Completed {
                                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                            };
                        }
                        tokio::select! {
                            changed = cancelled.changed() => {
                                changed.map_err(|_| crate::provider::ProviderError::Cancelled)?;
                            }
                            changed = moved.changed() => {
                                if changed.is_err() {
                                    std::future::pending::<()>().await;
                                }
                            }
                        }
                    };
                    let mut covered = vec![forge_provider_api::CoveredInput::new(
                        request.submission_id.clone(),
                        request.attempt_id.clone(),
                    )];
                    covered.extend(script.state().log.deliveries[index].steered.clone());
                    forge_provider_api::TurnResult::new(outcome, 2, None, covered, Vec::new(), None)
                        .map_err(|_| {
                            crate::provider::ProviderError::Observation(
                                forge_provider_api::ObservationFailure::Protocol,
                            )
                        })
                }
            });
        let script = self.clone();
        native.with_pre_dispatch(move |request| {
            let script = script.clone();
            async move {
                let index = script.attempt(&request);
                let mut live = LiveTurn {
                    provider: script.clone(),
                    index,
                    continues: false,
                };
                script.hold(index, Stage::BeforeDispatch).await;
                live.continues = true;
                Ok(())
            }
        });
        let script = self.clone();
        native.with_sending(move |request, _interrupted| {
            let script = script.clone();
            async move {
                let index = script.attempt(&request);
                let mut live = LiveTurn {
                    provider: script.clone(),
                    index,
                    continues: false,
                };
                script.hold(index, Stage::Sending).await;
                live.continues = true;
                Ok(())
            }
        });
        let script = self.clone();
        native.with_steering(move |request| {
            let script = script.clone();
            async move {
                let receipt = request.delivery.receipt().cloned();
                let covered = match &receipt {
                    Some(receipt) => Some(forge_provider_api::CoveredInput::new(
                        receipt.id().clone(),
                        receipt.attempt_id()?,
                    )),
                    None => None,
                };
                let mut state = script.state();
                if let Some(covered) = covered
                    && let Some(turn) = state
                        .log
                        .deliveries
                        .iter_mut()
                        .rev()
                        .find(|delivery| delivery.live)
                {
                    turn.steered.push(covered);
                }
                state.log.deliveries.push(Delivery {
                    text: user_text(&request.input),
                    steering: true,
                    reached: Stage::Accepted,
                    target: Stage::Accepted,
                    live: false,
                    steered: Vec::new(),
                });
                Ok(())
            }
        });
        native.with_models(vec![serde_json::from_value(serde_json::json!({
            "id":"fixture-model", "reasoning":["low","medium","high"],
            "context_window":[], "vision":false, "is_default":true,
        }))?]);
        Ok(native)
    }
}

/// Get the user's words from one provider input.
fn user_text(input: &forge_provider_api::forge::TurnInput) -> String {
    match input.user_input() {
        Some(PromptInput::Text(text)) => text.clone(),
        Some(PromptInput::Skill { name, arguments }) => format!("/{name} {arguments}"),
        None => String::new(),
    }
}
