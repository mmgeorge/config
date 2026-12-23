use super::runtime::ControlToolRuntime;
use super::{ControlToolInvocation, ControlToolResult, ControlTurnContext};
use crate::session::planning::PlanDocument;
use crate::session::tools::ToolResult as Result;
use std::sync::Mutex;
use tokio::sync::{Notify, watch};

/// Owns tool execution and cancellation for one provider turn.
pub(crate) struct ControlToolExecutor {
    lsp_mutations: std::sync::Arc<super::lsp::MutationWork>,
    completion: std::sync::Arc<crate::session::provider::CompletionSlot>,
    task_controller: Option<std::sync::Arc<crate::session::tasks::SessionTaskController>>,
    task_permit: Option<crate::session::tasks::TaskPermit>,
    authority: Option<crate::session::tasks::TaskAuthority>,
    mode: crate::session::provider::PromptMode,
    runtime: tokio::sync::Mutex<ControlToolRuntime>,
    admission: Mutex<Admission>,
    cancelled: watch::Sender<bool>,
    settled: Notify,
}

impl ControlToolExecutor {
    /// Get whether original mutation collection retained a failure despite a lost tool waiter.
    pub(crate) fn mutation_failed(&self) -> bool {
        self.lsp_mutations.failed()
    }

    /// Creates a fresh execution generation from the session state's turn context.
    pub(crate) fn new(context: ControlTurnContext) -> Self {
        let completion = context.provider_completion.clone();
        let runtime = ControlToolRuntime::new(context.clone());
        Self {
            lsp_mutations: runtime.lsp_mutations.clone(),
            completion,
            task_controller: context.task_controller.clone(),
            task_permit: context.task_permit.clone(),
            authority: context.task_authority(),
            mode: context.mode,
            runtime: tokio::sync::Mutex::new(runtime),
            admission: Mutex::new(Admission::default()),
            cancelled: watch::channel(false).0,
            settled: Notify::new(),
        }
    }

    /// Serializes canonical mutations while allowing cancellation to release any tool wait.
    pub(crate) async fn execute(
        &self,
        mut invocation: ControlToolInvocation,
    ) -> crate::error::Result<ControlToolOutcome<'_>> {
        if let Some(authority) = &self.authority {
            authority
                .validate_scope()
                .map_err(|error| self.name_replacement(error))?;
        }
        let execution = {
            let mut admission = self
                .admission
                .lock()
                .expect("control admission lock poisoned");
            if admission.closed {
                return Err(crate::session::state::TurnCancelled.into());
            }
            admission.active += 1;
            Execution { owner: self }
        };
        let permit = self
            .authority
            .as_ref()
            .map(|authority| authority.current_permit())
            .transpose()?
            .flatten()
            .or_else(|| self.task_permit.clone());
        invocation.admit_turn_control(
            self.task_controller.as_deref(),
            permit.as_ref(),
            self.mode,
        )?;
        let mut cancelled = self.cancelled.subscribe();
        let mut runtime = tokio::select! {
            biased;
            _ = cancelled.wait_for(|closed| *closed) => return Err(crate::session::state::TurnCancelled.into()),
            runtime = self.runtime.lock() => runtime,
        };
        if *cancelled.borrow() {
            return Err(crate::session::state::TurnCancelled.into());
        }
        if let Some(authority) = &self.authority {
            authority
                .validate_scope()
                .map_err(|error| self.name_replacement(error))?;
        }
        if super::waits_for_answer(
            invocation.request.name(),
            invocation.request.deserializer(),
            self.mode,
        ) && runtime.context.questions.is_some()
        {
            if let Some(authority) = &self.authority {
                authority.admit_mutation()?;
            }
            let prepared = super::questions::prepare_wait(&runtime, &invocation);
            let plan_document = runtime.plan_document().cloned();
            drop(runtime);
            // Question creation and wait retirement are owned by the session queue.
            // Publish cancellation as a settled tool result so host-effect collection
            // does not mistake this read wait for an abandoned mutation.
            let prepared = match prepared {
                Ok(prepared) => tokio::select! {
                    biased;
                    _ = cancelled.wait_for(|closed| *closed) => Err(crate::session::tools::ToolError::from(crate::session::state::TurnCancelled)),
                    wait = prepared.publish() => wait,
                },
                Err(error) => Err(error),
            };
            let result = match prepared {
                Ok(wait) => {
                    let answers = tokio::select! {
                        biased;
                        _ = cancelled.wait_for(|closed| *closed) => Err(crate::session::tools::ToolError::from(crate::session::state::TurnCancelled)),
                        answers = wait.answers() => answers.map_err(crate::session::tools::ToolError::from),
                    };
                    match answers {
                        Ok(answers) => {
                            if let Some(authority) = &self.authority {
                                authority.validate_scope()?;
                            }
                            ControlToolResult::structured(super::questions::Answers { answers })
                        }
                        Err(error) => Err(error),
                    }
                }
                Err(error) => Err(error),
            };
            return Ok(ControlToolOutcome {
                _execution: execution,
                result,
                plan_document,
            });
        }
        let result = tokio::select! {
            biased;
            result = runtime.invoke(invocation) => result,
            _ = cancelled.wait_for(|closed| *closed) => return Err(crate::session::state::TurnCancelled.into()),
        };
        Ok(ControlToolOutcome {
            _execution: execution,
            result,
            plan_document: runtime.plan_document().cloned(),
        })
    }

    /// Name the replacement task when a call loses its task authority because the user replaced
    /// the task while this turn was running.
    ///
    /// A task change commits beside the running turn instead of stopping it, so the turn's later
    /// control calls fail their scope check. A bare stale-task error tells the model nothing; the
    /// refusal says what changed and to end the turn. Other authority failures, such as a
    /// cleared task, keep their own error.
    fn name_replacement(&self, error: crate::error::HarnessError) -> crate::error::HarnessError {
        if matches!(error.kind(), crate::error::HarnessError::StaleTask(_))
            && let (Some(controller), Some(permit)) = (&self.task_controller, &self.task_permit)
            && let Err(replaced) = super::invocation::TaskReplaced::check(controller, permit)
        {
            return replaced;
        }
        error
    }

    /// Revokes this generation without waiting for the runtime's execution lock.
    pub(crate) fn cancel(&self) {
        self.admission
            .lock()
            .expect("control admission lock poisoned")
            .closed = true;
        self.cancelled.send_replace(true);
    }

    /// Cancels and collects all admitted calls before the provider releases its turn.
    pub(crate) async fn close(&self) {
        self.cancel();
        self.finish().await;
    }

    /// Close admission and collect published effects without cancelling admitted tool work.
    pub(crate) async fn finish(&self) {
        self.admission
            .lock()
            .expect("control admission lock poisoned")
            .closed = true;
        loop {
            let settled = self.settled.notified();
            tokio::pin!(settled);
            settled.as_mut().enable();
            if self
                .admission
                .lock()
                .expect("control admission lock poisoned")
                .active
                == 0
            {
                if let Some(failure) = self.lsp_mutations.finish().await {
                    let _ = self
                        .completion
                        .publish(crate::session::provider::ProviderCompletion {
                            control_error: Some(failure.to_string()),
                            ..Default::default()
                        });
                }
                return;
            }
            settled.await;
        }
    }
}

/// Preserves the outcome and holds admission until its consumer publishes or discards it.
pub(crate) struct ControlToolOutcome<'owner> {
    _execution: Execution<'owner>,
    /// Contains the accepted tool result or its semantic error.
    pub(crate) result: Result<ControlToolResult>,
    /// Captures the canonical plan after execution, including error context.
    pub(crate) plan_document: Option<PlanDocument>,
}

#[derive(Default)]
struct Admission {
    active: usize,
    closed: bool,
}

struct Execution<'owner> {
    owner: &'owner ControlToolExecutor,
}

impl std::fmt::Debug for Execution<'_> {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("Execution")
    }
}

impl Drop for Execution<'_> {
    fn drop(&mut self) {
        let mut admission = self
            .owner
            .admission
            .lock()
            .expect("control admission lock poisoned");
        admission.active -= 1;
        if admission.active == 0 {
            self.owner.settled.notify_waiters();
        }
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::error::Result;
    use crate::session::provider::PromptMode;

    #[tokio::test]
    async fn task_replacement_invalidates_running_and_queued_goal_controls() -> Result<()> {
        let (_root, mut store, controller) =
            crate::session::tasks::SessionTaskController::test_goal();
        let mut context = ControlTurnContext::inactive(PromptMode::Chat);
        context.bind_test_task_controller(controller.clone());
        let checkpoint = crate::session::checkpoints::ToolGate::new();
        context.checkpoint = Some(checkpoint.clone());
        let executor = ControlToolExecutor::new(context);
        #[derive(serde::Serialize)]
        struct ForgedPermit {
            revision: crate::session::tasks::TaskRevision,
        }
        #[derive(serde::Serialize)]
        struct ForgedInvocation {
            name: &'static str,
            arguments: forge_tools::goals::Completion,
            task_permit: ForgedPermit,
            call_id: &'static str,
        }
        let decoded: ControlToolInvocation =
            crate::codec::from_slice(&crate::codec::to_vec(&ForgedInvocation {
                name: "goal_complete",
                arguments: forge_tools::goals::Completion {
                    summary: "Finish the old goal".into(),
                },
                task_permit: ForgedPermit {
                    revision: controller.current()?.unwrap().revision.clone(),
                },
                call_id: "forged-model-identity",
            })?)?;
        assert!(decoded.task_permit.is_none() && decoded.call_id.is_none());
        let mut running = Box::pin(executor.execute(decoded.clone()));
        let mut queued = Box::pin(executor.execute(decoded.clone()));
        assert!(futures_util::poll!(running.as_mut()).is_pending());
        assert!(futures_util::poll!(queued.as_mut()).is_pending());
        let previous = controller.current()?.unwrap();
        let replacement = controller
            .change(
                &mut store,
                Some(&previous.revision),
                crate::session::tasks::TaskChange::Install(Box::new(
                    crate::session::tasks::Task::goal("Replacement".into(), Default::default(), 2),
                )),
                2,
            )?
            .unwrap();
        checkpoint.complete(Ok(()));
        checkpoint.complete(Err(
            crate::session::checkpoints::CheckpointGateError::OwnerEnded,
        ));
        let running = running.await?.result.unwrap_err();
        let queued = queued.await.err().expect("queued call must fail");
        // The running call loses its task authority when it commits. The queued call reaches its
        // scope check after the replacement, so it is refused by the replacement's name.
        assert!(
            running.is::<crate::session::tasks::StaleTask>(),
            "{running}"
        );
        assert!(
            queued
                .chain()
                .any(|cause| cause.is::<crate::session::tools::invocation::TaskReplaced>()),
            "{queued}"
        );
        assert_eq!(
            controller.current()?.unwrap().revision,
            replacement.revision
        );
        // A call admitted after it is refused by name, as an ordinary tool answer the turn survives.
        let refused = executor
            .execute(decoded.clone())
            .await
            .err()
            .expect("replacement must refuse the call");
        assert!(
            refused
                .chain()
                .any(|cause| cause.is::<crate::session::tools::invocation::TaskReplaced>())
                && refused.to_string().contains("the goal \"Replacement\""),
            "{refused}"
        );
        let failed = crate::session::checkpoints::ToolGate::new();
        failed.complete(Err(
            crate::session::checkpoints::CheckpointGateError::Persistence,
        ));
        failed.complete(Ok(()));
        assert_eq!(
            failed.wait().await,
            Err(crate::session::checkpoints::CheckpointGateError::Persistence)
        );
        let mut fresh = ControlTurnContext::inactive(PromptMode::Chat);
        fresh.bind_test_task_controller(controller.clone());
        let fresh_executor = ControlToolExecutor::new(fresh);
        let accepted = fresh_executor.execute(decoded).await?.result?;
        let mut completion = crate::session::provider::ProviderCompletion::default();
        accepted.apply(&mut completion);
        completion
            .goal_control
            .unwrap()
            .permit
            .validate(Some(&replacement))?;
        Ok(())
    }
}
