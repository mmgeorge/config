use super::{ToolInvocation, ToolOutput, ToolRuntime, ToolContext};
use crate::plan::PlanDocument;
use crate::session::tools::ToolResult as Result;
use std::sync::Mutex;
use tokio::sync::{Notify, watch};

/// Execute tools and cancel outstanding calls for one provider turn.
pub(crate) struct ToolExecutor {
    lsp_mutations: std::sync::Arc<super::lsp::MutationWork>,
    turn_updates: std::sync::Arc<crate::session::provider::TurnUpdates>,
    callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
    mode: crate::session::provider::PromptMode,
    runtime: tokio::sync::Mutex<ToolRuntime>,
    calls: Mutex<ActiveCalls>,
    cancelled: watch::Sender<bool>,
    settled: Notify,
}

impl ToolExecutor {
    /// Get whether original mutation collection retained a failure despite a lost tool waiter.
    pub(crate) fn mutation_failed(&self) -> bool {
        self.lsp_mutations.failed()
    }

    /// Create the tool executor for a provider turn.
    pub(crate) fn new(context: ToolContext) -> Self {
        let runtime = ToolRuntime::new(context);
        Self {
            lsp_mutations: runtime.lsp_mutations.clone(),
            turn_updates: runtime.context.turn_updates.clone(),
            callback_permit: runtime.context.callback_permit(),
            mode: runtime.context.mode,
            runtime: tokio::sync::Mutex::new(runtime),
            calls: Mutex::new(ActiveCalls::default()),
            cancelled: watch::channel(false).0,
            settled: Notify::new(),
        }
    }

    /// Serialize tool mutations and allow cancellation to release a question wait.
    pub(crate) async fn execute(
        &self,
        mut invocation: ToolInvocation,
    ) -> crate::error::Result<ToolExecution<'_>> {
        if let Some(callback_permit) = &self.callback_permit {
            callback_permit
                .validate_scope()
                .map_err(|error| self.name_replacement(error))?;
        }
        let call_guard = {
            let mut calls = self
                .calls
                .lock()
                .expect("tool calls lock poisoned");
            if calls.closed {
                return Err(crate::session::TurnCancelledError.into());
            }
            calls.count += 1;
            ToolCallGuard { executor: self }
        };
        let callback_permit = self.callback_permit.as_ref();
        let permit = callback_permit.map(|permit| permit.current_permit()).transpose()?.flatten();
        invocation.validate_task_access(
            callback_permit.map(|permit| permit.tasks()),
            permit.as_ref(),
            self.mode,
        )?;
        let mut cancelled = self.cancelled.subscribe();
        let mut runtime = tokio::select! {
            biased;
            _ = cancelled.wait_for(|closed| *closed) => return Err(crate::session::TurnCancelledError.into()),
            runtime = self.runtime.lock() => runtime,
        };
        if *cancelled.borrow() {
            return Err(crate::session::TurnCancelledError.into());
        }
        if let Some(callback_permit) = &self.callback_permit {
            callback_permit
                .validate_scope()
                .map_err(|error| self.name_replacement(error))?;
            runtime.context.task_permit = callback_permit.current_permit()?;
        }
        if invocation.request.name() == forge_tools::questions::ASK {
            let result = self.ask_question(runtime, invocation, &mut cancelled).await?;
            return Ok(ToolExecution {
                _call_guard: call_guard,
                result,
                rejected_plan: None,
            });
        }
        let submitting_plan = invocation.request.name() == forge_tools::plan::SUBMIT;
        let result = tokio::select! {
            biased;
            result = runtime.invoke(invocation) => result,
            _ = cancelled.wait_for(|closed| *closed) => return Err(crate::session::TurnCancelledError.into()),
        };
        Ok(ToolExecution {
            _call_guard: call_guard,
            rejected_plan: if submitting_plan && result.is_err() {
                runtime.context.plan_document.clone()
            } else {
                None
            },
            result,
        })
    }

    /// Register a question and release the executor lock before waiting for answers.
    async fn ask_question(
        &self,
        runtime: tokio::sync::MutexGuard<'_, ToolRuntime>,
        invocation: ToolInvocation,
        cancelled: &mut watch::Receiver<bool>,
    ) -> crate::error::Result<Result<ToolOutput>> {
        use super::questions::{self, Answers};
        use crate::session::{TurnCancelledError, questions::QuestionRequirement};

        let (drafts, requirement) = match questions::decode_ask(&runtime.context, &invocation) {
            Ok(request) => request,
            Err(error) => return Ok(Err(error)),
        };
        let capture = || {
            questions::capture_request(&runtime.context, &invocation, drafts, requirement)
        };
        if requirement == QuestionRequirement::Optional {
            let result = tokio::select! {
                biased;
                result = async {
                    runtime.validate_tool_available(invocation.request.name())?;
                    if let Some(callback_permit) = runtime.context.callback_permit() {
                        callback_permit.admit_mutation()?;
                    }
                    capture()?.ask().await
                } => result,
                _ = cancelled.wait_for(|closed| *closed) => return Err(TurnCancelledError.into()),
            };
            return Ok(result);
        }
        if runtime.context.questions.is_none() {
            return Ok(Err(super::error::rejected!("waiting questions require a session")));
        }
        if let Some(callback_permit) = &self.callback_permit {
            callback_permit.admit_mutation()?;
        }
        let request = match capture() {
            Ok(request) => request,
            Err(error) => return Ok(Err(error)),
        };
        drop(runtime);

        // Settle a cancelled wait so callback collection can release it.
        let answers = tokio::select! {
            biased;
            _ = cancelled.wait_for(|closed| *closed) => Err(TurnCancelledError.into()),
            answers = request.wait_for_answers() => answers,
        };
        let answers = match answers {
            Ok(answers) => answers,
            Err(error) => return Ok(Err(error)),
        };
        if let Some(callback_permit) = &self.callback_permit {
            callback_permit.validate_scope()?;
        }
        Ok(ToolOutput::structured(Answers { answers }))
    }

    /// Name the replacement task when a call loses its task authority because the user replaced
    /// the task while this turn was running.
    ///
    /// A task change commits beside the running turn instead of stopping it, so the turn's later
    /// tool calls fail their scope check. A bare stale-task error tells the model nothing; the
    /// refusal says what changed and to end the turn. Other authority failures, such as a
    /// cleared task, keep their own error.
    fn name_replacement(&self, error: crate::error::HarnessError) -> crate::error::HarnessError {
        if matches!(error.kind(), crate::error::HarnessError::StaleTaskError(_))
            && let Some(callback) = &self.callback_permit
            && let Some(permit) = callback.captured_permit()
            && let Err(replaced) = super::invocation::TaskReplacedError::check(callback.tasks(), permit)
        {
            return replaced;
        }
        error
    }

    /// Cancel outstanding calls and reject further tool requests.
    pub(crate) fn cancel(&self) {
        self.calls
            .lock()
            .expect("tool calls lock poisoned")
            .closed = true;
        self.cancelled.send_replace(true);
    }

    /// Reject new calls and wait for existing calls to finish.
    pub(crate) async fn finish(&self) {
        self.calls
            .lock()
            .expect("tool calls lock poisoned")
            .closed = true;
        loop {
            let settled = self.settled.notified();
            tokio::pin!(settled);
            settled.as_mut().enable();
            if self
                .calls
                .lock()
                .expect("tool calls lock poisoned")
                .count
                == 0
            {
                if let Some(failure) = self.lsp_mutations.finish().await {
                    let _ = self
                        .turn_updates
                        .record(crate::session::provider::TurnReport {
                            lsp_edit_error: Some(failure.to_string()),
                            ..Default::default()
                        });
                }
                return;
            }
            settled.await;
        }
    }
}

/// Keep the tool call open until its consumer handles the result.
pub(crate) struct ToolExecution<'executor> {
    _call_guard: ToolCallGuard<'executor>,
    /// Contains the accepted tool result or its semantic error.
    pub(crate) result: Result<ToolOutput>,
    /// Preserve the rejected plan's version and source paths for submission diagnostics.
    pub(crate) rejected_plan: Option<PlanDocument>,
}

#[derive(Default)]
struct ActiveCalls {
    count: usize,
    closed: bool,
}

struct ToolCallGuard<'executor> {
    executor: &'executor ToolExecutor,
}

impl std::fmt::Debug for ToolCallGuard<'_> {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("ToolCallGuard")
    }
}

impl Drop for ToolCallGuard<'_> {
    fn drop(&mut self) {
        let mut calls = self
            .executor
            .calls
            .lock()
            .expect("tool calls lock poisoned");
        calls.count -= 1;
        if calls.count == 0 {
            self.executor.settled.notify_waiters();
        }
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::error::Result;
    use crate::session::provider::PromptMode;

    #[tokio::test]
    async fn task_replacement_invalidates_running_and_queued_goal_requests() -> Result<()> {
        let (_root, mut store, tasks) =
            crate::session::tasks::SessionTasks::test_goal();
        let mut context = ToolContext::inactive(PromptMode::Chat);
        context.bind_test_tasks(tasks.clone());
        let checkpoint = crate::session::checkpoints::ToolGate::new();
        context.checkpoint = Some(checkpoint.clone());
        let executor = ToolExecutor::new(context);
        #[derive(serde::Serialize)]
        struct ForgedPermit {
            revision: crate::task::TaskRevision,
        }
        #[derive(serde::Serialize)]
        struct ForgedInvocation {
            name: &'static str,
            arguments: forge_tools::goals::GoalSummary,
            task_permit: ForgedPermit,
            call_id: &'static str,
        }
        let decoded: ToolInvocation =
            crate::codec::from_slice(&crate::codec::to_vec(&ForgedInvocation {
                name: "goal_complete",
                arguments: forge_tools::goals::GoalSummary {
                    summary: "Finish the old goal".into(),
                },
                task_permit: ForgedPermit {
                    revision: tasks.current()?.unwrap().revision.clone(),
                },
                call_id: "forged-model-identity",
            })?)?;
        assert!(decoded.task_permit.is_none() && decoded.call_id.is_none());
        let mut running = Box::pin(executor.execute(decoded.clone()));
        let mut queued = Box::pin(executor.execute(decoded.clone()));
        assert!(futures_util::poll!(running.as_mut()).is_pending());
        assert!(futures_util::poll!(queued.as_mut()).is_pending());
        let replacement = tasks.start_test_task(
            &mut store,
            crate::task::Task::goal("Replacement".into(), Default::default(), 2),
            2,
        )?;
        checkpoint.complete(Ok(()));
        checkpoint.complete(Err(
            crate::session::checkpoints::CheckpointGateError::GateClosed,
        ));
        let running = running.await?.result.unwrap_err();
        let queued = queued.await.err().expect("queued call must fail");
        // The running call loses its task authority when it commits. The queued call reaches its
        // scope check after the replacement, so it is refused by the replacement's name.
        assert!(
            running.is::<crate::task::StaleTaskError>(),
            "{running}"
        );
        assert!(
            queued
                .chain()
                .any(|cause| cause.is::<crate::session::tools::invocation::TaskReplacedError>()),
            "{queued}"
        );
        assert_eq!(
            tasks.current()?.unwrap().revision,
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
                .any(|cause| cause.is::<crate::session::tools::invocation::TaskReplacedError>())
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
        let mut fresh = ToolContext::inactive(PromptMode::Chat);
        fresh.bind_test_tasks(tasks.clone());
        let fresh_executor = ToolExecutor::new(fresh);
        let accepted = fresh_executor.execute(decoded).await?.result?;
        let mut report = crate::session::provider::TurnReport::default();
        accepted.into_message(&mut report);
        report
            .goal_request
            .unwrap()
            .permit
            .validate(Some(&replacement))?;
        Ok(())
    }
}
