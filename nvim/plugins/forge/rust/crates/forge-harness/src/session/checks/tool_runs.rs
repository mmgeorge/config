//! Route check tool requests and retain admitted runs through process collection.

use super::cancellation::CheckCancellation;
use super::supervisor::PreparedCheck;
use super::{
    CheckRun, CheckSupervisor,
    explicit::{Invocation, Operation},
};
use crate::session::provider::InvocationScope;
use futures_util::{StreamExt, future::BoxFuture, stream::FuturesUnordered};
use serde::Serialize;
use std::{
    collections::{HashMap, VecDeque},
    sync::Arc,
};
use tokio::{
    sync::{mpsc, oneshot},
    task::JoinHandle,
};

const CAPACITY: usize = forge_protocol::MAX_PENDING_FRAMES;

pub(crate) type CheckRequestError = forge_exchange::checks::CheckRequestError<crate::HarnessError>;

/// Identify the accepted run and any earlier run it replaced in this session.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub(crate) struct CheckRunIds {
    pub(crate) run_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) superseded_run_id: Option<String>,
}

/// Carry the authenticated invocation and its prepared check.
pub(crate) struct ToolCheckRequest {
    scope: InvocationScope,
    callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
    prepared: PreparedCheck,
    cancelled: tokio::sync::watch::Receiver<bool>,
}

/// Keep the authenticated request intact until the session accepts or rejects it.
pub(crate) enum CheckRequest {
    Run {
        check: Box<ToolCheckRequest>,
        reply: oneshot::Sender<Result<CheckRunIds, CheckRequestError>>,
    },
    Cancel {
        scope: InvocationScope,
        run_id: String,
        reply: oneshot::Sender<Result<(), CheckRequestError>>,
    },
}

impl CheckRequest {
    /// Get the host-assigned invocation that must still own this request.
    pub(crate) fn scope(&self) -> &InvocationScope {
        match self {
            Self::Run { check, .. } => &check.scope,
            Self::Cancel { scope, .. } => scope,
        }
    }

    /// Reject pending work without leaving its requesting tool waiting for a response.
    pub(crate) fn reject(self, error: CheckRequestError) {
        match self {
            Self::Run { reply, .. } => {
                let _ = reply.send(Err(error));
            }
            Self::Cancel { reply, .. } => {
                let _ = reply.send(Err(error));
            }
        }
    }
}

/// Submit check requests with bounded backpressure through the session loop.
#[derive(Clone)]
pub(crate) struct CheckRequests {
    sender: mpsc::Sender<CheckRequest>,
}

impl CheckRequests {
    /// Create the bounded route for one session's check requests.
    pub(crate) fn channel() -> (Self, mpsc::Receiver<CheckRequest>) {
        let (sender, receiver) = mpsc::channel(CAPACITY);
        (Self { sender }, receiver)
    }

    /// Queue a check and get the run IDs assigned by the session.
    pub(super) async fn start(
        &self,
        scope: InvocationScope,
        callback_permit: Option<crate::session::tasks::TaskCallbackPermit>,
        prepared: PreparedCheck,
        cancelled: tokio::sync::watch::Receiver<bool>,
    ) -> Result<CheckRunIds, CheckRequestError> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckRequest::Run {
            check: Box::new(ToolCheckRequest {
                scope,
                callback_permit,
                prepared,
                cancelled,
            }),
            reply,
        })
        .await?;
        receiver
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))?
    }

    /// Request cancellation of a session run on behalf of the authenticated invocation.
    pub(crate) async fn cancel(
        &self,
        scope: InvocationScope,
        run_id: String,
    ) -> Result<(), CheckRequestError> {
        let (reply, receiver) = oneshot::channel();
        self.send(CheckRequest::Cancel {
            scope,
            run_id,
            reply,
        })
        .await?;
        receiver
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))?
    }

    async fn send(&self, request: CheckRequest) -> Result<(), CheckRequestError> {
        self.sender
            .send(request)
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))
    }
}

/// Retain process collection independently of a dropped tool response receiver.
pub(crate) struct ToolCheckRuns {
    pub(crate) group_ready: Arc<tokio::sync::Notify>,
    runner: Arc<CheckSupervisor>,
    queued: VecDeque<QueuedToolCheck>,
    /// Whether the timeline already shows every waiting check.
    queue_shown: bool,
    running: HashMap<String, RunningToolCheck>,
    workers: FuturesUnordered<BoxFuture<'static, CheckRunResult>>,
}

struct RunningToolCheck {
    workspace: String,
    request: Invocation,
    cancellation: Arc<CheckCancellation>,
}

impl RunningToolCheck {
    /// Match intent across distinct calls, even if the source changed between them.
    fn same_check(&self, other: &Self) -> bool {
        self.workspace == other.workspace && self.request == other.request
    }
}

struct QueuedToolCheck {
    ticket: Option<super::serial_group::Ticket>,
    check: RunningToolCheck,
    run: CheckRun,
    bound: super::explicit::BoundInvocation,
    cancelled: tokio::sync::watch::Receiver<bool>,
}

/// Report actual process collection.
pub(crate) struct CheckRunResult {
    pub(crate) run_id: String,
    pub(crate) outcome: Result<(), CheckRequestError>,
}

impl ToolCheckRuns {
    /// Count accepted checks still waiting for execution.
    pub(crate) fn queued_count(&self) -> usize {
        self.queued.len()
    }

    /// Keep every replacement behind its collecting predecessors, including cancelled ones.
    fn can_start(&self, check: &RunningToolCheck) -> bool {
        !self.running.values().any(|active| {
            active.request.operation == Operation::Fix
                || check.request.operation == Operation::Fix
                || active.same_check(check)
        })
    }

    /// Track tool checks for one session's check supervisor.
    pub(crate) fn new(runner: Arc<CheckSupervisor>) -> Self {
        Self {
            group_ready: Arc::default(),
            runner,
            queued: VecDeque::new(),
            queue_shown: true,
            running: HashMap::new(),
            workers: FuturesUnordered::new(),
        }
    }

    /// Reply with the result of scheduling a run or stopping one.
    pub(crate) fn accept(&mut self, request: CheckRequest) {
        match request {
            CheckRequest::Run { check, reply } => {
                let _ = reply.send(self.accept_run(*check));
            }
            CheckRequest::Cancel { run_id, reply, .. } => {
                let _ = reply.send(
                    self.runner
                        .cancel(&run_id)
                        .map_err(CheckRequestError::Worker),
                );
            }
        }
    }

    /// Record an authenticated run before acknowledging its ID.
    fn accept_run(&mut self, check: ToolCheckRequest) -> Result<CheckRunIds, CheckRequestError> {
        let ToolCheckRequest {
            scope: _,
            callback_permit,
            prepared: PreparedCheck { run, bound },
            cancelled,
        } = check;
        if let Some(task) = callback_permit {
            task.validate_scope().map_err(CheckRequestError::Worker)?;
            task.admit_mutation().map_err(CheckRequestError::Worker)?;
        }
        if *cancelled.borrow() {
            return Err(CheckRequestError::StaleScope);
        }
        let cancellation = self
            .runner
            .queue_tool(&run)
            .map_err(CheckRequestError::Worker)?;
        let check = RunningToolCheck {
            workspace: run.workspace.clone(),
            request: run.commands[0].context.selection.clone(),
            cancellation,
        };
        let ids = CheckRunIds {
            superseded_run_id: self.supersede(&check, &run.id),
            run_id: run.id.clone(),
        };
        self.queued.push_back(QueuedToolCheck {
            ticket: super::serial_group::Ticket::register(
                std::path::Path::new(&run.workspace),
                &run,
                self.group_ready.clone(),
            ),
            check,
            run,
            bound,
            cancelled,
        });
        self.queue_shown = false;
        Ok(ids)
    }

    /// Cancel the newest identical check, once its replacement is recorded.
    fn supersede(&self, replacement: &RunningToolCheck, run_id: &str) -> Option<String> {
        self.queued
            .iter()
            .rev()
            .map(|queued| (&queued.run.id, &queued.check))
            .chain(&self.running)
            .find(|(_, check)| {
                check.same_check(replacement) && check.cancellation.supersede(run_id)
            })
            .map(|(id, _)| id.clone())
    }

    /// Bypass blocked verification groups without overtaking a source edit.
    pub(crate) fn advance_queue(&mut self, open: bool) {
        let mut index = 0;
        let mut barrier = false;
        while index < self.queued.len() {
            let queued = &self.queued[index];
            let cancelled =
                *queued.cancelled.borrow() || self.runner.queued_cancelled(&queued.run.id);
            let preparing = queued.check.request.operation == Operation::Fix;
            if !cancelled
                && (!open
                    || barrier
                    || (preparing && index != 0)
                    || !self.can_start(&queued.check)
                    || queued.ticket.as_ref().is_some_and(|ticket| !ticket.ready()))
            {
                barrier |= preparing;
                index += 1;
                continue;
            }
            let queued = self
                .queued
                .remove(index)
                .expect("selected queued check exists");
            self.start_or_settle(queued, cancelled);
        }
        // A check that starts at once never appears as queued.
        if !std::mem::replace(&mut self.queue_shown, true)
            && !self.queued.is_empty()
            && let Err(error) = self.runner.show_queue()
        {
            tracing::warn!(%error, "could not show the check queue");
        }
    }

    fn start_or_settle(&mut self, queued: QueuedToolCheck, cancelled: bool) {
        let QueuedToolCheck {
            ticket,
            check,
            run,
            bound,
            cancelled: invocation_cancelled,
        } = queued;
        let run_id = run.id.clone();
        let started = if cancelled {
            Err(None)
        } else {
            self.runner
                .launch_tool(run.clone(), bound, invocation_cancelled, ticket)
                .map_err(Some)
        };
        let worker_result = started.map_err(|error| {
            self.runner
                .finish_queued(run, error)
                .map_err(CheckRequestError::Worker)
        });
        self.running.insert(run_id.clone(), check);
        self.workers
            .push(Box::pin(collect_check(run_id, worker_result)));
    }

    /// Interrupt every retained run and preserve all collection futures.
    pub(crate) fn cancel_all(&self) -> Result<(), CheckRequestError> {
        let mut failure: Option<crate::error::HarnessError> = None;
        for run_id in self
            .running
            .keys()
            .chain(self.queued.iter().map(|check| &check.run.id))
        {
            if let Err(error) = self.runner.cancel_for_collection(run_id) {
                let error = error.context(format!("cancel check run {run_id}"));
                failure = Some(match failure {
                    Some(primary) => primary.with_secondary(error),
                    None => error,
                });
            }
        }
        if let Some(error) = failure {
            return Err(CheckRequestError::Worker(error));
        }
        Ok(())
    }

    /// Report whether actual worker collection is still required before replacement work.
    pub(crate) fn is_empty(&self) -> bool {
        self.running.is_empty()
    }

    /// Report whether a worker can still return a result.
    pub(crate) fn has_workers(&self) -> bool {
        !self.workers.is_empty()
    }

    /// Await one run result without holding a session state lock or a caller-command slot.
    pub(crate) async fn next(&mut self) -> Option<CheckRunResult> {
        self.workers.next().await
    }

    /// Release the run's slot after the supervisor confirms collection.
    pub(crate) fn settle(&mut self, result: &CheckRunResult) -> bool {
        if !self.runner.run_collected(&result.run_id) {
            return false;
        }
        self.running.remove(&result.run_id).is_some()
    }
}

async fn collect_check(
    run_id: String,
    worker_result: Result<JoinHandle<crate::error::Result<()>>, Result<(), CheckRequestError>>,
) -> CheckRunResult {
    let outcome = match worker_result {
        Ok(worker) => worker
            .await
            .map_err(|error| CheckRequestError::Worker(error.into()))
            .and_then(|result| result.map_err(CheckRequestError::Worker)),
        Err(settled) => settled,
    };
    CheckRunResult { run_id, outcome }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;

    #[tokio::test]
    async fn queued_fix_preserves_start_order() -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        let (live, scope) = session(root.path())?;
        let mut runs = ToolCheckRuns::new(live.view.check_runner.clone());
        let command = |operation, id| check_request(&live, scope.clone(), operation, id);
        let (active, mut active_reply) = command(Operation::Check, "active")?;
        runs.accept(active);
        let active = active_reply.try_recv()??;
        let queued = runs.queued.pop_front().context("missing first verifier")?;
        runs.running.insert(active.run_id, queued.check);
        let (fix, mut fix_reply) = command(Operation::Fix, "fix")?;
        let (verify, mut verify_reply) = command(Operation::Check, "last")?;
        runs.accept(fix);
        runs.accept(verify);
        let fix = fix_reply.try_recv()??;
        let verify = verify_reply.try_recv()??;
        runs.advance_queue(true);
        assert_eq!(runs.queued_count(), 2);
        assert_eq!(
            runs.runner.status(&fix.run_id, 0).await?.state,
            super::super::CheckState::Pending
        );
        assert_eq!(
            runs.runner.status(&verify.run_id, 0).await?.state,
            super::super::CheckState::Pending
        );

        runs.runner.cancel(&fix.run_id)?;
        runs.advance_queue(false);
        let result = runs
            .next()
            .await
            .context("queued cancellation must settle")?;
        result
            .outcome
            .as_ref()
            .expect("queue cancellation should succeed");
        assert!(runs.settle(&result));
        assert_eq!(result.run_id, fix.run_id);
        let record = runs.runner.status(&fix.run_id, 0).await?;
        assert_eq!(record.state, super::super::CheckState::Interrupted);
        assert!(
            record
                .commands
                .iter()
                .all(|command| command.started_at_ms.is_none())
        );
        assert_eq!(runs.queued_count(), 1);
        Ok(())
    }

    // Only a panic or a runtime shutdown can end a worker without its result.
    #[tokio::test]
    async fn lost_check_result_keeps_its_slot_until_supervisor_settlement()
    -> crate::error::Result<()> {
        let root = tempfile::tempdir()?;
        let (live, scope) = session(root.path())?;
        let runner = live.view.check_runner.clone();
        let mut runs = ToolCheckRuns::new(Arc::clone(&runner));
        let (request, mut response) =
            check_request(&live, scope, Operation::Check, "verify-chart")?;
        runs.accept(request);
        let run_id = response.try_recv()??.run_id;
        let queued = runs.queued.pop_front().context("missing admitted check")?;
        runs.running.insert(run_id.clone(), queued.check);
        let worker = tokio::spawn(std::future::pending());
        worker.abort();
        let lost = collect_check(run_id.clone(), Ok(worker)).await;
        assert_eq!(lost.run_id, run_id);
        assert!(lost.outcome.is_err());
        assert!(!runs.settle(&lost));

        let error = crate::error::HarnessError::Rejected("verification worker failed".into());
        assert!(runner.finish_queued(queued.run, Some(error)).is_err());
        assert!(runs.settle(&lost));
        assert!(runs.is_empty());
        Ok(())
    }

    fn session(
        root: &std::path::Path,
    ) -> crate::error::Result<(crate::session::Session, InvocationScope)> {
        crate::session::checks::configure_fixture(root);
        let mut session = crate::session::test::initialize(
            crate::session::test::initialize_request(root, &root.join("data"), "charts"),
        )?;
        session.store.save_session(&session.info)?;
        let mut exchange = crate::history::test::running_exchange("chart-checks");
        exchange.session_id.clone_from(&session.info.id);
        exchange.agent_id.clone_from(&session.info.primary_agent_id);
        session
            .store
            .save_allocated_exchange_opening(&mut exchange, None, None)?;
        let scope = InvocationScope::new(
            crate::session::provider::ThreadIdentity::root(&session.info.id),
            exchange.id,
        );
        Ok((session, scope))
    }

    fn check_request(
        session: &crate::session::Session,
        scope: InvocationScope,
        operation: Operation,
        id: &str,
    ) -> crate::error::Result<(
        CheckRequest,
        oneshot::Receiver<Result<CheckRunIds, CheckRequestError>>,
    )> {
        let runner = &session.view.check_runner;
        use super::super::explicit::{Command, Mapping, Mappings, Selector, SelectorType};
        let mappings = |program: &str| Mappings {
            select: vec![Mapping {
                selector: SelectorType::All,
                description: None,
                argv: vec![program.into()],
            }],
        };
        let definition = super::super::Definition::for_command(
            id,
            Command::Lint {
                check: mappings("inspect"),
                fix: Some(mappings("repair")),
            },
        )?;
        let mut run = runner.new_run(
            &runner.workspace,
            crate::session::timeline::TimelinePlacement::Exchange {
                session_id: runner.session_id.clone(),
                exchange_id: scope.exchange_id.to_string(),
                node_count: 0,
            },
            super::super::ConfigSnapshot::from_definitions(&runner.workspace, &[definition.clone()])?,
            None,
        )?;
        let (command, bound) = CheckSupervisor::bind_command(
            &runner.workspace,
            &definition,
            Invocation {
                check: id.into(),
                operation,
                select: Selector::All,
            },
            format!("{}:0", run.id),
        )?;
        run.commands.push(command);
        let (reply, response) = oneshot::channel();
        let check = ToolCheckRequest {
            scope,
            callback_permit: None,
            prepared: PreparedCheck { run, bound },
            cancelled: tokio::sync::watch::channel(false).1,
        };
        Ok((
            CheckRequest::Run {
                check: Box::new(check),
                reply,
            },
            response,
        ))
    }
}
