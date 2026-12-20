//! Command ownership for checks that finish when the root CLI exits.

use crate::process::{ProcessOwner, spawn_owned};
use process_wrap::tokio::ChildWrapper;
use std::{io, process::ExitStatus, sync::Arc};
use tokio::process::{ChildStderr, ChildStdin, ChildStdout, Command};
use tokio::sync::watch;

/// Retain collection evidence independently of the task awaiting check output.
#[derive(Clone, Default)]
pub struct CheckCollection(watch::Sender<CollectionState>);

#[derive(Clone, Copy, Default)]
struct CollectionState {
    pending: usize,
    unconfirmed: bool,
}

impl CheckCollection {
    /// Wait for launched children to finish cleanup and confirm that each tree was collected.
    ///
    /// The caller must have finished issuing launches before waiting.
    pub async fn confirm(&self) -> bool {
        let mut state = self.0.subscribe();
        !state
            .wait_for(|state| state.pending == 0)
            .await
            .expect("collection sender is retained")
            .unconfirmed
    }
}

struct CheckCollectionGuard {
    collection: CheckCollection,
    confirmed: bool,
}

impl Drop for CheckCollectionGuard {
    fn drop(&mut self) {
        self.collection.0.send_modify(|state| {
            state.pending -= 1;
            state.unconfirmed |= !self.confirmed;
        });
    }
}

/// Keep the admitted owner alive through collection and expose only the check wait policy.
pub struct CheckChild {
    child: Box<dyn ChildWrapper>,
    _owner: Option<Arc<dyn ProcessOwner>>,
    collection: Option<CheckCollectionGuard>,
    pub stdin: Option<ChildStdin>,
    pub stdout: Option<ChildStdout>,
    pub stderr: Option<ChildStderr>,
}

impl CheckChild {
    /// Start a contained CLI. Take the configured pipes before waiting.
    pub fn spawn(command: Command, owner: Option<Arc<dyn ProcessOwner>>) -> io::Result<Self> {
        Self::spawn_tracked(command, owner, None)
    }

    /// Start a contained CLI whose collection remains observable if the awaiting task unwinds.
    pub fn spawn_tracked(
        command: Command,
        owner: Option<Arc<dyn ProcessOwner>>,
        collection: Option<&CheckCollection>,
    ) -> io::Result<Self> {
        let mut child = match &owner {
            Some(owner) => owner.spawn(command)?,
            None => spawn_owned(command)?,
        };
        let collection = collection.map(|collection| {
            collection.0.send_modify(|state| state.pending += 1);
            CheckCollectionGuard {
                collection: collection.clone(),
                confirmed: false,
            }
        });
        Ok(Self {
            stdin: child.stdin().take(),
            stdout: child.stdout().take(),
            stderr: child.stderr().take(),
            child,
            _owner: owner,
            collection,
        })
    }

    /// Preserve the root exit status and clean up remaining Windows job members.
    pub async fn wait_with_cleanup_on_root_exit(&mut self) -> io::Result<ExitStatus> {
        let status = self.child.wait_with_cleanup_on_root_exit().await?;
        self.confirm_collection();
        Ok(status)
    }

    /// Terminate the owned tree and reap it before acknowledging cancellation.
    pub async fn terminate(&mut self) -> io::Result<ExitStatus> {
        self.child.start_kill()?;
        let status = self.child.wait().await?;
        self.confirm_collection();
        Ok(status)
    }

    fn confirm_collection(&mut self) {
        if let Some(guard) = self.collection.as_mut() {
            guard.confirmed = true;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::pin::Pin;

    struct JobOwner;

    impl ProcessOwner for JobOwner {
        fn spawn(&self, _command: Command) -> io::Result<Box<dyn ChildWrapper>> {
            Ok(Box::<Job>::default())
        }
    }

    /// Model an exited CLI with a helper still holding the job open.
    #[derive(Debug, Default)]
    struct Job {
        terminated: bool,
        stdin: Option<ChildStdin>,
        stdout: Option<ChildStdout>,
        stderr: Option<ChildStderr>,
    }

    impl ChildWrapper for Job {
        fn stdin(&mut self) -> &mut Option<ChildStdin> {
            &mut self.stdin
        }

        fn stdout(&mut self) -> &mut Option<ChildStdout> {
            &mut self.stdout
        }

        fn stderr(&mut self) -> &mut Option<ChildStderr> {
            &mut self.stderr
        }

        fn inner(&self) -> &dyn ChildWrapper {
            self
        }

        fn inner_mut(&mut self) -> &mut dyn ChildWrapper {
            self
        }

        fn into_inner(self: Box<Self>) -> Box<dyn ChildWrapper> {
            self
        }

        fn start_kill(&mut self) -> io::Result<()> {
            self.terminated = true;
            Ok(())
        }

        fn wait(&mut self) -> Pin<Box<dyn Future<Output = io::Result<ExitStatus>> + Send + '_>> {
            assert!(
                self.terminated,
                "ordinary collection still has a live helper"
            );
            Box::pin(std::future::ready(Ok(ExitStatus::default())))
        }

        fn wait_with_cleanup_on_root_exit(
            &mut self,
        ) -> Pin<Box<dyn Future<Output = io::Result<ExitStatus>> + Send + '_>> {
            assert!(!self.terminated, "preserve the root status before cleanup");
            self.terminated = true;
            self.wait()
        }
    }

    #[tokio::test]
    async fn check_collects_lingering_helpers_on_exit_and_cancellation() -> io::Result<()> {
        let command = || CheckChild {
            child: Box::<Job>::default(),
            _owner: None,
            collection: None,
            stdin: None,
            stdout: None,
            stderr: None,
        };
        assert!(command().wait_with_cleanup_on_root_exit().await?.success());
        command().terminate().await?;
        Ok(())
    }

    #[tokio::test]
    async fn lost_check_waiter_can_confirm_supervisor_cleanup() -> io::Result<()> {
        let collection = CheckCollection::default();
        let mut child = CheckChild::spawn_tracked(
            Command::new("test-command"),
            Some(Arc::new(JobOwner)),
            Some(&collection),
        )?;
        let mut confirmation = std::pin::pin!(collection.confirm());
        let pending = std::future::poll_fn(|cx| {
            std::task::Poll::Ready(confirmation.as_mut().poll(cx))
        })
        .await;
        assert!(pending.is_pending());
        child.terminate().await?;
        drop(child);
        assert!(confirmation.await);
        Ok(())
    }

    #[tokio::test]
    async fn dropped_check_child_does_not_confirm_process_collection() -> io::Result<()> {
        let collection = CheckCollection::default();
        drop(CheckChild::spawn_tracked(
            Command::new("test-command"),
            Some(Arc::new(JobOwner)),
            Some(&collection),
        )?);
        assert!(!collection.confirm().await);
        Ok(())
    }
}
