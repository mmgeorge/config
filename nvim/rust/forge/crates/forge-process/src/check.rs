//! Command ownership for checks that finish when the root CLI exits.

use crate::process::{ProcessOwner, spawn_owned};
use process_wrap::tokio::ChildWrapper;
use std::{io, process::ExitStatus, sync::Arc};
use tokio::process::{ChildStderr, ChildStdin, ChildStdout, Command};

/// Keep the admitted owner alive through collection and expose only the check wait policy.
pub struct CheckChild {
    child: Box<dyn ChildWrapper>,
    _owner: Option<Arc<dyn ProcessOwner>>,
    pub stdin: Option<ChildStdin>,
    pub stdout: Option<ChildStdout>,
    pub stderr: Option<ChildStderr>,
}

impl CheckChild {
    /// Start a contained CLI. Take the configured pipes before waiting.
    pub fn spawn(command: Command, owner: Option<Arc<dyn ProcessOwner>>) -> io::Result<Self> {
        let mut child = match &owner {
            Some(owner) => owner.spawn(command)?,
            None => spawn_owned(command)?,
        };
        Ok(Self {
            stdin: child.stdin().take(),
            stdout: child.stdout().take(),
            stderr: child.stderr().take(),
            child,
            _owner: owner,
        })
    }

    /// Preserve the root exit status and clean up remaining Windows job members.
    pub async fn wait_with_cleanup_on_root_exit(&mut self) -> io::Result<ExitStatus> {
        self.child.wait_with_cleanup_on_root_exit().await
    }

    /// Terminate the owned tree and reap it before acknowledging cancellation.
    pub async fn terminate(&mut self) -> io::Result<ExitStatus> {
        self.child.start_kill()?;
        self.child.wait().await
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::pin::Pin;

    /// Model an exited CLI with a helper still holding the job open.
    #[derive(Debug, Default)]
    struct Job {
        terminated: bool,
    }

    impl ChildWrapper for Job {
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
            stdin: None,
            stdout: None,
            stderr: None,
        };
        assert!(command().wait_with_cleanup_on_root_exit().await?.success());
        command().terminate().await?;
        Ok(())
    }
}
