//! Bind native processes to the selected conversation's runtime ownership.

use std::{
    io,
    path::{Path, PathBuf},
    sync::Mutex,
};

use forge_process::{
    containment::ProcessContainment, process::ProcessOwner, process_tree::ProcessIdentity,
};

use crate::history::state::StateLease;

enum ProcessState {
    Open(Option<Process>),
    Closed(Option<Process>),
    Collected,
}

struct Process {
    containment: Option<ProcessContainment>,
    /// The containment's processes as they were when the spawn gate closed.
    members: Vec<ProcessIdentity>,
    /// Why the members could not be read, which leaves escaped descendants unreachable.
    unlisted: Option<String>,
    /// The adapter-managed runtime's process, which roots the tree a containment would hold.
    runtime: Option<ProcessIdentity>,
    _state_lease: StateLease,
}

/// Own native processes for a conversation in the current host.
pub(super) struct ProcessScope {
    root: PathBuf,
    state: Mutex<ProcessState>,
}

impl forge_provider_api::registry::InstanceProcesses for ProcessScope {
    fn fence(&self) {
        self.close_admission();
    }

    fn verify_empty(&self) -> Result<(), forge_provider_api::ProviderError> {
        self.verify_descendants()
            .and_then(|()| self.finish())
            .map_err(shutdown_failure)
    }

    fn stop_remaining(&self) -> Result<(), forge_provider_api::ProviderError> {
        self.stop().map_err(shutdown_failure)
    }
}

fn shutdown_failure(error: io::Error) -> forge_provider_api::ProviderError {
    super::lifecycle_error::classify(
        forge_provider_api::ProviderOperation::Shutdown,
        error.into(),
    )
}

impl ProcessScope {
    /// Create a process scope without inspecting any previous host.
    pub(super) fn new(root: &Path) -> Self {
        Self {
            root: root.to_owned(),
            state: Mutex::new(ProcessState::Open(None)),
        }
    }

    /// Check both the containment and processes that escaped before graceful shutdown.
    fn verify_descendants(&self) -> io::Result<()> {
        let state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let ProcessState::Closed(Some(process)) = &*state else {
            return Ok(());
        };
        if let Some(cause) = &process.unlisted {
            return Err(io::Error::other(cause.clone()));
        }
        if let Some(containment) = &process.containment
            && !containment.collected()?
        {
            return Err(io::Error::other(
                "provider containment still owns native processes",
            ));
        }
        if !process.members.is_empty() {
            let table = forge_process::process_tree::snapshot()?;
            if table
                .iter()
                .any(|row| process.members.contains(&row.identity))
                || !forge_process::process_tree::descendants(&table, &process.members).is_empty()
            {
                return Err(io::Error::other(
                    "provider descendants survived graceful shutdown",
                ));
            }
        }
        Ok(())
    }

    /// Close the spawn gate before ending the registered process tree.
    ///
    /// Ends the containment and every process descended from its captured members that left
    /// it. A descendant that could not be stopped, or members that could not be read, is an
    /// error, so the stop reports unconfirmed cleanup instead of leaving work running unseen.
    pub(super) fn stop(&self) -> io::Result<()> {
        self.close_admission();
        let state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let ProcessState::Closed(Some(process)) = &*state
            && (process.containment.is_some() || process.runtime.is_some())
        {
            match &process.containment {
                Some(containment) => containment.terminate(&process.members)?,
                // An adapter-managed runtime has no containment, so its captured tree is all
                // that reaches the commands it started. Copilot's runtime ends its command
                // wrappers and leaves their commands running.
                None => forge_process::process_tree::terminate_tree(&process.members)?,
            }
            if let Some(cause) = &process.unlisted {
                return Err(io::Error::other(format!(
                    "could not identify the stopped conversation's processes: {cause}"
                )));
            }
        }
        Ok(())
    }

    /// Refuse further spawns and capture the containment's processes while they still run.
    ///
    /// The adapter ends its own process tree before `stop` runs. A process that left the
    /// containment, as a packaged shell and everything it starts does on Windows, is findable
    /// only through the members alive at this point, so the caller closes admission before it
    /// asks the adapter to terminate.
    pub(super) fn close_admission(&self) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let ProcessState::Open(process) = &mut *state {
            let mut process = process.take();
            if let Some(process) = &mut process
                && (process.containment.is_some() || process.runtime.is_some())
            {
                // Capture the members' whole tree, not the members alone: a wrapper that left
                // the containment and exits before the sweep would otherwise hide its children.
                let roots = match &process.containment {
                    Some(containment) => containment.members(),
                    None => Ok(process.runtime.into_iter().collect()),
                };
                match roots.and_then(|members| {
                    let table = forge_process::process_tree::snapshot()?;
                    Ok(forge_process::process_tree::with_descendants(
                        &table, members,
                    ))
                }) {
                    Ok(members) => process.members = members,
                    Err(error) => process.unlisted = Some(error.to_string()),
                }
            }
            *state = ProcessState::Closed(process);
        }
    }

    /// Finish the live scope after native collection and an empty containment.
    pub(super) fn finish(&self) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let process = match &*state {
            ProcessState::Open(process) | ProcessState::Closed(process) => process,
            ProcessState::Collected => return Ok(()),
        };
        if let Some(containment) = process
            .as_ref()
            .and_then(|process| process.containment.as_ref())
            && !containment.collected()?
        {
            return Err(io::Error::other(
                "stopped conversation still owns native processes",
            ));
        }
        *state = ProcessState::Collected;
        Ok(())
    }
}

impl ProcessOwner for ProcessScope {
    fn spawn(
        &self,
        command: tokio::process::Command,
    ) -> io::Result<Box<dyn process_wrap::tokio::ChildWrapper>> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let ProcessState::Open(process) = &mut *state else {
            return Err(io::Error::new(
                io::ErrorKind::Interrupted,
                "conversation has stopped",
            ));
        };
        if process.is_none() {
            let state_lease = StateLease::open(&self.root).map_err(io::Error::other)?;
            let identity = uuid::Uuid::new_v4().to_string();
            let containment = ProcessContainment::create(&identity)?;
            *process = Some(Process {
                containment: Some(containment),
                members: Vec::new(),
                unlisted: None,
                runtime: None,
                _state_lease: state_lease,
            });
        }
        process
            .as_ref()
            .and_then(|process| process.containment.as_ref())
            .ok_or_else(|| {
                io::Error::other("conversation already owns an adapter-managed runtime")
            })?
            .spawn(command)
    }

    fn register_external(&self) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match &mut *state {
            ProcessState::Open(slot @ None) => {
                let state_lease = StateLease::open(&self.root).map_err(io::Error::other)?;
                *slot = Some(Process {
                    containment: None,
                    members: Vec::new(),
                    unlisted: None,
                    runtime: None,
                    _state_lease: state_lease,
                });
                Ok(())
            }
            ProcessState::Open(Some(process)) if process.containment.is_none() => Ok(()),
            _ => Err(io::Error::other(
                "conversation cannot register an adapter-managed runtime",
            )),
        }
    }

    fn adopt_external(&self, process_id: u32) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let ProcessState::Open(Some(process)) = &mut *state else {
            return Err(io::Error::other(
                "conversation has no adapter-managed runtime to identify",
            ));
        };
        if process.containment.is_some() {
            return Err(io::Error::other(
                "conversation already contains its own runtime",
            ));
        }
        // A runtime that already exited has no tree to find.
        let Some(runtime) = forge_process::process_tree::identity(process_id)? else {
            return Ok(());
        };
        process.runtime = Some(runtime);
        Ok(())
    }
}
