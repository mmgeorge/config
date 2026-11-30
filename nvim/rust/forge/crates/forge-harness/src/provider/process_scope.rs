//! Bind native processes to the selected conversation's runtime ownership.

use std::{
    fs,
    io::{self, Write},
    path::{Path, PathBuf},
    sync::Mutex,
};

use forge_shell::{
    containment::{CollectionStatus, ProcessContainment},
    process::ProcessOwner,
    process_tree::ProcessIdentity,
};

use crate::storage::state::StateLease;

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

const EXTERNAL: &str = "adapter-owned";

/// Register containment before any binding process can start and retain the proof through collection.
pub(super) struct ProcessScope {
    root: PathBuf,
    record: PathBuf,
    state: Mutex<ProcessState>,
}

impl ProcessScope {
    pub(super) fn new(root: &Path, session: &str) -> Self {
        Self {
            root: root.to_owned(),
            record: record(root, session),
            state: Mutex::new(ProcessState::Open(None)),
        }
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
                None => forge_shell::process_tree::terminate_tree(&process.members)?,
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
                    let table = forge_shell::process_tree::snapshot()?;
                    Ok(forge_shell::process_tree::with_descendants(&table, members))
                }) {
                    Ok(members) => process.members = members,
                    Err(error) => process.unlisted = Some(error.to_string()),
                }
            }
            *state = ProcessState::Closed(process);
        }
    }

    /// Remove the crash-recovery record only after native collection and an empty containment.
    pub(super) fn finish(&self) -> io::Result<()> {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let process = match &*state {
            ProcessState::Open(process) | ProcessState::Closed(process) => process,
            ProcessState::Collected => return Ok(()),
        };
        if let Some(process) = process {
            if let Some(containment) = &process.containment
                && !containment.collected()?
            {
                return Err(io::Error::other(
                    "stopped conversation still owns native processes",
                ));
            }
            remove_record(&self.record)?;
        }
        *state = ProcessState::Collected;
        Ok(())
    }

    fn register(&self, identity: &str) -> io::Result<StateLease> {
        let lease = StateLease::open(&self.root).map_err(io::Error::other)?;
        let directory = self.record.parent().expect("scope record has a parent");
        fs::create_dir_all(directory)?;
        let mut pending = tempfile::NamedTempFile::new_in(directory)?;
        pending.write_all(identity.as_bytes())?;
        pending.as_file().sync_all()?;
        pending
            .persist_noclobber(&self.record)
            .map_err(|error| error.error)?;
        Ok(lease)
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
            let identity = uuid::Uuid::new_v4().to_string();
            let containment = ProcessContainment::create(&identity)?;
            let lease = self.register(&identity)?;
            *process = Some(Process {
                containment: Some(containment),
                members: Vec::new(),
                unlisted: None,
                runtime: None,
                _state_lease: lease,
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
                let lease = self.register(EXTERNAL)?;
                *slot = Some(Process {
                    containment: None,
                    members: Vec::new(),
                    unlisted: None,
                    runtime: None,
                    _state_lease: lease,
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
        let Some(runtime) = forge_shell::process_tree::identity(process_id)? else {
            return Ok(());
        };
        let directory = self.record.parent().expect("scope record has a parent");
        let mut pending = tempfile::NamedTempFile::new_in(directory)?;
        pending.write_all(external_record(runtime).as_bytes())?;
        pending.as_file().sync_all()?;
        pending.persist(&self.record).map_err(|error| error.error)?;
        process.runtime = Some(runtime);
        Ok(())
    }
}

/// Write the record of an adapter-managed runtime whose process is known.
fn external_record(runtime: ProcessIdentity) -> String {
    format!("{EXTERNAL}:{}:{}", runtime.id, runtime.started)
}

/// Read the runtime process from a record [`external_record`] wrote.
fn recorded_runtime(record: &str) -> Option<ProcessIdentity> {
    let (id, started) = record
        .strip_prefix(EXTERNAL)?
        .strip_prefix(':')?
        .split_once(':')?;
    Some(ProcessIdentity {
        id: id.parse().ok()?,
        started: started.parse().ok()?,
    })
}

/// Recover the former owner's process tree while holding the conversation's runtime lock.
pub(crate) fn recover(root: &Path, session: &str) -> anyhow::Result<()> {
    use anyhow::Context;

    let path = record(root, session);
    let identity = match fs::read_to_string(&path) {
        Ok(identity) => identity,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        Err(error) => return Err(error).context("read prior conversation process ownership"),
    };
    // The previous host named its adapter-managed runtime, so the runtime's tree is findable
    // without that host: end whatever of it still runs. The caller holds the session lock, so
    // no live host owns these processes.
    if let Some(runtime) = recorded_runtime(&identity) {
        forge_shell::process_tree::terminate_tree(&[runtime])
            .context("end the previous host's adapter-managed processes")?;
        return remove_record(&path).context("retire prior conversation process ownership");
    }
    anyhow::ensure!(
        identity != EXTERNAL,
        "Forge cannot verify cleanup of the previous host's adapter-managed process"
    );
    match ProcessContainment::recover(&identity)
        .context("recover prior conversation process ownership")?
    {
        CollectionStatus::Collected => {
            remove_record(&path).context("retire prior conversation process ownership")
        }
        CollectionStatus::Pending => {
            anyhow::bail!("the prior conversation still owns native processes")
        }
        CollectionStatus::Unsupported => anyhow::bail!(
            "Forge cannot verify native process cleanup after the previous host exited on this platform"
        ),
    }
}

fn record(root: &Path, session: &str) -> PathBuf {
    crate::storage::state::directory(root)
        .join("session-owner")
        .join(format!(
            "{}.native",
            crate::plan::digest(session.as_bytes())
        ))
}

fn remove_record(path: &Path) -> io::Result<()> {
    match fs::remove_file(path) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(()),
        result => result,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn adapter_owned_process_requires_proof_from_its_live_owner() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let owner = ProcessScope::new(root.path(), "chosen");
        owner.register_external()?;
        owner.stop()?;
        assert!(owner.register_external().is_err());
        assert!(recover(root.path(), "chosen").is_err());
        assert!(record(root.path(), "chosen").is_file());
        recover(root.path(), "sibling")?;
        owner.finish()?;
        recover(root.path(), "chosen")?;
        Ok(())
    }

    /// A host that exits without stopping its work leaves the record of a named runtime.
    ///
    /// The record once held no process, so the next host could prove nothing and refused the
    /// session for good after an editor was killed while Copilot ran a command.
    #[test]
    fn recovery_retires_a_named_adapter_runtime_that_exited() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let path = record(root.path(), "chosen");
        fs::create_dir_all(path.parent().expect("record has a parent"))?;
        let exited = ProcessIdentity {
            id: u32::MAX - 1,
            started: 1,
        };
        fs::write(&path, external_record(exited))?;
        assert_eq!(recorded_runtime(&external_record(exited)), Some(exited));
        assert_eq!(recorded_runtime(EXTERNAL), None);
        recover(root.path(), "chosen")?;
        assert!(!path.exists());
        Ok(())
    }

    #[cfg(windows)]
    #[test]
    fn windows_process_scope_recovers_its_exact_job() -> anyhow::Result<()> {
        let root = tempfile::tempdir()?;
        let owner = ProcessScope::new(root.path(), "chosen");
        let sibling = ProcessScope::new(root.path(), "sibling");
        let identity = uuid::Uuid::new_v4().to_string();
        let process = ProcessContainment::create(&identity)?;
        let lease = owner.register(&identity)?;
        sibling.register_external()?;
        drop(process);
        drop(lease);
        recover(root.path(), "chosen")?;
        assert!(!record(root.path(), "chosen").exists());
        assert!(record(root.path(), "sibling").is_file());
        sibling.finish()?;
        Ok(())
    }
}
