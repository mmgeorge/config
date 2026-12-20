//! Identify and stop the processes a native shell command left behind its own wrapper.
//!
//! A provider that runs each command through a wrapper process, such as Copilot's per-command
//! `pwsh -Command`, can stop the wrapper while the command's own processes keep running with a dead
//! parent. Neither Windows nor macOS reparents them in a way that keeps the tree findable later, so
//! the caller captures the tree while the wrapper is alive and stops what survives afterwards.
//!
//! A process id alone is not an identity: the operating system reuses ids, so a captured id may
//! name an unrelated process by the time it is stopped. Every identity here pairs the id with the
//! process creation time, and a process is stopped only when both still match.

use std::collections::{HashMap, HashSet};
use std::io;

/// One process, distinguished from any later process that reuses its id.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct ProcessIdentity {
    pub id: u32,
    /// Creation time in the platform's monotonic-enough clock units, comparable only within one
    /// machine: 100 ns FILETIME ticks on Windows, microseconds since the epoch on macOS.
    pub started: u64,
}

/// One row of a process table snapshot.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ProcessRecord {
    pub identity: ProcessIdentity,
    pub parent_id: u32,
}

/// Select the live descendants of one command wrapper, deepest first.
///
/// The wrapper itself is excluded: the provider that launched it owns its termination and exit
/// status, and stopping it here would race that. The selection is empty unless the wrapper is a
/// grandchild of `owner_id` through a parent that `owner_id` launched, which is how a provider
/// runtime launched by this process runs its commands. That check rejects a wrapper id that an
/// unrelated process reused after the wrapper exited, and it rejects a provider that reports its
/// own runtime's id, whose descendants would include every other command.
///
/// A row counts as a child only when its creation time is not earlier than its parent's: a
/// process whose recorded parent id was reused by a younger process is not that process's child.
pub fn command_descendants(
    table: &[ProcessRecord],
    wrapper_id: u32,
    owner_id: u32,
) -> Vec<ProcessIdentity> {
    let by_id = table
        .iter()
        .map(|record| (record.identity.id, record))
        .collect::<HashMap<_, _>>();
    let Some(wrapper) = by_id.get(&wrapper_id) else {
        return Vec::new();
    };
    let launcher_owned = by_id.get(&wrapper.parent_id).is_some_and(|launcher| {
        launcher.parent_id == owner_id
            && launcher.identity.id != owner_id
            && wrapper.identity.started >= launcher.identity.started
    });
    if !launcher_owned {
        return Vec::new();
    }
    descendants(table, &[wrapper.identity])
}

/// Select the live processes descended from any of `ancestors`, deepest first.
///
/// The ancestors themselves are excluded, and an ancestor need not be alive: a child row keeps
/// its parent's id after the parent exits, so a tree stays findable from the identities captured
/// while its roots were running. This is what reaches a process that left its launcher's job
/// object, which Windows does to a packaged application such as the Store build of `pwsh` and
/// to everything that application starts.
///
/// A row counts as a child only when its creation time is not earlier than its parent's, and,
/// when the parent's id now names a younger process, only when it was created before that
/// process: the operating system reuses ids, and the later rows belong to the new holder.
pub fn descendants(table: &[ProcessRecord], ancestors: &[ProcessIdentity]) -> Vec<ProcessIdentity> {
    let live = table
        .iter()
        .map(|record| (record.identity.id, record.identity.started))
        .collect::<HashMap<_, _>>();
    let mut children = HashMap::<u32, Vec<&ProcessRecord>>::new();
    for record in table {
        children.entry(record.parent_id).or_default().push(record);
    }
    let mut selected = Vec::new();
    let mut visited = ancestors.iter().copied().collect::<HashSet<_>>();
    let mut frontier = ancestors
        .iter()
        .map(|ancestor| (*ancestor, 0_usize))
        .collect::<Vec<_>>();
    while let Some((parent, depth)) = frontier.pop() {
        let reused = live
            .get(&parent.id)
            .copied()
            .filter(|started| *started != parent.started);
        for child in children.get(&parent.id).into_iter().flatten() {
            let created = child.identity.started;
            if created < parent.started
                || reused.is_some_and(|reused| created >= reused)
                || !visited.insert(child.identity)
            {
                continue;
            }
            selected.push((child.identity, depth + 1));
            frontier.push((child.identity, depth + 1));
        }
    }
    selected.sort_by_key(|(_, depth)| std::cmp::Reverse(*depth));
    selected.into_iter().map(|(identity, _)| identity).collect()
}

/// Extend `roots` with every process descended from them in `table`.
///
/// A later sweep finds a process only through an unbroken chain of known ancestors. A chain
/// breaks at an ancestor that is neither known nor alive: a provider that ends its command
/// wrapper leaves the wrapper's children with a parent id that names nothing. Capturing the
/// whole tree while it runs keeps every such wrapper known, so its children stay findable
/// after it exits. Copilot's stopped shell commands outlived their Stop for this reason.
pub fn with_descendants(
    table: &[ProcessRecord],
    roots: Vec<ProcessIdentity>,
) -> Vec<ProcessIdentity> {
    let mut tree = descendants(table, &roots);
    tree.extend(roots);
    tree
}

/// Identify one running process by id, or report that it exited or cannot be inspected.
pub fn identity(id: u32) -> io::Result<Option<ProcessIdentity>> {
    Ok(snapshot()?
        .into_iter()
        .map(|record| record.identity)
        .find(|identity| identity.id == id))
}

/// End every process in `known` that still runs and every process descended from one.
///
/// `known` holds identities captured while their processes ran. The table is read again until
/// it shows no new descendant, so a process started during the sweep is also ended. A process
/// that cannot be stopped is reported as an error after the rest has been ended.
pub fn terminate_tree(known: &[ProcessIdentity]) -> io::Result<()> {
    let mut refused = Vec::new();
    for process in known {
        if let Err(error) = terminate(*process) {
            refused.push(format!("{} ({error})", process.id));
        }
    }
    let mut known = known.to_vec();
    loop {
        let table = snapshot()?;
        let escaped = descendants(&table, &known);
        if escaped.is_empty() {
            break;
        }
        for process in &escaped {
            if let Err(error) = terminate(*process) {
                refused.push(format!("{} ({error})", process.id));
            }
        }
        known.extend(escaped);
    }
    if refused.is_empty() {
        Ok(())
    } else {
        Err(io::Error::other(format!(
            "processes started by the stopped work are still running: {}",
            refused.join(", ")
        )))
    }
}

/// Read the current process table, omitting processes this user cannot inspect.
pub fn snapshot() -> io::Result<Vec<ProcessRecord>> {
    platform::snapshot()
}

/// Stop one process only if its id still names the same process.
///
/// Returns whether this call stopped it; a process that already exited, or whose id now names a
/// different process, is left alone and reported as not stopped. An error means the process is
/// still running and this user could not stop it.
pub fn terminate(identity: ProcessIdentity) -> io::Result<bool> {
    platform::terminate(identity)
}

/// Identify one running process by id, or report that it exited or cannot be inspected.
#[cfg(windows)]
pub(crate) fn identify(id: u32) -> Option<(platform::OwnedHandle, ProcessIdentity)> {
    use windows::Win32::System::Threading::PROCESS_ACCESS_RIGHTS;
    platform::open(id, PROCESS_ACCESS_RIGHTS(0))
        .map(|(handle, started)| (handle, ProcessIdentity { id, started }))
}

#[cfg(windows)]
mod platform {
    use super::{ProcessIdentity, ProcessRecord};
    use std::io;
    use windows::Win32::Foundation::{CloseHandle, FILETIME, HANDLE, STILL_ACTIVE};
    use windows::Win32::System::Diagnostics::ToolHelp::{
        CreateToolhelp32Snapshot, PROCESSENTRY32W, Process32FirstW, Process32NextW,
        TH32CS_SNAPPROCESS,
    };
    use windows::Win32::System::Threading::{
        GetExitCodeProcess, GetProcessTimes, OpenProcess, PROCESS_ACCESS_RIGHTS,
        PROCESS_QUERY_LIMITED_INFORMATION, PROCESS_TERMINATE, TerminateProcess,
    };

    /// Close one kernel handle when its owner leaves scope.
    pub(crate) struct OwnedHandle(pub(crate) HANDLE);

    impl Drop for OwnedHandle {
        fn drop(&mut self) {
            // SAFETY: the handle came from a successful open and is closed exactly once.
            let _ = unsafe { CloseHandle(self.0) };
        }
    }

    /// Report whether the process behind an open handle has not exited yet.
    fn running(handle: &OwnedHandle) -> bool {
        let mut code = 0_u32;
        // SAFETY: the handle holds query access and `code` is a live local.
        unsafe { GetExitCodeProcess(handle.0, &mut code) }.is_ok() && code == STILL_ACTIVE.0 as u32
    }

    /// Open a process and read its creation time, or report that it cannot be inspected.
    pub(super) fn open(id: u32, access: PROCESS_ACCESS_RIGHTS) -> Option<(OwnedHandle, u64)> {
        // SAFETY: OpenProcess has no memory preconditions; failure returns an error.
        let handle = OwnedHandle(
            unsafe { OpenProcess(access | PROCESS_QUERY_LIMITED_INFORMATION, false, id) }.ok()?,
        );
        let mut created = FILETIME::default();
        let mut exited = FILETIME::default();
        let mut kernel = FILETIME::default();
        let mut user = FILETIME::default();
        // SAFETY: every output pointer refers to a live local FILETIME.
        unsafe { GetProcessTimes(handle.0, &mut created, &mut exited, &mut kernel, &mut user) }
            .ok()?;
        let started = (u64::from(created.dwHighDateTime) << 32) | u64::from(created.dwLowDateTime);
        Some((handle, started))
    }

    pub(super) fn snapshot() -> io::Result<Vec<ProcessRecord>> {
        // SAFETY: a process snapshot has no memory preconditions; failure returns an error.
        let table = OwnedHandle(
            unsafe { CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0) }.map_err(io::Error::other)?,
        );
        let mut entry = PROCESSENTRY32W {
            dwSize: size_of::<PROCESSENTRY32W>() as u32,
            ..Default::default()
        };
        let mut records = Vec::new();
        // SAFETY: `entry` is a live PROCESSENTRY32W whose dwSize is initialized.
        let mut more = unsafe { Process32FirstW(table.0, &mut entry) }.is_ok();
        while more {
            if let Some((_, started)) = open(entry.th32ProcessID, PROCESS_ACCESS_RIGHTS(0)) {
                records.push(ProcessRecord {
                    identity: ProcessIdentity {
                        id: entry.th32ProcessID,
                        started,
                    },
                    parent_id: entry.th32ParentProcessID,
                });
            }
            // SAFETY: as above; the snapshot handle stays open for the whole walk.
            more = unsafe { Process32NextW(table.0, &mut entry) }.is_ok();
        }
        Ok(records)
    }

    pub(super) fn terminate(identity: ProcessIdentity) -> io::Result<bool> {
        let Some((handle, started)) = open(identity.id, PROCESS_TERMINATE) else {
            // Without terminate access the same process may still be running. Anything else
            // that fails to open here has exited or belongs to a later holder of the id.
            return match open(identity.id, PROCESS_ACCESS_RIGHTS(0)) {
                Some((inspected, started))
                    if started == identity.started && running(&inspected) =>
                {
                    Err(io::Error::new(
                        io::ErrorKind::PermissionDenied,
                        format!("process {} denies termination", identity.id),
                    ))
                }
                _ => Ok(false),
            };
        };
        if started != identity.started {
            return Ok(false);
        }
        // SAFETY: the handle holds PROCESS_TERMINATE for the process whose identity matched, and
        // an open handle keeps that id from being reused until it closes.
        match unsafe { TerminateProcess(handle.0, 1) } {
            Ok(()) => Ok(true),
            // Windows refuses to terminate a process that has already exited.
            Err(_) if !running(&handle) => Ok(false),
            Err(error) => Err(io::Error::other(error)),
        }
    }
}

#[cfg(target_os = "macos")]
mod platform {
    use super::{ProcessIdentity, ProcessRecord};
    use std::io;

    /// Read one process's parent and start time, or report that it cannot be inspected.
    fn inspect(id: libc::pid_t) -> Option<ProcessRecord> {
        let mut info = std::mem::MaybeUninit::<libc::proc_bsdinfo>::zeroed();
        let size = size_of::<libc::proc_bsdinfo>() as libc::c_int;
        // SAFETY: the buffer is a live proc_bsdinfo of exactly `size` bytes.
        let written = unsafe {
            libc::proc_pidinfo(
                id,
                libc::PROC_PIDTBSDINFO,
                0,
                info.as_mut_ptr().cast(),
                size,
            )
        };
        if written != size {
            return None;
        }
        // SAFETY: proc_pidinfo filled the whole structure.
        let info = unsafe { info.assume_init() };
        Some(ProcessRecord {
            identity: ProcessIdentity {
                id: u32::try_from(id).ok()?,
                started: info
                    .pbi_start_tvsec
                    .saturating_mul(1_000_000)
                    .saturating_add(info.pbi_start_tvusec),
            },
            parent_id: info.pbi_ppid,
        })
    }

    pub(super) fn snapshot() -> io::Result<Vec<ProcessRecord>> {
        // SAFETY: a null buffer asks only for the current process count.
        let count = unsafe { libc::proc_listallpids(std::ptr::null_mut(), 0) };
        if count < 0 {
            return Err(io::Error::last_os_error());
        }
        // Processes may start between the two calls, so the buffer leaves room for them.
        let mut ids = vec![0 as libc::pid_t; count as usize * 2 + 64];
        let bytes = libc::c_int::try_from(ids.len() * size_of::<libc::pid_t>())
            .map_err(io::Error::other)?;
        // SAFETY: the buffer is live and `bytes` long.
        let filled = unsafe { libc::proc_listallpids(ids.as_mut_ptr().cast(), bytes) };
        if filled < 0 {
            return Err(io::Error::last_os_error());
        }
        ids.truncate(filled as usize);
        Ok(ids
            .into_iter()
            .filter(|id| *id > 0)
            .filter_map(inspect)
            .collect())
    }

    pub(super) fn terminate(identity: ProcessIdentity) -> io::Result<bool> {
        let Ok(id) = libc::pid_t::try_from(identity.id) else {
            return Ok(false);
        };
        if inspect(id).is_none_or(|record| record.identity != identity) {
            return Ok(false);
        }
        // SAFETY: kill has no memory preconditions. The identity matched immediately before, so
        // only a reuse inside that interval could redirect the signal.
        if unsafe { libc::kill(id, libc::SIGKILL) } == 0 {
            return Ok(true);
        }
        let error = io::Error::last_os_error();
        if error.raw_os_error() == Some(libc::ESRCH) {
            Ok(false)
        } else {
            Err(error)
        }
    }
}

#[cfg(not(any(windows, target_os = "macos")))]
mod platform {
    use super::{ProcessIdentity, ProcessRecord};
    use std::io;

    pub(super) fn snapshot() -> io::Result<Vec<ProcessRecord>> {
        Err(io::Error::from(io::ErrorKind::Unsupported))
    }

    pub(super) fn terminate(_identity: ProcessIdentity) -> io::Result<bool> {
        Err(io::Error::from(io::ErrorKind::Unsupported))
    }
}
