//! Recover process-tree ownership independently of a dead launcher's PID.

use std::io;

use crate::process_tree::ProcessIdentity;

/// Retain an operation's named containment before any child may execute.
#[derive(Debug)]
pub struct ProcessContainment {
    #[cfg(windows)]
    handle: std::os::windows::io::OwnedHandle,
}

/// Distinguish proven collection from work that still prevents admission.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CollectionStatus {
    Collected,
    Pending,
    Unsupported,
}

impl ProcessContainment {
    /// Create an empty container whose identity the caller must persist before spawning.
    pub fn create(identity: &str) -> io::Result<Self> {
        #[cfg(windows)]
        {
            windows::create(identity)
        }
        #[cfg(not(windows))]
        {
            let _ = identity;
            Ok(Self {})
        }
    }

    /// Launch into registered containment before the child runs any instruction.
    pub fn spawn(
        &self,
        command: tokio::process::Command,
    ) -> io::Result<Box<dyn process_wrap::tokio::ChildWrapper>> {
        #[cfg(windows)]
        {
            use std::os::windows::io::AsHandle;
            crate::process::spawn_contained(command, Some(self.handle.as_handle()))
        }
        #[cfg(not(windows))]
        {
            crate::process::spawn_owned(command)
        }
    }

    /// Stop a dead owner's exact container and report collection without trusting its PID.
    pub fn recover(identity: &str) -> io::Result<CollectionStatus> {
        #[cfg(windows)]
        {
            windows::recover(identity)
        }
        #[cfg(not(windows))]
        {
            let _ = identity;
            Ok(CollectionStatus::Unsupported)
        }
    }

    /// Identify the processes the container holds now, before anything ends them.
    ///
    /// Windows keeps a packaged application, such as the Store build of `pwsh`, out of its
    /// launcher's job, and everything that application starts stays out as well. Such a process
    /// is reachable only through the parent ids that lead back to a member, and a member's
    /// children stop being findable through intermediate members once those exit. A caller that
    /// lets another owner end members first therefore captures them here beforehand and passes
    /// them to [`Self::terminate`].
    pub fn members(&self) -> io::Result<Vec<ProcessIdentity>> {
        #[cfg(windows)]
        {
            windows::members(&self.handle)
        }
        #[cfg(not(windows))]
        {
            Ok(Vec::new())
        }
    }

    /// End the exact container and every process descended from `members` that left it.
    ///
    /// `members` are the identities [`Self::members`] returned while they were running, which
    /// the caller may extend with their captured tree; any of them still running is ended. A
    /// descendant that cannot be stopped is reported as an error after the rest has been ended.
    /// A descendant whose parent chain back to a member was already broken when the members
    /// were captured cannot be found and is not reported.
    ///
    /// On platforms without recoverable containment, the adapter terminates its process group.
    pub fn terminate(&self, members: &[ProcessIdentity]) -> io::Result<()> {
        #[cfg(windows)]
        windows::terminate(&self.handle, members)?;
        #[cfg(not(windows))]
        let _ = members;
        Ok(())
    }

    /// Check the live container before releasing repository ownership.
    pub fn collected(&self) -> io::Result<bool> {
        #[cfg(windows)]
        {
            windows::collected(&self.handle)
        }
        #[cfg(not(windows))]
        {
            Ok(true)
        }
    }
}

#[cfg(windows)]
mod windows {
    use super::{CollectionStatus, ProcessContainment, ProcessIdentity};
    use ::windows::{
        Win32::{
            Foundation::{
                ERROR_ALREADY_EXISTS, ERROR_FILE_NOT_FOUND, ERROR_MORE_DATA, GetLastError, HANDLE,
            },
            System::JobObjects::{
                CreateJobObjectW, IsProcessInJob, JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE,
                JOBOBJECT_BASIC_ACCOUNTING_INFORMATION, JOBOBJECT_BASIC_PROCESS_ID_LIST,
                JOBOBJECT_EXTENDED_LIMIT_INFORMATION, JobObjectBasicAccountingInformation,
                JobObjectBasicProcessIdList, JobObjectExtendedLimitInformation, OpenJobObjectW,
                QueryInformationJobObject, SetInformationJobObject, TerminateJobObject,
            },
            System::SystemServices::{JOB_OBJECT_QUERY, JOB_OBJECT_TERMINATE},
        },
        core::{BOOL, PCWSTR},
    };
    use std::{
        io,
        os::windows::io::{AsRawHandle, FromRawHandle, OwnedHandle},
    };

    /// Derive a kernel name from a host-generated UUID, never a serialized arbitrary path.
    fn name(identity: &str) -> io::Result<Vec<u16>> {
        if identity.len() != 36
            || !identity
                .bytes()
                .all(|byte| byte.is_ascii_hexdigit() || byte == b'-')
        {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "invalid process containment identity",
            ));
        }
        Ok(format!("Local\\ForgeRepository-{identity}\0")
            .encode_utf16()
            .collect())
    }

    /// Establish kill-on-close ownership before exposing an empty named job.
    pub(super) fn create(identity: &str) -> io::Result<ProcessContainment> {
        let name = name(identity)?;
        // SAFETY: name is terminated and remains valid for the call; security attributes are absent.
        let raw =
            unsafe { CreateJobObjectW(None, PCWSTR(name.as_ptr())) }.map_err(io::Error::other)?;
        // SAFETY: CreateJobObjectW returned a new owned handle.
        let handle = unsafe { OwnedHandle::from_raw_handle(raw.0) };
        // SAFETY: read the thread-local result immediately after CreateJobObjectW.
        if unsafe { GetLastError() } == ERROR_ALREADY_EXISTS {
            return Err(io::Error::new(
                io::ErrorKind::AlreadyExists,
                "process containment identity already exists",
            ));
        }
        let mut limits = JOBOBJECT_EXTENDED_LIMIT_INFORMATION::default();
        limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
        // SAFETY: the job and correctly sized limits remain live during configuration.
        unsafe {
            SetInformationJobObject(
                raw,
                JobObjectExtendedLimitInformation,
                &limits as *const _ as _,
                std::mem::size_of_val(&limits)
                    .try_into()
                    .expect("job limits fit DWORD"),
            )
        }
        .map_err(io::Error::other)?;
        Ok(ProcessContainment { handle })
    }

    /// Collect the named job or prove that the kernel has already destroyed it.
    pub(super) fn recover(identity: &str) -> io::Result<CollectionStatus> {
        let name = name(identity)?;
        // SAFETY: name is terminated; the returned handle belongs exclusively to this recovery attempt.
        let raw = match unsafe {
            OpenJobObjectW(
                JOB_OBJECT_QUERY | JOB_OBJECT_TERMINATE,
                false,
                PCWSTR(name.as_ptr()),
            )
        } {
            Ok(handle) => handle,
            Err(error) if error.code() == ERROR_FILE_NOT_FOUND.to_hresult() => {
                return Ok(CollectionStatus::Collected);
            }
            Err(error) => return Err(io::Error::other(error)),
        };
        // SAFETY: OpenJobObjectW returned a new owned handle.
        let handle = unsafe { OwnedHandle::from_raw_handle(raw.0) };
        let members = members(&handle)?;
        terminate(&handle, &members)?;
        Ok(if collected(&handle)? {
            CollectionStatus::Collected
        } else {
            CollectionStatus::Pending
        })
    }

    /// List the job's processes, each verified as a member through a handle that pins its id.
    pub(super) fn members(handle: &OwnedHandle) -> io::Result<Vec<ProcessIdentity>> {
        let job = HANDLE(handle.as_raw_handle());
        let offset = std::mem::offset_of!(JOBOBJECT_BASIC_PROCESS_ID_LIST, ProcessIdList);
        let header = offset.div_ceil(size_of::<usize>());
        let mut capacity = 64_usize;
        let ids = loop {
            let mut buffer = vec![0_usize; header + capacity];
            // SAFETY: the buffer is live, aligned for the list header, and as long as stated.
            let queried = unsafe {
                QueryInformationJobObject(
                    Some(job),
                    JobObjectBasicProcessIdList,
                    buffer.as_mut_ptr().cast(),
                    std::mem::size_of_val(buffer.as_slice())
                        .try_into()
                        .map_err(io::Error::other)?,
                    None,
                )
            };
            match queried {
                Ok(()) => {
                    // SAFETY: the query filled the header, which the buffer is aligned for.
                    let listed = unsafe {
                        (*buffer.as_ptr().cast::<JOBOBJECT_BASIC_PROCESS_ID_LIST>())
                            .NumberOfProcessIdsInList
                    } as usize;
                    break buffer[header..header + listed.min(capacity)].to_vec();
                }
                // The job holds more processes than the buffer has room for.
                Err(error) if error.code() == ERROR_MORE_DATA.to_hresult() => capacity *= 2,
                Err(error) => return Err(io::Error::other(error)),
            }
        };
        let mut members = Vec::with_capacity(ids.len());
        for id in ids {
            let Ok(id) = u32::try_from(id) else {
                continue;
            };
            // A listed id may name a later process once the member exits. The open handle keeps
            // the id from being reused while membership and creation time are read through it.
            let Some((process, identity)) = crate::process_tree::identify(id) else {
                continue;
            };
            let mut member = BOOL::default();
            // SAFETY: both handles are live and carry query access.
            if unsafe { IsProcessInJob(process.0, Some(job), &mut member) }.is_ok()
                && member.as_bool()
            {
                members.push(identity);
            }
        }
        Ok(members)
    }

    /// End the job, then every process descended from `members` that is running outside it.
    ///
    /// A process started by an escaped descendant between a table read and its termination
    /// appears in the next read under its now dead parent, so reads repeat until one finds no
    /// new descendant.
    pub(super) fn terminate(handle: &OwnedHandle, members: &[ProcessIdentity]) -> io::Result<()> {
        // SAFETY: the job handle has terminate rights and remains live for the call.
        unsafe { TerminateJobObject(HANDLE(handle.as_raw_handle()), 1) }
            .map_err(io::Error::other)?;
        if members.is_empty() {
            return Ok(());
        }
        // The members are the job's processes and, when the caller captured their tree, the
        // processes that left the job. The job's own are gone by now, and the rest end here.
        crate::process_tree::terminate_tree(members)
    }

    /// Query the kernel's active count instead of treating root exit as tree exit.
    pub(super) fn collected(handle: &OwnedHandle) -> io::Result<bool> {
        let mut accounting = JOBOBJECT_BASIC_ACCOUNTING_INFORMATION::default();
        // SAFETY: the output buffer has the required layout and the query handle remains live.
        unsafe {
            QueryInformationJobObject(
                Some(HANDLE(handle.as_raw_handle())),
                JobObjectBasicAccountingInformation,
                &mut accounting as *mut _ as _,
                std::mem::size_of_val(&accounting)
                    .try_into()
                    .expect("job accounting fits DWORD"),
                None,
            )
        }
        .map_err(io::Error::other)?;
        Ok(accounting.ActiveProcesses == 0)
    }
}

#[cfg(all(test, windows))]
mod tests {
    use super::ProcessContainment;
    use std::io::{BufRead, BufReader, Read, Write};
    use std::os::windows::io::AsRawHandle;
    use std::os::windows::process::CommandExt;
    use std::process::{Command, Stdio};
    use windows::Win32::Foundation::{CloseHandle, HANDLE, STILL_ACTIVE, WAIT_OBJECT_0};
    use windows::Win32::System::JobObjects::{
        AssignProcessToJobObject, IsProcessInJob, JOB_OBJECT_LIMIT_BREAKAWAY_OK,
        JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE, JOBOBJECT_EXTENDED_LIMIT_INFORMATION,
        JobObjectExtendedLimitInformation, SetInformationJobObject,
    };
    use windows::Win32::System::Threading::{
        CREATE_BREAKAWAY_FROM_JOB, GetExitCodeProcess, OpenProcess,
        PROCESS_QUERY_LIMITED_INFORMATION, PROCESS_SYNCHRONIZE, WaitForSingleObject,
    };
    use windows::core::BOOL;

    const ESCAPED: &str = "escaped-process=";

    /// Run one ignored fixture test of this binary as a separate process.
    fn fixture(name: &str) -> Command {
        let mut command = Command::new(std::env::current_exe().unwrap());
        command.args(["--exact", name, "--ignored", "--nocapture"]);
        command
    }

    /// Fixture process: stay alive until the launching test closes the shared input pipe.
    #[test]
    #[ignore = "fixture process for terminate_ends_descendants_that_left_the_job"]
    fn idle_until_input_closes() {
        let _ = std::io::stdin().read_to_end(&mut Vec::new());
    }

    /// Fixture process: start an idle child outside this process's job, report it, and idle.
    #[test]
    #[ignore = "fixture process for terminate_ends_descendants_that_left_the_job"]
    fn start_escaped_child_then_idle() {
        // The launching test assigns this process to its job before releasing it.
        std::io::stdin().read_exact(&mut [0_u8]).unwrap();
        let mut child = fixture("containment::tests::idle_until_input_closes")
            .stdin(Stdio::inherit())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .creation_flags(CREATE_BREAKAWAY_FROM_JOB.0)
            .spawn()
            .unwrap();
        println!("{ESCAPED}{}", child.id());
        let _ = std::io::stdin().read_to_end(&mut Vec::new());
        child.wait().unwrap();
    }

    /// Close one process handle when the test ends.
    struct Process(HANDLE);

    impl Drop for Process {
        fn drop(&mut self) {
            // SAFETY: the handle came from a successful open and is closed exactly once.
            let _ = unsafe { CloseHandle(self.0) };
        }
    }

    impl Process {
        fn running(&self) -> bool {
            let mut code = 0_u32;
            // SAFETY: the handle holds query access and `code` is a live local.
            unsafe { GetExitCodeProcess(self.0, &mut code) }.unwrap();
            code == STILL_ACTIVE.0 as u32
        }

        fn member(&self, containment: &ProcessContainment) -> bool {
            let mut member = BOOL::default();
            let job = HANDLE(containment.handle.as_raw_handle());
            // SAFETY: both handles are live and carry query access.
            unsafe { IsProcessInJob(self.0, Some(job), &mut member) }.unwrap();
            member.as_bool()
        }
    }

    /// A job cannot reach a process that left it, as a packaged shell and its children do.
    /// Termination must find such a process through the members captured while they ran, even
    /// after another owner has already ended the job's own processes.
    #[test]
    fn terminate_ends_descendants_that_left_the_job() {
        let identity = format!(
            "{:08x}-0000-4000-8000-{:012x}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
                & 0xffff_ffff_ffff
        );
        let containment = ProcessContainment::create(&identity).unwrap();
        let job = HANDLE(containment.handle.as_raw_handle());
        // Windows moves a packaged application out of its launcher's job without asking the job.
        // A test cannot launch one, so the fixture job permits the breakaway its child requests.
        let mut limits = JOBOBJECT_EXTENDED_LIMIT_INFORMATION::default();
        limits.BasicLimitInformation.LimitFlags =
            JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE | JOB_OBJECT_LIMIT_BREAKAWAY_OK;
        // SAFETY: the job and correctly sized limits remain live during configuration.
        unsafe {
            SetInformationJobObject(
                job,
                JobObjectExtendedLimitInformation,
                &limits as *const _ as _,
                size_of_val(&limits) as u32,
            )
        }
        .unwrap();
        let mut launcher = fixture("containment::tests::start_escaped_child_then_idle")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .unwrap();
        // SAFETY: both handles are live; the launcher waits for input before starting its child.
        unsafe { AssignProcessToJobObject(job, HANDLE(launcher.as_raw_handle())) }.unwrap();
        // Closing this pipe ends both fixture processes, so neither outlives a failed assertion.
        let mut input = launcher.stdin.take().unwrap();
        input.write_all(b"g").unwrap();
        let escaped_id = BufReader::new(launcher.stdout.take().unwrap())
            .lines()
            .find_map(|line| line.unwrap().strip_prefix(ESCAPED)?.parse::<u32>().ok())
            .expect("launcher reports its child");
        let escaped = Process(
            // SAFETY: OpenProcess has no memory preconditions; failure returns an error.
            unsafe {
                OpenProcess(
                    PROCESS_SYNCHRONIZE | PROCESS_QUERY_LIMITED_INFORMATION,
                    false,
                    escaped_id,
                )
            }
            .unwrap(),
        );
        assert!(!escaped.member(&containment), "fixture child left the job");

        let members = containment.members().unwrap();
        assert!(members.iter().any(|member| member.id == launcher.id()));
        // Ending only the job's own processes, as the job's kill does, leaves the child running.
        containment.terminate(&[]).unwrap();
        launcher.wait().unwrap();
        assert!(escaped.running(), "the job alone cannot reach the child");

        containment.terminate(&members).unwrap();
        // The bound only keeps a failing run from hanging; a stopped process signals at once.
        // SAFETY: the handle holds synchronize access for the wait.
        let exited = unsafe { WaitForSingleObject(escaped.0, 1_000) } == WAIT_OBJECT_0;
        assert!(exited, "a descendant outside the job survived termination");
        drop(input);
    }
}
