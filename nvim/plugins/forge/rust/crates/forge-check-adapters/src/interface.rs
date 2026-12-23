use super::AdapterProcesses;
use std::path::Path;

/// Supply the execution resources owned by one supervised check command.
pub struct AdapterContext<'a> {
    /// Repository root against which all protocol paths are interpreted.
    pub workspace: &'a Path,
    /// Validated check directory inside the repository.
    pub directory: &'a Path,
    /// Launcher carrying this command's cancellation, deadline, and log.
    pub processes: &'a AdapterProcesses,
    /// Private command directory for protocol files.
    pub scratch: &'a Path,
}
