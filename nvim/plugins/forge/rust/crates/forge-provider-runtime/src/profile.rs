use forge_provider_api::catalog::SkillDefinition;
use std::path::{Path, PathBuf};

/// Identify private resource preparation and collection failures without flattening their cause.
#[derive(Debug, thiserror::Error)]
pub enum ProfileError {
    #[error("resource filesystem operation failed: {0}")]
    Io(#[from] std::io::Error),
    /// Reject a selected skill with a nonportable directory name.
    #[error("skill {0:?} is not a portable resource directory name")]
    InvalidSkillName(String),
    /// Reject multiple selected skills with the same name.
    #[error("duplicate skill resource name {0:?}")]
    DuplicateSkillName(String),
    /// Reject a selected skill without a usable entrypoint.
    #[error("source for skill {0:?} is unavailable")]
    MissingSkillSource(String),
    /// Reject a selected skill without a usable parent directory.
    #[error("source for skill {0:?} has no directory")]
    MissingSkillDirectory(String),
    #[error("invalid resource destination")]
    InvalidDestination,
    #[error(transparent)]
    IncompleteCleanup(#[from] ProfileCleanupError),
}

/// Keep the filesystem cause for each private resource link that could not be removed.
#[derive(Debug)]
pub struct ProfileCleanupError {
    failures: Vec<(PathBuf, std::io::Error)>,
}

impl std::fmt::Display for ProfileCleanupError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("resource links could not be collected")?;
        for (link, error) in &self.failures {
            write!(formatter, "\n{}: {error}", link.display())?;
        }
        Ok(())
    }
}

impl std::error::Error for ProfileCleanupError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.failures
            .first()
            .map(|(_, error)| error as &(dyn std::error::Error + 'static))
    }
}

impl ProfileError {
    /// Classify private resource failures without exposing filesystem error payloads.
    pub fn into_provider_error(
        self,
        operation: forge_provider_api::ProviderOperation,
    ) -> forge_provider_api::ProviderError {
        use forge_provider_api::{ProviderError, ProviderOperationError, ProviderErrorKind};
        if let Self::IncompleteCleanup(error) = self {
            let failures = error
                .failures
                .into_iter()
                .map(|(_, source)| {
                    ProviderError::from_failure(
                        ProviderOperationError::new(operation, ProviderErrorKind::Runtime),
                        Some(format!("remove private resource link: {}", source.kind())),
                    )
                    .with_source(source)
                })
                .collect();
            return crate::error::combine_errors(failures);
        }
        let (kind, remedy) = match &self {
            Self::Io(error) if error.kind() == std::io::ErrorKind::PermissionDenied => {
                (ProviderErrorKind::Authorization, None)
            }
            Self::Io(_) => (ProviderErrorKind::Runtime, None),
            Self::IncompleteCleanup(_) => unreachable!("cleanup errors were combined above"),
            Self::InvalidSkillName(_) => (ProviderErrorKind::Rejected, Some("Rename the skill.")),
            Self::DuplicateSkillName(_) => (
                ProviderErrorKind::Rejected,
                Some("Disable one definition."),
            ),
            Self::MissingSkillSource(_) | Self::MissingSkillDirectory(_) => (
                ProviderErrorKind::Rejected,
                Some("Restore the source or disable the skill."),
            ),
            Self::InvalidDestination => (ProviderErrorKind::Rejected, None),
        };
        forge_provider_api::ProviderError::from_failure(
            forge_provider_api::ProviderOperationError::new(operation, kind),
            remedy.map(|remedy| format!("{self}. {remedy}")),
        )
        .with_source(self)
    }

    /// Get the OS condition behind a filesystem failure.
    pub fn io_kind(&self) -> Option<std::io::ErrorKind> {
        match self {
            Self::Io(error) => Some(error.kind()),
            Self::IncompleteCleanup(error) => error.failures.first().map(|(_, error)| error.kind()),
            Self::InvalidSkillName(_)
            | Self::DuplicateSkillName(_)
            | Self::MissingSkillSource(_)
            | Self::MissingSkillDirectory(_)
            | Self::InvalidDestination => None,
        }
    }
}

/// Own private native resource layouts without changing admitted source files.
pub struct ResourceProfile {
    directory: Option<tempfile::TempDir>,
    links: Vec<PathBuf>,
}

impl ResourceProfile {
    /// Create a temporary layout beneath the runtime's managed resource root.
    pub fn create(root: &Path, provider: &str) -> Result<Self, ProfileError> {
        let root = root.join("provider-runtime").join(provider);
        std::fs::create_dir_all(&root)?;
        Ok(Self {
            directory: Some(
                tempfile::Builder::new()
                    .prefix("session-")
                    .tempdir_in(root)?,
            ),
            links: Vec::new(),
        })
    }

    /// Bind enabled skill sources after validating their portable destination names.
    pub fn bind_skills(
        &mut self,
        skills: &[SkillDefinition],
        directory: &str,
    ) -> Result<(), ProfileError> {
        std::fs::create_dir_all(self.path().join(directory))?;
        for selection in selected_skill_paths(skills) {
            let (name, path) = selection?;
            let source = path
                .parent()
                .ok_or_else(|| ProfileError::MissingSkillDirectory(name.to_owned()))?;
            self.bind(source, &format!("{directory}/{name}"))?;
        }
        Ok(())
    }

    /// Get the native layout retained until all readers and processes are collected.
    pub fn path(&self) -> &Path {
        self.directory
            .as_ref()
            .expect("profile owns its directory until drop")
            .path()
    }

    /// Link an admitted directory into a private relative layout position.
    pub fn bind(&mut self, source: &Path, relative: &str) -> Result<(), ProfileError> {
        if relative.is_empty()
            || !Path::new(relative)
                .components()
                .all(|component| matches!(component, std::path::Component::Normal(_)))
        {
            return Err(ProfileError::InvalidDestination);
        }
        let target = self.path().join(relative);
        #[cfg(windows)]
        junction::create(dunce::canonicalize(source)?, &target)?;
        #[cfg(unix)]
        std::os::unix::fs::symlink(dunce::canonicalize(source)?, &target)?;
        self.links.push(target);
        Ok(())
    }

    /// Collect links and the private directory while retaining failed cleanup for retry.
    pub fn close(&mut self) -> Result<(), ProfileError> {
        let mut failures = Vec::new();
        for link in self.links.drain(..).rev() {
            #[cfg(windows)]
            let result = junction::delete(&link);
            #[cfg(unix)]
            let result = std::fs::remove_file(&link);
            if let Err(error) = result
                && error.kind() != std::io::ErrorKind::NotFound
            {
                failures.push((link, error));
            }
        }
        if !failures.is_empty() {
            self.links = failures.iter().map(|(link, _)| link.clone()).collect();
            return Err(ProfileCleanupError { failures }.into());
        }
        if let Some(directory) = &self.directory {
            match std::fs::remove_dir_all(directory.path()) {
                Ok(()) => {}
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(ProfileError::Io(error)),
            }
            self.directory.take();
        }
        Ok(())
    }
}

impl Drop for ResourceProfile {
    /// Detach links before removing the layout so source resources survive failed cleanup.
    fn drop(&mut self) {
        if self.close().is_err()
            && let Some(directory) = self.directory.take()
        {
            let _ = directory.keep();
        }
    }
}

/// Validate enabled skill identities before a provider projects their source files.
pub fn selected_skill_paths(
    skills: &[SkillDefinition],
) -> impl Iterator<Item = Result<(&str, &Path), ProfileError>> {
    let mut names = std::collections::HashSet::new();
    skills
        .iter()
        .filter(|skill| skill.enabled)
        .map(move |skill| {
            let name = skill.name.as_str();
            if name.is_empty()
                || name == "."
                || name == ".."
                || name.ends_with('.')
                || !name
                    .chars()
                    .all(|character| character.is_ascii_alphanumeric() || "-_.".contains(character))
            {
                return Err(ProfileError::InvalidSkillName(name.to_owned()));
            }
            if !names.insert(name) {
                return Err(ProfileError::DuplicateSkillName(name.to_owned()));
            }
            let path = skill
                .path
                .as_deref()
                .ok_or_else(|| ProfileError::MissingSkillSource(name.to_owned()))?;
            Ok((name, Path::new(path)))
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_provider_api::{ProviderError, ProviderOperation};
    use std::io::{Error, ErrorKind};

    /// Preserve each cleanup cause without exposing private link paths or source messages.
    #[test]
    fn profile_cleanup_retains_each_link_failure_without_exposing_paths() {
        let error = ProfileError::from(ProfileCleanupError {
            failures: vec![
                (
                    "private-link-one".into(),
                    Error::new(ErrorKind::PermissionDenied, "private-source-one"),
                ),
                (
                    "private-link-two".into(),
                    Error::new(ErrorKind::ResourceBusy, "private-source-two"),
                ),
            ],
        });
        let error = error.into_provider_error(ProviderOperation::ThreadClose);
        let diagnostic = error.to_string();
        let ProviderError::Combined { primary, secondary } = error else {
            panic!("profile cleanup lost an independent failure");
        };
        assert_eq!(secondary.len(), 1);
        assert!(
            primary
                .message()
                .unwrap()
                .contains(&ErrorKind::PermissionDenied.to_string())
        );
        assert!(
            secondary[0]
                .message()
                .unwrap()
                .contains(&ErrorKind::ResourceBusy.to_string())
        );
        assert!(!diagnostic.contains("private-link"));
        assert!(!diagnostic.contains("private-source"));
        assert!(
            std::iter::successors(
                Some(primary.as_ref() as &(dyn std::error::Error + 'static)),
                |error| error.source(),
            )
            .any(|cause| cause.downcast_ref::<std::io::Error>().is_some())
        );
        assert!(
            std::iter::successors(
                Some(&secondary[0] as &(dyn std::error::Error + 'static)),
                |error| error.source(),
            )
            .any(|cause| cause.downcast_ref::<std::io::Error>().is_some())
        );
    }
}
