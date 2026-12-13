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
    #[error("resource links could not be collected: {0}")]
    IncompleteCleanup(#[source] std::io::Error),
}

impl ProfileError {
    /// Classify private resource failures without exposing filesystem error payloads.
    pub fn into_provider_error(
        self,
        operation: forge_provider_api::ProviderOperation,
    ) -> forge_provider_api::ProviderError {
        use forge_provider_api::ProviderFailureKind;
        let (kind, remedy) = match &self {
            Self::Io(error) if error.kind() == std::io::ErrorKind::PermissionDenied => {
                (ProviderFailureKind::Authorization, None)
            }
            Self::Io(_) | Self::IncompleteCleanup(_) => (ProviderFailureKind::Runtime, None),
            Self::InvalidSkillName(_) => (ProviderFailureKind::Rejected, Some("Rename the skill.")),
            Self::DuplicateSkillName(_) => (
                ProviderFailureKind::Rejected,
                Some("Disable one definition."),
            ),
            Self::MissingSkillSource(_) | Self::MissingSkillDirectory(_) => (
                ProviderFailureKind::Rejected,
                Some("Restore the source or disable the skill."),
            ),
            Self::InvalidDestination => (ProviderFailureKind::Rejected, None),
        };
        forge_provider_api::ProviderError::from_failure(
            forge_provider_api::ProviderFailure::new(operation, kind),
            remedy.map(|remedy| format!("{self}. {remedy}")),
        )
    }

    /// Get the OS condition behind a filesystem failure, which the typed provider error drops.
    pub fn io_kind(&self) -> Option<std::io::ErrorKind> {
        match self {
            Self::Io(error) | Self::IncompleteCleanup(error) => Some(error.kind()),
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
        let mut failed = Vec::new();
        let mut cause = None;
        for link in self.links.drain(..).rev() {
            #[cfg(windows)]
            let result = junction::delete(&link);
            #[cfg(unix)]
            let result = std::fs::remove_file(&link);
            if let Err(error) = result
                && error.kind() != std::io::ErrorKind::NotFound
            {
                failed.push(link);
                cause.get_or_insert(error);
            }
        }
        self.links = failed;
        if let Some(cause) = cause {
            return Err(ProfileError::IncompleteCleanup(cause));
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

    /// Preserve the named selection problem without exposing filesystem error details.
    #[test]
    fn startup_diagnostic_skill_profile_rejection() {
        use forge_provider_api::{ProviderError, ProviderFailureKind, ProviderOperation};

        let operation = ProviderOperation::ThreadOpen;
        let invalid = skill("invalid\x1b", Path::new("skills/example/SKILL.md"), true);
        let root = tempfile::tempdir().unwrap();
        let selected = skill("example", &root.path().join("SKILL.md"), true);
        let mut missing = selected.clone();
        missing.path = None;
        let no_parent = skill("example", Path::new("/"), true);
        for (skills, expected) in [
            (vec![invalid], "Rename the skill"),
            (vec![selected.clone(), selected], "Disable one definition"),
            (vec![missing], "is unavailable"),
            (vec![no_parent], "has no directory"),
        ] {
            let mut profile = ResourceProfile::create(root.path(), "fixture").unwrap();
            let error = profile
                .bind_skills(&skills, "skills")
                .unwrap_err()
                .into_provider_error(operation);
            let text = error.to_string();
            assert!(text.contains(&format!("{:?}", skills[0].name)), "{text}");
            assert!(text.contains(expected), "{text}");
            assert!(!text.contains('\x1b'), "{text:?}");
            assert!(
                matches!(error, ProviderError::Failure { failure, message: Some(_) }
                if failure.kind() == ProviderFailureKind::Rejected && failure.operation() == operation)
            );
        }
        let error = ProfileError::Io(std::io::Error::new(
            std::io::ErrorKind::PermissionDenied,
            "/private/fixture-path",
        ))
        .into_provider_error(operation);
        assert!(!error.to_string().contains("/private/fixture-path"));
        assert!(
            matches!(error, ProviderError::Failure { failure, message: None }
            if failure.kind() == ProviderFailureKind::Authorization)
        );
    }

    fn skill(name: &str, path: &Path, enabled: bool) -> SkillDefinition {
        SkillDefinition {
            resource_id: None,
            scope: None,
            name: name.into(),
            description: String::new(),
            enabled,
            user_invocable: true,
            path: Some(path.to_string_lossy().into_owned()),
            source: None,
            argument_hint: None,
        }
    }

    #[test]
    fn multi_agent_skill_reaches_shared_provider_profiles() {
        let root = tempfile::tempdir().unwrap();
        let file = root.path().join("source/multi-agent/SKILL.md");
        let body =
            include_str!("../../../../../../rulesync-global/.rulesync/skills/multi-agent/SKILL.md");
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        std::fs::write(&file, body).unwrap();
        for provider in ["codex", "claude", "copilot"] {
            let mut profile = ResourceProfile::create(root.path(), provider).unwrap();
            profile
                .bind_skills(&[skill("multi-agent", &file, true)], "skills")
                .unwrap();
            let entrypoint = profile.path().join("skills/multi-agent/SKILL.md");
            assert_eq!(std::fs::read_to_string(entrypoint).unwrap(), body);
        }
    }

    #[test]
    fn selected_skill_links_exclude_siblings_and_drop_preserves_sources() {
        let root = tempfile::tempdir().unwrap();
        let selected = root.path().join("source/selected");
        let unselected = root.path().join("source/unselected");
        std::fs::create_dir_all(&selected).unwrap();
        std::fs::create_dir_all(&unselected).unwrap();
        let selected_file = selected.join("SKILL.md");
        let unselected_file = unselected.join("SKILL.md");
        std::fs::write(&selected_file, "selected content").unwrap();
        std::fs::write(&unselected_file, "unselected content").unwrap();

        let mut profile = ResourceProfile::create(root.path(), "fixture").unwrap();
        profile
            .bind_skills(&[skill("selected", &selected_file, true)], "skills")
            .unwrap();
        let profile_path = profile.path().to_owned();
        assert_eq!(
            std::fs::read_to_string(profile_path.join("skills/selected/SKILL.md")).unwrap(),
            "selected content",
        );
        assert!(!profile_path.join("skills/unselected").exists());

        drop(profile);
        assert!(!profile_path.exists());
        assert_eq!(
            std::fs::read_to_string(selected_file).unwrap(),
            "selected content"
        );
        assert_eq!(
            std::fs::read_to_string(unselected_file).unwrap(),
            "unselected content"
        );
    }
}
