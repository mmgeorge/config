//! Validate native runtime versions independently from compiled SDK versions.

use std::{
    fmt,
    path::{Path, PathBuf},
};

use crate::ProviderId;

/// An adapter-owned minimum version and the runtime selected for this initialization.
#[derive(Clone, Debug)]
pub struct RuntimeRequirement {
    provider: ProviderId,
    runtime: PathBuf,
    minimum: semver::Version,
}

impl RuntimeRequirement {
    /// Create a requirement after resolving the actual executable or native connection.
    pub fn new(provider: ProviderId, runtime: PathBuf, minimum: semver::Version) -> Self {
        Self {
            provider,
            runtime,
            minimum,
        }
    }

    /// Get the provider whose native runtime is being validated.
    pub fn provider(&self) -> &ProviderId {
        &self.provider
    }

    /// Get the selected executable or native connection identity.
    pub fn runtime(&self) -> &Path {
        &self.runtime
    }

    /// Preserve a failed native probe and its selected runtime requirement.
    pub fn probe_failed(&self) -> RuntimeVersionError {
        RuntimeVersionError::Probe {
            requirement: Box::new(self.clone()),
        }
    }

    /// Validate the native version before creating or resuming a thread.
    pub fn validate(
        &self,
        reported: Option<&str>,
    ) -> Result<ValidatedRuntime, RuntimeVersionError> {
        let reported = reported
            .filter(|version| !version.trim().is_empty())
            .ok_or_else(|| RuntimeVersionError::Missing {
                requirement: Box::new(self.clone()),
            })?;
        let version =
            semver::Version::parse(reported).map_err(|_| RuntimeVersionError::Malformed {
                requirement: Box::new(self.clone()),
            })?;
        if version < self.minimum {
            return Err(RuntimeVersionError::Unsupported {
                requirement: Box::new(self.clone()),
                detected: version,
            });
        }
        Ok(ValidatedRuntime { detected: version })
    }
}

impl fmt::Display for RuntimeRequirement {
    /// Render the selected runtime and upgrade requirement at a diagnostic boundary.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{:?} runtime {} requires version {} or newer",
            self.provider,
            self.runtime.display(),
            self.minimum
        )
    }
}

/// Proof that the selected runtime passed its adapter's version requirement.
#[derive(Clone, Debug)]
pub struct ValidatedRuntime {
    detected: semver::Version,
}

impl ValidatedRuntime {
    /// Get the validated native version.
    pub fn version(&self) -> &semver::Version {
        &self.detected
    }
}

/// Distinguish failed, missing, malformed, and unsupported runtime versions for initialization.
#[derive(Clone, Debug)]
pub enum RuntimeVersionError {
    /// The runtime could not provide a version because the native probe failed.
    Probe {
        requirement: Box<RuntimeRequirement>,
    },
    /// The native runtime supplied no usable version.
    Missing {
        requirement: Box<RuntimeRequirement>,
    },
    /// The reported value was not a semantic version.
    Malformed {
        requirement: Box<RuntimeRequirement>,
    },
    /// The selected runtime predates the adapter's required native API.
    Unsupported {
        requirement: Box<RuntimeRequirement>,
        detected: semver::Version,
    },
}

impl fmt::Display for RuntimeVersionError {
    /// Describe the installed and required versions with an explicit upgrade action.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Probe { requirement } => write!(
                f,
                "{requirement}; runtime version probe was unavailable. Check the selected runtime and install a supported version."
            ),
            Self::Missing { requirement } => write!(
                f,
                "{requirement}; no version was reported. Install a supported runtime."
            ),
            Self::Malformed { requirement } => write!(
                f,
                "{requirement}; reported version is malformed. Install a supported runtime."
            ),
            Self::Unsupported {
                requirement,
                detected,
            } => write!(
                f,
                "{requirement}; detected {detected}. Upgrade this runtime before retrying."
            ),
        }
    }
}

impl std::error::Error for RuntimeVersionError {}
