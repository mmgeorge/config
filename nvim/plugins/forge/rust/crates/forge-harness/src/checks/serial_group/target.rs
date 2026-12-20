//! Derive queue keys without starting a Cargo process during check admission.
use serde::Deserialize;
use std::path::{Path, PathBuf};

#[derive(Deserialize)]
struct Manifest {
    workspace: Option<serde::de::IgnoredAny>,
    package: Option<Package>,
}

#[derive(Deserialize)]
struct Package {
    workspace: Option<PathBuf>,
}

#[derive(Deserialize)]
struct Config {
    build: Option<Build>,
}

#[derive(Deserialize)]
struct Build {
    #[serde(rename = "target-dir")]
    target: Option<PathBuf>,
}

#[derive(Deserialize)]
struct Nextest {
    profile: Profiles,
}

#[derive(Deserialize)]
struct Profiles {
    default: Profile,
}

#[derive(Deserialize)]
struct Profile {
    #[serde(rename = "test-threads")]
    threads: i64,
}

/// Find the shared output directory, including when the check runs in a member crate.
pub(super) fn directory(directory: &Path) -> PathBuf {
    let directory = dunce::canonicalize(directory).unwrap_or_else(|_| directory.to_owned());
    let configured = std::env::var_os("CARGO_TARGET_DIR")
        .or_else(|| std::env::var_os("CARGO_BUILD_TARGET_DIR"))
        .map(|path| directory.join(path))
        .or_else(|| local_target(&directory))
        .or_else(|| {
            let home = std::env::var_os("CARGO_HOME")
                .map(PathBuf::from)
                .or_else(|| std::env::home_dir().map(|home| home.join(".cargo")))?;
            configured_target(&home)
        });
    let path = configured.unwrap_or_else(|| workspace(&directory).join("target"));
    // Resolve aliases even before the first build creates the target directory.
    for ancestor in path.ancestors() {
        if let Ok(root) = dunce::canonicalize(ancestor) {
            return root.join(path.strip_prefix(ancestor).expect("ancestor is a prefix"));
        }
    }
    path
}

/// Get the active default profile's test concurrency.
pub(super) fn threads(directory: &Path) -> u32 {
    let parallelism = std::thread::available_parallelism().map_or(1, |count| count.get() as i64);
    let configured = std::env::var("NEXTEST_TEST_THREADS")
        .ok()
        .and_then(|value| value.parse().ok())
        .or_else(|| {
            read::<Nextest>(&workspace(directory).join(".config/nextest.toml"))
                .map(|config| config.profile.default.threads)
        })
        .unwrap_or(parallelism);
    let count = if configured < 0 {
        parallelism + configured
    } else {
        configured
    };
    u32::try_from(count.max(1)).unwrap_or(u32::MAX)
}

/// Locate the nearest enclosing workspace or standalone package.
fn workspace(directory: &Path) -> PathBuf {
    let mut package = None;
    for root in directory.ancestors() {
        let Some(manifest) = read::<Manifest>(&root.join("Cargo.toml")) else {
            continue;
        };
        if manifest.workspace.is_some() {
            return root.to_owned();
        }
        if let Some(member) = manifest.package {
            if let Some(path) = member.workspace {
                return root.join(path);
            }
            package.get_or_insert(root);
        }
    }
    package.unwrap_or(directory).to_owned()
}

/// Use the closest Cargo configuration that specifies a build directory.
fn local_target(directory: &Path) -> Option<PathBuf> {
    directory
        .ancestors()
        .find_map(|root| configured_target(&root.join(".cargo")))
}

/// Resolve relative build paths against the directory containing .cargo.
fn configured_target(directory: &Path) -> Option<PathBuf> {
    let config = read::<Config>(&directory.join("config"))
        .or_else(|| read(&directory.join("config.toml")))?;
    Some(directory.parent()?.join(config.build?.target?))
}

/// Leave validation of unsupported settings to the command that owns them.
fn read<T: serde::de::DeserializeOwned>(path: &Path) -> Option<T> {
    toml::from_str(&std::fs::read_to_string(path).ok()?).ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn members_share_the_workspace_target_and_local_override() -> std::io::Result<()> {
        let root = tempfile::tempdir()?;
        let member = root.path().join("member");
        std::fs::create_dir(&member)?;
        std::fs::write(
            root.path().join("Cargo.toml"),
            "[workspace]\nmembers = ['member']",
        )?;
        std::fs::write(member.join("Cargo.toml"), "[package]\nname = 'member'")?;
        assert_eq!(workspace(&member), root.path());
        let config = root.path().join(".cargo");
        std::fs::create_dir(&config)?;
        std::fs::write(config.join("config.toml"), "[build]\ntarget-dir = 'shared'")?;
        assert_eq!(configured_target(&config), Some(root.path().join("shared")));
        assert_eq!(local_target(&member), local_target(root.path()));
        let profile: Nextest = toml::from_str("[profile.default]\ntest-threads = 8").unwrap();
        assert_eq!(profile.profile.default.threads, 8);
        Ok(())
    }
}
