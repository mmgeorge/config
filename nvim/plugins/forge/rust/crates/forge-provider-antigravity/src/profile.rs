use forge_provider_api::session::{ResourceOverrides, SessionMode, SessionRequest};
use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, ProviderOperationError, SessionHistory,
};
use std::path::{Path, PathBuf};

use forge_provider_runtime::profile::{ProfileError, ResourceProfile};

mod mcp;

const CLI_DATA_DIRECTORY: &str = "forge-cli-settings";
const NATIVE_SETTINGS_PATH: &str = "antigravity-cli/settings.json";

/// Project settings that can authenticate or restrict the native worker.
#[derive(Default, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct NativeSettings {
    #[serde(skip_serializing_if = "Option::is_none")]
    gcp: Option<CloudSettings>,
    #[serde(skip_serializing_if = "Option::is_none")]
    model_provider: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    permissions: Option<RestrictivePermissions>,
    #[serde(skip_serializing_if = "Option::is_none")]
    tool_permission: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    enable_terminal_sandbox: Option<bool>,
}

/// Pass the project and location while leaving credential resolution to the CLI.
#[derive(serde::Deserialize, serde::Serialize)]
struct CloudSettings {
    #[serde(skip_serializing_if = "Option::is_none")]
    project: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    location: Option<String>,
}

/// Retain restrictions without giving native allow rules authority to skip Forge.
#[derive(serde::Deserialize, serde::Serialize)]
struct RestrictivePermissions {
    #[serde(skip_serializing_if = "Option::is_none")]
    ask: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    deny: Option<Vec<String>>,
}

/// Load personal customizations through the native discovery manifests.
#[derive(serde::Serialize)]
struct Manifest<'a> {
    entries: Vec<ManifestEntry>,
    inherits: Vec<ManifestEntry>,
    exclude: Vec<&'a str>,
}

#[derive(serde::Serialize)]
struct ManifestEntry {
    path: PathBuf,
}

/// Prepare native discovery independently of history and host tool registration.
pub(crate) fn create(
    root: &Path,
    request: &SessionRequest,
) -> Result<(ResourceProfile, Vec<String>), ProviderError> {
    let interactive = request.mode != SessionMode::Background
        && matches!(request.history, SessionHistory::Durable { .. });
    let profile = antigravity(
        root,
        interactive,
        &request.history,
        request.configuration.resources.native_agents,
    )
    .map_err(|error| error.into_provider_error(ProviderOperation::ThreadOpen))?;
    let native = native_directory();
    write_native_settings(
        profile.path(),
        native
            .as_ref()
            .map(|root| root.join(NATIVE_SETTINGS_PATH))
            .as_deref(),
        ProviderOperation::ThreadOpen,
    )?;
    let servers = if interactive {
        let overrides = &request.configuration.resources;
        customizations(profile.path(), native.as_deref(), overrides)
            .map_err(|error| error.into_provider_error(ProviderOperation::ThreadOpen))?;
        mcp::configure_servers(&request.workspace, profile.path(), overrides)?
    } else {
        Vec::new()
    };
    Ok((profile, servers))
}

/// Get the CLI data path relative to Antigravity's application-data directory.
pub(super) fn cli_data_argument() -> PathBuf {
    Path::new("..").join(CLI_DATA_DIRECTORY)
}

/// Derive the native agent name from this private profile's generated directory name.
pub(super) fn agent_name(profile: &Path) -> String {
    let directory_name = profile
        .file_name()
        .and_then(std::ffi::OsStr::to_str)
        .expect("resource profile directories have generated ASCII names");
    format!("forge-harness-{}", hex::encode(directory_name))
}

/// Open a disposable catalog profile with its own native storage.
pub(super) fn discovery(root: &Path) -> Result<ResourceProfile, ProviderError> {
    let profile = antigravity(root, false, &SessionHistory::Temporary, false)
        .map_err(|error| error.into_provider_error(ProviderOperation::ModelList))?;
    write_native_settings(
        profile.path(),
        native_directory()
            .map(|root| root.join(NATIVE_SETTINGS_PATH))
            .as_deref(),
        ProviderOperation::ModelList,
    )?;
    Ok(profile)
}

/// Locate the native CLI directory before selecting a binding profile.
fn native_directory() -> Option<PathBuf> {
    let native = std::env::var_os("ANTIGRAVITY_GEMINI_DIR").filter(|value| !value.is_empty());
    let root = match native.as_deref().map(Path::new) {
        Some(path) if path.is_absolute() => path.to_owned(),
        relative => std::env::home_dir()?.join(relative.unwrap_or_else(|| Path::new(".gemini"))),
    };
    Some(root)
}

/// Write supported settings to the private CLI data directory.
fn write_native_settings(
    profile: &Path,
    source: Option<&Path>,
    operation: ProviderOperation,
) -> Result<(), ProviderError> {
    let Some(source) = source else {
        return Ok(());
    };
    let settings = match std::fs::read(source) {
        Ok(bytes) => bytes,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(error) => {
            let cause = ProfileError::Io(error).into_provider_error(operation);
            return Err(match cause {
                ProviderError::Failure {
                    failure, source, ..
                } => {
                    let error = ProviderError::from_failure(
                        failure,
                        Some("Could not read Antigravity CLI settings.json".into()),
                    );
                    source.map_or(error.clone(), |source| error.with_source(source))
                }
                other => other,
            });
        }
    };
    let mut settings = serde_json::from_slice::<NativeSettings>(&settings).map_err(|source| {
        ProviderError::from_failure(
            ProviderOperationError::new(operation, ProviderErrorKind::Rejected),
            Some(format!(
                "Antigravity CLI settings.json has invalid content at line {}, column {}",
                source.line(),
                source.column()
            )),
        )
        .with_source(source)
    })?;
    settings.tool_permission = settings.tool_permission.filter(|mode| mode == "strict");
    settings.enable_terminal_sandbox = settings.enable_terminal_sandbox.filter(|enabled| *enabled);
    let directory = profile.join(CLI_DATA_DIRECTORY);
    std::fs::create_dir_all(&directory)
        .map_err(|error| ProfileError::Io(error).into_provider_error(operation))?;
    let file = std::fs::File::create(directory.join("settings.json"))
        .map_err(|error| ProfileError::Io(error).into_provider_error(operation))?;
    serde_json::to_writer(file, &settings).map_err(|error| {
        ProviderError::from_failure(
            ProviderOperationError::new(operation, ProviderErrorKind::Runtime),
            Some(format!(
                "Could not write private Antigravity CLI settings.json: {:?}",
                error.classify()
            )),
        )
    })
}

/// Keep temporary history in its private profile and link durable history to the state version.
fn antigravity(
    root: &Path,
    inherit: bool,
    history: &SessionHistory,
    native_agents: bool,
) -> Result<ResourceProfile, ProfileError> {
    let mut profile = ResourceProfile::create(root, "antigravity")?;
    match history {
        SessionHistory::Durable { .. } => {
            let directory = root.join("provider-runtime/antigravity/cli");
            std::fs::create_dir_all(&directory)?;
            profile.bind(&directory, "antigravity-cli")?;
        }
        SessionHistory::Temporary => {}
    }
    write_agent_definition(profile.path(), inherit, native_agents)?;
    Ok(profile)
}

/// Grant delegation independently of inherited skills and MCP configuration.
fn write_agent_definition(
    profile: &Path,
    inherit: bool,
    native_agents: bool,
) -> Result<(), ProfileError> {
    let delegation = if inherit && native_agents {
        ", define_subagent, invoke_subagent, manage_subagents, send_message"
    } else {
        ""
    };
    let config = profile.join("config");
    // Keep native migration from moving legacy skill files out of shared runtime storage.
    std::fs::create_dir_all(config.join("skills"))?;
    let agent_name = agent_name(profile);
    let agents = config.join("agents");
    std::fs::create_dir_all(&agents)?;
    std::fs::write(
        agents.join(format!("{agent_name}.md")),
        format!(
            "---\nname: {agent_name}\ndescription: Forge Harness main agent.\nmainAgent: true\nsubagent: false\ninheritMcp: {inherit}\ninheritCustomizations: {inherit}\ntools: [read_file, write_file, edit_file, run_command, manage_task, search_web, ask_question{delegation}]\n---\n"
        ),
    )?;
    Ok(())
}

/// Point the CLI at original bundles so relative files and scripts keep their native paths.
fn customizations(
    profile: &Path,
    native: Option<&Path>,
    overrides: &ResourceOverrides,
) -> Result<(), ProfileError> {
    for category in ["skills", "agents", "rules", "plugins", "workflows"] {
        let filename = format!("{category}.json");
        let mut manifest = Manifest {
            entries: Vec::new(),
            inherits: Vec::new(),
            exclude: Vec::new(),
        };
        if let Some(native) = native {
            let config = native.join("config");
            let path = config.join(&filename);
            if path.try_exists()? {
                manifest.inherits.push(ManifestEntry { path });
            }
            let mut directories = vec![config.join(category)];
            if category == "skills" {
                // Legacy CLI roots ignore exclusions when mounted directly.
                directories.extend([native.join("skills"), native.join("antigravity-cli/skills")]);
            }
            for path in directories {
                if path.is_dir() {
                    manifest.entries.push(ManifestEntry { path });
                }
            }
        }
        if category == "skills" {
            for (name, enabled) in &overrides.skill_overrides {
                if !enabled {
                    manifest.exclude.push(name);
                }
            }
        }
        if manifest.entries.is_empty()
            && manifest.inherits.is_empty()
            && manifest.exclude.is_empty()
        {
            continue;
        }
        let file = std::fs::File::create(profile.join("config").join(filename))?;
        serde_json::to_writer(file, &manifest).map_err(std::io::Error::other)?;
    }
    if let Some(native) = native {
        for relative in ["AGENTS.md", "GEMINI.md", "config/hooks.json"] {
            let source = native.join(relative);
            if source.try_exists()? {
                link_file(&source, &profile.join(relative))?;
            }
        }
    }
    Ok(())
}

/// Expose native files to the CLI without copying credential-bearing contents.
fn link_file(source: &Path, destination: &Path) -> std::io::Result<()> {
    #[cfg(unix)]
    std::os::unix::fs::symlink(source, destination)?;
    #[cfg(windows)]
    std::os::windows::fs::symlink_file(source, destination)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Collecting an isolated profile must preserve the native history it linked.
    #[test]
    fn antigravity_profiles_share_history_and_isolate_customizations() {
        let root = tempfile::tempdir().unwrap();
        let durable = SessionHistory::Durable { resume: None };
        let first = antigravity(root.path(), true, &durable, true).unwrap();
        let second = antigravity(root.path(), true, &durable, false).unwrap();
        let first_agent = agent_name(first.path());
        let second_agent = agent_name(second.path());
        assert_ne!(first_agent, second_agent);
        let history = "antigravity-cli/history-fixture";
        std::fs::write(first.path().join(history), "native history").unwrap();
        let first_path = first.path().to_owned();
        let enabled =
            std::fs::read_to_string(first_path.join(format!("config/agents/{first_agent}.md")))
                .unwrap();
        drop(first);

        assert!(!first_path.exists());
        assert_eq!(
            std::fs::read_to_string(second.path().join(history)).unwrap(),
            "native history"
        );
        let definition = std::fs::read_to_string(
            second
                .path()
                .join(format!("config/agents/{second_agent}.md")),
        )
        .unwrap();
        assert!(definition.contains(&format!("\nname: {second_agent}\n")));
        assert!(definition.contains("run_command"));
        assert!(definition.contains("inheritMcp: true\ninheritCustomizations: true"));
        assert!(!definition.contains("schedule"));
        for tool in [
            "define_subagent",
            "invoke_subagent",
            "manage_subagents",
            "send_message",
        ] {
            assert!(enabled.contains(tool));
            assert!(!definition.contains(tool));
        }
        assert!(!second.path().join("config/mcp_config.json").exists());

        let temporary = antigravity(root.path(), false, &SessionHistory::Temporary, true).unwrap();
        let temporary_path = temporary.path().to_owned();
        let temporary_agent = agent_name(&temporary_path);
        let isolated = std::fs::read_to_string(
            temporary_path.join(format!("config/agents/{temporary_agent}.md")),
        )
        .unwrap();
        assert!(isolated.contains("inheritMcp: false\ninheritCustomizations: false"));
        assert!(!isolated.contains("invoke_subagent"));
        let temporary_history = temporary_path.join("antigravity-cli");
        std::fs::create_dir_all(&temporary_history).unwrap();
        assert!(!temporary.path().join(history).exists());
        std::fs::write(temporary_history.join("generated-history"), "temporary").unwrap();
        assert!(
            !second
                .path()
                .join("antigravity-cli/generated-history")
                .exists()
        );
        drop(temporary);
        assert!(!temporary_path.exists());
    }

    /// ACP only receives the profile path, so the wire fixture cannot see the manifest.
    #[test]
    fn antigravity_inherits_bundles_and_excludes_only_explicit_choices() {
        let root = tempfile::tempdir().unwrap();
        let native = root.path().join("personal");
        let skills = native.join("config/skills");
        std::fs::create_dir_all(&skills).unwrap();
        let profile = antigravity(
            root.path(),
            true,
            &SessionHistory::Durable { resume: None },
            false,
        )
        .unwrap();
        let mut overrides = ResourceOverrides::default();
        overrides.skill_overrides.insert("paint".into(), false);
        overrides.skill_overrides.insert("bake".into(), true);
        customizations(profile.path(), Some(&native), &overrides).unwrap();
        #[derive(serde::Deserialize)]
        struct Skills {
            entries: Vec<Entry>,
            exclude: Vec<String>,
        }
        #[derive(serde::Deserialize)]
        struct Entry {
            path: PathBuf,
        }
        let file = std::fs::File::open(profile.path().join("config/skills.json")).unwrap();
        let manifest: Skills = serde_json::from_reader(file).unwrap();
        assert_eq!(manifest.exclude, ["paint"]);
        assert_eq!(manifest.entries[0].path, skills);
        assert!(!profile.path().join("skills").exists());
    }

    /// Keep native settings snapshots independent of user files and shared native history.
    #[test]
    fn antigravity_projects_authentication_and_restrictions_into_private_cli_data() {
        let root = tempfile::tempdir().unwrap();
        let home = tempfile::tempdir().unwrap();
        let source = home.path().join(NATIVE_SETTINGS_PATH);
        std::fs::create_dir_all(source.parent().unwrap()).unwrap();
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct UserSettings<'a> {
            gcp: UserCloud<'a>,
            permissions: UserPermissions<'a>,
            model_provider: &'a str,
            enable_terminal_sandbox: bool,
            tool_permission: &'a str,
            api_key: &'a str,
        }
        #[derive(serde::Serialize)]
        struct UserCloud<'a> {
            #[serde(flatten)]
            cloud: &'a CloudSettings,
            credentials: &'a str,
        }
        #[derive(serde::Serialize)]
        struct UserPermissions<'a> {
            #[serde(flatten)]
            restrictions: &'a RestrictivePermissions,
            allow: [&'a str; 1],
        }
        let cloud = CloudSettings {
            project: Some("fixture-project".into()),
            location: Some("fixture-region".into()),
        };
        let restrictions = RestrictivePermissions {
            ask: Some(vec!["read_file(fixture)".into()]),
            deny: Some(vec!["write_file(fixture)".into()]),
        };
        let settings = serde_json::to_string(&UserSettings {
            gcp: UserCloud {
                cloud: &cloud,
                credentials: "unrelated fixture secret",
            },
            permissions: UserPermissions {
                restrictions: &restrictions,
                allow: ["command(fixture)"],
            },
            model_provider: "gemini",
            enable_terminal_sandbox: true,
            tool_permission: "always-proceed",
            api_key: "unrelated fixture key",
        })
        .unwrap();
        std::fs::write(&source, &settings).unwrap();
        let durable = SessionHistory::Durable { resume: None };
        let first = antigravity(root.path(), true, &durable, false).unwrap();
        let second = antigravity(root.path(), true, &durable, false).unwrap();
        write_native_settings(first.path(), Some(&source), ProviderOperation::ThreadOpen).unwrap();
        write_native_settings(second.path(), Some(&source), ProviderOperation::ThreadOpen).unwrap();

        let first_path = first.path().join(CLI_DATA_DIRECTORY).join("settings.json");
        let second_path = second.path().join(CLI_DATA_DIRECTORY).join("settings.json");
        #[derive(Debug, PartialEq, serde::Deserialize)]
        #[serde(deny_unknown_fields, rename_all = "camelCase")]
        struct IsolatedSettings {
            gcp: Project,
            permissions: Restrictions,
            model_provider: String,
            enable_terminal_sandbox: bool,
        }
        #[derive(Debug, PartialEq, serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Project {
            project: String,
            location: String,
        }
        #[derive(Debug, PartialEq, serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Restrictions {
            ask: Vec<String>,
            deny: Vec<String>,
        }
        let expected = IsolatedSettings {
            gcp: Project {
                project: cloud.project.unwrap(),
                location: cloud.location.unwrap(),
            },
            permissions: Restrictions {
                ask: restrictions.ask.unwrap(),
                deny: restrictions.deny.unwrap(),
            },
            model_provider: "gemini".into(),
            enable_terminal_sandbox: true,
        };
        assert!(!first.path().join(NATIVE_SETTINGS_PATH).exists());
        assert_eq!(
            serde_json::from_slice::<IsolatedSettings>(&std::fs::read(&first_path).unwrap())
                .unwrap(),
            expected,
        );
        std::fs::write(first_path, []).unwrap();
        drop(first);
        assert_eq!(
            serde_json::from_slice::<IsolatedSettings>(&std::fs::read(second_path).unwrap())
                .unwrap(),
            expected,
        );
        assert_eq!(std::fs::read_to_string(source).unwrap(), settings);
    }

    /// Report malformed user settings without including a value that the user entered.
    #[test]
    fn antigravity_reports_invalid_native_settings_without_echoing_values() {
        let root = tempfile::tempdir().unwrap();
        let source = root.path().join("settings.json");
        #[derive(serde::Serialize)]
        struct InvalidSettings {
            gcp: &'static str,
        }
        let invalid = serde_json::to_vec(&InvalidSettings {
            gcp: "fixture-secret",
        })
        .unwrap();
        std::fs::write(&source, &invalid).unwrap();
        let profile = antigravity(root.path(), false, &SessionHistory::Temporary, false).unwrap();

        let error =
            write_native_settings(profile.path(), Some(&source), ProviderOperation::ModelList)
                .unwrap_err();

        assert!(
            error
                .to_string()
                .contains("settings.json has invalid content")
        );
        assert!(!error.to_string().contains("fixture-secret"));
        assert!(!profile.path().join(CLI_DATA_DIRECTORY).exists());
        assert_eq!(std::fs::read(source).unwrap(), invalid);
    }
}
