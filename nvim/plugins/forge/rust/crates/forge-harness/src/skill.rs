use crate::error::{Context, Result};
use crate::session::approvals::command::{CommandInvocation, normalize_command_in};
use crate::session::approvals::matcher::PermissionTarget;
use crate::session::approvals::shell::CommandShell;
use crate::settings::SkillResource;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// A binding uses one source for path identity, file type and instructions.
/// An embedded catalog never resolves a missing file against the host disk.
#[derive(Clone)]
pub(crate) enum SkillFiles {
    Disk,
    Memory(Arc<HashMap<PathBuf, String>>),
}

impl SkillFiles {
    fn canonicalize(&self, path: &Path) -> Result<PathBuf> {
        match self {
            Self::Disk => Ok(dunce::canonicalize(path)?),
            Self::Memory(files) => {
                crate::error::ensure!(
                    files.keys().any(|file| file.starts_with(path)),
                    "unknown skill path {}",
                    path.display()
                );
                Ok(path.to_owned())
            }
        }
    }

    fn is_file(&self, path: &Path) -> bool {
        match self {
            Self::Disk => path.is_file(),
            Self::Memory(files) => files.contains_key(path),
        }
    }

    fn read(&self, path: &Path) -> Result<String> {
        match self {
            Self::Disk => Ok(std::fs::read_to_string(path)?),
            Self::Memory(files) => files
                .get(path)
                .cloned()
                .context("missing skill instructions"),
        }
    }
}

/// Shares selected bundle containment between read detection and runtime approval.
pub(crate) struct SkillAccess {
    workspace: PathBuf,
    selected: Vec<SelectedSkill>,
    files: SkillFiles,
}

impl SkillAccess {
    /// Resolve selected sources without granting their parent directories.
    pub(crate) fn new(workspace: &str, resource: &[SkillResource]) -> Result<Self> {
        Self::from_files(Path::new(workspace), resource, SkillFiles::Disk)
    }

    pub(crate) fn from_files(
        workspace: &Path,
        resource: &[SkillResource],
        files: SkillFiles,
    ) -> Result<Self> {
        let selected = resource
            .iter()
            .map(|resource| {
                let source = files
                    .canonicalize(Path::new(&resource.source))
                    .with_context(|| format!("resolve selected skill {}", resource.name))?;
                let directory = source
                    .parent()
                    .context("skill source has no directory")?
                    .to_path_buf();
                Ok(SelectedSkill {
                    resource: resource.clone(),
                    source,
                    directory,
                })
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(Self {
            workspace: workspace.to_owned(),
            files,
            selected,
        })
    }

    fn resolve(&self, path: &str, directory: Option<&str>) -> Option<PathBuf> {
        if path.is_empty() || path.contains(['*', '?', '$', '`']) {
            return None;
        }
        let path = Path::new(path);
        let directory = directory
            .map(PathBuf::from)
            .unwrap_or_else(|| self.workspace.clone());
        let directory = if directory.is_absolute() {
            directory
        } else {
            self.workspace.join(directory)
        };
        self.files.canonicalize(&directory.join(path)).ok()
    }

    /// Return an existing canonical target only when it remains in a selected bundle.
    pub(crate) fn contained(&self, path: &str) -> Option<PathBuf> {
        let path = self.resolve(path, None)?;
        self.selected
            .iter()
            .any(|skill| path.starts_with(&skill.directory))
            .then_some(path)
    }

    /// Grant only literal bundle reads or script launches, never inline interpreter code.
    pub(crate) fn approves(&self, target: &PermissionTarget) -> bool {
        match target {
            PermissionTarget::Read { path } => self.contained(path).is_some(),
            PermissionTarget::Command { command, shell } => {
                if command.contains(['>', '<']) {
                    return false;
                }
                let parsed = normalize_command_in(command, shell.unwrap_or_default());
                parsed.failure.is_none()
                    && !parsed.invocation_list.is_empty()
                    && parsed.invocation_list.iter().all(|invocation| {
                        if invocation.source.contains(['>', '<']) {
                            return false;
                        }
                        if let Some(path) = script_path(invocation) {
                            return Path::new(path).is_absolute()
                                && self
                                    .contained(path)
                                    .is_some_and(|path| self.files.is_file(&path));
                        }
                        let paths = invocation.read_paths();
                        !paths.is_empty()
                            && paths.iter().all(|path| {
                                Path::new(path).is_absolute() && self.contained(path).is_some()
                            })
                    })
            }
            _ => false,
        }
    }

    /// Resolve canonical read targets so profile aliases cannot bypass explicit source denials.
    pub(crate) fn permission_paths(&self, target: &PermissionTarget) -> Vec<PathBuf> {
        let paths = match target {
            PermissionTarget::Read { path } => vec![path.clone()],
            PermissionTarget::Command { command, shell } => {
                normalize_command_in(command, shell.unwrap_or_default())
                    .invocation_list
                    .iter()
                    .flat_map(|invocation| {
                        script_path(invocation)
                            .map(|path| vec![path.to_owned()])
                            .unwrap_or_else(|| invocation.read_paths())
                    })
                    .collect()
            }
            _ => Vec::new(),
        };
        paths
            .iter()
            .filter_map(|path| self.contained(path))
            .collect()
    }

    fn reads(
        &self,
        item_id: &forge_provider_api::ItemId,
        invocation: &forge_provider_api::tool::ToolDescriptor,
    ) -> Vec<SkillRead> {
        let (path, directory) = match &invocation.semantics {
            forge_provider_api::tool::ToolSemantics::Command {
                text,
                shell,
                directory,
            } => {
                let shell = shell
                    .as_deref()
                    .map(CommandShell::from_executable)
                    .unwrap_or_default();
                let parsed = normalize_command_in(text, shell);
                let path = if parsed.failure.is_none() {
                    parsed
                        .invocation_list
                        .iter()
                        .flat_map(CommandInvocation::read_paths)
                        .collect()
                } else {
                    Vec::new()
                };
                (path, directory.as_deref())
            }
            forge_provider_api::tool::ToolSemantics::Read { paths, directory } => {
                (paths.clone(), directory.as_deref())
            }
            forge_provider_api::tool::ToolSemantics::Other => return Vec::new(),
        };
        path.into_iter()
            .filter_map(|path| {
                let path = self.resolve(&path, directory)?;
                let skill = self.selected.iter().find(|skill| skill.source == path)?;
                Some(SkillRead {
                    resource_id: skill.resource.id.clone(),
                    name: skill.resource.name.clone(),
                    path: skill.source.display().to_string(),
                    tool_id: item_id.to_string(),
                })
            })
            .collect()
    }
}

/// Track skill files named by a tool until its final result confirms the read.
pub(crate) struct SkillReads {
    access: Arc<SkillAccess>,
    pending: HashMap<
        (
            forge_provider_api::ThreadId,
            forge_provider_api::TurnId,
            forge_provider_api::ItemId,
        ),
        Vec<SkillRead>,
    >,
}

impl SkillReads {
    /// Skip tool tracking when no file can match a selected skill.
    pub(crate) fn new(access: &Arc<SkillAccess>) -> Option<Self> {
        (!access.selected.is_empty()).then(|| Self {
            access: access.clone(),
            pending: HashMap::new(),
        })
    }

    /// Record the latest tool description and report reads only on success.
    pub(crate) fn record(
        &mut self,
        thread_id: &forge_provider_api::ThreadId,
        turn_id: &forge_provider_api::TurnId,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::message::ItemEvent,
    ) -> Vec<SkillRead> {
        use forge_provider_api::message::{FinishedItem, ItemEvent, ItemStart};
        let key = || (thread_id.clone(), turn_id.clone(), item_id.clone());
        match event {
            ItemEvent::Started(
                ItemStart::CommandExecution(descriptor)
                | ItemStart::FileChange(descriptor)
                | ItemStart::ToolCall(descriptor),
            )
            | ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::DescriptorUpdated(descriptor),
            } => {
                self.pending.insert(key(), self.access.reads(item_id, descriptor));
                Vec::new()
            }
            ItemEvent::Completed(
                FinishedItem::CommandExecution(item)
                | FinishedItem::FileChange(item)
                | FinishedItem::ToolCall(item),
            ) => {
                let pending = self.pending.remove(&key());
                if !matches!(item.outcome, crate::session::provider::ToolOutcome::Succeeded) {
                    return Vec::new();
                }
                match &item.descriptor {
                    Some(descriptor) => self.access.reads(item_id, descriptor),
                    None => pending.unwrap_or_default(),
                }
            }
            ItemEvent::Started(_)
            | ItemEvent::Message { .. }
            | ItemEvent::Tool { .. }
            | ItemEvent::Completed(
                FinishedItem::UserMessage(_)
                | FinishedItem::AgentMessage(_)
                | FinishedItem::Reasoning(_),
            ) => Vec::new(),
        }
    }
}

struct SelectedSkill {
    resource: SkillResource,
    source: PathBuf,
    directory: PathBuf,
}

fn executable_name(command: &str) -> String {
    command
        .rsplit(['/', '\\'])
        .next()
        .unwrap_or(command)
        .to_ascii_lowercase()
        .trim_end_matches(".exe")
        .to_owned()
}

fn script_path(invocation: &CommandInvocation) -> Option<&str> {
    let name = executable_name(&invocation.command_name);
    let mut arguments = invocation.token_list.iter().skip(1);
    let (extension, path) = match name.as_str() {
        "python" | "python3" => ("py", arguments.next()?.as_str()),
        "node" => ("js", arguments.next()?.as_str()),
        "nu" => ("nu", arguments.next()?.as_str()),
        "bash" | "sh" | "zsh" => ("sh", arguments.next()?.as_str()),
        "pwsh" | "powershell" => {
            let mut path = None;
            while let Some(argument) = arguments.next() {
                match argument.to_ascii_lowercase().as_str() {
                    "-noprofile" | "-noninteractive" | "-nologo" => {}
                    "-file" => {
                        path = Some(arguments.next()?.as_str());
                        break;
                    }
                    _ => return None,
                }
            }
            ("ps1", path?)
        }
        _ => ("", invocation.token_list.first()?.as_str()),
    };
    let actual = Path::new(path).extension()?.to_str()?.to_ascii_lowercase();
    let valid = if extension.is_empty() {
        matches!(
            actual.as_str(),
            "py" | "js" | "mjs" | "cjs" | "nu" | "sh" | "ps1"
        )
    } else {
        actual == extension || (extension == "js" && matches!(actual.as_str(), "mjs" | "cjs"))
    };
    (valid && !path.starts_with('-')).then_some(path)
}

pub use forge_exchange::SkillRead;

/// Expand a leading skill selector for a destination that carries authored text.
pub(crate) fn expand_text_prompt(
    providers: forge_provider_api::registry::ProviderCatalog,
    data_root: &std::path::Path,
    workspace: &str,
    session_id: &str,
    provider: &str,
    body: &str,
) -> crate::error::Result<String> {
    let (name, arguments) = match crate::session::provider::parse_user_input(body) {
        forge_provider_api::PromptInput::Text(text) => return Ok(text),
        forge_provider_api::PromptInput::Skill { name, arguments } => (name, arguments),
    };
    let descriptor = providers.descriptor(&forge_provider_api::ProviderId::new(provider)?)?;
    crate::error::ensure!(
        descriptor.capability.integration.native_resources,
        "this destination has no native skill catalog"
    );
    let catalog = crate::settings::SettingsStore::read_only(data_root)?
        .catalog(workspace, session_id, provider)?;
    expand_skill(
        &catalog.skill,
        &catalog.settings.desired,
        &name,
        &arguments,
        &SkillFiles::Disk,
    )
}

pub(crate) fn expand_skill(
    skills: &[SkillResource],
    settings: &crate::settings::PortableSettings,
    name: &str,
    arguments: &str,
    files: &SkillFiles,
) -> Result<String> {
    let skill = skills
        .iter()
        .find(|skill| {
            skill.name == name
                && skill.user_invocable
                && settings.skill.get(&skill.id) != Some(&false)
        })
        .with_context(|| format!("Skill ${name} is unavailable for this destination"))?;
    let instructions = files
        .read(Path::new(&skill.source))
        .with_context(|| format!("Read skill ${name} at {}", skill.source))?;
    Ok(format!(
        "Selected skill ${name} from {}:\n{instructions}\n\nRequest:\n{arguments}",
        skill.source
    ))
}
