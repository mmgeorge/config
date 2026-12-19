//! Read-only source locations for discovery before a provider has opened a conversation.
use crate::catalog::ResourceScope;
use std::path::{Path, PathBuf};

/// File format selected by the adapter for the agent directories it advertises.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AgentFormat {
    Markdown,
    Toml,
}

/// Native sources in precedence order, from user to workspace.
#[derive(Default)]
pub struct NativeSources {
    /// Skill bundle directories.
    pub skills: Vec<(PathBuf, ResourceScope)>,
    /// MCP configuration files. Providers retain ownership of all launch values.
    pub mcp: Vec<(PathBuf, ResourceScope)>,
    /// The CLI can only change a workspace server by editing the project's own file.
    pub workspace_mcp_read_only: bool,
    /// A server reported only at runtime cannot receive a configuration override.
    pub runtime_mcp_read_only: bool,
    /// Discover only definitions the provider itself can read.
    pub agent_format: Option<AgentFormat>,
    /// Custom agent directories.
    pub agents: Vec<(PathBuf, ResourceScope)>,
}

impl NativeSources {
    /// Get a nonempty native configuration directory override.
    pub fn configured_directory(variable: &str) -> Option<PathBuf> {
        std::env::var_os(variable)
            .filter(|value| !value.is_empty())
            .map(PathBuf::from)
    }

    /// List project layers from the nearest Git root to the working directory.
    /// Outside Git only the requested folder contributes project settings.
    pub fn workspace_layers(workspace: &Path) -> Vec<&Path> {
        let mut layers = Vec::new();
        for directory in workspace.ancestors() {
            layers.push(directory);
            if directory.join(".git").exists() {
                layers.reverse();
                return layers;
            }
        }
        vec![workspace]
    }

    /// Include a directory whose agents, skills and MCP settings share a common root.
    pub fn include(&mut self, directory: &Path, scope: ResourceScope, mcp: &str) {
        self.skills.push((directory.join("skills"), scope));
        self.agents.push((directory.join("agents"), scope));
        self.mcp.push((directory.join(mcp), scope));
    }

    /// List installed definition files in deterministic order for the profile picker.
    pub fn agent_definition_list(&self) -> std::io::Result<Vec<(PathBuf, ResourceScope)>> {
        let extension = match self.agent_format {
            Some(AgentFormat::Markdown) => "md",
            Some(AgentFormat::Toml) => "toml",
            None => return Ok(Vec::new()),
        };
        let mut sources = Vec::new();
        for (directory, scope) in &self.agents {
            if !directory.is_dir() {
                continue;
            }
            let mut paths = std::fs::read_dir(directory)?
                .map(|entry| entry.map(|entry| entry.path()))
                .collect::<std::io::Result<Vec<_>>>()?;
            paths.sort();
            sources.extend(
                paths
                    .into_iter()
                    .filter(|path| {
                        path.extension().is_some_and(|value| value == extension) && path.is_file()
                    })
                    .map(|path| (path, *scope)),
            );
        }
        Ok(sources)
    }
}
