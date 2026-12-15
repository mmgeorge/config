//! Embed the resource and policy layer without a host, database or native provider.
use crate::{
    agent::AgentProfiles,
    checks::{self, ConfigSnapshot, Definition},
    permissions::{
        document::{PermissionDecision, PermissionDocument, default_permission_document},
        matcher::{CompiledPermissionDocument, PermissionTarget},
    },
    provider::{ResourceScope, SkillDefinition},
    settings::{PortableSettings, SkillResource, select_skills},
    skill::{SkillAccess, SkillFiles, expand_skill},
};
use crate::error::{Context, Result, ensure};
use forge_provider_api::{PromptInput, ProviderDescriptor};
use std::{
    collections::{BTreeSet, HashMap},
    path::{Component, Path, PathBuf},
    sync::Arc,
};

/// An immutable workspace resource snapshot. Virtual paths never reach a process.
pub struct Harness {
    profiles: AgentProfiles,
    checks: ConfigSnapshot,
    skills: Vec<SkillResource>,
    files: SkillFiles,
    settings: PortableSettings,
    permissions: CompiledPermissionDocument,
}

enum SkillSource {
    Instructions(String),
    Markdown(String),
}

#[derive(Default)]
pub struct HarnessBuilder {
    profiles: Vec<String>,
    checks: Vec<Definition>,
    ignored: BTreeSet<String>,
    documents: Vec<(String, SkillSource)>,
    files: Vec<(String, PathBuf, String)>,
    disabled: BTreeSet<String>,
    permissions: Option<PermissionDocument>,
}

impl HarnessBuilder {
    pub fn agent_profile(mut self, markdown: impl Into<String>) -> Self {
        self.profiles.push(markdown.into());
        self
    }

    pub fn check(mut self, definition: Definition) -> Self {
        self.checks.push(definition);
        self
    }

    pub fn ignore_check(mut self, name: impl Into<String>) -> Self {
        self.ignored.insert(name.into());
        self
    }

    pub fn permissions(mut self, document: PermissionDocument) -> Self {
        self.permissions = Some(document);
        self
    }

    /// Register a bundle named after the skill, with default frontmatter.
    pub fn skill(mut self, name: &str, instructions: &str) -> Self {
        self.documents
            .push((name.into(), SkillSource::Instructions(instructions.into())));
        self
    }

    /// Register a complete SKILL.md, including provider targets and invocation settings.
    pub fn skill_document(mut self, bundle: &str, markdown: impl Into<String>) -> Self {
        self.documents
            .push((bundle.into(), SkillSource::Markdown(markdown.into())));
        self
    }

    pub fn skill_file(
        mut self,
        bundle: &str,
        relative: impl Into<PathBuf>,
        text: impl Into<String>,
    ) -> Self {
        self.files
            .push((bundle.into(), relative.into(), text.into()));
        self
    }

    pub fn disable_skill(mut self, bundle: &str) -> Self {
        self.disabled.insert(bundle.into());
        self
    }

    pub fn build(mut self) -> Result<Harness> {
        let workspace = if cfg!(windows) {
            Path::new(r"C:\workspace")
        } else {
            Path::new("/workspace")
        };
        let root = workspace.join(".rulesync").join("skills");
        let bundle_path = |name: &str| -> Result<PathBuf> {
            ensure!(
                Path::new(name).file_name() == Some(name.as_ref()),
                "invalid skill directory {name:?}"
            );
            Ok(root.join(name))
        };
        let mut files = HashMap::new();
        let mut skills = Vec::new();
        let mut settings = PortableSettings::default();
        for (bundle, document) in self.documents {
            let source = bundle_path(&bundle)?.join("SKILL.md");
            let (skill, text) = match document {
                SkillSource::Instructions(instructions) => {
                    let skill = SkillResource::in_memory(&source, bundle.clone())?;
                    // Validation excludes quotes and newlines. Preserve the virtual file for skill reads.
                    let text = format!("---\nname: \"{bundle}\"\n---\n{instructions}");
                    (skill, text)
                }
                SkillSource::Markdown(text) => {
                    let skill = SkillResource::parse(
                        &source,
                        &text,
                        Some(ResourceScope::Workspace),
                        "memory",
                    )?;
                    (skill, text)
                }
            };
            ensure!(
                files.insert(source, text).is_none(),
                "duplicate skill directory {bundle}"
            );
            if self.disabled.remove(&bundle) {
                settings.skill.insert(skill.id.clone(), false);
            }
            skills.push(skill);
        }
        ensure!(
            self.disabled.is_empty(),
            "unknown disabled skill directories: {:?}",
            self.disabled
        );
        for (bundle, relative, text) in self.files {
            let directory = bundle_path(&bundle)?;
            ensure!(
                files.contains_key(&directory.join("SKILL.md")),
                "unknown skill directory {bundle}"
            );
            ensure!(
                relative.file_name().is_some()
                    && relative
                        .components()
                        .all(|c| matches!(c, Component::Normal(_))),
                "invalid skill file {}",
                relative.display()
            );
            let path = directory.join(relative);
            ensure!(
                !files
                    .keys()
                    .any(|other| path.starts_with(other) || other.starts_with(&path)),
                "conflicting skill file {}",
                path.display()
            );
            files.insert(path, text);
        }
        Ok(Harness {
            profiles: AgentProfiles::from_markdown(self.profiles)?,
            checks: checks::in_memory(&self.checks, &self.ignored)?,
            skills,
            files: SkillFiles::Memory(Arc::new(files)),
            settings,
            permissions: CompiledPermissionDocument::compile(
                self.permissions.unwrap_or_else(default_permission_document),
                workspace,
            ),
        })
    }
}

impl Harness {
    pub fn in_memory() -> HarnessBuilder {
        HarnessBuilder::default()
    }

    pub fn profiles(&self) -> &AgentProfiles {
        &self.profiles
    }

    pub fn checks(&self) -> &ConfigSnapshot {
        &self.checks
    }

    /// Resolve the provider's selected resources without launching a native session.
    pub fn session(&self, provider: &ProviderDescriptor) -> Result<ResourceSession<'_>> {
        let target = provider
            .capability
            .integration
            .resource_target
            .as_deref()
            .context("this destination has no shared skill catalog")?;
        let resources = select_skills(self.skills.clone(), &self.settings, target)?;
        let access = SkillAccess::from_files(
            self.permissions.workspace(),
            &resources.selected_skill,
            self.files.clone(),
        )?;
        Ok(ResourceSession {
            harness: self,
            skills: resources.skill,
            access,
            target: target.to_owned(),
        })
    }
}

pub struct ResourceSession<'a> {
    harness: &'a Harness,
    skills: Vec<SkillDefinition>,
    access: SkillAccess,
    target: String,
}

impl ResourceSession<'_> {
    pub fn skills(&self) -> &[SkillDefinition] {
        &self.skills
    }

    pub fn expand_prompt(&self, text: &str) -> Result<String> {
        match crate::provider::parse_user_input(text) {
            PromptInput::Text(text) => Ok(text),
            PromptInput::Skill { name, arguments } => expand_skill(
                &self.harness.skills,
                &self.harness.settings,
                &self.target,
                &name,
                &arguments,
                &self.harness.files,
            ),
        }
    }

    /// Evaluate saved rules and bundle grants. Ask remains unresolved for the caller.
    /// The live host also applies execution-specific directory and approval policies.
    pub fn evaluate(&self, targets: &[PermissionTarget]) -> Result<PermissionDecision> {
        ensure!(!targets.is_empty(), "expected a permission target");
        let rules = &self.harness.permissions;
        let mut evaluation = rules.evaluate_targets(rules.workspace(), targets, false)?;
        crate::permissions::skill::apply_grants(&self.access, targets, &mut evaluation, |reads| {
            Ok(rules
                .evaluate_targets(rules.workspace(), &reads, false)?
                .decision)
        })
    }
}
