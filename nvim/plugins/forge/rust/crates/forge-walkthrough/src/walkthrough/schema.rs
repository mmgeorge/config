use crate::error::{Context, Result, ensure};
use forge_git::RepositoryPath;
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Artifact {
    pub version: u32,
    pub flow: Vec<Flow>,
    pub overview: String,
    pub root: String,
    pub commit: String,
    pub tasks: Vec<Task>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Flow {
    pub text: String,
    #[serde(default)]
    pub children: Vec<Flow>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Task {
    pub title: String,
    pub justification: Option<String>,
    pub subtasks: Vec<Subtask>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Subtask {
    pub title: String,
    pub justification: Option<String>,
    pub changes: Vec<Change>,
}

/// Accept source coordinates written either as JSON numbers or as numeric strings.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged)]
pub enum SourceLine {
    Number(f64),
    Text(String),
    #[serde(skip_serializing)]
    Invalid(serde::de::IgnoredAny),
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Change {
    pub action: Action,
    pub kind: Kind,
    pub target: String,
    pub role: Option<String>,
    pub note: String,
    pub file: Option<String>,
    pub line: Option<SourceLine>,
    pub annotation: Option<Annotation>,
    #[serde(skip_serializing)]
    children: Option<serde::de::IgnoredAny>,
    #[serde(skip_serializing)]
    annotations: Option<serde::de::IgnoredAny>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Annotation {
    pub title: String,
    pub comment: String,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub enum Action {
    Add,
    Modify,
    Remove,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub enum Kind {
    Class,
    Struct,
    Enum,
    Trait,
    Interface,
    Field,
    Function,
    Method,
    Constant,
    Test,
    Config,
}

impl Artifact {
    pub fn parse(bytes: &[u8]) -> Result<Self> {
        let artifact: Self = serde_json::from_slice(bytes).context("invalid walkthrough schema")?;
        artifact.validate()?;
        Ok(artifact)
    }

    pub fn validate(&self) -> Result<()> {
        ensure!(
            self.version == 12,
            "unsupported walkthrough version, expected 12"
        );
        text(&self.overview, "overview")?;
        text(&self.root, "root")?;
        ensure!(
            self.commit.len() == 40 && self.commit.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "walkthrough commit must be a full 40-digit HEAD SHA"
        );
        ensure!(
            !self.flow.is_empty() && !self.tasks.is_empty(),
            "walkthrough flow and tasks must not be empty"
        );
        for flow in &self.flow {
            flow.validate()?;
        }
        for task in &self.tasks {
            text(&task.title, "task title")?;
            optional(&task.justification, "task justification")?;
            ensure!(
                !task.subtasks.is_empty(),
                "walkthrough task has no subtasks"
            );
            let mut annotations = 0usize;
            for subtask in &task.subtasks {
                text(&subtask.title, "subtask title")?;
                optional(&subtask.justification, "subtask justification")?;
                ensure!(
                    !subtask.changes.is_empty(),
                    "walkthrough subtask has no changes"
                );
                for change in &subtask.changes {
                    change.validate()?;
                    annotations += usize::from(change.annotation.is_some());
                }
            }
            ensure!(annotations > 0, "walkthrough task has no annotated steps");
        }
        Ok(())
    }
}

impl Flow {
    fn validate(&self) -> Result<()> {
        let mut pending = vec![self];
        while let Some(flow) = pending.pop() {
            text(&flow.text, "flow text")?;
            pending.extend(&flow.children);
        }
        Ok(())
    }
}

impl Change {
    /// Create a change without a source annotation or legacy child entries.
    pub fn new(action: Action, kind: Kind, target: String, note: String) -> Self {
        Self {
            action,
            kind,
            target,
            note,
            role: None,
            file: None,
            line: None,
            annotation: None,
            children: None,
            annotations: None,
        }
    }

    fn validate(&self) -> Result<()> {
        text(&self.target, "change target")?;
        text(&self.note, "change note")?;
        optional(&self.role, "change role")?;
        ensure!(
            self.children.is_none() && self.annotations.is_none(),
            "change children and plural annotations are unsupported"
        );
        if let Some(annotation) = &self.annotation {
            text(&annotation.title, "annotation title")?;
            text(&annotation.comment, "annotation comment")?;
            self.source()?;
        } else {
            ensure!(
                self.file.is_none() && self.line.is_none(),
                "change file and line require annotation"
            );
        }
        Ok(())
    }

    pub fn source(&self) -> Result<(RepositoryPath, usize)> {
        let file = self
            .file
            .as_ref()
            .context("annotation is missing file")?
            .replace('\\', "/");
        let path =
            RepositoryPath::new(file.strip_prefix("./").unwrap_or(&file).as_bytes().to_vec())?;
        let value = self.line.as_ref().context("annotation is missing line")?;
        let line = match value {
            SourceLine::Number(number) => Some(*number),
            SourceLine::Text(text) => text.parse::<f64>().ok(),
            SourceLine::Invalid(_) => None,
        }
        .context("annotation line is not numeric")?;
        ensure!(
            line.is_finite() && line >= 1.0 && line <= u32::MAX as f64,
            "annotation line is outside supported source bounds"
        );
        Ok((path, line.floor() as usize - 1))
    }
}

fn text(value: &str, role: &str) -> Result<()> {
    ensure!(
        !value.trim().is_empty() && !value.contains('\0'),
        "walkthrough {role} is empty or contains NUL"
    );
    Ok(())
}

fn optional(value: &Option<String>, role: &str) -> Result<()> {
    if let Some(value) = value {
        text(value, role)?;
    }
    Ok(())
}
