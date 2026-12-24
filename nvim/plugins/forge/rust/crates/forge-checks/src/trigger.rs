use crate::error::{Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
/// Retain the path filter and trigger settings of a saved check.
pub enum CheckTrigger {
    /// Runs when the task changes at least one file.
    AnyChange,
    /// Runs when a changed path matches an include and no exclude pattern.
    Paths {
        /// Project-relative patterns supporting `*`, `?`, and whole-component `**`.
        include: Vec<String>,
        /// Patterns that remove individual paths from the included set.
        #[serde(default)]
        exclude: Vec<String>,
    },
    /// Runs once when task-relative changes match these file patterns.
    FilesChanged {
        /// Project-relative patterns supporting `*`, `?`, and whole-component `**`.
        include: Vec<String>,
        #[serde(default)]
        /// Patterns removing paths from the included set.
        exclude: Vec<String>,
    },
    /// Runs only through explicit selection or as another check's prerequisite.
    Manual,
}

impl CheckTrigger {
    /// Reject unsupported path patterns.
    pub fn validate(&self) -> Result<()> {
        if let Self::Paths { include, exclude } | Self::FilesChanged { include, exclude } = self {
            ensure!(
                !include.is_empty(),
                "path triggers require include patterns"
            );
            for pattern in include.iter().chain(exclude) {
                super::config::relative_path(pattern)?;
                ensure!(
                    !pattern.contains(['[', ']', '{', '}', '!'])
                        && pattern
                            .split('/')
                            .all(|component| !component.contains("**") || component == "**"),
                    "unsupported check trigger pattern: {pattern}"
                );
            }
        }
        Ok(())
    }

    /// Describes the saved trigger for plan reviews and check details.
    pub fn description(&self) -> String {
        match self {
            Self::AnyChange => "Any changed file".into(),
            Self::Manual => "Explicit runs only".into(),
            Self::Paths { include, exclude } | Self::FilesChanged { include, exclude } => {
                let included = include.join(", ");
                if exclude.is_empty() {
                    included
                } else {
                    format!("{included}, excluding {}", exclude.join(", "))
                }
            }
        }
    }

    /// Tests a project-relative path without consulting its current filesystem existence.
    pub fn matches_path(&self, path: &str) -> bool {
        match self {
            Self::AnyChange => true,
            Self::Manual => false,
            Self::Paths { include, exclude } | Self::FilesChanged { include, exclude } => {
                include.iter().any(|pattern| path_matches(pattern, path))
                    && !exclude.iter().any(|pattern| path_matches(pattern, path))
            }
        }
    }
}

fn path_matches(pattern: &str, path: &str) -> bool {
    let pattern: Vec<_> = pattern.split('/').collect();
    let path: Vec<_> = path.split('/').collect();
    let mut matched = vec![false; path.len() + 1];
    matched[0] = true;
    for component in pattern {
        let mut next = vec![false; path.len() + 1];
        if component == "**" {
            next[0] = matched[0];
            for position in 1..=path.len() {
                next[position] = matched[position] || next[position - 1];
            }
        } else {
            for position in 1..=path.len() {
                next[position] =
                    matched[position - 1] && component_matches(component, path[position - 1]);
            }
        }
        matched = next;
    }
    matched[path.len()]
}

fn component_matches(pattern: &str, name: &str) -> bool {
    let pattern: Vec<_> = pattern.chars().collect();
    let name: Vec<_> = name.chars().collect();
    let (mut pattern_index, mut name_index, mut star, mut retry) = (0, 0, None, 0);
    while name_index < name.len() {
        if pattern_index < pattern.len()
            && (pattern[pattern_index] == '?' || pattern[pattern_index] == name[name_index])
        {
            pattern_index += 1;
            name_index += 1;
        } else if pattern.get(pattern_index) == Some(&'*') {
            star = Some(pattern_index);
            pattern_index += 1;
            retry = name_index;
        } else if let Some(position) = star {
            retry += 1;
            name_index = retry;
            pattern_index = position + 1;
        } else {
            return false;
        }
    }
    pattern[pattern_index..]
        .iter()
        .all(|character| *character == '*')
}
