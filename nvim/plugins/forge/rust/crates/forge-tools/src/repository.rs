use crate::ControlToolDefinition;
use serde::Deserialize;
mod schema;
use schema::input_schema as repository_input_schema;

pub const CHANGED_PATHS: &str = "repository_changed_paths";
pub const DIFF: &str = "repository_diff";
pub const FILE_DIFF: &str = "repository_file_diff";
pub const STATUS: &str = "repository_status";

/// List the repository tools in presentation order.
pub(crate) fn definitions() -> Vec<ControlToolDefinition> {
    vec![status(), changed_paths(), diff(), file_diff()]
}

/// Identify a tool owned by the repository family.
pub fn is_tool(name: &str) -> bool {
    [STATUS, CHANGED_PATHS, DIFF, FILE_DIFF].contains(&name)
}

/// Describe the repository_changed_paths tool and its accepted inputs.
fn changed_paths() -> ControlToolDefinition {
    ControlToolDefinition {
        name: CHANGED_PATHS,
        description: "List changed repository paths with exact path_hex identities for the active interaction. At most \
                256 paths per fresh page.",
        input_schema: repository_input_schema(false, false).into_schema(),
    }
}

/// Describe the repository_diff tool and its accepted inputs.
fn diff() -> ControlToolDefinition {
    ControlToolDefinition {
        name: DIFF,
        description: "Inspect staged or unstaged changes in the active interaction repository. At most 8 files per \
                fresh page. Each file retains its complete source and hunks regardless of size. Read-only exact \
                hunks include source hashes.",
        input_schema: repository_input_schema(true, false).into_schema(),
    }
}

/// Describe the repository_file_diff tool and its accepted inputs.
fn file_diff() -> ControlToolDefinition {
    ControlToolDefinition {
        name: FILE_DIFF,
        description: "Inspect a changed file selected by exact path_hex from repository status. Inherits active \
                interaction workspace and read policy. Returns bounded read-only staged or unstaged hunks.",
        input_schema: repository_input_schema(true, true).into_schema(),
    }
}

/// Describe the repository_status tool and its accepted inputs.
fn status() -> ControlToolDefinition {
    ControlToolDefinition {
        name: STATUS,
        description: "Read bounded Git status for the authenticated active interaction workspace. No Status view is \
                required. Each page is a fresh observation, not a mutation precondition.",
        input_schema: repository_input_schema(false, false).into_schema(),
    }
}

/// Decode the advertised repository inspection fields before reading host state.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Inspection {
    #[serde(default)]
    pub offset: usize,
    #[serde(default)]
    pub side: DiffSide,
    pub path_hex: Option<String>,
}

#[derive(Clone, Copy, Default, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffSide {
    Staged,
    #[default]
    Unstaged,
}
