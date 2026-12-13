//! Decode rename requests before the host authorizes paths or acquires editor holds.
use super::SYMBOL;
use serde::{Deserialize, Serialize};
use serde_json::Value;

#[derive(Debug, thiserror::Error)]
pub enum RenameError {
    #[error("invalid_argument: {0}")]
    Argument(&'static str),
    #[error("invalid rename payload: {0}")]
    Json(#[from] serde_json::Error),
    #[error("invalid target: {0}")]
    Target(#[source] anyhow::Error),
}

/// Carry only the fields required by each editor preparation operation.
#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum Request {
    Symbol {
        workspace: super::request::WorkspaceSelection,
        target: super::request::Target,
        new_name: String,
    },
    File {
        workspace: super::request::WorkspaceSelection,
        old_path: String,
        new_path: String,
    },
}

#[derive(Deserialize)]
struct SymbolInput {
    workspace: Option<super::request::WorkspaceSelection>,
    new_name: Option<String>,
    #[serde(flatten)]
    target: super::request::TargetWire,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct FileInput {
    workspace: Option<super::request::WorkspaceSelection>,
    old_path: String,
    new_path: String,
}

/// Decode public arguments through the existing exact target validator.
pub fn parse(name: &str, value: Value) -> Result<Request, RenameError> {
    let missing_workspace = RenameError::Argument("workspace path and language are required");
    if name == SYMBOL {
        let SymbolInput {
            workspace,
            new_name,
            target,
        } = serde_json::from_value(value)?;
        let workspace = workspace.ok_or(missing_workspace)?;
        let new_name = new_name.ok_or(RenameError::Argument("new_name is required"))?;
        if new_name.trim().is_empty() {
            return Err(RenameError::Argument("new_name must be nonempty"));
        }
        Ok(Request::Symbol {
            workspace,
            target: target.try_into().map_err(RenameError::Target)?,
            new_name,
        })
    } else {
        let FileInput {
            workspace,
            old_path,
            new_path,
        } = serde_json::from_value(value)?;
        let workspace = workspace.ok_or(missing_workspace)?;
        if old_path.trim().is_empty() || new_path.trim().is_empty() {
            return Err(RenameError::Argument("paths must be nonempty"));
        }
        Ok(Request::File {
            workspace,
            old_path,
            new_path,
        })
    }
}
