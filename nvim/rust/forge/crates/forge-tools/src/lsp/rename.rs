//! Decode rename requests before the host authorizes paths or acquires editor holds.
use super::SYMBOL;
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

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

/// Decode public arguments through the existing exact target validator.
pub fn parse(name: &str, mut value: Value) -> Result<Request, RenameError> {
    let workspace = value
        .as_object_mut()
        .and_then(|fields| fields.remove("workspace"))
        .ok_or(RenameError::Argument(
            "workspace path and language are required",
        ))?;
    let workspace: super::request::WorkspaceSelection = serde_json::from_value(workspace)?;
    if name == SYMBOL {
        let new_name = value
            .as_object_mut()
            .ok_or(RenameError::Argument("expected object"))?
            .remove("new_name")
            .and_then(|value| value.as_str().map(str::to_owned))
            .ok_or(RenameError::Argument("new_name is required"))?;
        if new_name.trim().is_empty() {
            return Err(RenameError::Argument("new_name must be nonempty"));
        }
        super::request::Arguments::parse(super::DEFINITION, {
            let mut arguments = value.clone();
            arguments["workspace"] = json!(workspace);
            arguments
        })
        .map_err(RenameError::Target)?;
        Ok(Request::Symbol {
            workspace,
            target: serde_json::from_value(value)?,
            new_name,
        })
    } else {
        #[derive(Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Paths {
            old_path: String,
            new_path: String,
        }
        let Paths { old_path, new_path } = serde_json::from_value(value)?;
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

#[cfg(test)]
mod tests {
    use super::{SYMBOL, parse};
    use crate::lsp::FILE;
    use serde_json::json;

    /// Keep both mutation tools on the same selector as read-only tools.
    #[test]
    fn rename_tools_accept_lua_project_selection() {
        assert!(
            parse(
                SYMBOL,
                json!({"workspace":{"path":"nvim","language":"lua"},
            "path":"nvim/init.lua","symbol":"sample","new_name":"renamed"})
            )
            .is_ok()
        );
        assert!(
            parse(
                FILE,
                json!({"workspace":{"path":"nvim","language":"lua"},
            "old_path":"nvim/old.lua","new_path":"nvim/new.lua"})
            )
            .is_ok()
        );
        assert!(
            parse(
                FILE,
                json!({"workspace":"nvim/.luarc.json",
            "old_path":"nvim/old.lua","new_path":"nvim/new.lua"})
            )
            .is_err()
        );
    }
}
