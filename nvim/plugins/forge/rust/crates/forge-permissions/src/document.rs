use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

/// Report malformed permission documents while preserving JSON decoding causes.
/// Classify invalid permission documents and retain JSON parser failures.
#[derive(Debug, thiserror::Error)]
pub enum PermissionDocumentError {
    #[error("decode permissions JSON")]
    Decode(#[source] serde_json::Error),
    #[error("unsupported permission category: {0}")]
    UnsupportedCategory(String),
    #[error("permission category {category} contains an empty pattern")]
    EmptyDocumentPattern { category: String },
    #[error("permission pattern cannot be empty")]
    EmptyPattern,
}

pub const CATEGORY_BASH: &str = "bash";
pub const CATEGORY_EDIT: &str = "edit";
pub const CATEGORY_ELEVATE: &str = "elevate";
pub const CATEGORY_MCP: &str = "mcp";
pub const CATEGORY_READ: &str = "read";
pub const CATEGORY_TOOL: &str = "tool";
pub const CATEGORY_WEBFETCH: &str = "webfetch";

const CATEGORY_LIST: &[&str] = &[
    CATEGORY_BASH,
    CATEGORY_EDIT,
    CATEGORY_ELEVATE,
    CATEGORY_MCP,
    CATEGORY_READ,
    CATEGORY_TOOL,
    CATEGORY_WEBFETCH,
];

/// Defines one durable permission action in the Harness policy document.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum PermissionDecision {
    Allow,
    Ask,
    Deny,
}

/// Stores the permission rules owned by Harness.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PermissionDocument {
    #[serde(rename = "$schema", skip_serializing_if = "Option::is_none")]
    pub schema: Option<String>,
    pub permission: BTreeMap<String, BTreeMap<String, PermissionDecision>>,
}

/// Parse and validate one Harness permission document from JSON.
pub fn parse_permission_document(
    source: &str,
) -> Result<PermissionDocument, PermissionDocumentError> {
    let document: PermissionDocument =
        serde_json::from_str(source).map_err(PermissionDocumentError::Decode)?;
    validate_permission_document(document)
}

/// Validate decoded policy categories and patterns before compiling them.
pub fn validate_permission_document(
    document: PermissionDocument,
) -> Result<PermissionDocument, PermissionDocumentError> {
    for (category, rule_map) in &document.permission {
        if !CATEGORY_LIST.contains(&category.as_str()) {
            return Err(PermissionDocumentError::UnsupportedCategory(
                category.clone(),
            ));
        }
        for pattern in rule_map.keys() {
            if pattern.trim().is_empty() {
                return Err(PermissionDocumentError::EmptyDocumentPattern {
                    category: category.clone(),
                });
            }
        }
    }
    Ok(document)
}

/// Serialize one validated permission document into stable pretty JSON.
pub fn serialize_permission_document(
    document: &PermissionDocument,
) -> Result<String, serde_json::Error> {
    let mut source = serde_json::to_string_pretty(document)?;
    source.push('\n');
    Ok(source)
}

/// Replace one exact permission rule in the document.
pub fn set_permission_rule(
    document: &mut PermissionDocument,
    category: &str,
    pattern: &str,
    decision: PermissionDecision,
) -> Result<(), PermissionDocumentError> {
    if !CATEGORY_LIST.contains(&category) {
        return Err(PermissionDocumentError::UnsupportedCategory(
            category.to_owned(),
        ));
    }
    let pattern = pattern.trim();
    if pattern.is_empty() {
        return Err(PermissionDocumentError::EmptyPattern);
    }
    document
        .permission
        .entry(category.to_owned())
        .or_default()
        .insert(pattern.to_owned(), decision);
    Ok(())
}

/// Build the conservative default used before a personal policy exists.
pub fn default_permission_document() -> PermissionDocument {
    PermissionDocument {
        schema: None,
        permission: BTreeMap::from([
            (
                CATEGORY_READ.into(),
                BTreeMap::from([("*".into(), PermissionDecision::Allow)]),
            ),
            (
                CATEGORY_EDIT.into(),
                BTreeMap::from([(".".into(), PermissionDecision::Allow)]),
            ),
            (
                CATEGORY_WEBFETCH.into(),
                BTreeMap::from([("*".into(), PermissionDecision::Allow)]),
            ),
            (
                CATEGORY_MCP.into(),
                BTreeMap::from([("*".into(), PermissionDecision::Ask)]),
            ),
        ]),
    }
}
