//! Keep explicit native role preferences separate from provider-owned definitions.

use crate::error::{Context, Result, ensure};
use crate::storage::preferences;
use forge_provider_api::{
    ProviderModel,
    catalog::{AgentControls, AgentDefinition},
    session::AgentOverride,
};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::path::Path;

type Overrides = BTreeMap<String, AgentOverride>;

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Change {
    pub reported: bool,
    id: String,
    field: Field,
    value: Option<serde_json::Value>,
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum Field {
    Enabled,
    Model,
    Effort,
    Selection,
}

/// The shared model picker commits both fields in one settings transaction.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Selection {
    model: String,
    effort: Option<String>,
}

#[derive(Serialize)]
pub(crate) struct Catalog {
    capabilities: Discovery,
    sources: Vec<Source>,
}

#[derive(Serialize)]
struct Discovery {
    discovery: bool,
}

#[derive(Serialize)]
struct Source {
    id: String,
    name: String,
    description: Option<String>,
    path: Option<std::path::PathBuf>,
    enabled: Option<bool>,
    defaults: AgentOverride,
    overrides: AgentOverride,
    applied: Option<AgentOverride>,
    pending: bool,
    capabilities: AgentControls,
}

/// Scope provider type names and file identities to the workspace that resolved them.
pub(crate) fn key(workspace: &str, provider: &str) -> String {
    format!(
        "agent-overrides:{provider}:{}",
        hex::encode(Sha256::digest(workspace))
    )
}

pub(crate) fn load(root: &Path, workspace: &str, provider: &str) -> Result<Overrides> {
    Ok(preferences::host_get(root, &key(workspace, provider))?.unwrap_or_default())
}

/// Validate a change against fresh provider discovery after the binding check.
pub(crate) fn catalog(
    root: &Path,
    workspace: &str,
    provider: &str,
    definitions: Option<Vec<AgentDefinition>>,
    change: Option<Change>,
    models: &[ProviderModel],
    parent_model: Option<&str>,
) -> Result<Catalog> {
    let discovery = definitions.is_some();
    let definitions = definitions.unwrap_or_default();
    let mut counts = BTreeMap::new();
    for role in &definitions {
        *counts.entry(role.name.clone()).or_insert(0usize) += 1;
    }
    let key = key(workspace, provider);
    let mut connection = preferences::open(root)?;
    let transaction = connection.transaction_with_behavior(if change.is_some() {
        rusqlite::TransactionBehavior::Immediate
    } else {
        rusqlite::TransactionBehavior::Deferred
    })?;
    let mut saved: Overrides = preferences::host_get_on(&transaction, &key)?.unwrap_or_default();
    let mut sources = Vec::new();
    let mut requested = change;
    let mut changed = false;
    for role in definitions {
        let identity = serde_json::to_vec(&(&key, &role.name, &role.path))?;
        let id = hex::encode(Sha256::digest(identity));
        let unique = counts[&role.name] == 1;
        let controls = if unique {
            role.controls
        } else {
            AgentControls::default()
        };
        let mut overrides = saved
            .get(&role.name)
            .filter(|entry| unique && entry.source == role.path)
            .cloned()
            .unwrap_or_default();
        if requested.as_ref().is_some_and(|change| change.id == id) {
            let change = requested.take().context("missing agent preference")?;
            ensure!(change.reported && unique, "ambiguous agent definition");
            change.apply(&mut overrides, &role, models, parent_model)?;
            if overrides.enabled.is_none()
                && overrides.model.is_none()
                && overrides.effort.is_none()
            {
                saved.remove(&role.name);
                overrides = AgentOverride::default();
            } else {
                overrides.source = role.path.clone();
                saved.insert(role.name.clone(), overrides.clone());
            }
            changed = true;
        }
        let pending = role.applied.as_ref().unwrap_or(&AgentOverride::default()) != &overrides;
        sources.push(Source {
            id,
            name: role.name,
            description: role.description,
            path: role.path,
            enabled: role.enabled,
            defaults: AgentOverride {
                model: role.model,
                effort: role.effort,
                enabled: role.enabled,
                ..Default::default()
            },
            overrides,
            applied: role.applied,
            pending,
            capabilities: controls,
        });
    }
    ensure!(
        requested.is_none(),
        "agent definition changed during selection"
    );
    if changed {
        preferences::host_set_on(&transaction, &key, &saved)?;
    }
    transaction.commit()?;
    Ok(Catalog {
        capabilities: Discovery { discovery },
        sources,
    })
}

impl Change {
    pub(crate) fn needs_models(&self) -> bool {
        self.value.is_some() && !matches!(self.field, Field::Enabled)
    }

    fn apply(
        self,
        settings: &mut AgentOverride,
        role: &AgentDefinition,
        models: &[ProviderModel],
        parent_model: Option<&str>,
    ) -> Result<()> {
        let validate = self.needs_models();
        let text = |value: serde_json::Value| {
            value
                .as_str()
                .map(str::to_owned)
                .context("expected an agent setting name")
        };
        match self.field {
            Field::Enabled => {
                ensure!(
                    role.controls.enablement,
                    "native agent enablement unavailable"
                );
                settings.enabled = self
                    .value
                    .map(|value| value.as_bool().context("expected an enablement choice"))
                    .transpose()?;
                return Ok(());
            }
            Field::Model | Field::Selection => {
                ensure!(
                    role.controls.model,
                    "native agent model override unavailable"
                );
                if matches!(self.field, Field::Selection) {
                    ensure!(
                        role.controls.effort,
                        "native agent effort override unavailable"
                    );
                    let selection = self
                        .value
                        .map(serde_json::from_value::<Selection>)
                        .transpose()?;
                    (settings.model, settings.effort) = match selection {
                        Some(selection) => (Some(selection.model), selection.effort),
                        None => (None, None),
                    };
                } else {
                    settings.model = self.value.map(text).transpose()?;
                }
                if let (Some(model), Some(allowed)) = (&settings.model, role.controls.model_ids) {
                    ensure!(
                        allowed.contains(&model.as_str()),
                        "model unavailable for this agent"
                    );
                }
            }
            Field::Effort => {
                ensure!(
                    role.controls.effort,
                    "native agent effort override unavailable"
                );
                settings.effort = self.value.map(text).transpose()?;
            }
        }
        if validate {
            let selected = settings
                .model
                .as_deref()
                .or_else(|| role.model.as_deref().filter(|id| *id != "inherit"))
                .or(parent_model)
                .unwrap_or("default");
            let model = ProviderModel::resolve_model(models, selected)
                .context("agent model unavailable in the current provider catalog")?;
            ensure!(
                settings
                    .effort
                    .as_ref()
                    .is_none_or(|effort| model.reasoning.contains(effort)),
                "the selected model does not support this effort"
            );
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn native_role_preferences_follow_the_parent_and_reset_without_a_model_catalog() -> Result<()> {
        let root = tempfile::tempdir()?;
        let role = AgentDefinition {
            name: "cartographer".into(),
            model: Some("inherit".into()),
            controls: AgentControls {
                model: true,
                effort: true,
                ..Default::default()
            },
            ..Default::default()
        };
        let inspect = |change, models: &[ProviderModel]| {
            catalog(
                root.path(),
                "forest",
                "atlas",
                Some(vec![role.clone()]),
                change,
                models,
                Some("pine"),
            )
        };
        let id = inspect(None, &[])?.sources.remove(0).id;
        let edit = |field, value: Option<&str>| {
            Some(Change {
                reported: true,
                id: id.clone(),
                field,
                value: value.map(Into::into),
            })
        };
        let mut cedar = forge_test::model("cedar");
        cedar.is_default = true;
        cedar.reasoning = vec!["low".into()];
        let mut pine = forge_test::model("pine");
        pine.reasoning = vec!["high".into()];
        let models = [cedar, pine];
        inspect(edit(Field::Effort, Some("high")), &models)?;
        assert!(inspect(edit(Field::Model, Some("cedar")), &models).is_err());
        let select = |effort| {
            Some(Change {
                reported: true,
                id: id.clone(),
                field: Field::Selection,
                value: Some(serde_json::json!({ "model": "cedar", "effort": effort })),
            })
        };
        assert!(inspect(select("high"), &models).is_err());
        let previous = inspect(None, &[])?.sources.remove(0).overrides;
        assert_eq!(previous.model, None);
        assert_eq!(previous.effort.as_deref(), Some("high"));
        let saved = inspect(select("low"), &models)?.sources.remove(0).overrides;
        assert_eq!(saved.model.as_deref(), Some("cedar"));
        assert_eq!(saved.effort.as_deref(), Some("low"));
        inspect(edit(Field::Selection, None), &[])?;
        assert!(load(root.path(), "forest", "atlas")?.is_empty());
        inspect(edit(Field::Effort, Some("high")), &models)?;
        inspect(edit(Field::Model, Some("pine")), &models)?;
        let reset = inspect(edit(Field::Effort, None), &[])?;
        assert_eq!(reset.sources[0].overrides.model.as_deref(), Some("pine"));
        assert_eq!(reset.sources[0].overrides.effort, None);
        inspect(edit(Field::Model, None), &[])?;
        assert!(load(root.path(), "forest", "atlas")?.is_empty());
        Ok(())
    }

    #[test]
    fn native_role_preferences_require_one_matching_source_and_reset_independently() -> Result<()> {
        let root = tempfile::tempdir()?;
        let directory = root.path();
        let mut role = AgentDefinition {
            name: "survey".into(),
            path: Some(directory.join("coast.toml")),
            controls: AgentControls {
                enablement: true,
                ..Default::default()
            },
            ..Default::default()
        };
        let inspect =
            |roles, change| catalog(directory, "shore", "atlas", Some(roles), change, &[], None);
        let first = inspect(vec![role.clone()], None)?;
        let change = |value| {
            Some(Change {
                reported: true,
                id: first.sources[0].id.clone(),
                field: Field::Enabled,
                value,
            })
        };
        let disable = || change(Some(false.into()));
        assert!(inspect(vec![role.clone(), role.clone()], disable()).is_err());
        let saved = inspect(vec![role.clone()], disable())?;
        assert!(saved.sources[0].pending);
        assert!(load(directory, "shore", "river")?.is_empty());
        assert!(load(directory, "lake", "atlas")?.is_empty());
        let mut replacement = role.clone();
        replacement.path = Some(directory.join("inland.toml"));
        assert!(inspect(vec![replacement.clone()], disable()).is_err());
        assert_eq!(
            inspect(vec![replacement], None)?.sources[0]
                .overrides
                .enabled,
            None
        );
        role.applied = Some(saved.sources[0].overrides.clone());
        assert!(!inspect(vec![role.clone()], None)?.sources[0].pending);
        assert!(inspect(vec![role], change(None))?.sources[0].pending);
        assert!(load(directory, "shore", "atlas")?.is_empty());
        Ok(())
    }
}
