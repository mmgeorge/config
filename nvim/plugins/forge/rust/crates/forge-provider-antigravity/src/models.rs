//! Decode ACP model families and reasoning controls.

#[cfg(test)]
use crate::events as wire;
use crate::events::{Catalog, Choice, ConfigOption};
use forge_provider_api::ProviderModel;

/// Decode selectable model IDs and the reasoning levels offered for each model.
///
/// Use the configurable families as model IDs. The opening snapshot supplies reasoning levels for
/// inactive families, while the live effort control describes the active family.
pub(super) fn decode_model_catalog(catalog: &Catalog, vision: bool) -> Vec<ProviderModel> {
    let variants = &catalog.models.available_models;
    let families = find_option(catalog, "model").and_then(|option| option.options.as_ref());
    let current_model = current_model_id(catalog);
    let effort = effort_option(catalog);
    let selected_effort = effort.and_then(|option| option.current_value.as_deref());
    let current_efforts: Vec<&str> = effort
        .and_then(|option| option.options.as_ref())
        .into_iter()
        .flatten()
        .filter_map(|option| option.value.as_deref())
        .collect();
    let non_empty = |value: &Option<String>| {
        value
            .as_deref()
            .filter(|text| !text.trim().is_empty())
            .map(str::to_owned)
    };
    families
        .unwrap_or(variants)
        .iter()
        .filter_map(|model| {
            let id = model.model_id.as_deref().or(model.value.as_deref())?;
            let mut efforts = match families {
                Some(families) if Some(id) != current_model => variants
                    .iter()
                    .filter_map(|variant| variant.model_id.as_deref())
                    .filter(|variant| model_family(variant, families) == Some(id))
                    .filter_map(|variant| variant_effort(variant, id))
                    .collect(),
                _ => current_efforts.clone(),
            };
            efforts.sort_by_key(|effort| {
                let rank = match *effort {
                    "low" => 0,
                    "medium" => 1,
                    "high" => 2,
                    "xhigh" => 3,
                    _ => 4,
                };
                (rank, *effort)
            });
            efforts.dedup();
            let default_reasoning = selected_effort
                .filter(|effort| current_model == Some(id) && efforts.contains(effort));
            Some(ProviderModel {
                service_tiers: vec![forge_provider_api::ServiceTier::Standard],
                id: id.into(),
                label: non_empty(&model.name),
                reasoning: efforts.into_iter().map(str::to_owned).collect(),
                default_reasoning: default_reasoning.map(str::to_owned),
                selected_reasoning: None,
                context_window: Vec::new(),
                default_context_window: None,
                selected_context_window: None,
                vision,
                description: non_empty(&model.description),
                is_default: current_model == Some(id),
            })
        })
        .collect()
}

/// Check whether any available model accepts a reasoning effort.
pub(super) fn supports_effort(catalog: &Catalog) -> bool {
    decode_model_catalog(catalog, false)
        .iter()
        .any(|model| !model.reasoning.is_empty())
}

/// Get the selected model from the current configuration or the model snapshot.
pub(super) fn current_model_id(catalog: &Catalog) -> Option<&str> {
    find_option(catalog, "model")
        .and_then(|option| option.current_value.as_deref())
        .or(catalog.models.current_model_id.as_deref())
}

/// Get the advertised family that owns a concrete model identifier.
fn model_family<'catalog>(id: &str, families: &'catalog [Choice]) -> Option<&'catalog str> {
    families
        .iter()
        .filter_map(|family| family.value.as_deref())
        .filter(|family| id == *family || variant_effort(id, family).is_some())
        .max_by_key(|family| family.len())
}

/// Get the level encoded by a concrete model identifier.
fn variant_effort<'catalog>(id: &'catalog str, family: &str) -> Option<&'catalog str> {
    id.strip_prefix(family)?.strip_prefix('-')
}

/// Get the native config control for a category or identifier.
pub(super) fn find_option<'catalog>(
    catalog: &'catalog Catalog,
    category: &str,
) -> Option<&'catalog ConfigOption> {
    catalog
        .config_options
        .iter()
        .find(|option| option.category.as_deref() == Some(category) || option.id == category)
}

/// Get the current model's native effort control when the CLI publishes one.
pub(super) fn effort_option(catalog: &Catalog) -> Option<&ConfigOption> {
    find_option(catalog, "thought_level").or_else(|| find_option(catalog, "effort"))
}

/// Read the select value for the exact configuration control that was written.
pub(super) fn option_selection<'catalog>(
    catalog: &'catalog Catalog,
    id: &str,
) -> Option<&'catalog str> {
    catalog
        .config_options
        .iter()
        .find(|option| option.id == id && option.kind.as_deref() == Some("select"))?
        .current_value
        .as_deref()
}

/// Advertise a model family control independently of its concrete native variants.
#[cfg(test)]
pub(super) fn family_catalog(variants: &[&str], families: &[&str], levels: &[&str]) -> Catalog {
    let control = |id: &str, values: &[&str]| ConfigOption {
        id: id.into(),
        current_value: Some(values[0].into()),
        options: Some(
            values
                .iter()
                .map(|value| Choice {
                    value: Some((*value).into()),
                    ..Default::default()
                })
                .collect(),
        ),
        ..Default::default()
    };
    Catalog {
        models: wire::Models {
            current_model_id: Some(variants[0].into()),
            available_models: variants
                .iter()
                .map(|variant| Choice {
                    model_id: Some((*variant).into()),
                    ..Default::default()
                })
                .collect(),
        },
        config_options: vec![control("model", families), control("thought_level", levels)],
        ..Default::default()
    }
}
