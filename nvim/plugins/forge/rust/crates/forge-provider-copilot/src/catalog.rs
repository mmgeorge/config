use copilot_sdk::Model;
use copilot_sdk::rpc::Skill;
use copilot_sdk::session_events::SkillSource;
use forge_provider_api::catalog::{ResourceScope, SkillDefinition};
use forge_provider_api::{ProviderContextWindow, ProviderModel};

/// Map native discovery and live skill rows into the shared catalog.
pub(super) fn skill_definition(skill: Skill) -> SkillDefinition {
    SkillDefinition {
        scope: match skill.source {
            SkillSource::Project => Some(ResourceScope::Workspace),
            SkillSource::PersonalCopilot | SkillSource::PersonalAgents => {
                Some(ResourceScope::Global)
            }
            _ => None,
        },
        resource_id: None,
        name: skill.name,
        description: skill.description,
        enabled: skill.enabled,
        user_invocable: skill.user_invocable,
        path: skill.path,
        source: Some(
            match skill.source {
                SkillSource::Project => "project",
                SkillSource::Inherited => "inherited",
                SkillSource::PersonalCopilot => "personal-copilot",
                SkillSource::PersonalAgents => "personal-agents",
                SkillSource::Plugin => "plugin",
                SkillSource::Custom => "custom",
                SkillSource::Builtin => "builtin",
                SkillSource::Sdk => "sdk",
                SkillSource::Mcp => "mcp",
                SkillSource::Unknown => "Unknown",
            }
            .to_owned(),
        ),
        argument_hint: skill.argument_hint,
    }
}

/// Normalize a native model with tier-specific context sizes when available.
pub(crate) fn model_descriptor(model: Model) -> ProviderModel {
    let limits = model.capabilities.limits.as_ref();
    let model_capacity = limits
        .and_then(|limits| limits.max_context_window_tokens)
        .and_then(|limit| u64::try_from(limit).ok())
        .filter(|limit| *limit > 0);
    let token_prices = model
        .billing
        .as_ref()
        .and_then(|billing| billing.token_prices.as_ref());
    let long_context = token_prices.and_then(|prices| prices.long_context.as_ref());
    #[allow(deprecated)] // Copilot used contextMax for the same prompt budget.
    let default_capacity = token_prices.and_then(|prices| {
        let prompt_tokens = prices.max_prompt_tokens;
        tier_limit(prompt_tokens)
    });
    let mut context_window = vec![ProviderContextWindow {
        id: "default".into(),
        token_limit: if long_context.is_none() {
            default_capacity.or(model_capacity)
        } else {
            default_capacity
        },
    }];
    if let Some(long_context) = long_context {
        #[allow(deprecated)]
        let prompt_tokens = long_context.max_prompt_tokens;
        context_window.push(ProviderContextWindow {
            id: "long_context".into(),
            token_limit: tier_limit(prompt_tokens),
        });
    }
    let vision = model
        .capabilities
        .supports
        .as_ref()
        .and_then(|supports| supports.vision)
        .unwrap_or_else(|| {
            model
                .capabilities
                .limits
                .as_ref()
                .is_some_and(|limit| limit.vision.is_some())
        });
    ProviderModel {
        service_tiers: vec![forge_provider_api::ServiceTier::Standard],
        is_default: model.id == "auto",
        label: Some(model.name).filter(|name| !name.trim().is_empty()),
        id: model.id,
        reasoning: ordered_efforts(model.supported_reasoning_efforts.unwrap_or_default()),
        default_reasoning: model.default_reasoning_effort,
        selected_reasoning: None,
        context_window,
        default_context_window: Some("default".into()),
        selected_context_window: None,
        vision,
        description: None,
    }
}

/// Get the context limit advertised for this tier.
fn tier_limit(prompt_tokens: Option<i64>) -> Option<u64> {
    u64::try_from(prompt_tokens?)
        .ok()
        .filter(|limit| *limit > 0)
}

/// Order this provider's native effort vocabulary before publishing its model catalog.
fn ordered_efforts(mut choices: Vec<String>) -> Vec<String> {
    let order = [
        "none", "minimal", "low", "medium", "high", "xhigh", "max", "ultra",
    ];
    choices.sort_by_key(|value| {
        order
            .iter()
            .position(|item| *item == value)
            .unwrap_or(order.len())
    });
    choices
}

/// Order native catalog families without requiring the picker to parse provider identifiers.
pub(crate) fn order_models(models: &mut [ProviderModel]) {
    fn rank(id: &str) -> (u8, std::cmp::Reverse<Vec<u64>>, u8) {
        if id == "auto" {
            return (0, std::cmp::Reverse(vec![]), 0);
        }
        let normalized = id.to_ascii_lowercase();
        let id = normalized.as_str();
        let (family, version, variant) = if let Some(rest) = id.strip_prefix("claude-") {
            match rest.split_once('-') {
                Some((kind, version)) if ["opus", "sonnet", "haiku"].contains(&kind) => (
                    1,
                    version,
                    match kind {
                        "opus" => 0,
                        "sonnet" => 1,
                        "haiku" => 2,
                        _ => unreachable!(),
                    },
                ),
                _ => return (4, std::cmp::Reverse(vec![]), 0),
            }
        } else if let Some(version) = id.strip_prefix("gpt-") {
            (2, version, 0)
        } else if let Some(version) = id.strip_prefix("gemini-") {
            (3, version, 0)
        } else {
            return (4, std::cmp::Reverse(vec![]), 0);
        };
        if !version.starts_with(|c: char| c.is_ascii_digit()) {
            return (4, std::cmp::Reverse(vec![]), 0);
        }
        let version = version
            .split(|c: char| !c.is_ascii_digit())
            .take_while(|s| !s.is_empty())
            .filter_map(|s| s.parse().ok())
            .collect();
        (family, std::cmp::Reverse(version), variant)
    }
    models.sort_by(|a, b| {
        let left = rank(&a.id);
        let right = rank(&b.id);
        left.cmp(&right).then_with(|| {
            if left.0 == 4 {
                std::cmp::Ordering::Equal
            } else {
                a.id.cmp(&b.id)
            }
        })
    });
}
