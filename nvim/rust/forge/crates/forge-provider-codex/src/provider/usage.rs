//! Read and normalize account quota and session usage for the selected workspace.

use super::CodexProvider;
use super::open::initialize_connection;
use crate::error::{combine_primary, failure};
use crate::transport::requests;
use crate::transport::rpc::{MethodReply, NativeRpc};
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_api::usage::{
    EarnedResets, ProviderUsage, SessionUsageAmount, SessionUsageUnit, UsageBalance,
    UsageGroup, UsageSource, UsageStatus, UsageWindow,
};
use forge_provider_runtime::error::now_ms;
use serde::Deserialize;
use std::sync::Arc;

impl CodexProvider {
    /// Read quota against the native thread's current owner and reject a replacement during the read.
    pub(super) async fn read_codex_usage(
        &self,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        let session = self.binding(binding).await?;
        let (rpc, runtime, thread, model_provider) = {
            let _admission = session.admission.lock().await;
            crate::operation::check()?;
            session.check_input_admission(operation)?;
            (
                session.rpc.lock().await.shared(),
                session.runtime.lock().await.clone(),
                session.history_id(),
                session.native_model_provider.lock().await.clone(),
            )
        };
        // A legacy parameter rejection may lack a request ID. Keep it away from turn waiters.
        let Some(connection) = runtime
            .connect_for_usage(&rpc)
            .await
            .map_err(|source| {
                failure(operation, ProviderFailureKind::Transport).with_source(source)
            })?
        else {
            return Ok(None);
        };
        let inspection = NativeRpc::new(connection);
        // Keep the optional estimate from consuming the budget for quota and socket collection.
        let estimate_budget = crate::operation::current()
            .and_then(|native| native.context.remaining())
            .map(|remaining| remaining / 2);
        let usage = async {
            let native = initialize_connection(&inspection, &self.command, operation).await?;
            read_codex_quota(
                &inspection,
                thread.as_str(),
                model_provider.as_deref(),
                &session.workspace,
                native.version(),
            )
            .await
        };
        let estimate = async {
            let Some(connection) = runtime.connect_for_usage(&rpc).await.ok().flatten() else {
                return Ok(Vec::new());
            };
            #[derive(Deserialize)]
            #[serde(rename_all = "camelCase")]
            struct UsageReply {
                thread_usage: CodexThreadUsage,
            }
            let estimate_rpc = NativeRpc::new(connection);
            let read = async {
                initialize_connection(&estimate_rpc, &self.command, operation).await?;
                estimate_rpc
                    .method_request::<UsageReply>(
                        "account/usage/read",
                        requests::Thread {
                            thread_id: thread.as_str(),
                        },
                        operation,
                    )
                    .await
            };
            let reply = match estimate_budget {
                Some(budget) => match tokio::time::timeout(budget, read).await {
                    Ok(result) => result.map(Some),
                    Err(_) => Ok(None),
                },
                None => read.await.map(Some),
            };
            let cleanup = estimate_rpc.close().await;
            let amounts = match &reply {
                Ok(Some(MethodReply::Answered(Ok(reply)))) => decode_codex_session_usage(
                    Some(&reply.thread_usage),
                    thread.as_str(),
                    now_ms() / 1000,
                ),
                Ok(_) | Err(_) => Vec::new(),
            };
            match cleanup {
                Ok(()) => Ok(amounts),
                Err(cleanup) => Err(match reply {
                    Err(read) => combine_primary(read, cleanup),
                    Ok(_) => cleanup,
                }),
            }
        };
        // Legacy rejections can arrive without an ID, so quota and estimates use separate sockets.
        let (usage, amounts) = tokio::join!(usage, estimate);
        let cleanup = inspection.close().await;
        let mut errors = Vec::new();
        let mut reading = match usage {
            Ok(reading) => Some(reading),
            Err(error) => {
                errors.push(error);
                None
            }
        };
        let amounts = match amounts {
            Ok(amounts) => amounts,
            Err(error) => {
                errors.push(error);
                Vec::new()
            }
        };
        if let Err(error) = cleanup {
            errors.push(error);
        }
        if !errors.is_empty() {
            return Err(crate::error::combine_errors(errors)
                .expect_err("usage failures were collected"));
        }
        let mut reading = reading.take().flatten();
        let _admission = session.admission.lock().await;
        crate::operation::check()?;
        session.check_input_admission(operation)?;
        if session.history_id() != thread || !Arc::ptr_eq(&rpc, &session.rpc.lock().await.shared())
        {
            return Ok(None);
        }
        if !runtime
            .owns_connection(&rpc)
            .await
            .map_err(|source| {
                failure(operation, ProviderFailureKind::Transport).with_source(source)
            })?
        {
            return Ok(None);
        }
        if !amounts.is_empty() {
            let observed_at = amounts.first().and_then(|amount| amount.observed_at);
            let reading = reading.get_or_insert_with(|| ProviderUsage {
                source: UsageSource::Queried,
                observed_at,
                ..ProviderUsage::default()
            });
            reading.observed_at = reading.observed_at.max(observed_at);
            reading.session_usage = amounts;
        }
        Ok(reading)
    }
}

async fn read_codex_quota(
    rpc: &NativeRpc,
    thread: &str,
    model_provider: Option<&str>,
    workspace: &str,
    version: &semver::Version,
) -> Result<Option<ProviderUsage>, ProviderError> {
    let operation = ProviderOperation::UsageRead;
    let method = "account/rateLimits/read";
    let known_legacy = version <= &semver::Version::new(0, 174, 0);
    let account_scope =
        model_provider == Some("openai") && same_codex_account(rpc, workspace).await?;
    if known_legacy && !account_scope {
        return Ok(None);
    }
    if !known_legacy && !account_scope {
        // Old parsers can silently ignore threadId. Require proof that the selector is parsed
        // before trusting limits on a thread whose account differs from the server default.
        let probe = rpc
            .method_request::<serde::de::IgnoredAny>(
                method,
                requests::Thread {
                    thread_id: "invalid",
                },
                operation,
            )
            .await?;
        if !matches!(probe, MethodReply::InvalidUsageThread) {
            return Ok(None);
        }
    }
    let params = (!known_legacy).then_some(requests::Thread { thread_id: thread });
    let mut reply = rpc.method_request(method, params, operation).await?;
    if !known_legacy && account_scope && matches!(reply, MethodReply::LegacyUsageParameters) {
        reply = rpc.method_request(method, (), operation).await?;
    }
    match reply {
        MethodReply::Answered(reply) => reply
            .map(decode_codex_usage)
            .map_err(|source| {
                failure(ProviderOperation::UsageRead, ProviderFailureKind::Protocol)
                    .with_source(source)
            }),
        MethodReply::UnknownMethod | MethodReply::UsageUnavailable => Ok(None),
        MethodReply::LegacyUsageParameters | MethodReply::InvalidUsageThread => {
            Err(failure(operation, ProviderFailureKind::Protocol))
        }
    }
}

async fn same_codex_account(rpc: &NativeRpc, workspace: &str) -> Result<bool, ProviderError> {
    let operation = ProviderOperation::UsageRead;
    let defaults = rpc
        .request::<AccountScope>("config/read", requests::Empty {}, operation)
        .await?;
    let project = rpc
        .request::<AccountScope>(
            "config/read",
            requests::ReadConfig {
                cwd: workspace,
                include_layers: None,
            },
            operation,
        )
        .await?;
    let (Ok(defaults), Ok(project)) = (defaults, project) else {
        return Ok(false);
    };
    Ok(codex_account_scope_matches(&defaults, &project))
}

#[derive(Deserialize)]
struct AccountScope {
    config: AccountConfig,
}

#[derive(Deserialize)]
struct AccountConfig {
    // Missing provider metadata cannot establish that Codex selected the default account.
    #[serde(deserialize_with = "Option::deserialize")]
    model_provider: Option<String>,
    openai_base_url: Option<serde::de::IgnoredAny>,
    chatgpt_base_url: Option<String>,
    model_providers: Option<ModelProviders>,
    #[serde(default)]
    forced_chatgpt_workspace_id: WorkspaceScope,
}

#[derive(Default, Deserialize, PartialEq)]
#[serde(untagged)]
enum WorkspaceScope {
    #[default]
    #[serde(skip)]
    Unspecified,
    Cleared(()),
    Selected(String),
}

#[derive(Deserialize)]
struct ModelProviders {
    openai: Option<serde::de::IgnoredAny>,
}

fn codex_account_scope_matches(defaults: &AccountScope, project: &AccountScope) -> bool {
    [&defaults.config, &project.config]
        .into_iter()
        .all(|config| {
            matches!(config.model_provider.as_deref(), None | Some("openai"))
                && config.openai_base_url.is_none()
                && matches!(
                    config.chatgpt_base_url.as_deref(),
                    None | Some(
                        "https://chatgpt.com/backend-api" | "https://chatgpt.com/backend-api/"
                    )
                )
                && config
                    .model_providers
                    .as_ref()
                    .is_none_or(|providers| providers.openai.is_none())
        })
        && defaults.config.forced_chatgpt_workspace_id == project.config.forced_chatgpt_workspace_id
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexQuotaReply {
    ordinary_usage_allowed: Option<bool>,
    rate_limits: Option<CodexQuota>,
    rate_limits_by_limit_id: Option<std::collections::BTreeMap<String, CodexQuota>>,
    rate_limit_reset_credits: Option<CodexResetCredits>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexQuota {
    limit_id: Option<String>,
    limit_name: Option<String>,
    primary: Option<CodexWindow>,
    secondary: Option<CodexWindow>,
    credits: Option<CodexCredits>,
    individual_limit: Option<CodexSpendCap>,
    spend_control_reached: Option<bool>,
    plan_type: Option<String>,
    rate_limit_reached_type: Option<CodexReachedLimit>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum CodexReachedLimit {
    RateLimitReached,
    WorkspaceOwnerCreditsDepleted,
    WorkspaceMemberCreditsDepleted,
    WorkspaceOwnerUsageLimitReached,
    WorkspaceMemberUsageLimitReached,
    #[serde(other)]
    Unknown,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexWindow {
    used_percent: Option<f64>,
    window_duration_mins: Option<u64>,
    resets_at: Option<i64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexCredits {
    has_credits: Option<bool>,
    unlimited: Option<bool>,
    balance: Option<String>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexSpendCap {
    unit: Option<CodexSpendUnit>,
    limit: Option<String>,
    used: Option<String>,
    remaining_percent: Option<f64>,
    resets_at: Option<i64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "snake_case")]
enum CodexSpendUnit {
    Credit,
    Usd,
    #[serde(other)]
    Unknown,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexResetCredits {
    available_count: u64,
    credits: Option<Vec<CodexResetCredit>>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexResetCredit {
    status: Option<CodexResetStatus>,
    expires_at: Option<i64>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
enum CodexResetStatus {
    Available,
    #[serde(other)]
    Other,
}

fn decode_codex_usage(reply: CodexQuotaReply) -> Option<ProviderUsage> {
    let observed_at = now_ms() / 1000;
    let primary_id = reply
        .rate_limits
        .as_ref()
        .and_then(|row| row.limit_id.as_deref());
    let mut buckets = reply.rate_limits_by_limit_id.unwrap_or_default();
    let mut plan = reply
        .rate_limits
        .as_ref()
        .and_then(|row| row.plan_type.clone());
    let primary_id = primary_id.unwrap_or("codex").to_owned();
    if buckets.is_empty()
        && let Some(legacy) = reply.rate_limits
    {
        buckets.insert(primary_id.clone(), legacy);
    }
    let mut groups = Vec::new();
    if let Some(primary) = buckets.remove(&primary_id) {
        plan = primary.plan_type.clone().or(plan);
        if let Some(group) = codex_quota_group(primary, reply.ordinary_usage_allowed, observed_at) {
            groups.push(group);
        }
    }
    for (id, mut bucket) in buckets {
        if bucket.limit_name.is_none() {
            bucket.limit_name = Some(id);
        }
        if plan.is_none() {
            plan.clone_from(&bucket.plan_type);
        }
        if let Some(group) = codex_quota_group(bucket, None, observed_at) {
            groups.push(group);
        }
    }
    let earned_resets = reply.rate_limit_reset_credits.map(|summary| EarnedResets {
        available_count: summary.available_count,
        expiries: summary.credits.map(|credits| {
            credits
                .into_iter()
                .filter(|credit| matches!(credit.status, Some(CodexResetStatus::Available)))
                .map(|credit| credit.expires_at.filter(|expiry| *expiry > 0))
                .collect()
        }),
    });
    if groups.is_empty() && earned_resets.is_none() && plan.is_none() {
        return None;
    }
    Some(ProviderUsage {
        plan: plan
            .as_deref()
            .filter(|plan| !plan.is_empty())
            .map(codex_plan_name),
        session_usage: Vec::new(),
        source: UsageSource::Queried,
        observed_at: Some(observed_at),
        groups,
        earned_resets,
    })
}

fn codex_plan_name(plan: &str) -> String {
    let title = plan
        .split('_')
        .map(|word| {
            let mut characters = word.chars();
            let mut title = characters
                .next()
                .unwrap_or_default()
                .to_uppercase()
                .to_string();
            title.push_str(characters.as_str());
            title
        })
        .collect::<Vec<_>>()
        .join(" ");
    format!("ChatGPT {title}")
}

fn codex_quota_group(
    quota: CodexQuota,
    ordinary_usage_allowed: Option<bool>,
    observed_at: i64,
) -> Option<UsageGroup> {
    let mut windows = Vec::new();
    for (id, window) in [("primary", quota.primary), ("secondary", quota.secondary)] {
        if let Some(window) = window {
            let remaining_fraction = codex_percentage(window.used_percent).map(|used| 1.0 - used);
            let status = match (ordinary_usage_allowed, remaining_fraction) {
                (Some(true), Some(remaining)) if remaining > 0.0 => Some(UsageStatus::Available),
                (Some(false), Some(remaining))
                    if remaining == 0.0
                        && matches!(
                            quota.rate_limit_reached_type,
                            Some(CodexReachedLimit::RateLimitReached)
                        ) =>
                {
                    Some(UsageStatus::Exhausted)
                }
                _ => None,
            };
            let duration = window.window_duration_mins.filter(|minutes| *minutes > 0);
            let label = match duration {
                Some(10_080) => "Weekly".to_owned(),
                Some(1_440) => "Daily".to_owned(),
                Some(minutes) if minutes % 60 == 0 => format!("{}h", minutes / 60),
                Some(minutes) => format!("{minutes}m"),
                None if id == "primary" => "Primary".to_owned(),
                None => "Secondary".to_owned(),
            };
            windows.push(UsageWindow {
                id: id.to_owned(),
                label,
                duration_minutes: duration,
                remaining_fraction,
                balance: None,
                status,
                resets_at: window.resets_at.filter(|reset| *reset > 0),
                reset_estimated: false,
                observed_at: Some(observed_at),
                additional_usage: None,
            });
        }
    }
    if let Some(credits) = quota.credits {
        let status = match (
            credits.unlimited,
            credits.has_credits,
            &quota.rate_limit_reached_type,
        ) {
            (Some(true), _, _) => Some(UsageStatus::Unlimited),
            (_, Some(true), _) => Some(UsageStatus::Available),
            (
                _,
                _,
                Some(
                    CodexReachedLimit::WorkspaceOwnerCreditsDepleted
                    | CodexReachedLimit::WorkspaceMemberCreditsDepleted,
                ),
            ) => Some(UsageStatus::Exhausted),
            (_, Some(false), _) => Some(UsageStatus::Exhausted),
            _ => None,
        };
        windows.push(UsageWindow {
            id: "credits".to_owned(),
            label: "Credits".to_owned(),
            duration_minutes: None,
            remaining_fraction: None,
            balance: Some(UsageBalance {
                remaining: credits.balance,
                allowance: None,
                used: None,
                unit: "credits".to_owned(),
            }),
            status,
            resets_at: None,
            reset_estimated: false,
            observed_at: Some(observed_at),
            additional_usage: None,
        });
    }
    if let Some(cap) = quota.individual_limit {
        let unlimited = cap.limit.as_deref() == Some("unlimited");
        let status = if unlimited {
            Some(UsageStatus::Unlimited)
        } else if matches!(
            quota.rate_limit_reached_type,
            Some(
                CodexReachedLimit::WorkspaceOwnerUsageLimitReached
                    | CodexReachedLimit::WorkspaceMemberUsageLimitReached
            )
        ) {
            Some(UsageStatus::Exhausted)
        } else {
            quota.spend_control_reached.map(|reached| {
                if reached {
                    UsageStatus::Exhausted
                } else {
                    UsageStatus::Available
                }
            })
        };
        let unit = match cap.unit {
            Some(CodexSpendUnit::Usd) => Some("USD"),
            Some(CodexSpendUnit::Credit) | None => Some("credits"),
            Some(CodexSpendUnit::Unknown) => None,
        };
        windows.push(UsageWindow {
            id: "spend_cap".to_owned(),
            label: "Spend cap".to_owned(),
            duration_minutes: None,
            remaining_fraction: if unlimited {
                None
            } else {
                codex_percentage(cap.remaining_percent)
            },
            balance: unit.map(|unit| UsageBalance {
                remaining: None,
                allowance: cap.limit.filter(|_| !unlimited),
                used: cap.used,
                unit: unit.to_owned(),
            }),
            status,
            resets_at: cap.resets_at.filter(|reset| *reset > 0),
            reset_estimated: false,
            observed_at: Some(observed_at),
            additional_usage: None,
        });
    }
    (!windows.is_empty()).then_some(UsageGroup {
        label: quota.limit_name,
        active: false,
        windows,
    })
}

fn codex_percentage(percent: Option<f64>) -> Option<f64> {
    percent
        .filter(|percent| (0.0..=100.0).contains(percent))
        .map(|percent| percent / 100.0)
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct CodexThreadUsage {
    thread_id: String,
    estimated_usage_credits_micros: Option<u64>,
    estimated_usage_usd_micros: Option<u64>,
    native_usage_usd_micros: Option<u64>,
}

fn decode_codex_session_usage(
    reply: Option<&CodexThreadUsage>,
    thread_id: &str,
    observed_at: i64,
) -> Vec<SessionUsageAmount> {
    let Some(usage) = reply.filter(|usage| usage.thread_id == thread_id) else {
        return Vec::new();
    };
    [
        (
            usage.estimated_usage_credits_micros,
            SessionUsageUnit::Credits,
            true,
        ),
        (
            usage.estimated_usage_usd_micros,
            SessionUsageUnit::Usd,
            true,
        ),
        (usage.native_usage_usd_micros, SessionUsageUnit::Usd, false),
    ]
    .into_iter()
    .filter_map(|(micros, unit, estimated)| {
        let micros = micros?;
        let whole = micros / 1_000_000;
        let fractional = micros % 1_000_000;
        let amount = format!("{whole}.{fractional:06}")
            .trim_end_matches('0')
            .trim_end_matches('.')
            .to_owned();
        Some(SessionUsageAmount {
            amount,
            unit,
            estimated,
            observed_at: Some(observed_at),
        })
    })
    .collect()
}

#[cfg(test)]
mod quota_tests {
    use super::*;

    #[test]
    fn usage_accepts_codex_default_chatgpt_endpoint_for_account_scope() {
        let account = |model_provider: Option<&str>,
                       chatgpt_base_url: Option<&str>,
                       workspace: Option<&str>| AccountScope {
            config: AccountConfig {
                model_provider: model_provider.map(str::to_owned),
                chatgpt_base_url: chatgpt_base_url.map(str::to_owned),
                forced_chatgpt_workspace_id: workspace
                    .map(|id| WorkspaceScope::Selected(id.to_owned()))
                    .unwrap_or_default(),
                openai_base_url: None,
                model_providers: None,
            },
        };
        let defaults = account(None, None, None);
        let project = account(
            Some("openai"),
            Some("https://chatgpt.com/backend-api/"),
            None,
        );
        let proxy = account(
            Some("openai"),
            Some("https://proxy.example/backend-api/"),
            None,
        );
        let foreign = account(
            Some("openai"),
            Some("https://chatgpt.com/backend-api"),
            Some("different"),
        );
        assert!(codex_account_scope_matches(&defaults, &project));
        assert!(!codex_account_scope_matches(&defaults, &proxy));
        assert!(!codex_account_scope_matches(&defaults, &foreign));
    }

    fn limits() -> CodexQuota {
        CodexQuota {
            limit_id: Some("codex".into()),
            limit_name: None,
            primary: Some(CodexWindow {
                used_percent: Some(20.0),
                window_duration_mins: Some(300),
                resets_at: Some(1_800_000_000),
            }),
            secondary: Some(CodexWindow {
                used_percent: Some(35.0),
                window_duration_mins: Some(10080),
                resets_at: None,
            }),
            credits: Some(CodexCredits {
                has_credits: Some(true),
                unlimited: Some(false),
                balance: Some("8.25".into()),
            }),
            individual_limit: None,
            spend_control_reached: None,
            plan_type: Some("pro".into()),
            rate_limit_reached_type: None,
        }
    }

    fn legacy() -> CodexQuotaReply {
        CodexQuotaReply {
            ordinary_usage_allowed: None,
            rate_limits: Some(limits()),
            rate_limits_by_limit_id: None,
            rate_limit_reset_credits: None,
        }
    }

    #[test]
    fn usage_groups_codex_resets_without_counting_legacy_buckets() {
        let gateway = CodexQuota {
            limit_id: None,
            limit_name: Some("Gateway".into()),
            primary: None,
            secondary: None,
            credits: None,
            individual_limit: Some(CodexSpendCap {
                unit: Some(CodexSpendUnit::Usd),
                limit: Some("20".into()),
                used: Some("4.25".into()),
                remaining_percent: Some(79.0),
                resets_at: None,
            }),
            spend_control_reached: Some(false),
            plan_type: None,
            rate_limit_reached_type: None,
        };
        let mut reply = legacy();
        reply.ordinary_usage_allowed = Some(true);
        reply.rate_limits_by_limit_id = Some(std::collections::BTreeMap::from([
            ("codex".into(), limits()),
            ("gateway".into(), gateway),
        ]));
        let usage = decode_codex_usage(reply).unwrap();
        assert_eq!(usage.plan.as_deref(), Some("ChatGPT Pro"));
        assert_eq!(usage.source, UsageSource::Queried);
        assert_eq!(usage.groups.len(), 2);
        let [primary, secondary, credits] = usage.groups[0].windows.as_slice() else {
            panic!("expected two rolling windows and a credit balance");
        };
        assert_eq!(primary.label, "5h");
        assert_eq!(primary.duration_minutes, Some(300));
        assert_eq!(primary.remaining_fraction, Some(0.8));
        assert_eq!(primary.status, Some(UsageStatus::Available));
        assert_eq!(primary.resets_at, Some(1_800_000_000));
        assert_eq!(secondary.duration_minutes, Some(10_080));
        assert_eq!(secondary.label, "Weekly");
        assert_eq!(
            credits.balance.as_ref().unwrap().remaining.as_deref(),
            Some("8.25")
        );
        let cap = &usage.groups[1].windows[0];
        assert_eq!(cap.balance.as_ref().unwrap().unit, "USD");
        assert_eq!(cap.balance.as_ref().unwrap().used.as_deref(), Some("4.25"));
    }

    #[test]
    fn reset_expiries_include_only_available_credits() {
        let mut reply = legacy();
        let credit = |status, expires_at| CodexResetCredit {
            status: Some(status),
            expires_at,
        };
        reply.rate_limit_reset_credits = Some(CodexResetCredits {
            available_count: 4,
            credits: Some(vec![
                credit(CodexResetStatus::Available, Some(1_800_100_000)),
                credit(CodexResetStatus::Available, None),
                credit(CodexResetStatus::Other, Some(1_800_200_000)),
                credit(CodexResetStatus::Other, Some(1_800_300_000)),
            ]),
        });
        let usage = decode_codex_usage(reply).unwrap();
        assert_eq!(
            usage.earned_resets,
            Some(EarnedResets {
                available_count: 4,
                expiries: Some(vec![Some(1_800_100_000), None]),
            })
        );
    }

    #[test]
    fn legacy_usage_keeps_rolling_windows_and_balance() {
        let legacy = decode_codex_usage(legacy()).unwrap();
        assert_eq!(legacy.groups.len(), 1);
        assert_eq!(legacy.groups[0].windows.len(), 3);
    }

    #[test]
    fn usage_accepts_only_exact_codex_thread_estimates() {
        let reply = CodexThreadUsage {
            thread_id: "active".into(),
            estimated_usage_credits_micros: Some(1_234_567),
            estimated_usage_usd_micros: Some(42),
            native_usage_usd_micros: Some(0),
        };
        let amounts = decode_codex_session_usage(Some(&reply), "active", 5);
        assert_eq!(
            amounts,
            vec![
                SessionUsageAmount {
                    amount: "1.234567".to_owned(),
                    unit: SessionUsageUnit::Credits,
                    estimated: true,
                    observed_at: Some(5),
                },
                SessionUsageAmount {
                    amount: "0.000042".to_owned(),
                    unit: SessionUsageUnit::Usd,
                    estimated: true,
                    observed_at: Some(5),
                },
                SessionUsageAmount {
                    amount: "0".to_owned(),
                    unit: SessionUsageUnit::Usd,
                    estimated: false,
                    observed_at: Some(5),
                },
            ]
        );
        assert!(decode_codex_session_usage(Some(&reply), "foreign", 5).is_empty());
        assert!(decode_codex_session_usage(None, "active", 5).is_empty());
    }
}
