use copilot_sdk::rpc::{
    AccountGetQuotaResult, AuthInfoType, SessionQuotaPlanTier,
    SessionQuotaProjection as QuotaSnapshot,
};
use copilot_sdk::session::Session;
use copilot_sdk::session_events::{
    AiCreditsStatus, ModelProviderKind, ProviderQuotaAccessState, ProviderQuotaAcquisitionStatus,
    ProviderQuotaBudgetMetadata, ProviderQuotaCapacityState, ProviderQuotaObservationKind,
    ProviderQuotaQuantityKind, ProviderQuotaUnit, UsageGetMetricsResult,
};
use forge_provider_api::ProviderError;
use forge_provider_api::usage::{
    AdditionalUsage, CreditSubtotal, NativeUsageBreakdown, ProviderUsage, SessionUsageAmount,
    SessionUsageUnit, UsageBalance, UsageGroup, UsageSource, UsageStatus, UsageWindow,
};
use forge_provider_runtime::error::now_ms;
use forge_provider_runtime::running_operation;
use std::collections::BTreeMap;

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct AccountIdentity {
    #[serde(rename = "type")]
    kind: AuthInfoType,
    host: String,
    login: String,
    registration_id: Option<String>,
    env_var: Option<String>,
}

/// Normalize optional billing fields without converting missing amounts to zero.
pub(super) fn breakdown(metrics: UsageGetMetricsResult) -> NativeUsageBreakdown {
    fn credits(amount: Option<f64>, status: Option<AiCreditsStatus>) -> CreditSubtotal {
        let amount = amount
            .filter(|amount| amount.is_finite() && *amount >= 0.0)
            .filter(|amount| {
                matches!(
                    status,
                    Some(AiCreditsStatus::Complete | AiCreditsStatus::Partial)
                ) || (status.is_none() && *amount > 0.0)
            })
            .map(|amount| amount / 1e9);
        CreditSubtotal {
            amount,
            complete: amount.is_some() && status == Some(AiCreditsStatus::Complete),
        }
    }
    let cache_writes = (!metrics.model_metrics.is_empty())
        .then(|| {
            metrics
                .model_metrics
                .values()
                .try_fold(0_u64, |total, model| {
                    total.checked_add(u64::try_from(model.usage.cache_write_tokens).ok()?)
                })
        })
        .flatten();
    NativeUsageBreakdown {
        credits: credits(metrics.total_nano_aiu, metrics.ai_credits_status),
        models: metrics
            .model_metrics
            .into_iter()
            .map(|(model, metric)| {
                (
                    model,
                    credits(metric.total_nano_aiu, metric.ai_credits_status),
                )
            })
            .collect(),
        cache_writes,
        token_credits: None,
    }
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct BillingCategory {
    token_type: String,
    token_count: u64,
    batch_size: std::num::NonZeroU64,
    cost_per_batch: u64,
}

/// Read only billing events, and accept category costs only when they reconcile to the receipt.
pub(super) async fn token_credits(
    client: &copilot_sdk::Client,
    session_id: &str,
) -> Result<Option<[f64; 2]>, ProviderError> {
    use copilot_sdk::rpc::EventsReadResult;
    use forge_provider_api::{ProviderErrorKind, ProviderOperation};
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct ReadEvents<'a> {
        session_id: &'a str,
        types: [&'static str; 1],
        include_ephemeral: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        cursor: Option<&'a str>,
    }

    let failure =
        || super::error::native_failure(ProviderOperation::UsageRead, ProviderErrorKind::Runtime);
    let mut cursor = None;
    let mut seen = std::collections::HashSet::new();
    let mut total = [0.0; 2];
    let mut itemized = false;
    loop {
        let params = ReadEvents {
            session_id,
            types: ["assistant.usage"],
            include_ephemeral: false,
            cursor: cursor.as_deref(),
        };
        let reply = running_operation::wait(crate::transport::request::call(
            client,
            "session.eventLog.read",
            Some(params),
        ))
        .await?
        .map_err(|_| failure())?;
        let batch: EventsReadResult = reply.map_err(|_| failure())?;
        if batch.cursor_status != copilot_sdk::rpc::EventsCursorStatus::Ok {
            return Ok(None);
        }
        for event in batch.events {
            #[derive(Default, serde::Deserialize)]
            #[serde(default, rename_all = "camelCase")]
            struct ReceiptId<'a> {
                #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
                accounting: Option<Accounting<'a>>,
                #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
                api_call_id: Option<&'a str>,
            }
            #[derive(Default, serde::Deserialize)]
            #[serde(default, rename_all = "camelCase")]
            struct Accounting<'a> {
                #[serde(borrow, deserialize_with = "crate::transport::wire::present")]
                usage_id: Option<crate::transport::wire::TextField<'a>>,
            }
            let receipt: ReceiptId = crate::transport::wire::fields(&event.data);
            let identity = match receipt
                .accounting
                .and_then(|accounting| accounting.usage_id)
            {
                Some(id) => id.0,
                None => receipt.api_call_id,
            }
            .unwrap_or(&event.id);
            if event.event_type != "assistant.usage" || !seen.insert(identity.to_owned()) {
                continue;
            }
            let Some(split) = serde_json::from_value::<UsageEvent>(event.data)
                .ok()
                .and_then(|event| itemized_receipt(&event.copilot_usage))
            else {
                continue;
            };
            itemized = true;
            for (total, amount) in total.iter_mut().zip(split) {
                *total += amount;
            }
        }
        if !batch.has_more {
            return Ok(itemized.then(|| total.map(|amount| amount / 1e9)));
        }
        if cursor.as_ref() == Some(&batch.cursor) {
            return Err(failure());
        }
        cursor = Some(batch.cursor);
    }
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct BillingReceipt {
    total_nano_aiu: f64,
    token_details: Vec<BillingCategory>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct UsageEvent {
    copilot_usage: BillingReceipt,
}

fn itemized_receipt(receipt: &BillingReceipt) -> Option<[f64; 2]> {
    let reported = receipt.total_nano_aiu;
    let categories = &receipt.token_details;
    if categories.is_empty() || !reported.is_finite() || reported < 0.0 {
        return None;
    }
    let mut sums = [0.0; 3];
    for category in categories {
        let amount = (category.token_count as f64 / category.batch_size.get() as f64)
            * category.cost_per_batch as f64;
        let bucket = match category.token_type.as_str() {
            "input" | "cache_read" | "cache_write" | "cacheRead" | "cacheWrite" => 0,
            "output" | "reasoning" => 1,
            _ => 2,
        };
        sums[bucket] += amount;
    }
    ((sums.iter().sum::<f64>() - reported).abs() < 1.0).then_some([sums[0], sums[1]])
}

/// Read the account allowance and optional consumption for the addressed native session.
pub(super) async fn read(session: &Session) -> Result<Option<ProviderUsage>, ProviderError> {
    let metrics = session.rpc().usage();
    let (quota, metrics) = tokio::join!(
        read_quota(session),
        running_operation::wait(crate::transport::request::typed(
            "session.usage.getMetrics",
            metrics.get_metrics(),
        )),
    );
    let (quota, usage) = quota?;
    let metrics = metrics.ok().and_then(Result::ok);
    Ok(attach_session_usage(
        usage,
        quota.as_ref(),
        metrics.as_ref(),
    ))
}

async fn read_quota(
    session: &Session,
) -> Result<(Option<QuotaSnapshot>, Option<ProviderUsage>), ProviderError> {
    let quota_client = session.rpc().quota();
    let quota = running_operation::wait(crate::transport::request::typed(
        "session.quota.refresh",
        quota_client.refresh(),
    ))
    .await;
    let quota = quota?.ok();
    let mut usage = decode_copilot_usage(quota.as_ref(), None);
    if usage.as_ref().is_none_or(|usage| usage.groups.is_empty()) {
        running_operation::check()?;
        let fallback = running_operation::wait(account_quota(session)).await?;
        usage = decode_copilot_usage(quota.as_ref(), fallback.as_ref());
    }
    Ok((quota, usage))
}

async fn account_quota(session: &Session) -> Option<AccountGetQuotaResult> {
    use serde::Deserialize;
    #[derive(serde::Serialize)]
    struct CurrentAuth {}
    #[derive(Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Account {
        auth_info: AccountIdentity,
    }

    let client = session.client();
    // The generated SDK keeps the session's identity lookup private.
    let session_identity: AccountIdentity = crate::transport::request::call(
        client,
        "session.gitHubAuth.getCurrentAuthInfo",
        Some(crate::transport::request::SessionRequest {
            session_id: session.id().as_ref(),
        }),
    )
    .await
    .ok()?
    .ok()?;
    let client_identity = crate::transport::request::call::<Account>(
        client,
        "account.getCurrentAuth",
        Some(CurrentAuth {}),
    )
    .await
    .ok()?
    .ok()?
    .auth_info;
    if !matches!(
        session_identity.kind,
        AuthInfoType::User
            | AuthInfoType::Token
            | AuthInfoType::Env
            | AuthInfoType::GhCli
            | AuthInfoType::TokenProvider
    ) || session_identity.kind != client_identity.kind
        || session_identity.host.is_empty()
        || !session_identity
            .host
            .eq_ignore_ascii_case(&client_identity.host)
        || session_identity.registration_id != client_identity.registration_id
        || session_identity.env_var != client_identity.env_var
        || session_identity.login.is_empty()
        || !session_identity
            .login
            .eq_ignore_ascii_case(&client_identity.login)
    {
        return None;
    }
    running_operation::check().ok()?;
    crate::transport::request::typed("account.getQuota", client.rpc().account().get_quota())
        .await
        .ok()
}

fn decode_copilot_usage(
    quota: Option<&QuotaSnapshot>,
    fallback: Option<&AccountGetQuotaResult>,
) -> Option<ProviderUsage> {
    let mut windows = BTreeMap::new();
    let plan = quota.and_then(|quota| {
        let mut provider_ids = quota
            .provider_quotas
            .iter()
            .flatten()
            .filter(|provider_quota| provider_quota.provider.kind == ModelProviderKind::Copilot)
            .map(|provider_quota| provider_quota.provider.id.as_str());
        if let Some(first) = provider_ids.next()
            && provider_ids.any(|id| id != first)
        {
            return None;
        }
        for provider_quota in quota.provider_quotas.iter().flatten() {
            if provider_quota.provider.kind != ModelProviderKind::Copilot
                || provider_quota.quantity_kind
                    != Some(ProviderQuotaQuantityKind::AuthoritativeBudget)
                || !matches!(
                    provider_quota.observation_kind,
                    None | Some(ProviderQuotaObservationKind::AccountSnapshot)
                )
                || provider_quota
                    .acquisition_status
                    .as_ref()
                    .is_some_and(|status| *status != ProviderQuotaAcquisitionStatus::Succeeded)
            {
                continue;
            }
            let Some(budget) = &provider_quota.budget_metadata else {
                continue;
            };
            let unit = match provider_quota.unit {
                ProviderQuotaUnit::AiCredits => "AI credits",
                ProviderQuotaUnit::Requests => "requests",
                _ => continue,
            };
            let id = provider_quota
                .compatibility_key
                .as_deref()
                .unwrap_or(&provider_quota.quota_id);
            let mut window = budget_window(id, unit, budget, provider_quota.has_quota);
            if let Some(balance) = &mut window.balance
                && balance.allowance.is_some()
                && let Some(remaining) = provider_quota
                    .available_quantity
                    .filter(|value| *value >= 0)
            {
                balance.remaining = Some(remaining.to_string());
            }
            window.status = match (&provider_quota.access_state, &provider_quota.capacity_state) {
                (_, ProviderQuotaCapacityState::Unlimited) => Some(UsageStatus::Unlimited),
                (_, ProviderQuotaCapacityState::Exhausted) => Some(UsageStatus::Exhausted),
                (ProviderQuotaAccessState::Denied, _) => Some(UsageStatus::Disabled),
                (_, ProviderQuotaCapacityState::Available) => {
                    window.status.or(Some(UsageStatus::Available))
                }
                _ => window.status,
            };
            windows.insert(id.to_owned(), window);
        }
        for (id, snapshot) in &quota.snapshots {
            windows.entry(id.clone()).or_insert_with(|| {
                let unit = snapshot_unit(
                    id,
                    snapshot.token_based_billing.unwrap_or(quota.is_tbb_user),
                );
                let budget = ProviderQuotaBudgetMetadata {
                    consumed: snapshot.used_requests,
                    entitlement: snapshot.entitlement_requests,
                    overage: snapshot.overage,
                    overage_allowed_when_exhausted: snapshot.overage_allowed_with_exhausted_quota,
                    overage_limit: snapshot.overage_entitlement,
                    remaining_percentage: snapshot.remaining_percentage,
                    reset_at_epoch_ms: snapshot.reset_date_epoch_ms,
                    reset_estimated: snapshot.reset_date_estimated,
                    token_based_billing: snapshot.token_based_billing,
                    unlimited: snapshot.is_unlimited_entitlement,
                    usage_allowed_when_exhausted: snapshot.usage_allowed_with_exhausted_quota,
                };
                budget_window(id, unit, &budget, snapshot.has_quota)
            });
        }
        plan_name(&quota.plan_tier).map(str::to_owned)
    });
    let mut source = UsageSource::Queried;
    let mut reported_at = Some(now_ms() / 1000);
    if windows.is_empty()
        && let Some(fallback) = fallback.filter(|fallback| !fallback.quota_snapshots.is_empty())
    {
        source = UsageSource::Cached;
        reported_at = None;
        for (id, snapshot) in &fallback.quota_snapshots {
            let budget = ProviderQuotaBudgetMetadata {
                consumed: snapshot.used_requests as f64,
                entitlement: snapshot.entitlement_requests as f64,
                overage: snapshot.overage,
                overage_allowed_when_exhausted: snapshot.overage_allowed_with_exhausted_quota,
                overage_limit: None,
                remaining_percentage: snapshot.remaining_percentage,
                reset_at_epoch_ms: None,
                reset_estimated: None,
                token_based_billing: None,
                unlimited: snapshot.is_unlimited_entitlement || snapshot.entitlement_requests == -1,
                usage_allowed_when_exhausted: snapshot.usage_allowed_with_exhausted_quota,
            };
            let unit = snapshot_unit(id, quota.is_some_and(|quota| quota.is_tbb_user));
            let mut window = budget_window(id, unit, &budget, None);
            if let Some(balance) = &mut window.balance {
                balance.used = u64::try_from(snapshot.used_requests)
                    .ok()
                    .map(|value| value.to_string());
                if !budget.unlimited {
                    balance.allowance = u64::try_from(snapshot.entitlement_requests)
                        .ok()
                        .map(|value| value.to_string());
                    balance.remaining =
                        balance
                            .allowance
                            .as_ref()
                            .zip(balance.used.as_ref())
                            .map(|_| {
                                snapshot
                                    .entitlement_requests
                                    .saturating_sub(snapshot.used_requests)
                                    .max(0)
                                    .to_string()
                            });
                }
            }
            windows.insert(id.clone(), window);
        }
    }
    if windows.is_empty() && plan.is_none() {
        return None;
    }
    let groups = if windows.is_empty() {
        Vec::new()
    } else {
        vec![UsageGroup {
            label: None,
            active: false,
            windows: windows
                .into_values()
                .map(|mut window| {
                    window.reported_at = reported_at;
                    window
                })
                .collect(),
        }]
    };
    Some(ProviderUsage {
        plan,
        session_usage: Vec::new(),
        source,
        reported_at,
        groups,
        earned_resets: None,
    })
}

fn attach_session_usage(
    usage: Option<ProviderUsage>,
    quota: Option<&QuotaSnapshot>,
    metrics: Option<&UsageGetMetricsResult>,
) -> Option<ProviderUsage> {
    let amount = metrics.and_then(|metrics| {
        let (amount, unit) = match metrics.ai_credits_status {
            Some(AiCreditsStatus::Complete) => {
                (metrics.total_nano_aiu? / 1e9, SessionUsageUnit::AiCredits)
            }
            None if quota.is_some_and(|quota| quota.is_tbb_user) => (
                metrics.total_nano_aiu.filter(|amount| *amount > 0.0)? / 1e9,
                SessionUsageUnit::AiCredits,
            ),
            _ if quota
                .is_some_and(|quota| !quota.is_tbb_user && quota.premium_requests_billable) =>
            {
                (
                    metrics.total_premium_request_cost,
                    SessionUsageUnit::PremiumRequests,
                )
            }
            _ => return None,
        };
        Some(SessionUsageAmount {
            amount: decimal(amount)?,
            unit,
            estimated: false,
            reported_at: Some(now_ms() / 1000),
        })
    });
    let Some(amount) = amount else {
        return usage;
    };
    let mut usage = usage.unwrap_or(ProviderUsage {
        source: UsageSource::Queried,
        ..ProviderUsage::default()
    });
    usage.session_usage.push(amount);
    Some(usage)
}

fn budget_window(
    id: &str,
    unit: &str,
    budget: &ProviderQuotaBudgetMetadata,
    has_quota: Option<bool>,
) -> UsageWindow {
    let unlimited = budget.unlimited || budget.entitlement == -1.0;
    let resets_at = budget
        .reset_at_epoch_ms
        .filter(|value| value.is_finite() && *value >= 1000.0 && *value < i64::MAX as f64)
        .map(|value| (value / 1000.0) as i64);
    UsageWindow {
        id: id.to_owned(),
        label: match id {
            "premium_interactions" => "Monthly",
            "chat" => "Chat",
            "completions" => "Completions",
            _ => id,
        }
        .to_owned(),
        duration_minutes: None,
        remaining_fraction: (!unlimited
            && budget.entitlement > 0.0
            && (0.0..=100.0).contains(&budget.remaining_percentage))
        .then_some(budget.remaining_percentage / 100.0),
        balance: Some(UsageBalance {
            remaining: (!unlimited && budget.entitlement >= 0.0 && budget.consumed >= 0.0)
                .then(|| decimal((budget.entitlement - budget.consumed).max(0.0)))
                .flatten(),
            allowance: (!unlimited).then(|| decimal(budget.entitlement)).flatten(),
            used: decimal(budget.consumed),
            unit: unit.to_owned(),
        }),
        status: if unlimited {
            Some(UsageStatus::Unlimited)
        } else {
            has_quota.map(|allowed| {
                if allowed {
                    UsageStatus::Available
                } else {
                    UsageStatus::Exhausted
                }
            })
        },
        resets_at,
        reset_estimated: resets_at.is_some() && budget.reset_estimated == Some(true),
        reported_at: None,
        additional_usage: Some(AdditionalUsage {
            allowed: Some(budget.overage_allowed_when_exhausted),
            in_use: None,
            balance: Some(UsageBalance {
                remaining: None,
                allowance: budget.overage_limit.and_then(decimal),
                used: decimal(budget.overage),
                unit: unit.to_owned(),
            }),
            resets_at: None,
        }),
    }
}

fn decimal(value: f64) -> Option<String> {
    (value.is_finite() && value >= 0.0).then(|| value.to_string())
}

fn snapshot_unit(id: &str, token_based: bool) -> &'static str {
    match id {
        "premium_interactions" if token_based => "AI credits",
        "premium_interactions" => "premium requests",
        _ => "requests",
    }
}

fn plan_name(tier: &SessionQuotaPlanTier) -> Option<&'static str> {
    Some(match tier {
        SessionQuotaPlanTier::Access => "Copilot Access",
        SessionQuotaPlanTier::Free => "Copilot Free",
        SessionQuotaPlanTier::Edu => "Copilot Student",
        SessionQuotaPlanTier::Pro => "Copilot Pro",
        SessionQuotaPlanTier::ProPlus => "Copilot Pro+",
        SessionQuotaPlanTier::Business => "Copilot Business",
        SessionQuotaPlanTier::Enterprise => "Copilot Enterprise",
        SessionQuotaPlanTier::Max => "Copilot Max",
        SessionQuotaPlanTier::UnknownValue | SessionQuotaPlanTier::Unknown => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn usage_breakdown_accepts_only_reconciled_itemized_costs() {
        let category = |kind: &str, token_count, cost_per_batch| BillingCategory {
            token_type: kind.into(),
            token_count,
            batch_size: 10_u64.try_into().unwrap(),
            cost_per_batch,
        };
        let mut receipt = BillingReceipt {
            total_nano_aiu: 80.0,
            token_details: vec![category("input", 100, 2), category("output", 50, 12)],
        };
        assert_eq!(itemized_receipt(&receipt), Some([20.0, 60.0]));
        receipt.total_nano_aiu = 81.0;
        assert_eq!(itemized_receipt(&receipt), None);
    }
    use copilot_sdk::rpc::{AccountQuotaSnapshot, SessionQuotaSnapshot};
    use copilot_sdk::session_events::{ModelProviderRef, ProviderQuotaState};
    use std::collections::HashMap;

    #[test]
    fn usage_preserves_copilot_entitlement_units_and_reset_provenance() {
        let quota = QuotaSnapshot {
            plan_tier: SessionQuotaPlanTier::Pro,
            is_tbb_user: true,
            provider_quotas: Some(vec![ProviderQuotaState {
                provider: ModelProviderRef {
                    kind: ModelProviderKind::Copilot,
                    ..ModelProviderRef::default()
                },
                quantity_kind: Some(ProviderQuotaQuantityKind::AuthoritativeBudget),
                compatibility_key: Some("premium_interactions".to_owned()),
                unit: ProviderQuotaUnit::AiCredits,
                available_quantity: Some(0),
                budget_metadata: Some(ProviderQuotaBudgetMetadata {
                    entitlement: 1500.0,
                    consumed: 1500.0,
                    overage: 0.05,
                    reset_at_epoch_ms: Some(1_800_000_000_000.0),
                    reset_estimated: Some(true),
                    ..ProviderQuotaBudgetMetadata::default()
                }),
                ..ProviderQuotaState::default()
            }]),
            snapshots: HashMap::from([
                (
                    "premium_interactions".to_owned(),
                    SessionQuotaSnapshot {
                        entitlement_requests: 999.0,
                        ..SessionQuotaSnapshot::default()
                    },
                ),
                (
                    "completions".to_owned(),
                    SessionQuotaSnapshot {
                        entitlement_requests: -1.0,
                        is_unlimited_entitlement: true,
                        ..SessionQuotaSnapshot::default()
                    },
                ),
            ]),
            ..QuotaSnapshot::default()
        };
        let usage = decode_copilot_usage(Some(&quota), None).unwrap();
        assert_eq!(usage.plan.as_deref(), Some("Copilot Pro"));
        assert_eq!(usage.source, UsageSource::Queried);
        let windows = &usage.groups[0].windows;
        assert_eq!(windows[0].status, Some(UsageStatus::Unlimited));
        assert_eq!(windows[0].remaining_fraction, None);
        let monthly = &windows[1];
        let balance = monthly.balance.as_ref().unwrap();
        assert_eq!(balance.unit, "AI credits");
        assert_eq!(balance.allowance.as_deref(), Some("1500"));
        assert_eq!(balance.remaining.as_deref(), Some("0"));
        assert_eq!(monthly.remaining_fraction, Some(0.0));
        assert_eq!(monthly.resets_at, Some(1_800_000_000));
        assert!(monthly.reset_estimated);
        assert_eq!(
            monthly
                .additional_usage
                .as_ref()
                .unwrap()
                .balance
                .as_ref()
                .unwrap()
                .used
                .as_deref(),
            Some("0.05")
        );

        let cached = AccountGetQuotaResult {
            quota_snapshots: HashMap::from([(
                "premium_interactions".to_owned(),
                AccountQuotaSnapshot {
                    entitlement_requests: 10,
                    used_requests: 0,
                    remaining_percentage: 100.0,
                    reset_date: Some("2027-01-01T00:00:00Z".to_owned()),
                    ..AccountQuotaSnapshot::default()
                },
            )]),
        };
        let usage = decode_copilot_usage(None, Some(&cached)).unwrap();
        assert_eq!(usage.source, UsageSource::Cached);
        assert_eq!(usage.reported_at, None);
        let monthly = &usage.groups[0].windows[0];
        assert_eq!(monthly.resets_at, None);
        assert_eq!(monthly.balance.as_ref().unwrap().used.as_deref(), Some("0"));
    }

    #[test]
    fn usage_keeps_copilot_session_cost_separate_from_allowance() {
        let quota = QuotaSnapshot {
            is_tbb_user: true,
            snapshots: HashMap::from([(
                "premium_interactions".to_owned(),
                SessionQuotaSnapshot {
                    entitlement_requests: 1500.0,
                    used_requests: 420.0,
                    ..SessionQuotaSnapshot::default()
                },
            )]),
            ..QuotaSnapshot::default()
        };
        let usage = decode_copilot_usage(Some(&quota), None);
        let mut metrics = UsageGetMetricsResult {
            total_nano_aiu: Some(6_800_000_000.0),
            total_premium_request_cost: 1.5,
            ai_credits_status: Some(AiCreditsStatus::Complete),
            ..UsageGetMetricsResult::default()
        };
        let reading = attach_session_usage(usage.clone(), Some(&quota), Some(&metrics)).unwrap();
        assert_eq!(reading.session_usage[0].amount, "6.8");
        assert_eq!(reading.session_usage[0].unit, SessionUsageUnit::AiCredits);
        assert_eq!(
            reading.groups[0].windows[0]
                .balance
                .as_ref()
                .unwrap()
                .used
                .as_deref(),
            Some("420")
        );
        assert_eq!(
            attach_session_usage(usage.clone(), Some(&quota), None),
            usage
        );
        metrics.ai_credits_status = Some(AiCreditsStatus::Unavailable);
        assert_eq!(
            attach_session_usage(usage.clone(), Some(&quota), Some(&metrics)),
            usage
        );

        let legacy = QuotaSnapshot {
            premium_requests_billable: true,
            ..QuotaSnapshot::default()
        };
        let reading = attach_session_usage(None, Some(&legacy), Some(&metrics)).unwrap();
        assert_eq!(reading.session_usage[0].amount, "1.5");
        assert_eq!(
            reading.session_usage[0].unit,
            SessionUsageUnit::PremiumRequests
        );
    }
}
