//! Decode Antigravity quota reports and the usage of the reply that ends a turn.

use super::AntigravityProvider;
use forge_provider_api::session::{BindingId, PromptRequest};
use forge_provider_api::usage::{ProviderUsage, UsageGroup, UsageSource, UsageWindow};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderOperationError, ProviderPhase,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::operations::without_cleanup;

impl AntigravityProvider {
    /// Read usage from the profile and metadata of the exact live binding.
    async fn read_antigravity_usage(
        &self,
        context: &OperationContext,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let operation = ProviderOperation::UsageRead;
        let thread = self.bindings.get(binding, operation)?;
        context.check_admission(operation)?;
        thread.gate().ensure_admission(operation)?;
        let plan = thread.native.usage_plan();
        if let Some(launch) = thread.native.cli_launch()
            && let Some(output) = launch
                .query(
                    operation,
                    context,
                    thread.gate().admission_closed(),
                    &thread.cleanup,
                )
                .await?
        {
            let catalog = thread.native.callbacks().catalog().await;
            let models = crate::models::decode_model_catalog(&catalog, false);
            let mut selected = models.iter().filter(|model| model.is_default);
            let model = match (selected.next(), selected.next()) {
                (Some(model), None) => model.label.as_deref(),
                _ => None,
            };
            thread.gate().ensure_admission(operation)?;
            return decode_antigravity_usage(&output, plan, model).map(Some);
        }
        thread.gate().ensure_admission(operation)?;
        Ok(plan.map(|name| ProviderUsage {
            plan: Some(name.to_owned()),
            ..ProviderUsage::default()
        }))
    }
}

#[derive(serde::Deserialize)]
struct AntigravityUsageReply {
    status: String,
    command: AntigravityUsageCommand,
}

#[derive(serde::Deserialize)]
struct AntigravityUsageCommand {
    name: String,
    data: AntigravityUsageData,
}

#[derive(serde::Deserialize)]
pub(super) struct AntigravityUsageData {
    pub(super) groups: Vec<AntigravityUsageGroup>,
}

#[derive(serde::Deserialize)]
pub(super) struct AntigravityUsageGroup {
    pub(super) name: String,
    pub(super) description: Option<String>,
    pub(super) buckets: Vec<AntigravityUsageBucket>,
}

#[derive(serde::Deserialize)]
pub(super) struct AntigravityUsageBucket {
    pub(super) id: String,
    pub(super) name: String,
    pub(super) window: String,
    pub(super) remaining_fraction: Option<f64>,
    #[serde(default, deserialize_with = "reset_time_text")]
    pub(super) reset_time: Option<String>,
}

pub(super) fn reset_time_text<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<String>, D::Error> {
    #[derive(serde::Deserialize)]
    #[serde(untagged)]
    enum ResetTime {
        Text(String),
        Other(serde::de::IgnoredAny),
    }
    Ok(
        match <ResetTime as serde::Deserialize>::deserialize(input)? {
            ResetTime::Text(text) => Some(text),
            ResetTime::Other(_) => None,
        },
    )
}

/// Decode only the CLI's structured usage result and mark an exact, unique model match.
fn decode_antigravity_usage(
    output: &[u8],
    plan: Option<&str>,
    model: Option<&str>,
) -> Result<ProviderUsage, ProviderError> {
    let protocol_failure = || failure(ProviderOperation::UsageRead, ProviderErrorKind::Protocol);
    let reply: AntigravityUsageReply =
        serde_json::from_slice(output).map_err(|source| protocol_failure().with_source(source))?;
    if reply.status != "SUCCESS" || reply.command.name != "usage" {
        return Err(protocol_failure());
    }
    Ok(normalize_usage(reply.command.data, plan, model))
}

pub(super) fn normalize_usage(
    data: AntigravityUsageData,
    plan: Option<&str>,
    model: Option<&str>,
) -> ProviderUsage {
    let reported_at = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .ok()
        .and_then(|elapsed| i64::try_from(elapsed.as_secs()).ok());
    let mut groups: Vec<_> = data
        .groups
        .into_iter()
        .map(|group| UsageGroup {
            label: Some(group.name),
            active: model.is_some_and(|model| {
                group
                    .description
                    .as_deref()
                    .and_then(|description| description.strip_prefix("Models within this group: "))
                    .is_some_and(|members| members.split(", ").any(|member| member == model))
            }),
            windows: group
                .buckets
                .into_iter()
                .map(|bucket| UsageWindow {
                    id: bucket.id,
                    label: bucket.name,
                    duration_minutes: match bucket.window.as_str() {
                        "weekly" => Some(7 * 24 * 60),
                        "5h" => Some(5 * 60),
                        _ => None,
                    },
                    remaining_fraction: bucket
                        .remaining_fraction
                        .filter(|fraction| (0.0..=1.0).contains(fraction)),
                    balance: None,
                    status: None,
                    resets_at: bucket
                        .reset_time
                        .as_deref()
                        .and_then(antigravity_reset_time),
                    reset_estimated: false,
                    reported_at,
                    additional_usage: None,
                })
                .collect(),
        })
        .collect();
    if groups.iter().filter(|group| group.active).count() > 1 {
        for group in &mut groups {
            group.active = false;
        }
    }
    ProviderUsage {
        plan: plan.map(str::to_owned),
        source: UsageSource::Queried,
        reported_at,
        groups,
        session_usage: Vec::new(),
        earned_resets: None,
    }
}

/// Convert the CLI's UTC reset timestamp, omitting epoch or invalid dates.
fn antigravity_reset_time(value: &str) -> Option<i64> {
    let (date, clock) = value.strip_suffix('Z')?.split_once('T')?;
    let [year, month, day]: [&str; 3] = date.split('-').collect::<Vec<_>>().try_into().ok()?;
    let [hour, minute, seconds]: [&str; 3] =
        clock.split(':').collect::<Vec<_>>().try_into().ok()?;
    let second = match seconds.split_once('.') {
        Some((seconds, fraction))
            if !fraction.is_empty() && fraction.bytes().all(|digit| digit.is_ascii_digit()) =>
        {
            seconds
        }
        Some(_) => return None,
        None => seconds,
    };
    let parse = |field: &str, width| {
        (field.len() == width && field.bytes().all(|digit| digit.is_ascii_digit()))
            .then(|| field.parse::<i64>().ok())
            .flatten()
    };
    let (year, month, day) = (parse(year, 4)?, parse(month, 2)?, parse(day, 2)?);
    let (hour, minute, second) = (parse(hour, 2)?, parse(minute, 2)?, parse(second, 2)?);
    let leap = year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
    let months = [
        31,
        if leap { 29 } else { 28 },
        31,
        30,
        31,
        30,
        31,
        31,
        30,
        31,
        30,
        31,
    ];
    let month = usize::try_from(month.checked_sub(1)?).ok()?;
    if year < 1970
        || !(1..=*months.get(month)?).contains(&day)
        || hour >= 24
        || minute >= 60
        || second >= 60
    {
        return None;
    }
    let leap_days = |year: i64| year / 4 - year / 100 + year / 400;
    let days = 365 * (year - 1970) + leap_days(year - 1) - leap_days(1969)
        + months[..month].iter().sum::<i64>()
        + day
        - 1;
    let time = ((days * 24 + hour) * 60 + minute) * 60 + second;
    (time > 0).then_some(time)
}

/// Report the token counts of the reply that ended the turn.
///
/// The reply that ends a steered turn covers all of it, and handoff replies report none, so one
/// report per turn never double-counts.
pub(super) fn turn_usage(
    request: &PromptRequest,
    native_end: &crate::transport::response::NativePromptEnd,
    completed_at_ms: i64,
) -> Result<Option<forge_provider_api::TurnUsageReport>, ProviderError> {
    let protocol = || failure(ProviderOperation::TurnStart, ProviderErrorKind::Protocol);
    native_end
        .usage()
        .map(|usage| {
            let report_id = forge_provider_api::identity::UsageReportId::new(format!(
                "acp:turn:{}",
                request.turn_id
            ))
            .map_err(|source| protocol().with_source(source))?;
            forge_provider_api::TurnUsageReport::call(
                report_id,
                None,
                completed_at_ms,
                Some(usage.tokens()),
                None,
            )
            .map_err(|source| {
                ProviderError::from_failure(
                    ProviderOperationError::new(
                        ProviderOperation::TurnStart,
                        ProviderErrorKind::Protocol,
                    ),
                    Some("Antigravity turn accounting failed".into()),
                )
                .with_source(source)
            })
        })
        .transpose()
}

pub(super) async fn usage_read(
    adapter: &AntigravityProvider,
    context: OperationContext,
    binding: &BindingId,
) -> Result<Option<ProviderUsage>, ProviderError> {
    let provider = adapter.clone();
    let binding = binding.clone();
    let work_context = context.clone();
    let operation = ProviderOperation::UsageRead;
    adapter
        .bindings
        .operations
        .run(
            context,
            operation,
            async move {
                provider
                    .read_antigravity_usage(&work_context, &binding)
                    .await
            },
            without_cleanup(
                operation,
                ProviderPhase::ReadingResult,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}
