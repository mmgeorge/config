//! Read rate limits and cumulative cost from the CLI's result stream.

use super::wire::stdout::{RateLimit, ResultFrame, Window};
use forge_provider_api::usage::{
    AdditionalUsage, ProviderUsage, SessionUsageAmount, SessionUsageUnit, UsageGroup, UsageStatus,
    UsageWindow,
};
use std::collections::HashMap;
use std::time::{SystemTime, UNIX_EPOCH};

/// Retain the native quota windows and cumulative cost of one CLI process.
#[derive(Default)]
pub(super) struct ClaudeUsage {
    windows: HashMap<&'static str, UsageWindow>,
    cost: Option<SessionUsageAmount>,
    limits_reported_at: Option<i64>,
}

/// Decode valid, independently optional fields on a native quota bucket.
#[derive(Default)]
struct LimitFields {
    resets_at: Option<i64>,
    remaining: Option<f64>,
    status: Option<UsageStatus>,
}

impl LimitFields {
    /// Read valid fields independently so unsupported values cannot discard a window.
    fn decode(value: &Window) -> Self {
        Self {
            resets_at: unix_reset(value.resets_at),
            remaining: value
                .utilization
                .filter(|used| (0.0..=1.0).contains(used))
                .map(|used| 1.0 - used),
            status: limit_status(value.status.as_deref()),
        }
    }
}

impl ClaudeUsage {
    /// Merge fields from unified windows and the event's explicit subject.
    pub(super) fn record_limits(&mut self, event: &RateLimit, now: i64) {
        let subject = event.rate_limit_type.as_deref();
        for (id, label, duration_minutes) in [
            ("five_hour", "5-hour", Some(300)),
            ("seven_day", "Weekly", Some(10_080)),
            ("seven_day_opus", "Weekly (Opus)", Some(10_080)),
            ("seven_day_sonnet", "Weekly (Sonnet)", Some(10_080)),
            ("overage", "Extra usage", None),
        ] {
            let mut fields = event
                .unified_windows
                .get(id)
                .map(LimitFields::decode)
                .unwrap_or_default();
            if subject == Some(id) {
                let subject = LimitFields::decode(&event.subject);
                if let (Some(subject_reset), Some(unified_reset)) =
                    (subject.resets_at, fields.resets_at)
                    && subject_reset != unified_reset
                {
                    fields = subject;
                } else {
                    fields.resets_at = subject.resets_at.or(fields.resets_at);
                    fields.remaining = subject.remaining.or(fields.remaining);
                    fields.status = subject.status.or(fields.status);
                }
            }
            let mut overage_status = None;
            let mut in_use = None;
            if id == "overage" {
                overage_status = limit_status(event.overage_status.as_deref());
                in_use = event.is_using_overage;
                if let Some(reset) = unix_reset(event.overage_resets_at) {
                    if fields.resets_at.is_some_and(|previous| previous != reset) {
                        fields.remaining = None;
                        fields.status = None;
                    }
                    fields.resets_at = Some(reset);
                }
                fields.status = overage_status.or(fields.status);
            }
            if fields.resets_at.is_none()
                && fields.remaining.is_none()
                && fields.status.is_none()
                && in_use.is_none()
            {
                continue;
            }
            self.limits_reported_at = Some(now);
            let window = self.window_merge(id, label, duration_minutes, fields, now);
            if id == "overage" {
                let additional = window.additional_usage.get_or_insert(AdditionalUsage {
                    allowed: None,
                    in_use: None,
                    balance: None,
                    resets_at: None,
                });
                additional.allowed = overage_status
                    .map(|status| status != UsageStatus::Exhausted)
                    .or(additional.allowed);
                additional.in_use = in_use.or(additional.in_use);
            }
        }
    }

    /// Preserve a prior percentage only while the named window is still current.
    fn window_merge(
        &mut self,
        id: &'static str,
        label: &str,
        duration_minutes: Option<u64>,
        fields: LimitFields,
        now: i64,
    ) -> &mut UsageWindow {
        let window = self.windows.entry(id).or_insert_with(|| UsageWindow {
            id: id.to_owned(),
            label: label.to_owned(),
            duration_minutes,
            remaining_fraction: None,
            balance: None,
            status: None,
            resets_at: None,
            reset_estimated: false,
            reported_at: None,
            additional_usage: None,
        });
        let changed_reset = fields.resets_at.is_some() && fields.resets_at != window.resets_at;
        let elapsed = window.resets_at.is_some_and(|reset| reset <= now);
        if changed_reset || elapsed {
            window.remaining_fraction = None;
            window.status = None;
            window.additional_usage = None;
        }
        window.resets_at = fields.resets_at.or(window.resets_at);
        window.status = fields.status.or(window.status);
        if let Some(remaining) = fields.remaining {
            window.remaining_fraction = Some(remaining);
            window.reported_at = Some(now);
        } else if window.remaining_fraction.is_none() {
            window.reported_at = Some(now);
        }
        window
    }

    /// Retain a valid cumulative estimate from an already serving native thread.
    pub(super) fn record_cost(&mut self, session_id: &str, result: &ResultFrame, now: i64) {
        let Some(cost) = result.total_cost_usd else {
            return;
        };
        if result.session_id.as_deref() != Some(session_id)
            || !cost.is_finite()
            || cost < 0.0
            || (cost == 0.0
                && (result.is_error || result.subtype != "success" || !result.errors.is_empty()))
        {
            return;
        }
        self.cost = Some(SessionUsageAmount {
            amount: cost.to_string(),
            unit: SessionUsageUnit::Usd,
            estimated: true,
            reported_at: Some(now),
        });
    }

    /// Read usage with the latest quota windows and cost estimate.
    pub(super) fn snapshot(
        &self,
        plan: Option<String>,
        selected_model: Option<&str>,
        now: i64,
    ) -> Option<ProviderUsage> {
        if plan.is_none() && self.cost.is_none() && self.windows.is_empty() {
            return None;
        }
        let mut groups = Vec::new();
        for (ids, family) in [
            (&["five_hour", "seven_day", "overage"][..], None),
            (&["seven_day_opus"][..], Some("opus")),
            (&["seven_day_sonnet"][..], Some("sonnet")),
        ] {
            let windows: Vec<_> = ids
                .iter()
                .filter_map(|id| self.windows.get(id).cloned())
                .map(|mut window| {
                    if window.resets_at.is_some_and(|reset| reset <= now) {
                        window.remaining_fraction = None;
                        window.status = None;
                    }
                    window
                })
                .collect();
            if !windows.is_empty() {
                groups.push(UsageGroup {
                    label: None,
                    active: family
                        .zip(selected_model)
                        .is_some_and(|(family, model)| model_matches_family(model, family)),
                    windows,
                });
            }
        }
        Some(ProviderUsage {
            plan,
            session_usage: self.cost.iter().cloned().collect(),
            groups,
            reported_at: self.limits_reported_at,
            ..ProviderUsage::default()
        })
    }
}

/// Match a known model family alias or a family named in a native model id.
pub(crate) fn model_matches_family(model: &str, family: &str) -> bool {
    model == family
        || model
            .strip_prefix("claude-")
            .and_then(|name| name.strip_prefix(family))
            .is_some_and(|suffix| suffix.starts_with('-'))
}

/// Decode the recognized native rate limit states.
fn limit_status(value: Option<&str>) -> Option<UsageStatus> {
    match value? {
        "allowed" => Some(UsageStatus::Available),
        "allowed_warning" => Some(UsageStatus::NearLimit),
        "rejected" => Some(UsageStatus::Exhausted),
        _ => None,
    }
}

/// Decode a provider reset expressed in Unix seconds.
fn unix_reset(value: Option<i64>) -> Option<i64> {
    value.filter(|reset| *reset > 0)
}

/// Get the wall-clock time used to label an observation.
pub(super) fn unix_now() -> i64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .ok()
        .and_then(|duration| i64::try_from(duration.as_secs()).ok())
        .unwrap_or_default()
}

#[cfg(test)]
mod quota_tests {
    use super::*;

    fn window(resets_at: i64, utilization: f64) -> Window {
        Window {
            resets_at: Some(resets_at),
            utilization: Some(utilization),
            status: None,
        }
    }

    fn rolling_windows() -> ClaudeUsage {
        let mut usage = ClaudeUsage::default();
        usage.record_limits(
            &RateLimit {
                overage_status: Some("rejected".into()),
                is_using_overage: Some(false),
                ..RateLimit::default()
            },
            10,
        );
        usage.record_limits(
            &RateLimit {
                rate_limit_type: Some("five_hour".into()),
                subject: Window {
                    status: Some("allowed".into()),
                    resets_at: Some(100),
                    utilization: None,
                },
                unified_windows: [
                    ("five_hour".into(), window(100, 0.25)),
                    ("seven_day".into(), window(200, 0.5)),
                    ("seven_day_opus".into(), window(200, 0.75)),
                    (
                        "seven_day_sonnet".into(),
                        Window {
                            utilization: Some(-1.0),
                            ..Window::default()
                        },
                    ),
                ]
                .into(),
                ..RateLimit::default()
            },
            20,
        );
        usage
    }

    #[test]
    fn usage_merges_claude_partial_observations_by_window() {
        let mut usage = rolling_windows();
        usage.record_limits(
            &RateLimit {
                rate_limit_type: Some("five_hour".into()),
                subject: Window {
                    status: Some("allowed_warning".into()),
                    resets_at: Some(100),
                    utilization: None,
                },
                ..RateLimit::default()
            },
            30,
        );
        let reading = usage.snapshot(None, Some("claude-opus-4-6"), 30).unwrap();
        let short = &reading.groups[0].windows[0];
        let weekly = &reading.groups[0].windows[1];
        assert_eq!(short.remaining_fraction, Some(0.75));
        assert_eq!(short.status, Some(UsageStatus::NearLimit));
        assert_eq!(short.reported_at, Some(20));
        assert_eq!(weekly.remaining_fraction, Some(0.5));
        assert_eq!(weekly.reported_at, Some(20));
        assert_eq!(reading.reported_at, Some(30));
        assert_eq!(reading.groups.len(), 2);
        assert!(reading.groups[1].active);
        let overage = reading.groups[0].windows[2]
            .additional_usage
            .as_ref()
            .unwrap();
        assert_eq!(overage.allowed, Some(false));
        assert_eq!(overage.in_use, Some(false));
    }

    #[test]
    fn reset_invalidates_only_the_elapsed_window() {
        let mut usage = rolling_windows();
        let elapsed = usage.snapshot(None, None, 100).unwrap();
        assert_eq!(elapsed.groups[0].windows[0].remaining_fraction, None);
        assert_eq!(elapsed.groups[0].windows[0].resets_at, Some(100));
        assert_eq!(elapsed.groups[0].windows[1].remaining_fraction, Some(0.5));
        usage.record_limits(
            &RateLimit {
                rate_limit_type: Some("five_hour".into()),
                subject: Window {
                    resets_at: Some(170),
                    ..Window::default()
                },
                ..RateLimit::default()
            },
            110,
        );
        let refreshed = usage.snapshot(None, None, 110).unwrap();
        assert_eq!(refreshed.groups[0].windows[0].remaining_fraction, None);
        assert_eq!(refreshed.groups[0].windows[0].resets_at, Some(170));
    }

    #[test]
    fn usage_keeps_latest_claude_cost_without_summing_results() {
        let mut usage = ClaudeUsage::default();
        for (session, total_cost_usd, is_error, now) in [
            ("active", Some(0.12), false, 10),
            ("active", Some(0.13), false, 20),
            ("other", Some(14.0), false, 30),
            ("active", Some(0.0), true, 40),
            ("active", None, false, 50),
        ] {
            let result = ResultFrame {
                total_cost_usd,
                subtype: if is_error {
                    "error_during_execution"
                } else {
                    "success"
                }
                .into(),
                is_error,
                session_id: Some(session.into()),
                uuid: "fixture".into(),
                errors: Vec::new(),
                result: None,
                stop_reason: None,
                terminal_reason: None,
                num_turns: None,
                duration_ms: None,
                usage: None,
                local_command: None,
                api_error_status: None,
                origin: None,
            };
            usage.record_cost("active", &result, now);
        }
        let amounts = usage.snapshot(None, None, 60).unwrap().session_usage;
        assert_eq!(
            amounts,
            [SessionUsageAmount {
                amount: "0.13".to_owned(),
                unit: SessionUsageUnit::Usd,
                estimated: true,
                reported_at: Some(20)
            }]
        );
    }
}
