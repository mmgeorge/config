//! Derive provider-model timing comparisons from saved turn evidence.

use std::collections::BTreeMap;

use anyhow::Result;
use rusqlite::params;
use serde::Serialize;

use super::{state_code::StateCode, turn::record::Lifecycle};
use crate::{exchange::HistoryDisposition, storage::SqliteStore, turn::MessageState};

const DAY_MS: i64 = 24 * 60 * 60 * 1_000;

const TIMINGS: &str = r#"
WITH RECURSIVE family(id) AS (
    SELECT ?1
    UNION
    SELECT child.id FROM family
    JOIN session child ON child.parent_id = family.id AND child.deleted = 0
    JOIN subagent ON subagent.session_id = child.id
),
eligible AS (
    SELECT t.id, t.exchange_id, t.provider, t.model_id, t.reasoning_effort,
           t.requested_service_tier AS tier,
           t.started_at_ms, t.finished_at_ms, e.session_id IN family AS in_session,
           t.output_tokens, t.estimated_model_active_ms, t.completion_reason, t.native_model_active_ms
    FROM turn t
    JOIN exchange e ON e.id = t.exchange_id
    JOIN session s ON s.id = e.session_id AND s.deleted = 0
    WHERE t.state = ?4 AND e.history_disposition = ?5
      AND t.finished_at_ms BETWEEN t.started_at_ms AND ?2
      AND (e.session_id IN family OR t.finished_at_ms >= ?3)
),
matched AS (
    SELECT eligible.*, max(in_session) OVER (
        PARTITION BY provider, model_id, reasoning_effort, tier
    ) AS used_in_session
    FROM eligible
)
SELECT provider, model_id, reasoning_effort, tier, in_session, started_at_ms, finished_at_ms,
       (SELECT min(x.display_at_ms) FROM exchange_text x
        WHERE x.exchange_id = t.exchange_id AND x.turn_id = t.id
          AND x.display_at_ms >= t.started_at_ms
          AND json_extract(x.content_json, '$.content') IN ('agent', 'reasoning')),
       (SELECT min(k.display_at_ms) FROM tool_call k
        WHERE k.exchange_id = t.exchange_id AND k.turn_id = t.id
          AND k.display_at_ms BETWEEN t.started_at_ms AND t.finished_at_ms),
       (SELECT min(k.started_at_ms) FROM tool_call k
        WHERE k.exchange_id = t.exchange_id AND k.turn_id = t.id
          AND k.display_at_ms BETWEEN t.started_at_ms AND t.finished_at_ms
          AND k.started_at_ms BETWEEN t.started_at_ms AND t.finished_at_ms),
       (SELECT max(x.finished_at_ms) FROM exchange_text x
        WHERE x.exchange_id = t.exchange_id AND x.turn_id = t.id AND x.state = ?6
          AND x.finished_at_ms >= t.started_at_ms
          AND json_extract(x.content_json, '$.content') = 'agent'
          AND json_extract(x.content_json, '$.classification.role') = 'response'),
       output_tokens, estimated_model_active_ms, completion_reason, native_model_active_ms
FROM matched t WHERE used_in_session
"#;

/// Identify a model group by the configuration recorded with its turns.
#[derive(Serialize, PartialEq, Eq, PartialOrd, Ord)]
struct ModelGroup {
    provider: String,
    model: Option<String>,
    thinking: Option<String>,
    service_tier: Option<String>,
}

/// Describe one model group's medians across the selected periods.
#[derive(Serialize)]
pub(crate) struct ModelPerformance {
    #[serde(flatten)]
    group: ModelGroup,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    native_timing_supported: bool,
    session: TurnTiming,
    day: TurnTiming,
    week: TurnTiming,
    month: TurnTiming,
}

#[derive(Serialize)]
struct TurnTiming {
    first_output_ms: Option<i64>,
    first_tool_ms: Option<i64>,
    final_output_ms: Option<i64>,
    tps: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    native_tps: Option<f64>,
}

#[derive(Default)]
struct TurnSamples {
    timings: [Vec<i64>; 3],
    tps: Vec<f64>,
    native_tps: Vec<f64>,
}

impl SqliteStore {
    /// Compare the selected session and subagents with the last day, week, and 30 days.
    pub(crate) fn model_performance(
        &self,
        session_id: &str,
        now_ms: i64,
    ) -> Result<Vec<ModelPerformance>> {
        let day_start = now_ms.saturating_sub(DAY_MS);
        let week_start = now_ms.saturating_sub(7 * DAY_MS);
        let month_start = now_ms.saturating_sub(30 * DAY_MS);
        let mut statement = self.connection.prepare_cached(TIMINGS)?;
        let mut rows = statement.query(params![
            session_id,
            now_ms,
            month_start,
            StateCode(Lifecycle::Completed),
            StateCode(HistoryDisposition::Current),
            StateCode(MessageState::Completed),
        ])?;
        let mut by_group = BTreeMap::<ModelGroup, [TurnSamples; 4]>::new();
        let normal_reason =
            serde_json::to_string(&forge_provider_api::turn::TurnCompletionReason::Normal)?;
        while let Some(row) = rows.next()? {
            let group = ModelGroup {
                provider: row.get(0)?,
                model: row.get(1)?,
                thinking: row.get(2)?,
                service_tier: row.get(3)?,
            };
            let in_session: bool = row.get(4)?;
            let start: i64 = row.get(5)?;
            let finish: i64 = row.get(6)?;
            let text: Option<i64> = row.get(7)?;
            let tool_request: Option<i64> = row.get(8)?;
            let timings = [
                text.into_iter().chain(tool_request).min(),
                row.get(9)?,
                row.get(10)?,
            ];
            let output: Option<u64> = row.get(11)?;
            let active_ms: u64 = row.get(12)?;
            let reason: Option<String> = row.get(13)?;
            let native_ms: Option<u64> = row.get(14)?;
            let (tps, native_tps) = if reason.as_deref() == Some(normal_reason.as_str()) {
                use crate::exchange::metrics::timing::tokens_per_second;
                (
                    tokens_per_second(output, active_ms),
                    native_ms.and_then(|ms| tokens_per_second(output, ms)),
                )
            } else {
                (None, None)
            };
            let windows = by_group.entry(group).or_default();
            for (include, window) in [
                in_session,
                finish >= day_start,
                finish >= week_start,
                finish >= month_start,
            ]
            .into_iter()
            .zip(windows)
            {
                if include {
                    for (samples, timestamp) in window.timings.iter_mut().zip(timings) {
                        samples.extend(timestamp.map(|at| at.saturating_sub(start)));
                    }
                    window.tps.extend(tps);
                    window.native_tps.extend(native_tps);
                }
            }
        }
        Ok(by_group
            .into_iter()
            .map(|(group, windows)| {
                let [session, day, week, month] = windows.map(|samples| {
                    let [first_output_ms, first_tool_ms, final_output_ms] =
                        samples.timings.map(median);
                    TurnTiming {
                        first_output_ms,
                        first_tool_ms,
                        final_output_ms,
                        tps: median_rate(samples.tps),
                        native_tps: median_rate(samples.native_tps),
                    }
                });
                ModelPerformance {
                    native_timing_supported: matches!(
                        group.provider.as_str(),
                        "claude" | "copilot"
                    ),
                    group,
                    session,
                    day,
                    week,
                    month,
                }
            })
            .collect())
    }
}

fn median(mut samples: Vec<i64>) -> Option<i64> {
    let count = samples.len();
    if count == 0 {
        return None;
    }
    samples.sort_unstable();
    let low = samples[(count - 1) / 2];
    Some(low + (samples[count / 2] - low) / 2)
}

fn median_rate(mut samples: Vec<f64>) -> Option<f64> {
    let count = samples.len();
    if count == 0 {
        return None;
    }
    samples.sort_unstable_by(f64::total_cmp);
    let low = samples[(count - 1) / 2];
    Some(low + (samples[count / 2] - low) / 2.0)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::SessionStore;

    #[test]
    fn health_compares_saved_output_by_model_and_recorded_tier() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open(root.path())?;
        for id in ["current", "other"] {
            store.save_session(&crate::storage::test::session(id, "workspace"))?;
        }
        let now = 32 * DAY_MS;
        store.connection.execute_batch(
            "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
             VALUES (1, 'current', 3, 0, 0), (2, 'other', 3, 0, 0)",
        )?;
        for (id, exchange, offset, first_output, input) in [
            (1, 1, 500, 40, Some("fast")),
            (2, 2, 500, 80, Some("fast")),
            (3, 2, 2 * DAY_MS, 120, Some("fast")),
            (4, 2, 500, 5, None),
            (5, 2, 8 * DAY_MS, 160, Some("fast")),
            (6, 2, 31 * DAY_MS, 10, Some("fast")),
        ] {
            let start = now - offset;
            store.connection.execute(
                "INSERT INTO turn (id, exchange_id, provider, model_id, reasoning_effort,
                    state, requested_at_ms, started_at_ms, finished_at_ms, requested_service_tier)
                 VALUES (?1, ?2, 'codex', 'model', 'medium', ?3, ?4, ?4, ?5, ?6)",
                params![
                    id,
                    exchange,
                    StateCode(Lifecycle::Completed),
                    start,
                    start + 200,
                    input
                ],
            )?;
            for (item_id, offset, content) in [
                ("echo", 0, r#"{"content":"user"}"#),
                (
                    "answer",
                    first_output,
                    r#"{"content":"agent","classification":{"kind":"known","role":"response"}}"#,
                ),
            ] {
                store.connection.execute(
                    "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                         display_at_ms, content_json, pending_check_ids_json, state, finished_at_ms,
                         stream_id, text_end_byte)
                     VALUES (?1, ?2, ?3, ?3, ?4, ?5, '[]', ?6, ?7, ?3, 0)",
                    params![
                        exchange,
                        id,
                        item_id,
                        start + offset,
                        content,
                        StateCode(MessageState::Completed),
                        start + 180
                    ],
                )?;
            }
        }
        store.connection.execute(
            "UPDATE turn SET completion_reason = ?1",
            [serde_json::to_string(
                &forge_provider_api::turn::TurnCompletionReason::Normal,
            )?],
        )?;
        store.connection.execute_batch(
            "UPDATE turn SET output_tokens = 100, estimated_model_active_ms = 2000 WHERE id = 1;
             UPDATE turn SET output_tokens = 80, estimated_model_active_ms = 1000 WHERE id = 2;
             UPDATE turn SET output_tokens = 200, estimated_model_active_ms = 4000 WHERE id = 5;
             UPDATE turn SET output_tokens = 999 WHERE id = 3;",
        )?;
        let report = store.model_performance("current", now)?;
        let [group] = report.as_slice() else {
            anyhow::bail!("only the tier recorded in this session should be compared");
        };
        assert_eq!(group.group.service_tier.as_deref(), Some("fast"));
        assert_eq!(group.group.thinking.as_deref(), Some("medium"));
        assert_eq!(group.session.first_output_ms, Some(40));
        assert_eq!(group.day.first_output_ms, Some(60));
        assert_eq!(group.week.first_output_ms, Some(80));
        assert_eq!(group.month.first_output_ms, Some(100));
        assert_eq!(group.session.tps, Some(50.0));
        assert_eq!(group.day.tps, Some(65.0));
        assert_eq!(group.week.tps, Some(65.0));
        assert_eq!(group.month.tps, Some(50.0));
        assert_eq!(group.session.first_tool_ms, None);
        assert_eq!(group.week.final_output_ms, Some(180));
        assert!(!group.native_timing_supported);
        store.connection.execute_batch(
            "UPDATE turn SET provider = 'claude';
             UPDATE turn SET native_model_active_ms = 1000 WHERE id = 1;
             UPDATE turn SET native_model_active_ms = 2000 WHERE id = 2;
             UPDATE turn SET native_model_active_ms = 500, completion_reason = '\"token_limit\"' WHERE id = 5;",
        )?;
        let report = store.model_performance("current", now)?;
        let [group] = report.as_slice() else {
            anyhow::bail!("expected the selected Claude group");
        };
        assert!(group.native_timing_supported);
        assert_eq!(group.session.native_tps, Some(100.0));
        assert_eq!(group.day.native_tps, Some(70.0));
        assert_eq!(group.month.native_tps, Some(70.0));
        Ok(())
    }
}
