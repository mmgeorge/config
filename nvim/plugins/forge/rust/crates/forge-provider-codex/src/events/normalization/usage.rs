//! Attribute native token accounting to the original turn.

use super::invalid_event_warning;
use crate::events::decode::{NativeUsageReport, TokenExpenditure, token_expenditure};
use forge_provider_api::{
    AdapterActivity, ThreadId, TurnAddress, TurnId, TurnMetadataEvent, TurnUsageReport,
    UsageReportId,
};
use forge_provider_runtime::error::now_ms;
use std::collections::HashMap;

/// Keep accounting and cumulative keys together so rejected replays cannot advance them.
#[derive(Default)]
pub(super) struct TurnUsage {
    reports: HashMap<TurnId, Vec<TurnUsageReport>>,
    latest: HashMap<ThreadId, (TurnId, String)>,
}

impl TurnUsage {
    /// Get accounting retained for the original response cycle.
    pub(super) fn reports(&self, turn: &TurnId) -> Vec<TurnUsageReport> {
        self.reports.get(turn).cloned().unwrap_or_default()
    }

    /// Publish accounting or a warning without accepting malformed or conflicting reports.
    pub(super) fn record(
        &mut self,
        usage_report: &NativeUsageReport,
        invalid_usage: bool,
        address: &TurnAddress,
        events: &mut Vec<AdapterActivity>,
    ) {
        if invalid_usage {
            events.push(invalid_event_warning(
                address,
                "Codex token usage contains invalid counters. Skipped this report.",
            ));
            return;
        }
        match self.accept(address, usage_report) {
            Ok(Some(report)) => events.push(AdapterActivity::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnMetadataEvent::Usage(report),
            }),
            Ok(None) => {}
            Err(warning) => events.push(invalid_event_warning(address, warning)),
        }
    }

    fn accept(
        &mut self,
        address: &TurnAddress,
        usage_report: &NativeUsageReport,
    ) -> Result<Option<TurnUsageReport>, &'static str> {
        // Context adjustments describe occupancy and do not certify token expenditure.
        let Some(TokenExpenditure {
            report_key,
            usage,
            cumulative,
            cumulative_total,
        }) = token_expenditure(usage_report)
        else {
            return Ok(None);
        };
        // An unchanged cumulative total spends nothing, so a repeat that reaches a
        // later turn belongs to the turn that first reported it.
        if self
            .latest
            .get(&address.thread_id)
            .is_some_and(|(turn, key)| *key == report_key && *turn != address.turn_id)
        {
            return Ok(None);
        }
        let report_id = UsageReportId::new(report_key.clone())
            .map_err(|_| "Codex token usage has an invalid report ID. Skipped this report.")?;
        let report = TurnUsageReport::tokens(
            report_id,
            None,
            now_ms(),
            Some(usage),
            Some(cumulative),
            cumulative_total,
        )
        .map_err(
            |_| "Codex token usage contains inconsistent measurements. Skipped this report.",
        )?;
        self.retain(&address.turn_id, &report)?;
        self.latest.insert(
            address.thread_id.clone(),
            (address.turn_id.clone(), report_key),
        );
        Ok(Some(report))
    }

    fn retain(&mut self, turn: &TurnId, report: &TurnUsageReport) -> Result<(), &'static str> {
        let reports = self.reports.entry(turn.clone()).or_default();
        if let Some(old) = reports
            .iter_mut()
            .find(|old| old.report_id() == report.report_id())
        {
            old.merge(report).map_err(|_| {
                "Codex replayed token usage with conflicting measurements. Kept the original report."
            })?;
            return Ok(());
        }
        reports.push(report.clone());
        Ok(())
    }
}
