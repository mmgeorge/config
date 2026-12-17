//! Request-local measurements never become part of a cached graph or page.

use std::{cell::RefCell, time::Instant};

use forge_call_analysis::SideTiming;
use serde::Serialize;

use super::{CallPage, Progress};

#[derive(Debug, Default, Serialize)]
pub struct CallTiming {
    pub host_us: f64,
    pub snapshot_us: f64,
    pub snapshot_cached: bool,
    pub wait_us: f64,
    pub page_cached: bool,
    pub graph_cached: bool,
    pub declaration_us: f64,
    pub changed_definitions: usize,
    pub merge_us: f64,
    pub reachability_us: f64,
    pub roots_us: f64,
    pub root_count: usize,
    pub verify_us: f64,
    pub adapters: Vec<AdapterTiming>,
}

#[derive(Debug, Serialize)]
pub struct AdapterTiming {
    pub language: &'static str,
    pub source_us: f64,
    pub source_reads: usize,
    pub source_hits: usize,
    pub adapter_us: f64,
    pub failed: bool,
    pub sides: Vec<SideTiming>,
}

tokio::task_local! {
    static CURRENT: RefCell<CallTiming>;
    static PROGRESS: Progress;
}

pub(super) fn phase(name: &'static str, language: &'static str, count: usize) {
    let _ = PROGRESS.try_with(|send| send(name, language, count));
}

pub(super) fn observer() -> Option<Progress> {
    PROGRESS.try_with(Clone::clone).ok()
}

impl CallPage {
    /// Scope the measurements to one RPC, including lock waits and snapshot validation.
    pub async fn measure<E>(
        progress: Option<Progress>,
        request: impl Future<Output = Result<Self, E>>,
    ) -> Result<Self, E> {
        let Some(progress) = progress else {
            return request.await;
        };
        let started = Instant::now();
        CURRENT.scope(RefCell::default(), async {
            let mut page = PROGRESS.scope(progress, request).await?;
            let mut stats = CURRENT.with(RefCell::take);
            stats.host_us = microseconds(started);
            page.timing = Some(stats);
            Ok(page)
        }).await
    }
}

pub(super) fn start() -> Option<Instant> {
    CURRENT.try_with(|_| Instant::now()).ok()
}

pub(super) fn microseconds(start: Instant) -> f64 {
    start.elapsed().as_secs_f64() * 1_000_000.0
}

pub(super) fn record(start: Option<Instant>, update: impl FnOnce(&mut CallTiming, f64)) {
    if let Some(start) = start {
        CURRENT.with(|stats| update(&mut stats.borrow_mut(), microseconds(start)));
    }
}
