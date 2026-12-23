// This fixture builds storage through a handle of its own, outside any running host.
#![allow(clippy::disallowed_methods)]
//! Measure exchange serialization and timeline replacement without modifying retained state.

use std::{hint::black_box, path::Path, time::Instant};

use forge_harness::error::{Context, Result};
use forge_harness::history::SqliteStore;
use forge_harness::session::state_machine::SessionPhase;
use forge_harness::session::updates::stream::TimelineStream;

const SAMPLE_COUNT: usize = 5;

/// Read one exchange as diagnostic input and measure independent processing stages.
fn main() -> Result<()> {
    let arguments: Vec<_> = std::env::args().skip(1).collect();
    forge_harness::error::ensure!(
        arguments.len() == 2,
        "usage: exchange_profile DATABASE EXCHANGE_ID"
    );
    let database = Path::new(&arguments[0]).canonicalize()?;
    let data_root = database
        .ancestors()
        .nth(3)
        .context("expected a Forge history database path")?;
    forge_harness::error::ensure!(
        forge_harness::history::state::database(data_root) == database,
        "expected the current Forge history database at state/v{}/harness.sqlite3",
        forge_harness::history::state::VERSION,
    );
    let source = SqliteStore::read_only(data_root)?;
    let exchange = source
        .load_exchange(&arguments[1])?
        .context("diagnostic exchange is missing")?;
    let encoded = serde_json::to_string(&exchange)?;
    println!("payload_bytes={}", encoded.len());
    measure("serialize_string", || {
        Ok(black_box(serde_json::to_string(&exchange)?))
    })?;
    measure("parse_exchange", || {
        Ok(black_box(serde_json::from_str::<
            forge_harness::session::Exchange,
        >(&encoded)?))
    })?;
    measure("load_exchange", || {
        Ok(black_box(
            source
                .load_exchange(&arguments[1])?
                .context("diagnostic exchange is missing")?,
        ))
    })?;
    let mut timeline = TimelineStream::new(exchange.session_id.clone());
    let mut replacement = (0..SAMPLE_COUNT)
        .map(|index| {
            let mut incoming = source
                .load_exchange(&exchange.id)?
                .context("fixture exchange is missing")?;
            incoming.prompt = format!("{} · sample {index}", incoming.prompt);
            Ok(incoming)
        })
        .collect::<Result<Vec<_>>>()?
        .into_iter();
    timeline.update_live(Some(exchange), SessionPhase::Idle, false)?;
    measure("replace_timeline", || {
        Ok(black_box(timeline.update_live(
            replacement.next(),
            SessionPhase::Idle,
            false,
        )?))
    })?;
    Ok(())
}

/// Report individual samples, including destruction, without retaining payload contents.
fn measure<T>(name: &str, mut operation: impl FnMut() -> Result<T>) -> Result<()> {
    let mut samples = Vec::new();
    for _ in 0..SAMPLE_COUNT {
        let started = Instant::now();
        drop(operation()?);
        samples.push(started.elapsed().as_secs_f64() * 1000.0);
    }
    println!("{name}_ms={samples:?}");
    Ok(())
}
