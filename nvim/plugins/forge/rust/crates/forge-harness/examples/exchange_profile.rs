// This fixture builds storage through a handle of its own, outside any running host.
#![allow(clippy::disallowed_methods)]
//! Measure exchange serialization, timeline replacement and tool starts without modifying retained
//! state.

use std::{
    collections::HashMap,
    hint::black_box,
    path::Path,
    time::{Duration, Instant},
};

use forge_buffer::identity::{DocumentId, ViewId};
use forge_buffer::node::{NodeKind, NodeState};
use forge_buffer::width::WidthProfile;
use forge_exchange::test_support::running_exchange;
use forge_exchange::turn::{
    ToolAddress,
    test_support::{address, item_event},
};
use forge_harness::error::{Context, Result};
use forge_harness::history::HistoryStore;
use forge_harness::session::Exchange;
use forge_harness::session::timeline::{SessionTimeline, TimelineEntry};
use forge_provider_api::{
    InspectableArguments, ItemEvent, ItemId, ItemStart, ToolDescriptor, TurnAddress,
};
use forge_transcript::nodes::{NodeAction, NodeRequest};
use forge_transcript::update::{TimelineOperation, TimelineView, TranscriptEntryUpdate};
use forge_transcript::{NodePage, Transcript};

const SAMPLE_COUNT: usize = 5;
const TOOL_COUNT: usize = 500;
const NOW_MS: i64 = 1_000;

/// Measure one saved exchange, or a synthetic one that starts many tools.
fn main() -> Result<()> {
    let arguments: Vec<_> = std::env::args().skip(1).collect();
    if arguments == ["tool-starts"] {
        return profile_tool_starts();
    }
    forge_harness::error::ensure!(
        arguments.len() == 2,
        "usage: exchange_profile DATABASE EXCHANGE_ID, or exchange_profile tool-starts"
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
    let source = HistoryStore::read_only(data_root)?;
    let exchange = source
        .load_exchange(&arguments[1])?
        .context("diagnostic exchange is missing")?;
    measure("load_exchange", || {
        Ok(black_box(
            source
                .load_exchange(&arguments[1])?
                .context("diagnostic exchange is missing")?,
        ))
    })?;
    let mut timeline = SessionTimeline::new(exchange.session_id.clone());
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
    timeline.reconcile(vec![entry(exchange)], None)?;
    measure("replace_timeline", || {
        let next = replacement.next().map(entry).into_iter().collect();
        Ok(black_box(timeline.reconcile(next, None)?))
    })?;
    Ok(())
}

fn entry(exchange: Exchange) -> TimelineEntry {
    TimelineEntry::Exchange {
        id: exchange.id.clone(),
        created_at_ms: exchange.created_at_ms,
        exchange: exchange.into(),
        agent_summaries: Vec::new(),
    }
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

/// Choose the transcript operation that displays a tool start.
#[derive(Clone, Copy)]
enum ToolStartPath {
    /// Append the call to its visible group.
    Append,
    /// Render the whole entry and send the blocks that differ.
    FullRender,
}

/// Time each of 500 tool starts in one expanded exchange through both update paths.
fn profile_tool_starts() -> Result<()> {
    let mut displayed = Vec::new();
    for (name, path) in [
        ("append_visible_tool", ToolStartPath::Append),
        ("full_render", ToolStartPath::FullRender),
    ] {
        let mut profile = ToolStarts::open()?;
        let samples = (1..TOOL_COUNT)
            .map(|index| profile.start_tool(index, path))
            .collect::<Result<Vec<_>>>()?;
        report_tool_starts(name, &samples);
        displayed.push(profile.rows()?);
    }
    forge_harness::error::ensure!(
        displayed[0] == displayed[1],
        "the append and the full render displayed different rows"
    );
    Ok(())
}

/// Report the mean and maximum, with the first and last 50 starts showing growth with length.
fn report_tool_starts(name: &str, samples: &[Duration]) {
    let mean_us = |samples: &[Duration]| {
        samples.iter().sum::<Duration>().as_secs_f64() * 1e6 / samples.len() as f64
    };
    println!(
        "{name}: starts={} mean_us={:.1} first_50_us={:.1} last_50_us={:.1} max_us={:.1}",
        samples.len(),
        mean_us(samples),
        mean_us(&samples[..50]),
        mean_us(&samples[samples.len() - 50..]),
        samples
            .iter()
            .max()
            .map_or(0.0, |max| max.as_secs_f64() * 1e6),
    );
}

/// One running exchange displayed with every activity fold open.
struct ToolStarts {
    transcript: Transcript,
    entries: [TimelineEntry; 1],
    positions: HashMap<String, usize>,
    turn: TurnAddress,
    revision: u64,
    node_sequence: u64,
}

impl ToolStarts {
    /// Open the exchange with its first tool running, so later starts extend a visible group.
    fn open() -> Result<Self> {
        let mut exchange = running_exchange("tool-starts");
        let turn = address(&exchange, "inspect");
        exchange.start_turn(turn.clone(), NOW_MS)?;
        exchange.apply_event(&tool_start(&turn, 0), NOW_MS)?;
        let positions = HashMap::from([(exchange.id.clone(), 0)]);
        let entries = [entry(exchange)];
        let recent = vec![entries[0].id()];
        let transcript = Transcript::open(
            DocumentId("tool-starts".into()),
            ViewId("main".into()),
            WidthProfile::default(),
            &timeline_view(&entries, &positions, 0),
            None,
            recent,
        )?;
        let mut profile = Self {
            transcript,
            entries,
            positions,
            turn,
            revision: 0,
            node_sequence: 0,
        };
        for kind in [NodeKind::Exchange, NodeKind::Thought, NodeKind::ToolGroup] {
            profile.expand(kind)?;
        }
        Ok(profile)
    }

    /// Start one tool and time only the transcript update and flush that display it.
    fn start_tool(&mut self, index: usize, path: ToolStartPath) -> Result<Duration> {
        self.entries[0]
            .exchange_mut()
            .context("profile entry has no exchange")?
            .apply_event(&tool_start(&self.turn, index), NOW_MS)?;
        let operation = match path {
            ToolStartPath::Append => TimelineOperation::ToolLifecycle {
                exchange_id: self.entries[0].id().as_str().into(),
                call: ToolAddress {
                    turn: self.turn.clone(),
                    item_id: tool_id(index),
                },
            },
            ToolStartPath::FullRender => TimelineOperation::Replace {
                index: 0,
                entry: TranscriptEntryUpdate::from(&self.entries[0]),
            },
        };
        let base = self.revision;
        self.revision += 1;
        let timeline = timeline_view(&self.entries, &self.positions, self.revision);
        let started = Instant::now();
        self.transcript
            .update(&timeline, base, std::iter::once(&operation), None)?;
        self.transcript.flush()?;
        Ok(started.elapsed())
    }

    fn expand(&mut self, kind: NodeKind) -> Result<()> {
        self.transcript.flush()?;
        let (frame, _) = self.transcript.open_snapshots()?;
        let node: NodeState = frame
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == kind)
            .context("profile activity fold is missing")?
            .clone();
        self.node_sequence += 1;
        let request = NodeRequest {
            document: self.transcript.id().clone(),
            view: ViewId("main".into()),
            sequence: self.node_sequence,
            node: node.id.0,
            generation: node.generation,
            action: NodeAction::SetExpansion { expanded: true },
            rows: 48,
            width: self.transcript.width().clone(),
        };
        self.transcript.admit_node(&request)?;
        self.transcript
            .apply_node(request, NodePage::default(), NOW_MS)?;
        Ok(())
    }

    fn rows(&mut self) -> Result<Vec<String>> {
        self.transcript.flush()?;
        let (frame, _) = self.transcript.open_snapshots()?;
        Ok(frame
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .map(str::to_owned)
            .collect())
    }
}

fn timeline_view<'a>(
    entries: &'a [TimelineEntry; 1],
    positions: &'a HashMap<String, usize>,
    revision: u64,
) -> TimelineView<'a> {
    TimelineView {
        session_id: "session",
        revision,
        entries,
        positions,
        heading_display: Default::default(),
        now_ms: NOW_MS,
    }
}

fn tool_start(turn: &TurnAddress, index: usize) -> forge_exchange::turn::test_support::NativeEvent {
    let descriptor = ToolDescriptor {
        name: "shell".into(),
        title: format!("Inspect seed tray {index}"),
        semantics: Default::default(),
        arguments: InspectableArguments::empty(),
    };
    item_event(
        turn,
        tool_id(index).as_str(),
        ItemEvent::Started(ItemStart::CommandExecution(descriptor)),
    )
}

fn tool_id(index: usize) -> ItemId {
    ItemId::new(format!("tray-{index}")).expect("fixture item ID is nonempty")
}
