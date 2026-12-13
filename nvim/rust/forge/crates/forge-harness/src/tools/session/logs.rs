use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use serde_json::Value;
use std::collections::{HashSet, VecDeque};
use std::fs::File;
use std::io::{ErrorKind, Read, Seek, SeekFrom};
use std::path::Path;

/// Restrict a session log read by wall-clock bounds, event names, and conversation ownership.
pub(super) struct LogFilter {
    from_ms: Option<i64>,
    to_ms: Option<i64>,
    events: Option<HashSet<String>>,
    exchange_id: Option<String>,
}

/// Captures every retained segment's extent before reading a growing session log.
pub(super) struct LogSnapshot {
    segments: VecDeque<LogSegment>,
    filter: LogFilter,
    next_record: Option<Value>,
}

/// Reads captured bytes backwards without indexing or decoding the whole file.
struct LogSegment {
    file: File,
    remaining: u64,
    buffer: Vec<u8>,
    trailing_newline: bool,
    pending: bool,
}

/// Decode the physical envelope used when one logical record spans log segments.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct TraceChunk {
    id: String,
    sequence: usize,
    part_count: usize,
    payload_hex: String,
}

/// Only the common trace envelope participates in timestamp and event filters.
#[derive(Default, Deserialize)]
struct LogMetadata<'a> {
    timestamp_ms: Option<i64>,
    event: Option<&'a str>,
}

impl LogFilter {
    /// Validate explicit filters and intersect the timestamp bounds with a captured exchange.
    pub(super) fn new(
        from_ms: Option<i64>,
        to_ms: Option<i64>,
        events: Option<Vec<String>>,
        exchange: Option<&crate::exchange::Exchange>,
    ) -> Result<Self> {
        ensure!(
            from_ms.zip(to_ms).is_none_or(|(from, to)| from <= to),
            "from_ms must be less than or equal to to_ms"
        );
        ensure!(
            events.as_ref().is_none_or(|events| {
                !events.is_empty() && events.iter().all(|name| !name.trim().is_empty())
            }),
            "events must contain at least one event name and no empty names"
        );
        let (from_ms, to_ms, exchange_id) = if let Some(exchange) = exchange {
            let from_ms = Some(from_ms.map_or(exchange.created_at_ms, |from| {
                from.max(exchange.created_at_ms)
            }));
            let to_ms = exchange
                .completed_at_ms()
                .map(|completed| to_ms.map_or(completed, |to| to.min(completed)))
                .or(to_ms);
            (from_ms, to_ms, Some(exchange.id.clone()))
        } else {
            (from_ms, to_ms, None)
        };
        Ok(Self {
            from_ms,
            to_ms,
            events: events.map(|names| names.into_iter().collect()),
            exchange_id,
        })
    }

    /// Check the same diagnostic metadata exposed in the session log response.
    fn matches(&self, record: &Value) -> bool {
        let LogMetadata {
            timestamp_ms: timestamp,
            event,
        } = LogMetadata::deserialize(record).unwrap_or_default();
        self.from_ms
            .is_none_or(|from| timestamp.is_some_and(|at| at >= from))
            && self
                .to_ms
                .is_none_or(|to| timestamp.is_some_and(|at| at <= to))
            && self
                .events
                .as_ref()
                .is_none_or(|events| event.is_some_and(|name| events.contains(name)))
            && self.exchange_id.as_ref().is_none_or(|id| {
                [
                    "/payload/exchange_id",
                    "/payload/data/exchange_id",
                    "/payload/params/exchange_id",
                ]
                .into_iter()
                .filter_map(|path| record.pointer(path).and_then(Value::as_str))
                .all(|record_id| record_id == id.as_str())
            })
    }

    /// Detect a query that can use unread bytes alone to advertise another page.
    fn is_unfiltered(&self) -> bool {
        self.from_ms.is_none() && self.to_ms.is_none() && self.events.is_none()
    }
}

impl LogSnapshot {
    /// Open the current log before older rotations, retaining their captured byte lengths.
    pub(super) fn open(current: &Path, filter: LogFilter) -> Result<Option<Self>> {
        let mut segments = VecDeque::new();
        for path in std::iter::once(current.to_owned())
            .chain((1..=10).map(|generation| current.with_extension(format!("jsonl.{generation}"))))
        {
            let file = match File::open(&path) {
                Ok(file) => file,
                Err(error) if error.kind() == ErrorKind::NotFound => continue,
                Err(error) => return Err(error).context("open session log"),
            };
            let length = file.metadata()?.len();
            segments.push_back(LogSegment {
                file,
                remaining: length,
                buffer: Vec::new(),
                trailing_newline: true,
                pending: length > 0,
            });
        }
        Ok((!segments.is_empty()).then_some(Self {
            segments,
            filter,
            next_record: None,
        }))
    }

    /// Read the newest matching record without following later appends.
    pub(super) fn next(
        &mut self,
        mut check_active: impl FnMut() -> Result<()>,
    ) -> Result<Option<Value>> {
        if let Some(record) = self.next_record.take() {
            return Ok(Some(record));
        }
        if self
            .filter
            .from_ms
            .zip(self.filter.to_ms)
            .is_some_and(|(from, to)| from > to)
        {
            return Ok(None);
        }
        // Producers capture wall-clock time before enqueueing, so file order cannot bound a scan.
        while let Some(record) = self.next_logical(&mut check_active)? {
            if self.filter.matches(&record) {
                return Ok(Some(record));
            }
        }
        Ok(None)
    }

    /// Assemble the next complete record before applying filters to its metadata.
    fn next_logical(
        &mut self,
        mut check_active: impl FnMut() -> Result<()>,
    ) -> Result<Option<Value>> {
        let Some(mut record) = self.next_physical(&mut check_active)? else {
            return Ok(None);
        };
        let Some(envelope) = record.get_mut("trace_chunk") else {
            return Ok(Some(record));
        };
        let chunk: TraceChunk =
            serde_json::from_value(envelope.take()).context("decode session log chunk")?;
        ensure!(
            chunk.part_count > 0 && chunk.sequence == chunk.part_count - 1,
            "session log record is incomplete after rotation"
        );
        let mut fragments =
            vec![hex::decode(&chunk.payload_hex).context("decode session log chunk bytes")?];
        for expected in (0..chunk.sequence).rev() {
            check_active()?;
            let mut next = self
                .next_physical(&mut check_active)?
                .context("session log record is incomplete after rotation")?;
            let envelope = next
                .get_mut("trace_chunk")
                .context("session log chunk sequence was interrupted")?;
            let next: TraceChunk =
                serde_json::from_value(envelope.take()).context("decode session log chunk")?;
            ensure!(
                next.id == chunk.id
                    && next.part_count == chunk.part_count
                    && next.sequence == expected,
                "session log chunk sequence does not match its retained record"
            );
            fragments
                .push(hex::decode(&next.payload_hex).context("decode session log chunk bytes")?);
        }
        let bytes: Vec<u8> = fragments.into_iter().rev().flatten().collect();
        crate::codec::from_str(
            std::str::from_utf8(&bytes).context("session log record is not UTF-8")?,
        )
        .context("decode reassembled session log record")
        .map(Some)
    }

    /// Read one captured physical line, advancing across rotated segments.
    fn next_physical(
        &mut self,
        mut check_active: impl FnMut() -> Result<()>,
    ) -> Result<Option<Value>> {
        while let Some(segment) = self.segments.front_mut() {
            check_active()?;
            let Some(line) = segment.next_line(&mut check_active)? else {
                self.segments.pop_front();
                continue;
            };
            return crate::codec::from_str(
                std::str::from_utf8(&line).context("session log is not UTF-8")?,
            )
            .context("decode session log record")
            .map(Some);
        }
        Ok(None)
    }

    /// Capture one matching lookahead so a filtered cursor always leads to another result.
    pub(super) fn prepare_next(&mut self, check_active: impl FnMut() -> Result<()>) -> Result<()> {
        if !self.filter.is_unfiltered() && self.next_record.is_none() {
            self.next_record = self.next(check_active)?;
        }
        Ok(())
    }

    /// Detect another match or unread bytes in an unfiltered log.
    pub(super) fn has_remaining(&self) -> bool {
        self.next_record.is_some()
            || (self.filter.is_unfiltered() && self.segments.iter().any(|segment| segment.pending))
    }
}

impl LogSegment {
    /// Assemble one reverse-read line while preserving UTF-8 across bounded I/O blocks.
    fn next_line(
        &mut self,
        mut check_active: impl FnMut() -> Result<()>,
    ) -> Result<Option<Vec<u8>>> {
        if !self.pending {
            return Ok(None);
        }
        let mut fragments = Vec::new();
        loop {
            check_active()?;
            if let Some(delimiter) = self.buffer.iter().rposition(|byte| *byte == b'\n') {
                fragments.push(self.buffer.split_off(delimiter + 1));
                self.buffer.truncate(delimiter);
                break;
            }
            if self.remaining == 0 {
                fragments.push(std::mem::take(&mut self.buffer));
                self.pending = false;
                break;
            }
            if !self.buffer.is_empty() {
                fragments.push(std::mem::take(&mut self.buffer));
            }
            let start = self.remaining.saturating_sub(64 * 1024);
            let mut block = vec![0; usize::try_from(self.remaining - start)?];
            self.file.seek(SeekFrom::Start(start))?;
            if let Err(error) = self.file.read_exact(&mut block) {
                ensure!(
                    error.kind() != ErrorKind::UnexpectedEof,
                    "session log was truncated during inspection; retry the read"
                );
                return Err(error).context("read session log");
            }
            self.remaining = start;
            if self.trailing_newline {
                if block.last() == Some(&b'\n') {
                    block.pop();
                }
                self.trailing_newline = false;
            }
            self.buffer = block;
        }
        Ok(Some(fragments.into_iter().rev().flatten().collect()))
    }
}
