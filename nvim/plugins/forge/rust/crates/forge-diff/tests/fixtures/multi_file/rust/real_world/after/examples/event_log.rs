//! Append fixed-size gateway events to a memory log and replay one station.
use std::collections::BTreeMap;
use std::io::{self, Write as _};
use std::ops::Range;
use std::slice;

const RECORD_BYTES: usize = 8;
const _: () = assert!(size_of::<Event>() == RECORD_BYTES);

/// A fixed-width record with a stable byte layout.
///
/// # Safety
/// Every byte of an instance must be initialized, including padding. Records
/// must not contain pointers, interior mutability or platform-dependent fields.
unsafe trait WireRecord: Copy {
    const WIDTH: usize = size_of::<Self>();

    fn bytes(&self) -> &[u8] {
        // SAFETY: implementations guarantee a fully initialized representation.
        unsafe { slice::from_raw_parts(std::ptr::from_ref(self).cast::<u8>(), size_of::<Self>()) }
    }
}

#[derive(Clone, Copy, Debug)]
#[repr(C)]
struct Event {
    station: [u8; 3],
    r#type: u8,
    sequence: [u8; 4],
}

impl Event {
    const fn new(station: [u8; 3], kind: u8, sequence: u32) -> Self {
        Self { station, r#type: kind, sequence: sequence.to_le_bytes() }
    }

    fn parse(bytes: &[u8]) -> Option<Self> {
        let [a, b, c, kind, w, x, y, z] = *bytes else { return None };
        Some(Self { station: [a, b, c], r#type: kind, sequence: [w, x, y, z] })
    }
}

// SAFETY: all fields are byte arrays or bytes, with alignment one and no padding.
unsafe impl WireRecord for Event {}

#[derive(Default)]
struct Log {
    data: Vec<u8>,
    batches: BTreeMap<u64, Range<usize>>,
}

impl Log {
    fn begin(&mut self, id: u64) -> Option<Batch<'_>> {
        if self.batches.contains_key(&id) {
            return None;
        }
        let start = self.data.len();
        Some(Batch { log: self, id, start, committed: false })
    }

    fn replay<'log, 'key>(
        &'log self,
        station: &'key [u8; 3],
    ) -> impl Iterator<Item = Event> + 'key
    where
        'log: 'key,
    {
        self.data.chunks_exact(Event::WIDTH)
            .filter_map(Event::parse)
            .filter(move |event| &event.station == station)
    }
}

/// Drop rolls back an unfinished batch, including an early return from the caller.
#[must_use]
struct Batch<'a> {
    log: &'a mut Log,
    id: u64,
    start: usize,
    committed: bool,
}

impl Batch<'_> {
    fn append(&mut self, event: Event) -> io::Result<()> {
        self.log.data.write_all(event.bytes())
    }

    fn commit(mut self) -> usize {
        let end = self.log.data.len();
        self.log.batches.insert(self.id, self.start..end);
        self.committed = true;
        (end - self.start) / Event::WIDTH
    }
}

impl Drop for Batch<'_> {
    fn drop(&mut self) {
        if !self.committed {
            self.log.data.truncate(self.start);
        }
    }
}

fn main() -> io::Result<()> {
    let mut log = Log::default();
    let mut first = log.begin(1).expect("new event log");
    first.append(Event::new(*b"BAY", 1, 20))?;
    first.append(Event::new(*b"CTR", 1, 21))?;
    first.append(Event::new(*b"BAY", 2, 22))?;
    println!("{} records", first.commit());

    if let Some(mut pending) = log.begin(2) {
        pending.append(Event::new(*b"BAY", 1, 23))?;
        // The final gateway acknowledgement was missing.
    }

    for event in log.replay(b"BAY") {
        println!("{} · type {}", u32::from_le_bytes(event.sequence), event.r#type);
    }
    Ok(())
}
