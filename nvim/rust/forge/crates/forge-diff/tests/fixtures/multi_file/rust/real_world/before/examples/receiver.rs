//! Convert four-byte track sensor payloads from the station gateway.
#![deny(unsafe_op_in_unsafe_fn)]

use std::{
    cell::Cell,
    fmt::{self, Display},
    marker::PhantomData,
    num::NonZeroU16,
    sync::{
        LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
};

const PAYLOAD_SIZE: usize = size_of::<Payload>();
static REJECTED: AtomicUsize = AtomicUsize::new(0);
static DISTRICTS: LazyLock<Vec<&str>> = LazyLock::new(|| {
    vec!["Quay", "Central", "Airport"]
});

thread_local! {
    static LAST_SENSOR: Cell<Option<Sensor>> = const { Cell::new(None) };
}

type Word = [u8; PAYLOAD_SIZE];
type Decoder = fn(Word) -> Result<Value, InvalidReading>;
type Visit<'a> = &'a mut dyn for<'b> FnMut(Frame<'b>);

#[derive(Clone, Copy, Debug)]
#[repr(u8)]
enum Kind {
    Temperature = 1,
    Occupancy = 2,
    Counter = 7,
}

impl TryFrom<u8> for Kind {
    type Error = InvalidReading;

    fn try_from(byte: u8) -> Result<Self, Self::Error> {
        match byte {
            1 => Ok(Self::Temperature),
            2 => Ok(Self::Occupancy),
            7 => Ok(Self::Counter),
            unknown => Err(InvalidReading::Kind(unknown)),
        }
    }
}

#[derive(Debug)]
enum Value {
    Celsius(f32),
    Occupied(bool),
    Trains { east: u16, west: u16 },
}

impl Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Celsius(value) => write!(f, "{value:.1} °C"),
            Self::Occupied(true) => f.write_str("occupied"),
            Self::Occupied(false) => f.write_str("clear"),
            Self::Trains { east, west } => write!(f, "east {east} · west {west}"),
        }
    }
}

#[derive(Debug)]
enum InvalidReading {
    Kind(u8),
    Sensor,
    NonFinite,
    InvalidFlag,
    Truncated,
}

/// The gateway presents a native-endian word. Both views accept every bit pattern.
#[repr(C)]
union Payload {
    bits: u32,
    temperature: f32,
}

impl Payload {
    fn decode(bytes: Word) -> Result<Value, InvalidReading> {
        let payload = Self { bits: u32::from_le_bytes(bytes) };
        // SAFETY: the entire four-byte word is initialized and all f32 bit patterns are valid.
        let temperature = unsafe { payload.temperature };
        temperature.is_finite()
            .then_some(Value::Celsius(temperature))
            .ok_or(InvalidReading::NonFinite)
    }
}

#[derive(Clone, Copy, Debug)]
#[repr(transparent)]
struct Sensor(NonZeroU16);

struct Frame<'a> {
    sensor: Sensor,
    district: &'a str,
    value: Value,
}

/// Select a decode function once per stream, outside the packet loop.
struct Stream<'a, T: ?Sized> {
    district: &'a str,
    decoder: Decoder,
    source: &'a T,
}

impl Stream<'_, [u8]> {
    fn visit(&self, visitor: Visit<'_>) -> Result<(), InvalidReading> {
        let mut packets = self.source.chunks_exact(6);
        for bytes in packets.by_ref() {
            let id = u16::from_le_bytes([bytes[0], bytes[1]]);
            let sensor = Sensor(NonZeroU16::new(id).ok_or(InvalidReading::Sensor)?);
            let word = bytes[2..].try_into().map_err(|_| InvalidReading::Truncated)?;
            let value = (self.decoder)(word)?;
            LAST_SENSOR.with(|last| last.set(Some(sensor)));
            visitor(Frame { sensor, district: self.district, value });
        }
        if packets.remainder().is_empty() {
            Ok(())
        } else {
            Err(InvalidReading::Truncated)
        }
    }
}

#[repr(C)]
struct Gateway {
    write: extern "C" fn(u16, u32) -> i32,
    reset: Option<extern "C" fn()>,
}

// A vendor handle is only valid during its registration callback.
#[repr(transparent)]
struct Registration<'a>(*const Gateway, PhantomData<&'a Gateway>);

impl<'a> From<&'a Gateway> for Registration<'a> {
    fn from(gateway: &'a Gateway) -> Self {
        Self(gateway, PhantomData)
    }
}

impl Registration<'_> {
    fn publish(&self, sensor: Sensor, raw: u32) -> i32 {
        // SAFETY: From borrows a live Gateway for the lifetime of this registration.
        let gateway = unsafe { &*self.0 };
        (gateway.write)(sensor.0.get(), raw)
    }
}

extern "C" fn record(sensor: u16, raw: u32) -> i32 {
    println!("gateway {sensor:04} {raw:08x}");
    0
}

fn decoder(kind: Kind) -> Decoder {
    fn occupancy(bytes: Word) -> Result<Value, InvalidReading> {
        match u32::from_le_bytes(bytes) {
            0 => Ok(Value::Occupied(false)),
            1 => Ok(Value::Occupied(true)),
            _ => Err(InvalidReading::InvalidFlag),
        }
    }

    match kind {
        Kind::Temperature => Payload::decode,
        Kind::Occupancy => occupancy,
        Kind::Counter => |[a, b, c, d]| Ok(Value::Trains {
            east: u16::from_le_bytes([a, b]),
            west: u16::from_le_bytes([c, d]),
        }),
    }
}

fn main() {
    let gateway = Gateway { write: record, reset: None };
    let registration = Registration::from(&gateway);
    let packets = [12, 0, 2, 0, 4, 0, 13, 0, 8, 0, 0, 0];
    let stream = Stream {
        district: DISTRICTS[1],
        decoder: decoder(Kind::Counter),
        source: &packets[..],
    };

    let result = stream.visit(&mut |frame| {
        println!("{} #{} · {}", frame.district, frame.sensor.0, frame.value);
        if let Value::Trains { east, west } = frame.value {
            registration.publish(frame.sensor, u32::from(east) + u32::from(west));
        }
    });
    if let Err(problem) = result {
        REJECTED.fetch_add(1, Ordering::Relaxed);
        match problem {
            InvalidReading::Kind(code) => eprintln!("unknown device class {code}"),
            other => eprintln!("incomplete batch: {other:?}"),
        }
    }
}
