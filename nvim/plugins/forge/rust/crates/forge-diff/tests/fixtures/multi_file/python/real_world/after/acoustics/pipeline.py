"""Run independent recording feeds, then publish their combined chronological review."""

from __future__ import annotations

import asyncio
from collections import Counter
from collections.abc import AsyncIterable, AsyncIterator, Callable, Iterable, Iterator
from contextlib import asynccontextmanager, contextmanager
from dataclasses import dataclass, field
from typing import Protocol, Self, final, runtime_checkable

from .ingest import Decoder, MalformedPacket, Payload
from .model import Archive, Band, Calibration, Detection, Fault, SpeciesId


@runtime_checkable
class Gate(Protocol):
    def accepts(self, event: Detection, /) -> bool: ...


class Sink[T](Protocol):
    async def publish(self, value: T, /) -> None: ...


@dataclass(slots=True)
class Threshold:
    calibration: Calibration
    bands: frozenset[Band] = frozenset(Band)

    def accepts(self, event: Detection, /) -> bool:
        return any(
            peak.band in self.bands and self.calibration.accepts(peak)
            for peak in event.peaks
        )


@dataclass(slots=True)
class FieldNotes:
    excluded: frozenset[str] = frozenset({"maintenance", "test", "calibration"})

    def accepts(self, event: Detection, /) -> bool:
        match event:
            case Detection(faults=flags) if flags & Fault.UNUSABLE:
                return False
            case Detection(annotations=(*_, "verified")):
                return True
            case Detection(annotations=notes):
                return self.excluded.isdisjoint(notes)
        return False


@contextmanager
def listening_level(calibration: Calibration, gain: float) -> Iterator[Calibration]:
    previous = calibration.gain
    calibration.gain = gain
    try:
        yield calibration
    finally:
        calibration.gain = previous


@dataclass(slots=True)
class Feed:
    name: str
    decoder: Decoder
    packets: AsyncIterable[Payload]

    async def __aiter__(self) -> AsyncIterator[Detection]:
        number = 0
        async for packet in self.packets:
            number += 1
            try:
                yield self.decoder.decode(packet)
            except (ValueError, KeyError, TypeError) as exc:
                raise MalformedPacket(self.name, number, str(exc)) from exc


@final
@dataclass(slots=True)
class Review:
    @dataclass(frozen=True, slots=True)
    class Entry:
        event: Detection
        rejected_by: tuple[str, ...]

        @property
        def accepted(self) -> bool:
            return not self.rejected_by

    entries: list[Entry] = field(default_factory=list)
    errors: list[str] = field(default_factory=list)

    def add(self, event: Detection, *gates: Gate) -> Self:
        failures = tuple(type(gate).__name__ for gate in gates if not gate.accepts(event))
        self.entries.append(self.Entry(event, failures))
        return self

    def approved_events(self) -> Iterator[Detection]:
        yield from (entry.event for entry in self.entries if entry.accepted)

    def counts(self) -> Counter[SpeciesId]:
        return Counter(event.species for event in self.approved_events())

    def stations(self) -> set[str]:
        return {event.site.code for event in self.approved_events()}


@asynccontextmanager
async def publication(sink: Sink[Review]) -> AsyncIterator[Review]:
    summary = Review()
    yield summary
    await sink.publish(summary)


async def review(
    feeds: Iterable[Feed],
    *gates: Gate,
    sink: Sink[Review],
    progress: Callable[[str, int], None] | None = None,
) -> Review:
    """Quarantine a malformed feed without discarding complete sibling feeds."""
    records: Archive[Detection] = Archive()

    async def collect(feed: Feed) -> None:
        batch = [event async for event in feed]
        records.extend(batch)
        if progress is not None:
            progress(feed.name, len(batch))

    async with publication(sink) as summary:
        async def isolated(feed: Feed) -> None:
            try:
                await collect(feed)
            except MalformedPacket as error:
                summary.errors.append(str(error))

        async with asyncio.TaskGroup() as group:
            for feed in feeds:
                group.create_task(isolated(feed), name=feed.name)

        summary.errors.sort()
        for event in records:
            summary.add(event, *gates)
    return summary
