"""Combine overlapping field recordings into listening sessions."""

from __future__ import annotations

from collections import defaultdict
from collections.abc import Iterable, Iterator
from dataclasses import dataclass, field
from datetime import datetime, timedelta
from enum import Enum
from typing import Protocol


class Quality(Enum):
    CLEAR = "clear"
    WIND = "wind"
    CLIPPED = "clipped"


@dataclass(frozen=True, slots=True)
class Recording:
    site: str
    start: datetime
    duration: timedelta
    species: tuple[str, ...]
    quality: Quality = Quality.CLEAR

    def __post_init__(self) -> None:
        if self.duration <= timedelta():
            raise ValueError("recording must have a positive duration")

    @property
    def end(self) -> datetime:
        return self.start + self.duration


class Gate(Protocol):
    def accepts(self, recording: Recording) -> bool: ...


@dataclass(slots=True)
class SpeciesGate:
    allowed: frozenset[str]

    def accepts(self, recording: Recording) -> bool:
        match recording:
            case Recording(quality=Quality.CLIPPED):
                return False
            case Recording(species=names, quality=Quality.WIND) if len(names) < 2:
                return False
            case Recording(species=names):
                return not self.allowed.isdisjoint(names)


@dataclass(slots=True)
class Session:
    site: str
    start: datetime
    end: datetime
    detections: set[str] = field(default_factory=set)

    @classmethod
    def open(cls, clip: Recording) -> Session:
        return cls(clip.site, clip.start, clip.end, set(clip.species))

    def extend(self, clip: Recording) -> None:
        if clip.site != self.site or clip.start < self.start:
            raise ValueError("out-of-order recording")
        self.end = max(self.end, clip.end)
        self.detections.update(clip.species)


def sessions(
    recordings: Iterable[Recording],
    gate: Gate,
    *,
    gap: timedelta = timedelta(minutes=5),
) -> Iterator[Session]:
    grouped: dict[str, list[Recording]] = defaultdict(list)
    for recording in recordings:
        if gate.accepts(recording):
            grouped[recording.site].append(recording)

    for site in sorted(grouped):
        clips = sorted(grouped[site], key=lambda clip: clip.start)
        current = Session.open(clips[0])
        for clip in clips[1:]:
            if clip.start > current.end + gap:
                yield current
                current = Session.open(clip)
            else:
                current.extend(clip)
        yield current


def bulletin(records: Iterable[Session]) -> str:
    def describe(item: Session) -> str:
        names = ", ".join(sorted(item.detections))
        return f"{item.start:%H:%M}–{item.end:%H:%M} · {item.site} · {names}"

    return "\n".join(describe(item) for item in records)


if __name__ == "__main__":
    dawn = datetime(2025, 6, 8, 4, 50)
    short = timedelta(minutes=3)
    morning = [
        Recording("Île", dawn, short, ("tern", "gull")),
        Recording("Fen", dawn, short, ("snipe",), Quality.WIND),
        Recording("Île", dawn + short, short, ("tern", "eider")),
        Recording("Fen", dawn + 4 * short, short, ("snipe", "rail")),
    ]
    print(bulletin(sessions(morning, SpeciesGate(frozenset({"tern", "rail"})))))
