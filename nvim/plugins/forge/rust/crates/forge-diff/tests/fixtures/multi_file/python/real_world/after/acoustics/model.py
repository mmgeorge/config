"""Acoustic observations and calibration settings shared by all recorders."""

from __future__ import annotations

from collections.abc import Iterable, Iterator
from dataclasses import InitVar, dataclass, field
from datetime import datetime, timedelta
from enum import IntFlag, StrEnum, auto, unique
from functools import cached_property
from math import isfinite
from typing import ClassVar, Final, NamedTuple, NewType, Self, overload

type Coordinates = tuple[float, float]
type TrackKey = tuple[str, datetime]
type Window[T] = tuple[T, T]
SpeciesId = NewType("SpeciesId", str)

MAX_SAMPLE_RATE: Final = 192_000


@unique
class Band(StrEnum):
    LOW = "low"
    MID = "mid"
    HIGH = "high"

    @classmethod
    def at(cls, frequency: float) -> Self:
        if frequency < 400:
            return cls.LOW
        if frequency < 4_000:
            return cls.MID
        return cls.HIGH


class Fault(IntFlag):
    NONE = 0
    WIND = auto()
    CLIPPED = auto()
    HANDLING = auto()
    UNUSABLE = CLIPPED | HANDLING


class Peak(NamedTuple):
    hz: float
    db: float
    channel: int = 0

    @property
    def band(self) -> Band:
        return Band.at(self.hz)


class Decibels:
    """Store a finite mixer setting under its owning field's private name."""

    def __init__(self, minimum: float, maximum: float) -> None:
        self.minimum, self.maximum = minimum, maximum

    def __set_name__(self, owner: type, name: str) -> None:
        self.key = f"_{owner.__name__}_{name}"

    @overload
    def __get__(self, instance: None, owner: type) -> Self: ...

    @overload
    def __get__(self, instance: object, owner: type | None = None) -> float: ...

    def __get__(self, instance: object | None, owner: type | None = None) -> Self | float:
        if instance is None:
            return self
        return vars(instance)[self.key]

    def __set__(self, instance: object, value: float) -> None:
        if not self.minimum <= value <= self.maximum:
            raise ValueError(f"{self.key} outside calibrated range")
        vars(instance)[self.key] = float(value)


class Calibration:
    gain = Decibels(-30, 60)
    floor = Decibels(-140, 0)

    def __init__(self, *, gain: float = 0, floor: float = -72) -> None:
        self.gain = gain
        self.floor = floor

    @property
    def threshold(self) -> float:
        return self.floor + self.gain

    @threshold.setter
    def threshold(self, value: float) -> None:
        self.floor = value - self.gain

    def accepts(self, peak: Peak) -> bool:
        return peak.db >= self.threshold


@dataclass(frozen=True, slots=True, order=True)
class Site:
    code: str
    coordinates: Coordinates = field(compare=False)
    name: str = field(compare=False)

    def __post_init__(self) -> None:
        lat, lon = self.coordinates
        if not (-90 <= lat <= 90 and -180 <= lon <= 180):
            raise ValueError(f"invalid coordinates for {self.code}")

    @classmethod
    def from_row(cls, code: str, name: str, /, *, lat: float, lon: float) -> Self:
        return cls(code.upper(), (lat, lon), name.strip())


@dataclass(frozen=True, kw_only=True)
class Detection:
    site: Site
    start: datetime
    duration: timedelta
    species: SpeciesId
    peaks: tuple[Peak, ...]
    rate: InitVar[int] = 48_000
    faults: Fault = Fault.NONE
    annotations: tuple[str, ...] = ()
    min_duration: ClassVar[timedelta] = timedelta(milliseconds=40)

    def __post_init__(self, rate: int) -> None:
        if self.start.utcoffset() is None:
            raise ValueError("recordings need a time zone")
        if self.duration < self.min_duration or not self.peaks:
            raise ValueError("empty detection")
        if not 0 < rate <= MAX_SAMPLE_RATE:
            raise ValueError("unsupported sample rate")
        for peak in self.peaks:
            if not 0 < peak.hz <= rate / 2 or not isfinite(peak.db):
                raise ValueError(f"invalid peak {peak!r}")

    @property
    def key(self) -> TrackKey:
        return self.site.code, self.start

    @property
    def window(self) -> Window[datetime]:
        return self.start, self.start + self.duration

    @cached_property
    def strongest(self) -> Peak:
        return max(self.peaks, key=lambda peak: peak.db)

    def overlaps(self, other: Detection, /) -> bool:
        left, right = self.window
        start, end = other.window
        return self.site == other.site and left < end and start < right


class Archive[T: Detection]:
    """Group detections by recorder start without discarding simultaneous calls."""

    def __init__(self, events: Iterable[T] = ()) -> None:
        self._groups: dict[TrackKey, list[T]] = {}
        self.extend(events)

    def extend(self, events: Iterable[T]) -> None:
        for event in events:
            self._groups.setdefault(event.key, []).append(event)

    def __iter__(self) -> Iterator[T]:
        for key in sorted(self._groups):
            yield from self._groups[key]

    def __getitem__(self, key: TrackKey) -> tuple[T, ...]:
        return tuple(self._groups[key])

    def __len__(self) -> int:
        return sum(map(len, self._groups.values()))

    def __contains__(self, key: object) -> bool:
        return isinstance(key, tuple) and key in self._groups
