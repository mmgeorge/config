"""Decode compact recorder packets and annotated submissions into the same archive."""

from __future__ import annotations

import json
from abc import ABC, abstractmethod
from collections.abc import Callable, Iterable, Iterator, Mapping
from datetime import datetime, timedelta
from functools import singledispatch, wraps
from typing import ClassVar, Literal, NotRequired, TypedDict, override

from .model import Detection, Fault, Peak, Site, SpeciesId


class Submission(TypedDict):
    site: str
    start: str
    species: str
    seconds: float
    peaks: list[list[float]]
    faults: NotRequired[list[str]]
    notes: NotRequired[list[str]]


type WireFormat = Literal["json", "tab"]
type Payload = Mapping[str, object] | str | bytes


class MalformedPacket(ValueError):
    """A recorder submitted a packet that cannot be assigned to a survey."""

    def __init__(self, source: str, number: int, reason: str) -> None:
        super().__init__(f"{source} line {number}: {reason}")
        self.source, self.number = source, number


def counted[**P, R](counts: dict[str, int]) -> Callable[[Callable[P, R]], Callable[P, R]]:
    def decorate(function: Callable[P, R]) -> Callable[P, R]:
        key = function.__qualname__

        @wraps(function)
        def capture(*args: P.args, **kwargs: P.kwargs) -> R:
            result = function(*args, **kwargs)
            counts[key] = counts.get(key, 0) + 1
            return result

        return capture

    return decorate


@singledispatch
def unpack(payload: object) -> object:
    raise TypeError(f"unknown packet type {type(payload).__name__}")


@unpack.register(bytes)
def _binary(payload: bytes) -> object:
    return unpack(payload.decode("utf-8-sig"))


@unpack.register(str)
def _text(payload: str) -> object:
    return json.loads(payload)


@unpack.register(Mapping)
def _mapping(payload: Mapping[str, object]) -> object:
    return payload


def parse_peak(value: object) -> Peak:
    match value:
        case [int() | float() as hz, int() | float() as db]:
            return Peak(hz, db)
        case [hz, db, int(channel)] if channel >= 0:
            return Peak(float(hz), float(db), channel)
        case {"hz": hz, "db": db, **metadata}:
            return Peak(float(hz), float(db), int(metadata.get("channel", 0)))
        case _:
            raise ValueError(f"invalid frequency sample {value!r}")


decoded: dict[str, int] = {}


class Decoder(ABC):
    formats: ClassVar[dict[str, type[Decoder]]] = {}

    def __init_subclass__(cls, *, format_name: WireFormat, **kwargs: object) -> None:
        super().__init_subclass__(**kwargs)
        if format_name in cls.formats:
            raise ValueError(f"duplicate decoder {format_name}")
        cls.formats[format_name] = cls

    def __init__(self, sites: Iterable[Site]) -> None:
        self.sites = {site.code: site for site in sites}

    @classmethod
    def open(cls, kind: WireFormat, sites: Iterable[Site]) -> Decoder:
        return cls.formats[kind](sites)

    @abstractmethod
    def decode(self, payload: Payload, /) -> Detection:
        """Return a validated observation or raise a packet error."""

    def read(self, source: str, packets: Iterable[Payload]) -> Iterator[Detection]:
        for number, packet in enumerate(packets, start=1):
            try:
                yield self.decode(packet)
            except (ValueError, TypeError, KeyError) as exc:
                raise MalformedPacket(source, number, str(exc)) from exc


class JsonDecoder(Decoder, format_name="json"):
    @staticmethod
    def _flags(names: Iterable[str]) -> Fault:
        flags = Fault.NONE
        for name in names:
            flags |= Fault[name.upper()]
        return flags

    @override
    @counted(decoded)
    def decode(self, payload: Payload, /) -> Detection:
        match unpack(payload):
            case {
                "site": str(code),
                "start": str(stamp),
                "species": str(species),
                "seconds": seconds,
                "peaks": [first, *rest],
                **metadata,
            }:
                return Detection(
                    site=self.sites[code.upper()],
                    start=datetime.fromisoformat(stamp),
                    duration=timedelta(seconds=float(seconds)),
                    species=SpeciesId(species),
                    peaks=tuple(parse_peak(value) for value in [first, *rest]),
                    faults=self._flags(metadata.get("faults", [])),
                    annotations=tuple(metadata.get("notes", [])),
                )
            case {"site": str(code)}:
                raise ValueError(f"incomplete packet from {code}")
            case _:
                raise ValueError("missing station code")


class TabDecoder(Decoder, format_name="tab"):
    @override
    @counted(decoded)
    def decode(self, payload: Payload, /) -> Detection:
        if isinstance(payload, bytes):
            payload = payload.decode("utf-8-sig")
        if not isinstance(payload, str):
            raise TypeError("compact recorders send text")
        code, stamp, species, seconds, hz, db, *notes = payload.rstrip("\r\n").split("\t")
        return Detection(
            site=self.sites[code.upper()],
            start=datetime.fromisoformat(stamp),
            duration=timedelta(seconds=float(seconds)),
            species=SpeciesId(species),
            peaks=(Peak(float(hz), float(db)),),
            annotations=tuple(notes),
        )
