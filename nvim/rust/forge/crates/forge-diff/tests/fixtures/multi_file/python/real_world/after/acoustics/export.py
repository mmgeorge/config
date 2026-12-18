"""Produce stable tabular exports for regional survey coordinators."""

from __future__ import annotations

import csv
from collections.abc import Callable, Iterable
from io import StringIO
from typing import Any, ClassVar, Self

from .model import Detection

type Cell = str | int | float
type Reader = Callable[[Detection], Cell]


class Column:
    """A labelled column evaluated against one accepted detection."""

    def __init__(self, label: str, read: Reader) -> None:
        self.label = label
        self.read = read

    def __call__(self, event: Detection) -> Cell:
        return self.read(event)


def column(label: str) -> Callable[[Reader], Column]:
    def wrap(read: Reader) -> Column:
        return Column(label, read)

    return wrap


def validate_headings(name: str, columns: dict[str, Column]) -> None:
    labels = [field.label for field in columns.values()]
    if len(set(labels)) != len(labels):
        raise TypeError(f"duplicate column headings in {name}")


class TableMeta(type):
    """Preserve inherited positions when a regional format overrides one column."""

    def __new__(
        mcls,
        name: str,
        bases: tuple[type, ...],
        namespace: dict[str, Any],
    ) -> Self:
        columns: dict[str, Column] = {}
        for base in reversed(bases):
            columns.update(getattr(base, "columns", {}))

        for key, value in namespace.items():
            if isinstance(value, Column):
                columns[key] = value
            elif key in columns:
                raise TypeError(f"{name}.{key} hides a report column")

        validate_headings(name, columns)
        namespace["columns"] = columns
        return super().__new__(mcls, name, bases, namespace)


class SurveyTable(metaclass=TableMeta):
    columns: ClassVar[dict[str, Column]]
    station = Column("Station", lambda event: event.site.code)
    species = Column("Species", lambda event: event.species)

    @column("Local time")
    def recorded(event: Detection) -> str:
        return event.start.isoformat(timespec="seconds")

    @column("Duration (s)")
    def duration(event: Detection) -> float:
        return round(event.duration.total_seconds(), 3)

    def __init__(self, delimiter: str = ",") -> None:
        self.__delimiter = delimiter

    def render(self, events: Iterable[Detection]) -> str:
        with StringIO(newline="") as buffer:
            writer = csv.writer(buffer, delimiter=self.__delimiter, lineterminator="\n")
            writer.writerow(field.label for field in self.columns.values())
            for event in events:
                writer.writerow(field(event) for field in self.columns.values())
            return buffer.getvalue()


class HabitatTable(SurveyTable):
    station = Column("Station name", lambda event: event.site.name)

    @column("Peak (Hz)")
    def peak(event: Detection) -> float:
        return event.strongest.hz

    @column("Latitude, longitude")
    def location(event: Detection) -> str:
        lat, lon = event.site.coordinates
        return f"{lat:.5f}, {lon:.5f}"


class EquipmentTable(SurveyTable):
    @column("Duration (ms)")
    def duration(event: Detection) -> int:
        return round(1000 * event.duration.total_seconds())

    @column("Channel")
    def channel(event: Detection) -> int:
        return event.strongest.channel

    @column("Peak (dB)")
    def peak(event: Detection) -> float:
        return event.strongest.db
