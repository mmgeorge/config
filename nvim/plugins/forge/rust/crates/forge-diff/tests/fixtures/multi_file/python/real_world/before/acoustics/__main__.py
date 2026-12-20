"""Run the local dawn survey with python -m acoustics from python/integration/ on Python 3.12+."""

import asyncio
from collections.abc import AsyncIterator

from .export import EquipmentTable, HabitatTable
from .ingest import Decoder, Payload, Submission, decoded
from .model import Band, Calibration, Site
from .pipeline import Feed, FieldNotes, Review, Threshold, listening_level, review

SITES = (
    Site.from_row("bay", "Baie d’Été", lat=46.2, lon=-1.28),
    Site.from_row("hbr", "Hafenstraße", lat=53.5, lon=9.9),
)


class Console:
    async def publish(self, value: Review) -> None:
        print(f"Active stations: {', '.join(sorted(value.stations()))}")
        for species, count in value.counts().most_common():
            print(f"{species}: {count} calls")
        for table in (HabitatTable(), EquipmentTable(delimiter="\t")):
            print(table.render(value.accepted()), end="")
        for error in value.errors:
            print(f"Quarantined: {error}")


async def packets(*values: Payload) -> AsyncIterator[Payload]:
    for value in values:
        yield value


def morning_feeds() -> list[Feed]:
    first: Submission = {
        "site": "BAY",
        "start": "2026-04-03T05:32:00+02:00",
        "species": "Sterna hirundo",
        "seconds": 3.2,
        "peaks": [[820, -44], [4100, -61, 1]],
        "notes": ["verified"],
    }
    second = {**first, "seconds": 1.2, "faults": ["wind", "clipped"]}
    compact = "\t".join((
        "HBR", "2026-04-03T05:33:47+02:00", "Larus canus", "1.4", "950", "-52",
    ))
    return [
        Feed("shore", Decoder.open("json", SITES), packets(first, second)),
        Feed("pier", Decoder.open("tab", SITES), packets(compact.encode())),
        Feed("spare", Decoder.open("json", SITES), packets(b'{"site":"BAY"}')),
    ]


async def main() -> None:
    calibration = Calibration(floor=-67)
    calibration.threshold = -65
    with listening_level(calibration, gain=4) as level:
        gate = Threshold(level, frozenset({Band.MID, Band.HIGH}))
        await review(
            morning_feeds(),
            gate,
            FieldNotes(),
            sink=Console(),
            progress=lambda name, count: print(f"{name} · {count} packets"),
        )
    print("Decoded:", sorted(decoded.items()))


if __name__ == "__main__":
    asyncio.run(main())
