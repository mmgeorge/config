---
title: North Sound field manual
edition: 3
owner: Field desk
tags:
  - handover
  - quality
sources:
  stations: ../../json/integration/network.json
  observations: ../../data/levels.csv
---

# North Sound field manual

Use this guide to reconcile a half-hour tide report with the original station records. At handover you should be able to explain each exceptional row, identify missing measurements and tell the next operator what still needs a check.

## Before the shift

Keep a copy of the [station register][network] and the [observations][levels] together. The worked example covers **12 May 2026**, from 20:00 to 20:30 UTC inclusive. The [completed report](shift-report.md) shows the figures for that interval.

> [!IMPORTANT]
> Compare the station code and timestamp together. Both stations report at 20:10, but only one value is an estimate.

## Prepare the register

Use the interval from the register to decide when each station owes a reading.

| Code | Station | Sensors | Interval (min) | Warning (m) | Critical (m) |
| :--- | :--- | :--- | ---: | ---: | ---: |
| `BAY` | Baie d’Été | Wind, tide | 5 | 1.80 | 2.40 |
| `HBR` | Hafenstraße | Rain, tide | 10 | 2.10 | 2.90 |
| `ISL` | Île du Nord | Wind | 15 | 1.50 | 2.20 |

1. Open the register and record its revision.
2. Include stations that meet both conditions.
   - The station is enabled.
   - The sensor list contains `tide`.
3. Record skipped station codes separately.
4. Group rows by station and order each group by `observed_at`.
   1. Include both ends of the shift.
   2. Check each expected timestamp exactly once.
   3. Set duplicate timestamps aside until the desk resolves the conflict.

The register lists levels for Île du Nord, but its only sensor measures wind. The station is also disabled. Keep its cable inspection on the maintenance list and leave it out of the tide count.

### Baie d’Été

Find the observation immediately before the peak. The value at 20:10 is an *estimate* and the one at 20:15 is **measured**. Carry those labels forward even if the report rounds the heights.

~~~csv
code,observed_at,height,quality
BAY,2026-05-12T20:10:00Z,2.05,estimated
BAY,2026-05-12T20:15:00Z,2.42,measured
~~~

### Hafenstraße

Keep the empty third field between the two commas. It tells the next operator that the device reported an outage.

    HBR,2026-05-12T20:20:00Z,,offline

A row at 20:25 belongs to Baie d’Été. Hafenstraße next owes a sample at 20:30.

<!-- Preserve the separate quality and band columns when copying this worksheet. -->

<dl>
  <dt>Reported</dt>
  <dd>A row exists for the station and timestamp.</dd>
  <dt>Numeric</dt>
  <dd>A height exists, measured or estimated.</dd>
  <dt>Measured</dt>
  <dd>The instrument supplied the reported height.</dd>
</dl>

## Classify the readings

The [quality guide](quality.md#two-independent-fields) distinguishes the origin of a reading from the alarm band. Use the [classification function][classify] for the boundary cases.

```mermaid
flowchart TD
    A[Scheduled slot] --> B{Row present?}
    B -->|No| C[Missing record]
    B -->|Yes| D{Height present?}
    D -->|No| E[Offline row]
    D -->|Yes| F[Compare station limits]
```

- **Critical** starts at the critical level.
- **Warning** starts at the warning level and ends just below critical.
- **Normal** covers lower numeric readings.
- **Unknown** applies when a reported height is absent.

> The desk received all eleven rows.
>
> > Ten contain heights, and nine contain instrument measurements.
>
> Keep the denominator beside each count so the next reader knows which question it answers.

## Close the shift

Copy the open items into the [handover worksheet][worksheet]. Mark an item complete after examining its source.

- [x] Confirm the network revision and time zone.
- [x] Account for every expected tide slot.
  - [x] Seven rows at Baie d’Été
  - [x] Four rows at Hafenstraße
- [ ] Ask the field desk about the estimated value.
- [ ] Request the receiver log for the offline slot.

---

Use the **overnight** channel for this register. The worksheet prepares a local copy. The operator decides where to send it.

[network]: ../../json/integration/network.json "North Sound · revision 3"
[levels]: ../../data/levels.csv "Tide readings in UTC"
[classify]: ../../sql/integration/reports.sql "Station-specific level bands"
[worksheet]: ../../html/integration/handover.html
