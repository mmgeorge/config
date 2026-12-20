North Sound evening report
==========================

**12 May 2026** · 20:00–20:30 UTC · Register revision 3

Baie d’Été reached **2.42 m at 20:15**, the only critical reading. Hafenstraße missed one measurement and supplied an offline record for that slot. Both stations ended the interval below warning.

[Read the field manual](field-manual.md) · [Open the browser report](../../html/integration/index.html) · [Download the observations][levels]

Time series
-----------

The chart shows measured values as circles or squares. The open diamond marks a single estimate. The gap in the harbour series preserves the outage.

![Bay rises to a peak at 20:15. Harbour has no height at 20:20.][tide-chart]

The station limits differ.
Compare the alarm bands in the ledger before ranking heights across stations.

| UTC | Baie d’Été (m) | Band | Hafenstraße (m) | Band |
| :--- | ---: | :--- | ---: | :--- |
| 20:00 | 1.68 | Normal | 2.06 | Normal |
| 20:05 | 1.84 | Warning | — | Unscheduled |
| 20:10 | 2.05[^estimate] | Warning | 2.16 | Warning |
| 20:15 | **2.42** | **Critical** | — | Unscheduled |
| 20:20 | 2.15 | Warning | —[^offline] | Unknown |
| 20:25 | 1.97 | Warning | — | Unscheduled |
| 20:30 | 1.77 | Normal | 2.08 | Normal |

### Baie d’Été

The height increased by 0.74 m between the first reading and the peak. The final reading was 0.09 m above the opening value.

#### Check the peak

The measured excess above the critical level is small enough to lose if the report rounds to a single decimal place.

$$
2.42\,\mathrm{m} - 2.40\,\mathrm{m} = 0.02\,\mathrm{m}
$$

Classify using the original value and round only for display.

### Hafenstraße

The last confirmed measurement before the outage was 2.16 m. At 20:30 the station reported 2.08 m. The first instant at which the water fell below warning remains unknown.

#### Check the recovery

The 20:30 measurement confirms one report after the gap. It cannot establish how long the receiver was unavailable.

<details>
<summary>Compare the harbour rows around the outage</summary>

```csv
HBR,2026-05-12T20:10:00Z,2.16,measured
HBR,2026-05-12T20:20:00Z,,offline
HBR,2026-05-12T20:30:00Z,2.08,measured
```

</details>

Desk handover
-------------

The desk corrected the first summary from ~~eleven measurements~~ to **eleven records**. The file contains nine measurements, one estimate and one offline report.

> [!NOTE]
> A complete list of timestamps can still contain an outage.
> Check the quality field before counting measurements.

Review the [quality definitions][quality] and send outstanding questions to the channel listed in the [register].

[^estimate]: The original row carries `estimated`. Keep it visible in the height series and exclude it from instrument-only counts.
[^offline]: The empty field represents an unavailable height. A dash in an unscheduled cell has a different meaning.

[levels]: ../../data/levels.csv
[tide-chart]: ../../html/integration/levels.svg "North Sound tide heights"
[quality]: quality.md
[register]: ../../json/integration/network.json
