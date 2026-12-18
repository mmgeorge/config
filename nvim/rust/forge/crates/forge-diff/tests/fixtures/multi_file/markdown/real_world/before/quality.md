# Reading the quality ledger

The overnight desk records the origin of each value separately from the level it reached. A measured row can trigger any numeric band. An estimated row can too.

## Two independent fields

The acquisition system supplies the quality field. The report computes a band from the height and the station limits.

| Field | Accepted values | Example |
| --- | --- | --- |
| Quality | measured \| estimated \| offline | `BAY` at 20:10 carries `estimated` |
| Band | normal \| warning \| critical \| unknown | `BAY` at 20:10 reaches warning |

### Receiving a numeric value

Keep the supplied value and quality together through export. To identify the measured peak, select rows carrying `measured` before sorting by height.

#### Operator note

The overnight desk uses this short note in its paper ledger.

> **BAY** · 20:10 UTC · 2.05 m · estimated
>
> Retain the estimate in the chart.
> Ask for the original gauge sample if one exists.

### Receiving an empty value

Preserve the pair of commas in `,,offline`. A literal number such as `0.00` would describe a real height and could change the lowest reading.

#### Operator note

The entry below includes a copyable Markdown block for a plain-text handover.

````markdown
### HBR · 20:20 UTC

No height available. Receiver log requested.

```csv
HBR,2026-05-12T20:20:00Z,,offline
```
````

## Reconcile the counts

The expected number of slots for an aligned inclusive window is $1 + \lfloor d / i \rfloor$, where $d$ is the duration in minutes and $i$ is the station interval.

1. Count seven slots for `BAY` and four for `HBR`.
2. Match each slot by code and UTC timestamp.
3. Count readings by quality.
   - Six measured and one estimated at `BAY`.
   - Three measured and one offline at `HBR`.
4. Confirm that the three quality counts sum to eleven.

<!-- Preserve the separate quality and band columns when copying this worksheet. -->

<dl>
  <dt>Reported</dt>
  <dd>A row exists for the station and timestamp.</dd>
  <dt>Numeric</dt>
  <dd>A height exists, measured or estimated.</dd>
  <dt>Measured</dt>
  <dd>The instrument supplied the reported height.</dd>
</dl>

See the [report][report] for the values and the [manual][] for the review procedure.

[report]: shift-report.md
[manual]: field-manual.md
