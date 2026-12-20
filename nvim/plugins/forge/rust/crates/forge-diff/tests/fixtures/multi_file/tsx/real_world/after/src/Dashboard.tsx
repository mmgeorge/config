import { useId, type CSSProperties, type JSX } from "react"
import { Choice, SurveyTable, type Column } from "./controls"
import { measurementFormat, measurements, timeFormat, type Observation, type Station } from "./observations"
import { useSurvey } from "./SurveyContext"
import { Trend } from "./Trend"

type StationProps = {
  station: Station
}

const coasts = ["all", "north", "south"] as const
const metrics = ["tide", "temperature", "wind"] as const

const coastLabels = {
  all: "Both coasts",
  north: "North coast",
  south: "South coast",
}

const pageStyle: CSSProperties = {
  maxWidth: "68rem",
  margin: "0 auto",
  padding: "1rem",
  fontFamily: "system-ui, sans-serif",
  color: "#123b54",
  lineHeight: 1.6,
  accentColor: "#087e83",
}

const panelStyle: CSSProperties = {
  display: "grid",
  gridTemplateColumns: "repeat(auto-fit, minmax(min(100%, 22rem), 1fr))",
  alignItems: "start",
  gap: "2rem",
}

/** Arrange the station list and detail panels for the survey day. */
export function SurveyDashboard({ date }: { date: string }): JSX.Element {
  const { selected } = useSurvey()
  return (
    <main style={pageStyle}>
      <header>
        <p>Tideline · Coastal Observatory</p>
        <h1>Morning survey</h1>
        <time dateTime={date}>{date}</time>
        <SurveyFilters />
      </header>
      <StationList />
      {selected && (
        <article key={selected.id} style={panelStyle}>
          <ShiftNotes station={selected} />
          <StationReport station={selected} />
        </article>
      )}
    </main>
  )
}

/** Apply coast and metric choices to both the list and the station report. */
function SurveyFilters(): JSX.Element {
  const { preferences, dispatch } = useSurvey()
  return (
    <div style={{ display: "flex", gap: "1rem", flexWrap: "wrap", marginBlock: "1.5rem" }}>
      <Choice
        legend="Coverage"
        options={coasts}
        selected={preferences.coast}
        onSelect={coast => dispatch({ kind: "coast", coast })}
      >
        {coast => coastLabels[coast]}
      </Choice>
      <Choice
        legend="Measurement"
        options={metrics}
        selected={preferences.metric}
        onSelect={metric => dispatch({ kind: "metric", metric })}
      >
        {metric => <>{measurements[metric].title} ({measurements[metric].unit})</>}
      </Choice>
    </div>
  )
}

/** Compare the latest scheduled sample at each visible station. */
function StationList(): JSX.Element {
  const { stations, selected, series, preferences, dispatch } = useSurvey()
  const { metric } = preferences
  const columns: Column<Station>[] = [
    {
      key: "name",
      heading: "Station",
      render: station => (
        <button
          type="button"
          style={{
            background: station.id === selected?.id ? "#c8dddc" : "white",
            color: "inherit",
            border: "1px solid #087e83",
            borderRadius: "0.4rem",
            padding: "0.4rem 0.8rem",
            cursor: "pointer",
          }}
          aria-pressed={station.id === selected?.id}
          onClick={() => dispatch({ kind: "station", stationId: station.id })}
        >
          {station.name}
        </button>
      ),
    },
    {
      key: "value",
      heading: measurements[metric].title,
      render: station => {
        const latest = series.get(station.id)?.at(-1)
        return latest ? measurementFormat(metric, latest) : "—"
      },
    },
    {
      key: "time",
      heading: "Latest slot (UTC)",
      render: station => {
        const latest = series.get(station.id)?.at(-1)
        return latest ? timeFormat(latest.time) : "—"
      },
    },
  ]

  return (
    <SurveyTable
      caption="Monitoring stations"
      columns={columns}
      rows={stations}
      rowKey={station => station.id}
      empty="No stations on this coast."
    />
  )
}

/** Show the selected platform, its trend and the numeric values behind the plot. */
function StationReport({ station }: StationProps): JSX.Element {
  const { preferences, series } = useSurvey()
  const { metric } = preferences
  const samples = series.get(station.id) ?? []
  const readings = samples.filter(sample => sample.kind === "reading")
  const latest = readings.at(-1)
  const columns: Column<Observation>[] = [
    {
      key: "time",
      heading: "Time (UTC)",
      render: sample => <time dateTime={new Date(sample.time).toISOString()}>{timeFormat(sample.time)}</time>,
    },
    {
      key: "value",
      heading: measurements[metric].title,
      render: sample => sample.kind === "gap"
        ? <em>{sample.reason}</em>
        : measurementFormat(metric, sample),
    },
  ]

  return (
    <section>
      <h2>{station.name} · {station.id}</h2>
      <p>
        <PlatformLabel station={station} />
        {" · "}{readings.length} of {samples.length} samples received
      </p>
      {latest && (
        <p>
          Last valid reading <strong>{measurementFormat(metric, latest)}</strong>
          {" at "}{timeFormat(latest.time)} UTC
        </p>
      )}
      <Trend metric={metric} samples={samples} />
      <SurveyTable
        caption="Hourly log"
        rows={samples}
        columns={columns}
        rowKey={sample => sample.time}
        empty="No samples scheduled."
      />
    </section>
  )
}

/** Track handover acknowledgements independently for each note. */
function ShiftNotes({ station }: StationProps): JSX.Element {
  const heading = useId()
  const { notes, preferences, dispatch } = useSurvey()
  const entries = notes.filter(note => note.stationId === station.id)
  const pendingCount = entries.filter(note => !preferences.reviewed.has(note.id)).length
  return (
    <aside aria-labelledby={heading} style={{ padding: "1rem", background: "#ecf6f6" }}>
      <h2 id={heading}>Shift notes</h2>
      <p aria-live="polite">{pendingCount} pending · {entries.length} total</p>
      {entries.map(note => (
        <label key={note.id} style={{ display: "block" }}>
          <input
            type="checkbox"
            checked={preferences.reviewed.has(note.id)}
            onChange={() => dispatch({ kind: "review", noteId: note.id })}
          />
          <strong>{note.author}</strong> · {note.message}
        </label>
      ))}
    </aside>
  )
}

/** Identify the instrument location at the selected station. */
function PlatformLabel({ station }: StationProps): JSX.Element {
  const { platform } = station
  return platform.kind === "buoy"
    ? <>Buoy anchored at {platform.depth} m</>
    : <>Pier sensor at berth {platform.berth}</>
}
