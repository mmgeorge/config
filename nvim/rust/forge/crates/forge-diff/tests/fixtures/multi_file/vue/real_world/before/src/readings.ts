import network from "../../../json/integration/network.json"
import observations from "../../../data/levels.csv?raw"

/** A station from the survey's versioned register. */
export type Station = (typeof network.stations)[number]

/** The station-specific alarm band and quality remain independent. */
export type Band = "normal" | "warning" | "critical" | "unknown"

/** One reported slot. Offline entries carry no inferred height. */
export type Reading = {
  readonly id: string
  readonly station: Station
  readonly timestamp: string
} & (
  | { quality: "offline", height: null, band: "unknown" }
  | { quality: "measured" | "estimated", height: number, band: Exclude<Band, "unknown"> }
)

/** Readings and register metadata bundled with the evening report. */
export const report = {
  name: network.name,
  revision: network.revision,
  contact: network.contact,
  stations: network.stations,
  rows: readingsParse(network.stations, observations),
}

const clock = new Intl.DateTimeFormat("en-GB", {
  timeZone: network.timeZone,
  hour: "2-digit",
  minute: "2-digit",
})

/** Format the slot in the network's time zone. */
export function timeLabel(row: Reading): string {
  return clock.format(new Date(row.timestamp))
}

/** Separate the source quality from the display precision of a numeric height. */
export function heightLabel(row: Reading): string {
  return row.height === null ? "Offline" : `${row.height.toFixed(2)} m`
}

/** Select the rows that need an operator's attention before handover. */
export function needsReview(row: Reading): boolean {
  return row.quality !== "measured" || row.band === "critical"
}

/** Decode the register's four unquoted CSV columns and reject duplicate slots. */
function readingsParse(stations: readonly Station[], csv: string): Reading[] {
  const [header, ...lines] = csv.trimEnd().split(/\r?\n/)
  if (header !== "code,observed_at,height,quality") {
    throw new Error("Unexpected tide ledger columns")
  }
  const byCode = new Map(stations.map(station => [station.code, station]))
  const seen = new Set<string>()

  return lines.map((line, index): Reading => {
    const [code, timestamp, raw, quality, extra] = line.split(",")
    const station = byCode.get(code ?? "")
    const source = `levels.csv line ${index + 2}`
    if (!station?.enabled || !station.sensors.includes("tide")) {
      throw new Error(`${source} has no active tide station`)
    }
    if (timestamp === undefined || !timestamp.endsWith("Z")
      || !Number.isFinite(Date.parse(timestamp)) || extra !== undefined) {
      throw new Error(`${source} has an invalid UTC slot`)
    }

    const id = `${station.code}/${timestamp}`
    if (seen.has(id)) throw new Error(`Duplicate observation ${id}`)
    seen.add(id)
    const slot = { id, station, timestamp }
    if (quality === "offline" && raw === "") {
      return { ...slot, quality, height: null, band: "unknown" }
    }
    const height = Number(raw)
    if (!raw?.trim() || !Number.isFinite(height) || (quality !== "measured" && quality !== "estimated")) {
      throw new Error(`${source} has inconsistent quality and height`)
    }

    const { warning, critical } = station.levels
    if (height >= critical) return { ...slot, height, quality, band: "critical" }
    if (height >= warning) return { ...slot, height, quality, band: "warning" }
    return { ...slot, height, quality, band: "normal" }
  })
}
