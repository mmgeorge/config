/** A station's fixed position and observing platform. */
export type Station = {
  readonly id: string
  readonly name: string
  readonly coast: "north" | "south"
  readonly platform:
    | { kind: "pier", berth: string }
    | { kind: "buoy", depth: number }
}

/** A complete sample or an explicit gap in the station's reporting schedule. */
export type Observation = {
  readonly stationId: string
  readonly time: number
} & (
  | { kind: "reading", temperature: number, tide: number, wind: number }
  | { kind: "gap", reason: "maintenance" | "signal lost" }
)

/** Numeric measurements available from all platforms. */
export type Metric = "temperature" | "tide" | "wind"

/** A field note stays with the station even when the selected metric changes. */
export type FieldNote = {
  readonly id: string
  readonly stationId: string
  readonly author: string
  readonly message: string
}

/** Labels and display precision for measurements in their native units. */
export const measurements = {
  temperature: { title: "Water temperature", unit: "°C", digits: 1 },
  tide: { title: "Tide height", unit: "m", digits: 2 },
  wind: { title: "Wind speed", unit: "m/s", digits: 1 },
} satisfies Record<Metric, { title: string, unit: string, digits: number }>

const clock = new Intl.DateTimeFormat("en-GB", {
  hour: "2-digit",
  minute: "2-digit",
  timeZone: "UTC",
})

/** Group the reporting schedule by station, oldest observations first. */
export function observationsIndex(
  observations: readonly Observation[],
): Map<string, Observation[]> {
  const series = new Map<string, Observation[]>()
  for (const observation of observations) {
    const samples = series.get(observation.stationId)
    if (samples) {
      samples.push(observation)
    } else {
      series.set(observation.stationId, [observation])
    }
  }

  for (const samples of series.values()) {
    samples.sort((left, right) => left.time - right.time)
  }
  return series
}

/** Format an observation without concealing gaps behind a stale value. */
export function measurementFormat(metric: Metric, observation: Observation): string {
  if (observation.kind === "gap") return observation.reason
  const { digits, unit } = measurements[metric]
  return `${observation[metric].toFixed(digits)} ${unit}`
}

/** Get a UTC time label for the current survey day. */
export function timeFormat(time: number): string {
  return clock.format(time)
}
