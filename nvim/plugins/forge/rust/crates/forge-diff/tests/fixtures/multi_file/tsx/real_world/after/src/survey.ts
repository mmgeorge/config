import type { FieldNote, Observation, Station } from "./observations"

/** Monitoring sites in the morning survey. */
export const stations: readonly Station[] = [
  { id: "N1", name: "Pointe d’Écume", coast: "north", platform: { kind: "pier", berth: "A2" } },
  { id: "N2", name: "North Reach", coast: "north", platform: { kind: "buoy", depth: 18 } },
  { id: "S1", name: "Bahía Azul", coast: "south", platform: { kind: "pier", berth: "B4" } },
  { id: "S2", name: "南岬沖", coast: "south", platform: { kind: "buoy", depth: 42 } },
]

/** Hourly samples for the survey on 13 June 2026, including missed transmissions. */
export const observations: readonly Observation[] = [
  ...schedule("N1", [
    [13.2, -0.14, 3.6],
    [13.5, 0.12, 3.8],
    [13.6, 0.34, 4.1],
    [13.7, 0.49, 3.9],
    [13.9, 0.52, 4.8],
    [14.2, 0.41, 5.3],
  ]),
  ...schedule("N2", [
    [12.1, -0.09, 4.2],
    [12.1, 0.08, 4.3],
    "signal lost",
    [12.2, 0.38, 5.2],
    [12.4, 0.43, 5.7],
    [12.3, 0.36, 6.4],
  ]),
  ...schedule("S1", [
    [14.8, -0.21, 2.2],
    [14.7, 0.01, 2.0],
    [15.0, 0.22, 2.1],
    [15.1, 0.31, 2.5],
    [15.3, 0.39, 2.5],
    "maintenance",
  ]),
  ...schedule("S2", [
    [14.3, -0.18, 2.7],
    [14.4, 0.04, 3.0],
    [14.5, 0.26, 3.2],
    [14.7, 0.41, 3.1],
    [14.8, 0.45, 3.6],
    [14.6, 0.38, 3.8],
  ]),
]

/** Handover notes from the field crew. */
export const notes: readonly FieldNote[] = [
  { id: "sensor", stationId: "N1", author: "Zoë", message: "Probe cleaned before the first reading." },
  { id: "radio", stationId: "N2", author: "Léo", message: "Radio link restored at 08:35 UTC." },
  { id: "cable", stationId: "S1", author: "Inés", message: "Tide gauge offline during cable replacement." },
  { id: "mooring", stationId: "S2", author: "海斗", message: "Mooring inspected ⚓️" },
]

/** Expand each platform's compact log starting at 06:00 UTC. */
function schedule(
  stationId: string,
  samples: readonly ([temperature: number, tide: number, wind: number] | "maintenance" | "signal lost")[],
): Observation[] {
  return samples.map((sample, index) => {
    const time = Date.UTC(2026, 5, 13, 6 + index)
    if (typeof sample === "string") {
      return { kind: "gap", stationId, time, reason: sample }
    }
    const [temperature, tide, wind] = sample
    return { kind: "reading", stationId, time, temperature, tide, wind }
  })
}
