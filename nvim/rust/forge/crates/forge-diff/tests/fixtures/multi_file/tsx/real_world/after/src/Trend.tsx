import { useId, type JSX } from "react"
import { measurementFormat, measurements, timeFormat, type Metric, type Observation } from "./observations"

type TrendProps = {
  metric: Metric
  samples: readonly Observation[]
}

type PlotPoint =
  | { kind: "gap", x: number, label: string, time: number }
  | { kind: "reading", x: number, y: number, label: string, time: number }

const width = 560
const height = 150
const inset = 12

/** Plot the day's readings with breaks for missed transmissions. */
export function Trend({ metric, samples }: TrendProps): JSX.Element {
  const title = useId()
  const points = pointsCalculate(metric, samples)
  if (points.length === 0) return <p>No readings to plot.</p>

  return (
    <figure style={{ marginInline: 0 }}>
      <svg width="100%" viewBox={`0 0 ${width} ${height}`} role="img" aria-labelledby={title}>
        <title id={title}>{measurements[metric].title} over time</title>
        <g stroke="#c8dddc" strokeDasharray="3 6">
          {[inset, height / 2, height - inset].map(y => (
            <line key={y} x1={inset} y1={y} x2={width - inset} y2={y} />
          ))}
        </g>
        {points.map((point, index) => {
          const previous = points[index - 1]
          if (point.kind === "gap") {
            return (
              <g key={point.time} transform={`translate(${point.x}, ${height / 2})`}>
                <title>{point.label}</title>
                <path d="M-4 -4 L4 4 M4 -4 L-4 4" stroke="#ad4f27" strokeWidth={2} />
              </g>
            )
          }
          return (
            <g key={point.time}>
              <title>{point.label}</title>
              {previous?.kind === "reading" && (
                <line
                  x1={previous.x}
                  y1={previous.y}
                  x2={point.x}
                  y2={point.y}
                  stroke="#087e83"
                  strokeWidth={2}
                />
              )}
              <circle cx={point.x} cy={point.y} r={5} fill="#12675a" />
            </g>
          )
        })}
      </svg>
      <figcaption>Hourly samples in UTC · × marks a missed transmission</figcaption>
    </figure>
  )
}

/** Scale the time axis across all samples and the value axis across readings only. */
function pointsCalculate(metric: Metric, samples: readonly Observation[]): PlotPoint[] {
  const first = samples.at(0)
  const last = samples.at(-1)
  if (first === undefined || last === undefined) return []

  const { low, high } = boundsCalculate(metric, samples)
  if (low === Infinity) return []

  const duration = last.time - first.time
  return samples.map(sample => {
    const { time } = sample
    const x = duration === 0 ? width / 2 : inset + (time - first.time) / duration * (width - 2 * inset)
    const label = `${timeFormat(time)} UTC · ${measurementFormat(metric, sample)}`
    if (sample.kind === "gap") return { kind: "gap", time, x, label }
    const y = high === low ? height / 2 : inset + (high - sample[metric]) / (high - low) * (height - 2 * inset)
    return { kind: "reading", time, x, y, label }
  })
}

/** Exclude outages when scaling the vertical axis. */
function boundsCalculate(metric: Metric, samples: readonly Observation[]): { low: number, high: number } {
  let low = Infinity
  let high = -Infinity
  for (const sample of samples) {
    if (sample.kind === "gap") continue
    low = Math.min(low, sample[metric])
    high = Math.max(high, sample[metric])
  }
  return { low, high }
}
