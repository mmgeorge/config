import { Fragment, memo, useMemo, type JSX, type ReactNode } from "react"
import {
  measurementFormat,
  measurements,
  timeFormat,
  type Metric,
  type Observation,
  type Station,
} from "./observations"
import { useSurvey } from "./SurveyContext"
import { StationBadge } from "./StationBadge"

type Series = readonly Observation[]

type SamplePair = {
  time: number
  primary: Observation | undefined
  reference: Observation | undefined
}

type ComparisonProps = {
  metric: Metric
  primary: Station
  reference: Station
}

type PairProps<Item> = {
  left: Item | undefined
  right: Item | undefined
  children: (left: Item, right: Item) => ReactNode
}

const empty: Series = []

/** Distinguish unscheduled observations from missed transmissions. */
const Cell = memo(function Cell({
  metric,
  sample,
}: {
  metric: Metric
  sample: Observation | undefined
}): JSX.Element {
  if (sample === undefined) return <td>Unscheduled</td>
  if (sample.kind === "gap") return <td><em>{sample.reason}</em></td>
  return <td>{measurementFormat(metric, sample)}</td>
})

/** Render a comparison only when both sides have a sample. */
const Pair = <Item,>({ left, right, children }: PairProps<Item>): JSX.Element =>
  left === undefined || right === undefined
    ? <span aria-label="Unscheduled">—</span>
    : <>{children(left, right)}</>

/** Align readings by timestamp and display primary minus reference. */
export default function Samples({ metric, primary, reference }: ComparisonProps): JSX.Element {
  const { series } = useSurvey()
  const left = series.get(primary.id) ?? empty
  const right = series.get(reference.id) ?? empty
  const pairs = useMemo(() => samplesAlign(left, right), [left, right])
  const { title, digits, unit } = measurements[metric]

  return (
    <table>
      <caption>{title} · UTC</caption>
      <thead>
        <tr>
          <th scope="col">Time</th>
          {[primary, reference].map(station => (
            <th key={station.id} scope="col">
              <StationBadge station={station} title={station.id}>
                <StationBadge.Name />
                <br />
                <StationBadge.Platform />
              </StationBadge>
            </th>
          ))}
          <th scope="col">Δ ({unit})</th>
        </tr>
      </thead>
      <tbody>
        {pairs.map(({ time, primary, reference }) => (
          <Fragment key={time}>
            <tr>
              <th scope="row">{timeFormat(time)}</th>
              <Cell sample={primary} metric={metric} />
              <Cell sample={reference} metric={metric} />
              <td>
                <Pair<Observation> left={primary} right={reference}>
                  {(left, right) => {
                    if (left.kind === "gap" || right.kind === "gap") return "Unavailable"
                    const delta = left[metric] - right[metric]
                    return <output>{delta > 0 && "+"}{delta.toFixed(digits)}</output>
                  }}
                </Pair>
              </td>
            </tr>
            {primary?.kind === "gap" && reference?.kind === "gap" && (
              <tr>
                <td colSpan={4}>Both stations missed this slot. Check the receiver log.</td>
              </tr>
            )}
          </Fragment>
        ))}
      </tbody>
    </table>
  )
}

/** Merge the two schedules by UTC instant without interpolating absent samples. */
function samplesAlign(primary: Series, reference: Series): SamplePair[] {
  const left = new Map(primary.map(sample => [sample.time, sample]))
  const right = new Map(reference.map(sample => [sample.time, sample]))
  const times = new Set([...left.keys(), ...right.keys()])
  return Array.from(times)
    .sort((a, b) => a - b)
    .map(time => ({ time, primary: left.get(time), reference: right.get(time) }))
}
