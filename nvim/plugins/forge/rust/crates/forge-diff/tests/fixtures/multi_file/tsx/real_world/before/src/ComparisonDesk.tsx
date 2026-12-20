import {
  Component,
  Suspense,
  lazy,
  useDeferredValue,
  useId,
  useState,
  type ErrorInfo,
  type JSX,
  type ReactNode,
} from "react"
import { Choice } from "./controls"
import { measurements, type Metric, type Station } from "./observations"
import { useSurvey } from "./SurveyContext"
import { Handover } from "./Handover"

type BoundaryProps = {
  children: ReactNode
  onFailure?: (message: string) => void
}

type BoundaryState =
  | { kind: "available" }
  | { kind: "failed", message: string }

type StationChoice = {
  title: string
  stations: readonly Station[]
  selected: Station
  onSelect: (station: Station) => void
}

const Samples = lazy(() => import("./Samples"))
const metrics = ["temperature", "tide", "wind"] as const satisfies readonly Metric[]

/** Keep the station controls available if the measurement panel cannot load. */
class PanelBoundary extends Component<BoundaryProps, BoundaryState> {
  override state: BoundaryState = { kind: "available" }

  /** Capture failures raised by the panel or its deferred module. */
  static getDerivedStateFromError(error: Error): BoundaryState {
    return { kind: "failed", message: error.message }
  }

  /** Include the component stack in the optional operator diagnostic. */
  override componentDidCatch(error: Error, info: ErrorInfo): void {
    this.props.onFailure?.(`${error.message}${info.componentStack ?? ""}`)
  }

  /** Offer a fresh load if a cached module failed. */
  override render(): ReactNode {
    if (this.state.kind === "available") return this.props.children
    return (
      <section role="alert">
        <h2>Unable to compare these samples</h2>
        <p>{this.state.message}</p>
        <button type="button" onClick={() => window.location.reload()}>Reload survey</button>
      </section>
    )
  }
}

/** Compare two distinct stations without losing the primary selection. */
export function ComparisonDesk({ title }: { title: string }): JSX.Element {
  const { selected, stations, preferences, dispatch } = useSurvey()
  const [referenceId, referenceSelect] = useState<string | null>(null)
  const metric = useDeferredValue(preferences.metric)
  const alternatives = stations.filter(station => station.id !== selected?.id)
  const reference = alternatives.find(station => station.id === referenceId) ?? alternatives[0]
  if (selected === undefined || reference === undefined) {
    return <p>Choose a survey with at least two stations.</p>
  }

  const pair = { primary: selected, reference }
  return (
    <>
      <h1>{title}</h1>
      <StationPicker
        title="Primary"
        stations={stations}
        selected={selected}
        onSelect={station => dispatch({ kind: "station", stationId: station.id })}
      />
      <StationPicker
        title="Reference"
        stations={alternatives}
        selected={reference}
        onSelect={station => referenceSelect(station.id)}
      />
      <Choice
        legend="Compare"
        selected={preferences.metric}
        options={metrics}
        onSelect={metric => dispatch({ kind: "metric", metric })}
      >
        {metric => measurements[metric].title}
      </Choice>
      <section aria-busy={metric !== preferences.metric}>
        <PanelBoundary key={`${selected.id}/${reference.id}`}>
          <Suspense fallback={<p role="status">Loading measurements…</p>}>
            <Samples {...pair} metric={metric} />
          </Suspense>
        </PanelBoundary>
      </section>
      <Handover key={selected.id} station={selected} />
    </>
  )
}

/** Resolve the selected identifier against the visible station list. */
function StationPicker({ title, stations, selected, onSelect }: StationChoice): JSX.Element {
  const id = useId()
  return (
    <label htmlFor={id}>
      {title}
      <select
        id={id}
        value={selected.id}
        onChange={event => {
          const next = stations.find(station => station.id === event.currentTarget.value)
          if (next) onSelect(next)
        }}
      >
        {stations.map(({ id, name }) => (
          <option key={id} value={id}>{name} · {id}</option>
        ))}
      </select>
    </label>
  )
}
