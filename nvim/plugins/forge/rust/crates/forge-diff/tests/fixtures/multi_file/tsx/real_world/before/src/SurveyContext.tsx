import {
  createContext,
  useContext,
  useMemo,
  useReducer,
  type Dispatch,
  type JSX,
  type ReactNode,
} from "react"
import { observationsIndex, type FieldNote, type Metric, type Observation, type Station } from "./observations"

type Coast = "all" | Station["coast"]

type Preferences = {
  coast: Coast
  stationId: string | null
  metric: Metric
  reviewed: ReadonlySet<string>
}

type Action =
  | { kind: "coast", coast: Coast }
  | { kind: "station", stationId: string }
  | { kind: "metric", metric: Metric }
  | { kind: "review", noteId: string }

type Survey = {
  stations: readonly Station[]
  notes: readonly FieldNote[]
  series: ReadonlyMap<string, readonly Observation[]>
  selected: Station | undefined
  preferences: Preferences
  dispatch: Dispatch<Action>
}

type SurveyProps = {
  stations: readonly Station[]
  observations: readonly Observation[]
  notes: readonly FieldNote[]
  children: ReactNode
}

const initialPreferences: Preferences = {
  coast: "all",
  stationId: null,
  metric: "tide",
  reviewed: new Set(),
}

const SurveyContext = createContext<Survey | null>(null)

/** Share the visible stations and selected metric across a single dashboard. */
export function SurveyProvider({ stations, observations, notes, children }: SurveyProps): JSX.Element {
  const [preferences, dispatch] = useReducer(preferencesReduce, initialPreferences)
  const series = useMemo(() => observationsIndex(observations), [observations])
  const visible = useMemo(
    () => stations.filter(station => preferences.coast === "all" || station.coast === preferences.coast),
    [preferences.coast, stations],
  )
  const selected = visible.find(station => station.id === preferences.stationId) ?? visible[0]

  return (
    <SurveyContext.Provider value={{ stations: visible, notes, series, selected, preferences, dispatch }}>
      {children}
    </SurveyContext.Provider>
  )
}

/** Read the nearest survey or fail when a panel has no provider. */
export function useSurvey(): Survey {
  const survey = useContext(SurveyContext)
  if (survey === null) throw new Error("Survey panels require a SurveyProvider")
  return survey
}

/** Keep the requested station across filter changes so clearing the filter restores it. */
function preferencesReduce(state: Preferences, action: Action): Preferences {
  switch (action.kind) {
    case "coast":
      return { ...state, coast: action.coast }
    case "station":
      return { ...state, stationId: action.stationId }
    case "metric":
      return { ...state, metric: action.metric }
    case "review": {
      const reviewed = new Set(state.reviewed)
      if (reviewed.has(action.noteId)) {
        reviewed.delete(action.noteId)
      } else {
        reviewed.add(action.noteId)
      }
      return { ...state, reviewed }
    }
  }
}
