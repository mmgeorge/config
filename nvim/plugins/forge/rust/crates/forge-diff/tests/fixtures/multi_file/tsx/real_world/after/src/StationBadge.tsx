import { createContext, useContext, type HTMLAttributes, type JSX, type ReactNode } from "react"
import type { Station } from "./observations"

type BadgeProps = {
  station: Station
  children: ReactNode
} & Omit<HTMLAttributes<HTMLSpanElement>, "children">

type NameProps = {
  mode?: "compact" | "full"
}

const StationContext = createContext<Station | null>(null)

/** Compose a primary or reference label with a shared station scope. */
export function StationBadge({ station, children, ...attributes }: BadgeProps): JSX.Element {
  return (
    <StationContext.Provider value={station}>
      <span {...attributes} data-station={station.id}>{children}</span>
    </StationContext.Provider>
  )
}

/** Display a compact code in narrow headers or the complete place name. */
StationBadge.Name = function StationName({ mode = "full" }: NameProps): JSX.Element {
  const station = useStation()
  return mode === "compact"
    ? <abbr title={station.name}>{station.id}</abbr>
    : <bdi>{station.name}</bdi>
}

/** Explain the sampling position in the column heading. */
StationBadge.Platform = function Platform(): JSX.Element {
  const { platform } = useStation()
  if (platform.kind === "pier") return <small>Berth {platform.berth}</small>
  return <small>Buoy · {platform.depth} m</small>
}

/** Require a shared station when rendering a badge field. */
function useStation(): Station {
  const station = useContext(StationContext)
  if (station === null) throw new Error("Badge fields need a StationBadge")
  return station
}
