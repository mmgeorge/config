import React, { StrictMode, Suspense, lazy } from "react"
import { createRoot } from "react-dom/client"
import { DeskProvider, useDesk } from "./Desk.jsx"
import { collection } from "./collection.js"
import Catalogue from "./Catalogue.jsx"
import { Condition } from "./Condition.jsx"

const Manifest = lazy(() => import("./Manifest.jsx"))
const container = document.getElementById("desk")

/** Group the catalogue, condition report and courier manifest on one desk. */
function LoanDesk() {
  const { packed } = useDesk()
  return (
    <main style={{ fontFamily: "system-ui", maxWidth: "52rem", margin: "auto" }}>
      <header>
        <p>Musée de la Lumière · Lyon</p>
        <h1>Winter departures · {packed.size} packed</h1>
      </header>
      <Catalogue />
      <Condition>
        {packingSummary}
      </Condition>
      <Suspense fallback={<p role="status">Opening manifest…</p>}>
        <Manifest latest={Array.from(packed).at(-1)} />
      </Suspense>
    </main>
  )
}

if (container === null) throw new Error("Missing loan desk mount point")
createRoot(container).render(
  <StrictMode>
    <DeskProvider collection={collection}>
      <LoanDesk />
    </DeskProvider>
  </StrictMode>,
)

/** Show dimensions for frames and sleeve counts for portfolios. */
function packingSummary(packing) {
  return packing.kind === "frame"
    ? <p>Frame · {packing.width} × {packing.height} cm</p>
    : <p>Portfolio · {packing.count} sleeves ({packing.sleeve})</p>
}
