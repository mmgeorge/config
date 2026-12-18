import { StrictMode } from "react"
import { createRoot } from "react-dom/client"
import { Dashboard } from "./Dashboard"
import { SurveyProvider } from "./SurveyContext"
import { notes, observations, stations } from "./survey"

const container = document.getElementById("observatory")

if (container === null) throw new Error("Missing observatory mount point")

createRoot(container).render(
  <StrictMode>
    <SurveyProvider stations={stations} observations={observations} notes={notes}>
      <Dashboard date="2026-06-13" />
    </SurveyProvider>
  </StrictMode>,
)
