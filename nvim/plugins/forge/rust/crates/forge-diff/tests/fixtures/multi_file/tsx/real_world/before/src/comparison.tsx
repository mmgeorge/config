import { StrictMode } from "react"
import { createRoot } from "react-dom/client"
import { SurveyProvider } from "./SurveyContext"
import { notes, observations, stations } from "./survey"
import { ComparisonDesk } from "./ComparisonDesk"

const container = document.getElementById("comparison")
if (container === null) throw new Error("Missing comparison panel")

createRoot(container).render(
  <StrictMode>
    <SurveyProvider stations={stations} notes={notes} observations={observations}>
      <ComparisonDesk title="Morning survey · 13 June 2026" />
    </SurveyProvider>
  </StrictMode>,
)
