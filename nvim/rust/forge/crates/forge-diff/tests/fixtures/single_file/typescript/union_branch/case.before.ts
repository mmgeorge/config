type Outcome = "closed" | "timeout" | "cancelled"

export function explain(outcome: Outcome): string {
  switch (outcome) {
    case "timeout":
      return "Try again"
    case "closed":
      return "Finished"
    default:
      return "Unknown"
  }
}
