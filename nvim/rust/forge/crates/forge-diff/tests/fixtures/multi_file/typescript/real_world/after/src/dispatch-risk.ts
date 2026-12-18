import type { Service } from "./model.ts"

/** Describe how soon the warehouse needs to act on a pickup. */
export type DispatchRisk = "missed" | "urgent" | "routine"

/** Use epoch milliseconds for both times and count chilled units at one warehouse. */
type Pickup = {
  service: Service
  now: number
  cutoff: number
  chilledUnits: number
}

const minute = 60_000

const preparationMinutes = {
  priority: 60,
  economy: 30,
} satisfies Record<Service, number>

const rankByRisk = {
  missed: 0,
  urgent: 1,
  routine: 2,
} satisfies Record<DispatchRisk, number>

/** Prioritize a missed handoff ahead of work that can still catch the driver. */
export class DispatchRiskPolicy {
  /** Classify a single pick at the report's timestamp. */
  static assess(pickup: Pickup): DispatchRisk {
    const remaining = pickup.cutoff - pickup.now
    if (remaining <= 0) return "missed"

    const lead = this.leadTime(pickup.service, pickup.chilledUnits)
    if (remaining <= lead) return "urgent"

    return "routine"
  }

  /** Get the primary sort key before service and promised date break ties. */
  static rank(risk: DispatchRisk): number {
    return rankByRisk[risk]
  }

  /** Reserve one extra cold-chain inspection per pickup, regardless of quantity. */
  private static leadTime(service: Service, chilledUnits: number): number {
    const inspection = chilledUnits > 0 ? 15 : 0
    return (preparationMinutes[service] + inspection) * minute
  }
}
