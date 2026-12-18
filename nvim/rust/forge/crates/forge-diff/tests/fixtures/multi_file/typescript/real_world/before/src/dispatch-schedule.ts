import type { DispatchSlot, OrderRequest } from "./model.ts"
import type { Warehouse } from "./warehouse.ts"
import type { Candidate } from "./dispatch-plan.ts"
import { CarrierCalendar } from "./calendar.ts"
import { CarrierRoutes } from "./routing.ts"

const horizonByService = { economy: 9, priority: 6 }

/** Own the dispatch windows consulted by the planner and the capacity report. */
export class DispatchSchedule {
  private readonly windows: DispatchSlot[]

  /** Take ownership of the seeded window records. */
  constructor(windows: DispatchSlot[]) {
    const seen = new Set<string>()
    this.windows = windows.map((slot) => {
      const key = JSON.stringify([slot.warehouse, slot.date, slot.cutoffHour])
      if (seen.has(key)) {
        throw new Error(`Duplicate dispatch window ${key}`)
      }
      seen.add(key)
      return { ...slot }
    })
  }

  /** Select bookable windows that meet the service calendar and promised date. */
  candidates(warehouses: ReadonlyMap<string, Warehouse>, request: OrderRequest, now: number): Candidate[] {
    const today = CarrierCalendar.dateKey(now)
    const lastPickup = CarrierCalendar.advance(today, horizonByService[request.service], null)
    const available: Candidate[] = []
    for (const slot of this.windows) {
      if (slot.date < today || slot.date > lastPickup || slot.booked >= slot.capacity) {
        continue
      }
      const window = CarrierCalendar.pickup(slot.date, slot.cutoffHour, request.service)
      if (!window.open || window.cutoff <= now) {
        continue
      }
      const warehouse = warehouses.get(slot.warehouse)
      if (!warehouse?.zones.includes(request.zone)) {
        continue
      }
      const route = CarrierRoutes.offer(slot, request.zone, request.service)
      if (!route || request.deliverBy && route.arrival > request.deliverBy) {
        continue
      }
      available.push({ slot, warehouse, route })
    }
    return available
  }
}
