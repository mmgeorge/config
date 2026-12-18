import { OrderError } from "./model.ts"
import type { Allocation, DispatchSlot, Handling, OrderRequest, Zone } from "./model.ts"
import type { ProductCatalog } from "./catalog.ts"
import { DispatchPlanner } from "./dispatch-plan.ts"
import type { DispatchPlan } from "./dispatch-plan.ts"
import { DispatchSchedule } from "./dispatch-schedule.ts"

/** Stock and handling capabilities at a dispatch facility. */
export type Warehouse = {
  id: string
  zones: readonly Zone[]
  handling: readonly Handling[]
  stock: Map<string, number>
}

/** Warehouse availability with the lines it can supply independently. */
export type FacilityCapacity = {
  warehouse: string
  departures: number
  supportedSkus: string[]
  earliestArrival: string
  carrier: string
  windows: { cutoffHour: number; departures: number; parcelWeight: number; chilledUnits: number }[]
}

/** Available capacity for one pickup date. */
export type CapacityDay = {
  date: string
  departures: number
  facilities: FacilityCapacity[]
}

/** Release tentative stock and capacity unless checkout publishes the hold. */
export class WarehouseHold implements Disposable {
  readonly plan: DispatchPlan
  private rollback: (() => void) | undefined
  private state: "open" | "committed" | "released" = "open"

  /** Bind the reservation snapshot to the yard operation that would undo it. */
  constructor(plan: DispatchPlan, rollback: () => void) {
    if (plan.allocations.length === 0 || plan.slots.length === 0) {
      throw new Error("A warehouse hold requires stock and a dispatch window")
    }
    this.plan = structuredClone(plan)
    this.rollback = rollback
    if (this.plan.promisedDate === "") {
      throw new Error("A warehouse hold requires a promised delivery date")
    }
  }

  /** Publish a validated hold and transfer its ownership to the order. */
  commit<Result>(publish: (plan: DispatchPlan) => Result): Result {
    if (this.state !== "open") {
      throw new Error(`Cannot publish a warehouse hold in state ${this.state}`)
    }

    const warehouse = new Set<string>()
    for (const slot of this.plan.slots) {
      if (warehouse.has(slot.warehouse)) {
        throw new Error(`Duplicate hold for warehouse ${slot.warehouse}`)
      }
      warehouse.add(slot.warehouse)
    }
    for (const allocation of this.plan.allocations) {
      if (!warehouse.has(allocation.warehouse) || allocation.quantity <= 0) {
        throw new Error(`Invalid held allocation for ${allocation.sku}`)
      }
    }

    const result = publish(this.plan)
    this.state = "committed"
    this.rollback = undefined
    return result
  }

  /** Restore the booking resources once if checkout leaves without publishing. */
  [Symbol.dispose](): void {
    if (this.state !== "open") {
      return
    }

    const rollback = this.rollback
    this.state = "released"
    this.rollback = undefined
    if (rollback) {
      rollback()
    }
  }
}

/** Allocate stock and dispatch capacity in one in-memory operation. */
export class FulfillmentYard {
  private readonly warehouse: Map<string, Warehouse>
  private readonly schedule: DispatchSchedule
  private readonly planner = new DispatchPlanner()
  private readonly holds = new Map<string, DispatchPlan>()

  /** Take ownership of the seeded facilities and dispatch windows. */
  constructor(warehouse: Warehouse[], slots: DispatchSlot[]) {
    this.warehouse = new Map()
    for (const facility of warehouse) {
      if (this.warehouse.has(facility.id)) {
        throw new Error(`Duplicate warehouse ${facility.id}`)
      }
      this.warehouse.set(facility.id, { ...facility, stock: new Map(facility.stock) })
    }
    for (const slot of slots) {
      if (!this.warehouse.has(slot.warehouse)) throw new Error(`Unknown warehouse ${slot.warehouse}`)
    }
    this.schedule = new DispatchSchedule(slots)
  }

  /** Book stock and windows and return a scope that rolls back unless checkout commits. */
  reserve(id: string, request: OrderRequest, catalog: ProductCatalog, now: number): WarehouseHold {
    if (this.holds.has(id)) {
      throw new OrderError("duplicate_hold", 409, "Order already holds warehouse capacity")
    }
    const candidates = this.schedule.candidates(this.warehouse, request, now)
    const plan = this.planner.select(request, catalog, candidates)
    const hold = new WarehouseHold(plan, () => this.finish(id, "restore"))
    for (const allocation of plan.allocations) {
      this.adjustStock(allocation, -allocation.quantity)
    }
    for (const slot of plan.slots) slot.booked += 1
    this.holds.set(id, plan)
    return hold
  }

  /** Group usable departures by day and warehouse, retaining each booking window. */
  capacity(request: OrderRequest, catalog: ProductCatalog, now: number): CapacityDay[] {
    const lines = DispatchPlanner.pickLines(request, catalog)
    const schedule = new Map<string, Map<string, FacilityCapacity>>()
    for (const { warehouse, slot, route } of this.schedule.candidates(this.warehouse, request, now)) {
      const supportedSkus: string[] = []
      for (const { line, product } of lines) {
        const fitsWeight = line.quantity * product.weight <= slot.parcelWeight
        const fitsHandling = product.handling !== "chilled" || line.quantity <= slot.chilledUnits
        if (fitsWeight && fitsHandling && DispatchPlanner.stockFor(warehouse, route, product) >= line.quantity) {
          supportedSkus.push(line.sku)
        }
      }
      if (supportedSkus.length === 0) continue

      const departures = slot.capacity - slot.booked
      const facilities = schedule.get(slot.date) ?? new Map<string, FacilityCapacity>()
      const facility: FacilityCapacity = facilities.get(warehouse.id) ?? {
        warehouse: warehouse.id,
        departures: 0,
        supportedSkus,
        earliestArrival: route.arrival,
        carrier: route.carrier,
        windows: [],
      }
      facility.supportedSkus = [...new Set([...facility.supportedSkus, ...supportedSkus])].sort()
      facility.departures += departures
      facility.windows.push({
        cutoffHour: slot.cutoffHour,
        departures,
        parcelWeight: slot.parcelWeight,
        chilledUnits: route.acceptsCold ? slot.chilledUnits : 0,
      })
      facilities.set(warehouse.id, facility)
      schedule.set(slot.date, facilities)
    }

    return [...schedule].sort(([left], [right]) => left.localeCompare(right)).map(([date, byWarehouse]) => {
      const facilities = [...byWarehouse.values()].sort((left, right) =>
        left.earliestArrival.localeCompare(right.earliestArrival) || left.warehouse.localeCompare(right.warehouse),
      )
      for (const facility of facilities) {
        facility.windows.sort((left, right) => left.cutoffHour - right.cutoffHour)
      }
      const departures = facilities.reduce((total, facility) => total + facility.departures, 0)
      return { date, departures, facilities }
    })
  }

  /** End a hold, restoring cancelled resources or retaining consumed capacity. */
  finish(id: string, outcome: "restore" | "consume"): void {
    const plan = this.holds.get(id)
    if (!plan) {
      throw new Error(`No active hold for order ${id}`)
    }
    if (outcome === "restore") {
      for (const allocation of plan.allocations) {
        this.adjustStock(allocation, allocation.quantity)
      }
      for (const slot of plan.slots) {
        slot.booked -= 1
      }
    }
    this.holds.delete(id)
  }

  /** Update stock at the facility that owns the allocation. */
  private adjustStock(allocation: Allocation, difference: number): void {
    const warehouse = this.warehouse.get(allocation.warehouse)
    if (!warehouse) {
      throw new Error(`Missing warehouse ${allocation.warehouse}`)
    }
    const stock = (warehouse.stock.get(allocation.sku) ?? 0) + difference
    if (stock < 0) {
      throw new Error(`Negative stock for ${allocation.sku} at ${warehouse.id}`)
    }
    warehouse.stock.set(allocation.sku, stock)
  }
}
