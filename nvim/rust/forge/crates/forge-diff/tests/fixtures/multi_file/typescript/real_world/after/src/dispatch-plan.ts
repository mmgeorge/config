import { OrderError } from "./model.ts"
import type { Allocation, DispatchPreference, DispatchSlot, OrderLine, OrderRequest, Product } from "./model.ts"
import type { Warehouse } from "./warehouse.ts"
import type { RouteOffer } from "./routing.ts"
import type { ProductCatalog } from "./catalog.ts"

/** A committed hold on stock and one slot per warehouse. */
export type DispatchPlan = {
  allocations: Allocation[]
  slots: DispatchSlot[]
  promisedDate: string
}

/** A warehouse with the route and pickup window available for an order. */
export type Candidate = {
  warehouse: Warehouse
  slot: DispatchSlot
  route: RouteOffer
  departures: number
}

/** One resolved line available to the planning strategies. */
export type PickLine = { line: OrderLine; product: Product }

type PlanCandidate = { plan: DispatchPlan; mileage: number }

type Parcel = { candidate: Candidate; weightLeft: number; chilledLeft: number; units: number }

/** Explore feasible warehouse combinations before the yard commits stock. */
export class DispatchPlanner {
  private readonly topology = new WarehouseTopology()
  /** Select the earliest complete plan and break ties by shipment count and mileage. */
  select(request: OrderRequest, catalog: ProductCatalog, candidates: Candidate[]): DispatchPlan {
    const lines = DispatchPlanner.pickLines(request, catalog)
    if (lines.length === 0) {
      throw new OrderError("empty_order", 422, "Dispatch requires at least one item")
    }
    const eligible = [...candidates].sort((left, right) =>
      left.route.arrival.localeCompare(right.route.arrival)
      || left.slot.date.localeCompare(right.slot.date)
      || right.departures - left.departures
      || left.route.mileage - right.route.mileage
      || left.slot.cutoffHour - right.slot.cutoffHour
      || left.warehouse.id.localeCompare(right.warehouse.id),
    )
    let best: PlanCandidate | undefined
    for (const candidate of this.topology.plans(lines, eligible, request.allowSplit)) {
      if (!best || PlanRanking.compare(request.preference, candidate, best) < 0) {
        best = candidate
      }
    }
    if (best) {
      return best.plan
    }
    const message = request.deliverBy
      ? `No complete allocation can arrive by ${request.deliverBy}`
      : "No dispatch plan can supply every requested line"
    throw new OrderError("cannot_allocate", 409, message)
  }

  /** Resolve each requested product once before testing warehouse windows. */
  static pickLines(request: OrderRequest, catalog: ProductCatalog): PickLine[] {
    const result: PickLine[] = []
    for (const line of request.lines) {
      const product = catalog.require(line.sku)
      if (!Number.isSafeInteger(line.quantity) || line.quantity < 1) {
        throw new OrderError("invalid_quantity", 422, `Invalid pick quantity for ${line.sku}`)
      }
      result.push({ line, product })
    }
    return result
  }

  /** Get stock that both the facility and carrier can handle. */
  static stockFor(warehouse: Warehouse, route: RouteOffer, product: Product): number {
    if (!warehouse.handling.includes(product.handling)) {
      return 0
    }
    if (product.handling === "chilled" && !route.acceptsCold) {
      return 0
    }
    const available = warehouse.stock.get(product.sku)
    return available ?? 0
  }
}

/** Explore consolidated and split departures for the requested stock. */
class WarehouseTopology {
  /** Yield the packings that fit the requested topology and carrier limits. */
  *plans(lines: PickLine[], candidates: Candidate[], allowSplit: boolean): Iterable<PlanCandidate> {
    const requiredWeight = lines.reduce((total, { line, product }) => total + line.quantity * product.weight, 0)
    for (const [index, primary] of candidates.entries()) {
      const direct = primary.slot.parcelWeight >= requiredWeight
        ? new ParcelPacking([primary]).pack(lines)
        : undefined
      if (direct) {
        yield direct
      }
      if (!allowSplit) {
        continue
      }

      for (const secondary of candidates.slice(index + 1)) {
        if (primary.warehouse.id === secondary.warehouse.id) {
          continue
        }
        const combinedLimit = primary.slot.parcelWeight + secondary.slot.parcelWeight
        if (requiredWeight > combinedLimit) {
          continue
        }
        const split = new ParcelPacking([primary, secondary]).pack(lines)
        if (split?.plan.slots.length === 2) {
          yield split
        }
      }
    }
  }
}

/** Track remaining carrier allowances during a single tentative packing search. */
class ParcelPacking {
  private readonly parcels: Parcel[]

  /** Start a fresh packing attempt with the capacity of each candidate window. */
  constructor(candidates: Candidate[]) {
    if (candidates.length === 0 || candidates.length > 2) {
      throw new Error("Packing expects one or two warehouse candidates")
    }
    this.parcels = candidates.map((candidate) => ({
      candidate,
      weightLeft: candidate.slot.parcelWeight,
      chilledLeft: candidate.route.acceptsCold ? candidate.slot.chilledUnits : 0,
      units: 0,
    }))
  }

  /** Build a plan from the first feasible packing of this warehouse combination. */
  pack(lines: PickLine[]): PlanCandidate | undefined {
    const available = lines.map((entry) => ({
      ...entry,
      stock: this.parcels.map(({ candidate }) => DispatchPlanner.stockFor(candidate.warehouse, candidate.route, entry.product)),
    }))
    available.sort((left, right) => {
      const leftSites = left.stock.filter((units) => units > 0).length
      const rightSites = right.stock.filter((units) => units > 0).length
      return leftSites - rightSites
        || Number(right.product.handling === "chilled") - Number(left.product.handling === "chilled")
        || right.product.weight - left.product.weight
        || left.line.sku.localeCompare(right.line.sku)
    })

    const allocations: Allocation[] = []
    if (!this.search(available, 0, allocations, new Set())) return undefined
    const selected = this.parcels.filter((parcel) => parcel.units > 0)
    const promisedDate = selected.reduce((latest, { candidate }) =>
      candidate.route.arrival > latest ? candidate.route.arrival : latest, "")
    const mileage = selected.reduce((distance, { candidate }) => distance + candidate.route.mileage, 0)
    return {
      plan: {
        allocations,
        slots: selected.map(({ candidate }) => candidate.slot),
        promisedDate,
      },
      mileage,
    }
  }

  /** Try every viable quantity split for the current line and backtrack on capacity conflicts. */
  private search(
    lines: (PickLine & { stock: number[] })[],
    index: number,
    allocations: Allocation[],
    failed: Set<string>,
  ): boolean {
    const entry = lines[index]
    if (!entry) return true
    const [first, second] = this.parcels
    if (!first) return false

    const signature = JSON.stringify([index, ...this.parcels.map((parcel) => [
      parcel.weightLeft, parcel.chilledLeft, parcel.units > 0,
    ])])
    if (failed.has(signature)) return false
    const { product, line, stock } = entry
    const firstLimit = this.maxUnits(first, product, stock[0] ?? 0)
    const secondLimit = second ? this.maxUnits(second, product, stock[1] ?? 0) : 0
    const lowerBound = Math.max(0, line.quantity - secondLimit)
    const upperBound = Math.min(firstLimit, line.quantity)

    for (let firstUnits = upperBound; firstUnits >= lowerBound; firstUnits -= 1) {
      const secondUnits = line.quantity - firstUnits
      const restoreLength = allocations.length
      if (firstUnits > 0) {
        allocations.push({ warehouse: first.candidate.warehouse.id, sku: line.sku, quantity: firstUnits })
        this.adjust(first, product, firstUnits)
      }
      if (second && secondUnits > 0) {
        allocations.push({ warehouse: second.candidate.warehouse.id, sku: line.sku, quantity: secondUnits })
        this.adjust(second, product, secondUnits)
      }

      if (this.search(lines, index + 1, allocations, failed)) return true

      if (second && secondUnits > 0) this.adjust(second, product, -secondUnits)
      if (firstUnits > 0) this.adjust(first, product, -firstUnits)
      allocations.length = restoreLength
    }
    failed.add(signature)
    return false
  }

  /** Bound a pick by facility stock and carrier handling allowances. */
  private maxUnits(parcel: Parcel, product: Product, stock: number): number {
    const weightLimit = Math.floor(parcel.weightLeft / product.weight)
    if (stock <= 0 || weightLimit <= 0) {
      return 0
    }
    if (product.handling === "chilled") {
      return Math.min(stock, weightLimit, parcel.chilledLeft)
    }
    return Math.min(stock, weightLimit)
  }

  /** Consume capacity or restore it when backing out a tentative pick. */
  private adjust(parcel: Parcel, product: Product, units: number): void {
    const weight = units * product.weight
    parcel.units += units
    parcel.weightLeft -= weight
    if (product.handling === "chilled") {
      parcel.chilledLeft -= units
    }
    if (parcel.weightLeft < 0 || parcel.chilledLeft < 0 || parcel.units < 0) {
      throw new Error("Tentative parcel exceeded its packing budget")
    }
  }
}


/** Compare feasible plans under the customer's selected ranking policy. */
class PlanRanking {
  /** Prioritize the requested metric, then use the other metrics to break ties. */
  static compare(preference: DispatchPreference, left: PlanCandidate, right: PlanCandidate): number {
    const arrival = left.plan.promisedDate.localeCompare(right.plan.promisedDate)
    const parcels = left.plan.slots.length - right.plan.slots.length
    const mileage = left.mileage - right.mileage

    let ordering: number
    switch (preference) {
      case "earliest":
        ordering = arrival || parcels || mileage
        break
      case "consolidated":
        ordering = parcels || arrival || mileage
        break
      case "shortest":
        ordering = mileage || arrival || parcels
        break
    }

    if (ordering !== 0) {
      return ordering
    }
    const leftWindows = left.plan.slots.map((slot) => [slot.warehouse, slot.date, slot.cutoffHour])
    const rightWindows = right.plan.slots.map((slot) => [slot.warehouse, slot.date, slot.cutoffHour])
    return JSON.stringify(leftWindows).localeCompare(JSON.stringify(rightWindows))
  }
}
