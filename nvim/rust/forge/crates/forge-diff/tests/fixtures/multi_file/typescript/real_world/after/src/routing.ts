import type { DispatchSlot, Service, Zone } from "./model.ts"
import { CarrierCalendar } from "./calendar.ts"

/** Scheduled carrier service between a warehouse and destination zone. */
export type Lane = {
  mileage: number
  economyDays: number
  priorityDays: number
  acceptsCold: boolean
  carrier: string
}

const lane: ReadonlyMap<string, Partial<Record<Zone, Lane>>> = new Map([
  ["harbor", {
    metro: { mileage: 31, economyDays: 1, priorityDays: 1, acceptsCold: false, carrier: "Café Courier" },
    regional: { mileage: 121, economyDays: 3, priorityDays: 2, acceptsCold: false, carrier: "Café Courier" },
    remote: { mileage: 342, economyDays: 6, priorityDays: 4, acceptsCold: false, carrier: "Longhaul" },
  }],
  ["ridge", {
    metro: { mileage: 52, economyDays: 2, priorityDays: 1, acceptsCold: true, carrier: "North Cold" },
    regional: { mileage: 66, economyDays: 3, priorityDays: 2, acceptsCold: true, carrier: "North Cold" },
  }],
  ["cedar", {
    regional: { mileage: 91, economyDays: 2, priorityDays: 2, acceptsCold: false, carrier: "Longhaul" },
    remote: { mileage: 235, economyDays: 5, priorityDays: 3, acceptsCold: false, carrier: "Cedar Freight" },
  }],
])

/** A carrier lane with its projected delivery date for one open slot. */
export type RouteOffer = Lane & { arrival: string }

/** Map dispatch windows to bookable lanes and their delivery promises. */
export class CarrierRoutes {
  /** Resolve the destination, validate the pickup, and calculate arrival. */
  static offer(slot: DispatchSlot, zone: Zone, service: Service): RouteOffer | undefined {
    const lanes = lane.get(slot.warehouse)
    if (!lanes) {
      return undefined
    }
    const route = lanes[zone]
    if (!route) {
      return undefined
    }

    const window = CarrierCalendar.pickup(slot.date, slot.cutoffHour, service)
    if (!window.open) {
      return undefined
    }
    const sameDayHandoff = slot.cutoffHour < 17
    const transit = service === "priority" ? route.priorityDays : route.economyDays
    const consolidationDays = sameDayHandoff || zone === "metro" ? 0 : 1
    const arrival = CarrierCalendar.advance(slot.date, transit + consolidationDays, service)
    return {
      ...route,
      arrival,
    }
  }
}

/** Carrier handoff request dispatched asynchronously for one warehouse shipment. */
export type CarrierHandoff = {
  orderId: string
  warehouse: string
  pickupDate: string
  carrier: string
}

/** Acceptance evidence returned by the carrier. */
export type CarrierAcceptance = {
  warehouse: string
  trackingNumber: string
}

/** Share carrier futures and retain each accepted tracking number for replay. */
export class CarrierGateway {
  private readonly pending = new Map<string, Promise<CarrierAcceptance>>()
  private readonly accepted = new Map<string, CarrierAcceptance>()
  private sequence = 0

  /** Start the demo carrier's asynchronous acknowledgement or join the in-flight request. */
  accept(handoff: CarrierHandoff): Promise<CarrierAcceptance> {
    const key = JSON.stringify([handoff.orderId, handoff.warehouse, handoff.pickupDate])
    const accepted = this.accepted.get(key)
    if (accepted) return Promise.resolve(accepted)
    const pending = this.pending.get(key)
    if (pending) return pending

    const acceptance = Promise.resolve().then(() => {
      this.sequence += 1
      const normalized = handoff.carrier.normalize("NFD").replaceAll(/\p{M}/gu, "")
      const prefix = normalized.replaceAll(/[^a-z]/gi, "").slice(0, 4).toUpperCase()
      const receipt = {
        warehouse: handoff.warehouse,
        trackingNumber: `${prefix}-${handoff.pickupDate.replaceAll("-", "")}-${this.sequence}`,
      }
      this.accepted.set(key, receipt)
      return receipt
    })
    this.pending.set(key, acceptance)
    void acceptance.then(() => this.pending.delete(key), () => this.pending.delete(key))
    return acceptance
  }
}

/** Keep every carrier future alive until the dispatch attempt leaves its scope. */
export class CarrierBatch implements AsyncDisposable {
  private readonly pending: Promise<CarrierAcceptance>[]
  private state: "open" | "approved" | "closed" = "open"

  /** Start one carrier future for each validated warehouse handoff. */
  constructor(gateway: CarrierGateway, handoffs: CarrierHandoff[]) {
    const warehouses = new Set<string>()
    for (const handoff of handoffs) {
      if (warehouses.has(handoff.warehouse)) {
        throw new Error(`Duplicate handoff to ${handoff.warehouse}`)
      }
      warehouses.add(handoff.warehouse)
    }

    this.pending = handoffs.map((handoff) => gateway.accept(handoff))
  }

  /** Collect all acknowledgements before publishing warehouse shipment states. */
  async approvals(): Promise<CarrierAcceptance[]> {
    if (this.state !== "open") {
      throw new Error("Carrier approvals can only be collected once")
    }
    const responses = await Promise.allSettled(this.pending)
    const approvals: CarrierAcceptance[] = []
    const rejected: unknown[] = []
    for (const response of responses) {
      if (response.status === "fulfilled") {
        approvals.push(response.value)
      } else {
        rejected.push(response.reason)
      }
    }
    if (rejected.length > 0) {
      throw new AggregateError(rejected, "One or more carriers declined the handoff")
    }
    if (this.state !== "open") {
      throw new Error("Carrier batch closed before approval")
    }

    const warehouses = new Set<string>()
    const tracking = new Set<string>()
    for (const receipt of approvals) {
      if (warehouses.has(receipt.warehouse)) {
        throw new Error(`Multiple carrier approvals for ${receipt.warehouse}`)
      }
      if (tracking.has(receipt.trackingNumber) || receipt.trackingNumber === "") {
        throw new Error("Carrier returned an invalid tracking number")
      }
      warehouses.add(receipt.warehouse)
      tracking.add(receipt.trackingNumber)
    }

    this.state = "approved"
    return approvals
  }

  /** Drain outstanding carrier work on both success and failure. */
  async [Symbol.asyncDispose](): Promise<void> {
    const previous = this.state
    this.state = "closed"
    if (previous === "closed") {
      return
    }
    try {
      await Promise.allSettled(this.pending)
    } finally {
      this.pending.length = 0
    }
  }
}
