import type { Order, OrderRequest } from "./model.ts"
import type { ProductCatalog } from "./catalog.ts"
import type { OrderJournal } from "./order-journal.ts"
import { CarrierCalendar } from "./calendar.ts"

/** Requested interval for the dispatch and refund report. */
export type ReportWindow = {
  from: string
  through: string
  warehouse: string | null
}

/** Work awaiting dispatch for a single warehouse and pickup day. */
export type DispatchManifest = {
  warehouse: string
  date: string
  orderCount: number
  units: number
  chilledUnits: number
  fragileUnits: number
  urgentUnits: number
  cutoffHour: number
  orders: {
    id: string
    zone: OrderRequest["zone"]
    service: OrderRequest["service"]
    promisedDate: string
    urgent: boolean
    units: number
  }[]
}

/** Daily movements and refunds for operations reconciliation. */
export type LedgerDay = {
  date: string
  reservations: number
  cancellations: number
  expirations: number
  dispatches: number
  deliveries: number
  refundCount: number
  refundedCents: number
}

/** A read-time snapshot of pending warehouse work and settled activity. */
export type OperationsReport = {
  generatedAt: number
  manifests: DispatchManifest[]
  ledger: LedgerDay[]
}

/** Reconcile the warehouse manifest with the order lifecycle journal. */
export class OperationsReporter {
  /** List the pending dispatch manifest and reconcile lifecycle totals by UTC day. */
  build(
    window: ReportWindow,
    now: number,
    orders: Iterable<Order>,
    journal: OrderJournal,
    catalog: ProductCatalog,
  ): OperationsReport {
    return {
      generatedAt: now,
      manifests: this.manifest(window, now, orders, catalog),
      ledger: this.ledger(window, journal),
    }
  }

  /** Group waiting parcels by warehouse and cutoff, with urgent parcels first. */
  private manifest(window: ReportWindow, now: number, orders: Iterable<Order>, catalog: ProductCatalog): DispatchManifest[] {
    const manifest = new Map<string, DispatchManifest>()
    for (const order of orders) {
      if (order.state !== "reserved" && order.state !== "shipping") continue
      const waiting = new Set(order.shipments.filter((shipment) => shipment.state === "waiting").map((item) => item.warehouse))
      for (const slot of order.slots) {
        if (!waiting.has(slot.warehouse)) continue
        if (slot.date < window.from || slot.date > window.through) continue
        if (window.warehouse && slot.warehouse !== window.warehouse) continue
        const key = JSON.stringify([slot.date, slot.warehouse, slot.cutoffHour])
        const row: DispatchManifest = manifest.get(key) ?? {
          date: slot.date,
          warehouse: slot.warehouse,
          cutoffHour: slot.cutoffHour,
          orderCount: 0,
          units: 0,
          chilledUnits: 0,
          fragileUnits: 0,
          urgentUnits: 0,
          orders: [],
        }
        const pickup = CarrierCalendar.pickup(slot.date, slot.cutoffHour, order.request.service)
        const timeLeft = pickup.cutoff - now
        const urgent = timeLeft <= 60 * 60_000
        let units = 0
        for (const pick of order.allocations) {
          if (pick.warehouse !== slot.warehouse) continue
          const product = catalog.require(pick.sku)
          if (product?.handling === "chilled") row.chilledUnits += pick.quantity
          if (product?.handling === "fragile") row.fragileUnits += pick.quantity
          units += pick.quantity
        }
        row.orderCount += 1
        row.units += units
        if (urgent) row.urgentUnits += units
        row.orders.push({
          id: order.id,
          zone: order.request.zone,
          service: order.request.service,
          urgent,
          promisedDate: order.promisedDate,
          units,
        })
        manifest.set(key, row)
      }
    }

    const rows = [...manifest.values()].sort(OperationsReporter.compareManifest)
    for (const row of rows) {
      row.orders.sort((left, right) =>
        Number(right.urgent) - Number(left.urgent)
        || Number(right.service === "priority") - Number(left.service === "priority")
        || left.promisedDate.localeCompare(right.promisedDate)
        || left.id.localeCompare(right.id),
      )
    }
    return rows
  }

  /** Summarize lifecycle events for the network by their recorded UTC day. */
  private ledger(window: ReportWindow, journal: OrderJournal): LedgerDay[] {
    const ledger = new Map<string, LedgerDay>()
    for (const { date, event } of journal.between(window.from, window.through)) {
      const day = ledger.get(date) ?? OperationsReporter.createLedgerDay(date)
      switch (event.effect) {
        case "reserved":
          day.reservations += 1
          break
        case "cancelled":
          day.cancellations += 1
          break
        case "expired":
          day.expirations += 1
          break
        case "dispatched":
          day.dispatches += 1
          break
        case "delivered":
          day.deliveries += 1
          break
        case "refunded":
          day.refundCount += 1
          day.refundedCents += event.refund ?? 0
          break
      }
      ledger.set(date, day)
    }
    return [...ledger.values()].sort((left, right) => left.date.localeCompare(right.date))
  }

  /** Start all daily counts at zero before folding the first lifecycle event. */
  private static createLedgerDay(date: string): LedgerDay {
    return {
      date,
      reservations: 0,
      cancellations: 0,
      expirations: 0,
      dispatches: 0,
      deliveries: 0,
      refundCount: 0,
      refundedCents: 0,
    }
  }

  /** Sort manifests by operational sequence and then facility. */
  private static compareManifest(left: DispatchManifest, right: DispatchManifest): number {
    const day = left.date.localeCompare(right.date)
    if (day !== 0) {
      return day
    }
    const cutoff = left.cutoffHour - right.cutoffHour
    if (cutoff !== 0) {
      return cutoff
    }
    return left.warehouse.localeCompare(right.warehouse)
  }
}
