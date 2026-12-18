import type { Order, OrderEvent, OrderRequest } from "./model.ts"
import type { ProductCatalog } from "./catalog.ts"
import type { OrderJournal } from "./order-journal.ts"
import { CarrierCalendar } from "./calendar.ts"
import { DispatchRiskPolicy } from "./dispatch-risk.ts"
import type { DispatchRisk } from "./dispatch-risk.ts"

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
  missedUnits: number
  pickBySku: { sku: string; quantity: number }[]
  cutoffHour: number
  orders: {
    id: string
    zone: OrderRequest["zone"]
    service: OrderRequest["service"]
    promisedDate: string
    urgent: boolean
    risk: DispatchRisk
    grams: number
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
  warehouseActivity: WarehouseActivity[]
}

/** Parcel scans used to compare activity across warehouses. */
export type WarehouseActivity = {
  warehouse: string
  dispatched: number
  delivered: number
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

  /** Summarize lifecycle events for the network by their recorded UTC day. */
  private ledger(window: ReportWindow, journal: OrderJournal): LedgerDay[] {
    const ledger = new Map<string, LedgerDay>()
    const activity = new Map<string, Map<string, WarehouseActivity>>()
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
      OperationsReporter.recordWarehouseScan(activity, date, event)
    }
    return [...ledger.values()].sort((left, right) => left.date.localeCompare(right.date)).map((day) => {
      const byWarehouse = activity.get(day.date)
      day.warehouseActivity = [...(byWarehouse?.values() ?? [])]
        .sort((left, right) => left.warehouse.localeCompare(right.warehouse))
      return day
    })
  }

  /** Count physical handoff and delivery scans by day and warehouse. */
  private static recordWarehouseScan(
    activity: Map<string, Map<string, WarehouseActivity>>,
    date: string,
    event: OrderEvent,
  ): void {
    if (!event.warehouse || (event.effect !== "dispatched" && event.effect !== "delivered")) {
      return
    }
    const byWarehouse = activity.get(date) ?? new Map<string, WarehouseActivity>()
    const warehouse = event.warehouse
    const counts = byWarehouse.get(warehouse) ?? { warehouse, dispatched: 0, delivered: 0 }
    if (event.effect === "dispatched") {
      counts.dispatched += 1
    } else {
      counts.delivered += 1
    }
    byWarehouse.set(warehouse, counts)
    activity.set(date, byWarehouse)
  }

  /** Group waiting parcels by warehouse and cutoff, with urgent parcels first. */
  private manifest(window: ReportWindow, now: number, orders: Iterable<Order>, catalog: ProductCatalog): DispatchManifest[] {
    const manifest = new Map<string, DispatchManifest>()
    const pickCounts = new Map<string, Map<string, number>>()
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
          missedUnits: 0,
          pickBySku: [],
          orders: [],
        }
        const pickup = CarrierCalendar.pickup(slot.date, slot.cutoffHour, order.request.service)
        const counts = pickCounts.get(key) ?? new Map<string, number>()
        const pick = OperationsReporter.countPicks(order, slot.warehouse, catalog, counts)
        const { chilledUnits, fragileUnits, grams, units } = pick
        const risk = DispatchRiskPolicy.assess({
          service: order.request.service,
          now,
          cutoff: pickup.cutoff,
          chilledUnits,
        })
        const urgent = risk !== "routine"
        row.units += units
        row.chilledUnits += chilledUnits
        row.fragileUnits += fragileUnits
        row.orderCount += 1
        if (urgent) row.urgentUnits += units
        if (risk === "missed") row.missedUnits += units
        row.orders.push({
          id: order.id,
          zone: order.request.zone,
          service: order.request.service,
          promisedDate: order.promisedDate,
          urgent,
          risk,
          grams,
          units,
        })
        manifest.set(key, row)
        pickCounts.set(key, counts)
      }
    }

    return OperationsReporter.rankManifests(manifest, pickCounts)
  }

  /** Count stock picks and parcel handling totals for the warehouse. */
  private static countPicks(
    order: Order,
    warehouse: string,
    catalog: ProductCatalog,
    counts: Map<string, number>,
  ): { chilledUnits: number; fragileUnits: number; grams: number; units: number } {
    let chilledUnits = 0
    let fragileUnits = 0
    let grams = 0
    let units = 0
    for (const pick of order.allocations) {
      if (pick.warehouse !== warehouse) {
        continue
      }
      const product = catalog.require(pick.sku)
      const quantity = pick.quantity
      if (product.handling === "chilled") {
        chilledUnits += quantity
      }
      if (product.handling === "fragile") {
        fragileUnits += quantity
      }
      grams += quantity * product.weight
      units += quantity
      counts.set(pick.sku, (counts.get(pick.sku) ?? 0) + quantity)
    }
    return { chilledUnits, fragileUnits, grams, units }
  }

  /** Finalize pick order and sort the manifests by their cutoff. */
  private static rankManifests(
    manifest: Map<string, DispatchManifest>,
    pickCounts: Map<string, Map<string, number>>,
  ): DispatchManifest[] {
    const rows = [...manifest].map(([key, row]) => {
      const counts = pickCounts.get(key) ?? new Map<string, number>()
      row.pickBySku = [...counts]
        .sort(([leftSku, leftCount], [rightSku, rightCount]) =>
          rightCount - leftCount || leftSku.localeCompare(rightSku),
        )
        .map(([sku, quantity]) => ({ sku, quantity }))
      row.orders.sort((left, right) =>
        DispatchRiskPolicy.rank(left.risk) - DispatchRiskPolicy.rank(right.risk)
        || Number(right.service === "priority") - Number(left.service === "priority")
        || left.promisedDate.localeCompare(right.promisedDate)
        || left.id.localeCompare(right.id),
      )
      return row
    })
    return rows.sort(OperationsReporter.compareManifest)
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
      warehouseActivity: [],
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
