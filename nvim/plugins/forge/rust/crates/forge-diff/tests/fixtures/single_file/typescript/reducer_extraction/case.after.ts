import { randomUUID } from "node:crypto"
import { OrderError } from "./model.ts"
import type { Order, OrderEvent, OrderRequest, Quote, Reservation, ReturnReceipt, Shipment } from "./model.ts"
import type { QuoteEngine } from "./pricing.ts"
import type { ReturnClaim } from "./returns.ts"
import { CarrierCalendar } from "./calendar.ts"
import { CarrierBatch, CarrierGateway, CarrierRoutes } from "./routing.ts"
import type { CarrierHandoff } from "./routing.ts"
import { FulfillmentYard } from "./warehouse.ts"
import type { CapacityDay } from "./warehouse.ts"

import type { ProductCatalog } from "./catalog.ts"
import { OperationsReporter } from "./operations-report.ts"
import type { OperationsReport, ReportWindow } from "./operations-report.ts"
import { OrderJournal } from "./order-journal.ts"
import { RefundLedger } from "./refund-ledger.ts"

type CheckoutReceipt = { fingerprint: string; orderId: string }
type Booking = Extract<Order, { state: "reserved" }>

type ActiveOrder = Exclude<Order, { state: "cancelled" | "delivered" }>

const holdByTier = { guest: 25, member: 40, contract: 75 }

/** Own the lifecycle and idempotency keys of all orders in one yard. */
export class OrderService {
  private readonly orders = new Map<string, Order>()
  private readonly journal = new OrderJournal()
  private readonly carrier = new CarrierGateway()
  private readonly refund = new RefundLedger()
  private readonly operations: OperationsReporter
  private readonly checkoutReceipt = new Map<string, CheckoutReceipt>()
  private readonly catalog: ProductCatalog
  private readonly yard: FulfillmentYard
  private readonly pricing: QuoteEngine

  /** Create a service over the supplied product catalog and stock allocator. */
  constructor(
    catalog: ProductCatalog,
    yard: FulfillmentYard,
    pricing: QuoteEngine,
  ) {
    this.catalog = catalog
    this.yard = yard
    this.pricing = pricing
    this.operations = new OperationsReporter()
  }

  /** Calculate a quote without holding resources. */
  quote(request: OrderRequest): Quote {
    const quote = this.pricing.quote(request)
    const lineTax = quote.lines.reduce((sum, line) => sum + line.tax, 0)
    if (lineTax !== quote.tax) {
      throw new Error("Quoted line tax does not reconcile")
    }
    if (quote.subtotal - quote.discount + quote.freight + lineTax !== quote.total) {
      throw new Error("Quoted line amounts do not reconcile")
    }
    return quote
  }

  /** Describe dispatch capacity for the supplied order without reserving stock. */
  capacity(request: OrderRequest, now: number): CapacityDay[] {
    this.expire(now)
    if (request.deliverBy !== null && request.deliverBy < CarrierCalendar.dateKey(now)) {
      return []
    }
    return this.yard.capacity(
      request,
      this.catalog,
      now,
    )
  }

  /** Publish a priced order and transfer its hold to the yard, or replay the checkout key. */
  checkout(request: OrderRequest, key: string, now: number): Order {
    this.expire(now)
    const fingerprint = JSON.stringify(request)
    const prior = this.checkoutReceipt.get(key)
    if (prior) {
      if (prior.fingerprint !== fingerprint) {
        throw new OrderError("checkout_key_conflict", 409, "A different order uses this checkout key")
      }
      return structuredClone(this.current(prior.orderId, now))
    }

    const quote = this.quote(request)
    const id = randomUUID()
    using booking = this.yard.reserve(id, request, this.catalog, now)
    return booking.commit((plan) => {
      const hold = holdByTier[request.tier] * 60_000
      const finalPickup = plan.slots.reduce((latest, slot) => {
        const pickup = CarrierCalendar.pickup(slot.date, slot.cutoffHour, request.service)
        return Math.max(latest, pickup.cutoff)
      }, now)
      const order: Order = {
        id,
        request,
        quote,
        ...plan,
        shipments: plan.slots.map((slot) => ({ warehouse: slot.warehouse, state: "waiting" })),
        reservedAt: now,
        expiresAt: finalPickup + hold,
        state: "reserved",
      }
      const snapshot = this.publish(order, [{ orderId: id, occurredAt: now, effect: "reserved" }])
      this.checkoutReceipt.set(key, { fingerprint, orderId: id })
      return snapshot
    })
  }

  /** Inspect the order snapshot or its event stream after settling an expired hold. */
  inspect(id: string, now: number, view: "order" | "history"): Order | OrderEvent[] {
    const order = this.current(id, now)

    switch (view) {
      case "order":
        return structuredClone(order)
      case "history":
        return this.journal.forOrder(id)
    }
  }

  /** Release a reserved order and preserve repeat cancellation responses. */
  cancel(id: string, now: number): Order {
    const current = this.current(id, now)
    if (current.state === "cancelled") {
      return structuredClone(current)
    }
    if (current.state !== "reserved") {
      throw new OrderError("cannot_cancel", 409, "The order has already left the warehouse")
    }
    return this.cancelReservation(current, now, "customer")
  }

  /** Dispatch acknowledged parcels after rechecking the order for intervening cancellation. */
  async dispatch(id: string, now: number, warehouse: string | null = null): Promise<Order> {
    const current = this.current(id, now)
    const selected = this.selectShipments(current, warehouse)
    if (current.state === "cancelled") {
      throw new OrderError("cannot_dispatch", 409, "An active reservation is required")
    }
    if (current.state === "dispatched" || current.state === "delivered") return structuredClone(current)

    const waiting = selected.filter((shipment) => shipment.state === "waiting")
    if (waiting.length === 0) {
      return structuredClone(current)
    }

    const handoffs = this.prepareHandoffs(current, waiting, now)

    await using batch = new CarrierBatch(this.carrier, handoffs)
    const approvals = await batch.approvals()
    if (approvals.length !== handoffs.length) throw new Error("Carrier acknowledgement is incomplete")

    // Another scan or a cancellation can publish while the carrier responds.
    const latest = this.current(id, now)
    if (latest.state === "cancelled") {
      throw new OrderError("dispatch_cancelled", 409, "Reservation ended before acknowledgement")
    }
    if (latest.state === "dispatched" || latest.state === "delivered") return structuredClone(latest)
    const tracking = new Map(approvals.map(({ warehouse, trackingNumber }) => [warehouse, trackingNumber]))
    const events: OrderEvent[] = []
    const shipments = latest.shipments.map((shipment): Shipment => {
      const trackingNumber = tracking.get(shipment.warehouse)
      if (shipment.state !== "waiting" || !trackingNumber) return shipment
      events.push({
        orderId: id,
        occurredAt: now,
        effect: "dispatched",
        warehouse: shipment.warehouse,
        trackingNumber,
      })
      return { ...shipment, state: "in_transit", dispatchedAt: now, trackingNumber }
    })
    if (events.length === 0) {
      return structuredClone(latest)
    }
    const order = this.shipmentStatus(latest, shipments)
    const snapshot = this.publish(order, events)
    if (order.state === "dispatched") {
      this.yard.finish(id, "consume")
    }
    return snapshot
  }

  /** Record delivery for a carrier scan, keeping other warehouses' shipments in flight. */
  deliver(id: string, now: number, warehouse: string | null = null): Order {
    const current = this.current(id, now)
    this.validateWarehouse(current, warehouse)
    if (current.state === "delivered") return structuredClone(current)
    if (current.state === "cancelled" || current.state === "reserved") {
      throw new OrderError("cannot_deliver", 409, "Delivery must follow dispatch")
    }
    for (const shipment of selected) {
      if (shipment.state === "waiting" || now < shipment.dispatchedAt) {
        throw new OrderError("cannot_deliver", 409, `${shipment.warehouse} delivery must follow dispatch`)
      }
    }

    const selectedWarehouse = new Set(selected.map((shipment) => shipment.warehouse))
    const events: OrderEvent[] = []
    const shipments = current.shipments.map((shipment): Shipment => {
      if (!selectedWarehouse.has(shipment.warehouse) || shipment.state !== "in_transit") return shipment
      events.push({
        orderId: id,
        occurredAt: now,
        effect: "delivered",
        warehouse: shipment.warehouse,
        trackingNumber: shipment.trackingNumber,
      })
      return { ...shipment, state: "delivered", deliveredAt: now }
    })
    if (events.length === 0) return structuredClone(current)
    return this.publish(this.shipmentStatus(current, shipments), events)
  }

  /** Derive the aggregate order state from the states of its constituent shipments. */
  private shipmentStatus(order: ActiveOrder, shipments: Shipment[]): Order {
    const snapshot: Reservation = {
      id: order.id,
      request: order.request,
      quote: order.quote,
      allocations: order.allocations,
      slots: order.slots,
      promisedDate: order.promisedDate,
      reservedAt: order.reservedAt,
      shipments,
      expiresAt: order.expiresAt,
    }
    let latestDispatch = 0
    let latestDelivery = 0
    let pendingPickup = false
    let pendingDelivery = false
    for (const shipment of shipments) {
      if (shipment.state === "waiting") {
        pendingPickup = true
        continue
      }
      latestDispatch = Math.max(latestDispatch, shipment.dispatchedAt)
      if (shipment.state === "in_transit") {
        pendingDelivery = true
        continue
      }
      latestDelivery = Math.max(latestDelivery, shipment.deliveredAt)
    }

    if (pendingPickup) return { ...snapshot, state: "shipping" }
    if (pendingDelivery) return { ...snapshot, state: "dispatched", dispatchedAt: latestDispatch }
    return { ...snapshot, state: "delivered", deliveredAt: latestDelivery, returns: [] }
  }

  /** Resolve a whole-order scan or the specific parcel named by the caller. */
  private selectShipments(order: Order, warehouse: string | null): Shipment[] {
    if (warehouse === null) {
      return order.shipments
    }
    const selected = order.shipments.find((shipment) => shipment.warehouse === warehouse)
    if (!selected) {
      throw new OrderError("unknown_shipment", 404, `No shipment for warehouse ${warehouse}`)
    }
    return [selected]
  }

  /** Settle the entire return batch and replay matching requests with the same key. */
  returnBatch(id: string, claims: ReturnClaim[], key: string | null, now: number): ReturnReceipt[] {
    const current = this.current(id, now)
    if (current.state !== "delivered") {
      throw new OrderError("cannot_return", 409, "Delivery is required before recording returns")
    }
    const result = this.refund.settle(current, claims, key, now)
    if (result.type === "settled") {
      const refund = result.lines.reduce((sum, line) => sum + line.refund, 0)
      const updated = { ...current, returns: [...current.returns, ...result.lines] }
      this.publish(updated, [{ orderId: id, occurredAt: now, effect: "refunded", refund }])
    }
    return structuredClone(result.lines)
  }

  /** Collect pending warehouse work and daily order activity. */
  report(window: ReportWindow, now: number): OperationsReport {
    this.expire(now)
    return this.operations.build(
      window,
      now,
      this.orders.values(),
      this.journal,
      this.catalog,
    )
  }

  /** Resolve a stored order and release its reservation once when it expires. */
  private current(id: string, now: number): Order {
    const order = this.orders.get(id)
    if (!order) {
      throw new OrderError("order_missing", 404, "Unknown order")
    }
    if (order.state === "reserved" && order.expiresAt <= now) {
      return this.cancelReservation(order, now, "expired")
    }
    return order
  }

  /** Validate all selected pickups before opening futures with the carrier. */
  private prepareHandoffs(order: ActiveOrder, waiting: Shipment[], now: number): CarrierHandoff[] {
    if (now < order.reservedAt) {
      throw new OrderError("dispatch_too_early", 409, "Dispatch cannot precede checkout")
    }

    const handoffs: CarrierHandoff[] = []
    const today = CarrierCalendar.dateKey(now)
    for (const shipment of waiting) {
      const slot = order.slots.find((entry) => entry.warehouse === shipment.warehouse)
      if (!slot) {
        throw new Error(`Missing booked slot for ${shipment.warehouse}`)
      }
      if (slot.date > today) {
        throw new OrderError("dispatch_too_early", 409, `${shipment.warehouse} is scheduled for a later date`)
      }

      const route = CarrierRoutes.offer(slot, order.request.zone, order.request.service)
      if (!route) {
        throw new Error(`Missing carrier for ${shipment.warehouse}`)
      }
      handoffs.push({
        orderId: order.id,
        warehouse: shipment.warehouse,
        pickupDate: slot.date,
        carrier: route.carrier,
      })
    }
    return handoffs
  }

  /** Restore an unshipped reservation and publish its cancellation reason. */
  private cancelReservation(order: Booking, now: number, reason: "customer" | "expired"): Order {
    const cancelled: Order = { ...order, state: "cancelled", reason }
    const event: OrderEvent = {
      orderId: order.id,
      occurredAt: now,
      effect: reason === "expired" ? "expired" : "cancelled",
    }
    this.yard.finish(order.id, "restore")
    return this.publish(cancelled, [event])
  }

  /** Publish one snapshot and append every event from the same transition. */
  private publish(order: Order, events: OrderEvent[]): Order {
    const snapshot = structuredClone(order)
    if (events.length === 0) {
      throw new Error("An order transition requires a journal event")
    }
    if (events.some((event) => event.orderId !== order.id)) {
      throw new Error("An order transition cannot publish another order's events")
    }
    this.journal.appendBatch(events)
    this.orders.set(order.id, order)
    return snapshot
  }

  /** Release expired holds before allocating another order. */
  private expire(now: number): void {
    const expired: Booking[] = []
    for (const order of this.orders.values()) {
      if (order.state === "reserved" && order.expiresAt <= now) {
        expired.push(order)
      }
    }
    for (const order of expired) {
      this.cancelReservation(order, now, "expired")
    }
  }
}
