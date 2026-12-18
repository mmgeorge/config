/** Customer contract used to calculate service and discount eligibility. */
export type AccountTier = "guest" | "member" | "contract"

/** Service speeds supported by the carrier network. */
export type Service = "economy" | "priority"

/** Destination group used for both routing and taxes. */
export type Zone = "metro" | "regional" | "remote"

/** Warehouse capability required by a product. */
export type Handling = "standard" | "fragile" | "chilled"

/** An orderable product with prices in cents and weight in grams. */
export type Product = {
  sku: string
  price: number
  weight: number
  handling: Handling
}

/** A requested quantity of one product. */
export type OrderLine = {
  sku: string
  quantity: number
}

/** Customer choices that affect allocation and checkout. */
export type OrderRequest = {
  tier: AccountTier
  zone: Zone
  service: Service
  coupon: string | null
  deliverBy: string | null
  allowSplit: boolean
  preference: DispatchPreference
  lines: OrderLine[]
}

/** How to choose between feasible dispatch plans. */
export type DispatchPreference = "earliest" | "consolidated" | "shortest"

/** A priced order line with its allocated discount in cents. */
export type QuotedLine = OrderLine & {
  subtotal: number
  discount: number
  tax: number
  handling: Handling
  taxExempt: boolean
}

/** The financial snapshot retained at checkout. All amounts are in cents. */
export type Quote = {
  lines: QuotedLine[]
  subtotal: number
  discount: number
  freight: number
  tax: number
  total: number
}

/** The quantity held for dispatch at a single warehouse. */
export type Allocation = OrderLine & {
  warehouse: string
}

/** A spendable warehouse dispatch slot. */
export type DispatchSlot = {
  warehouse: string
  date: string
  cutoffHour: number
  parcelWeight: number
  chilledUnits: number
  priorityReserve?: number
  capacity: number
  booked: number
}

/** Warehouse-level carrier handoff and delivery progress. */
export type Shipment =
  | { warehouse: string; state: "waiting" }
  | { warehouse: string; state: "in_transit"; dispatchedAt: number; trackingNumber: string }
  | { warehouse: string; state: "delivered"; dispatchedAt: number; deliveredAt: number; trackingNumber: string }

/** The active reservations, deadlines and prices for an order. */
export type Reservation = {
  id: string
  request: OrderRequest
  quote: Quote
  allocations: Allocation[]
  slots: DispatchSlot[]
  promisedDate: string
  reservedAt: number
  shipments: Shipment[]
  expiresAt: number
}

/** The state machine for a parcel order. */
export type Order =
  | (Reservation & { state: "reserved" })
  | (Reservation & { state: "cancelled"; reason: "customer" | "expired" })
  | (Reservation & { state: "shipping" })
  | (Reservation & { state: "dispatched"; dispatchedAt: number })
  | (Reservation & { state: "delivered"; deliveredAt: number; returns: ReturnReceipt[] })

/** Return conditions that change the refundable amount. */
export type ReturnReason = "unwanted" | "damaged" | "incorrect"

/** Settled refund for one line. */
export type ReturnReceipt = OrderLine & {
  reason: ReturnReason
  merchandise: number
  tax: number
  fee: number
  refund: number
}

/** A business rejection with a status suitable for an HTTP response. */
export class OrderError extends Error {
  /** Create an error with a stable code callers can use for recovery. */
  constructor(
    readonlyCode: string,
    status: number,
    message: string,
  ) {
    super(message)
    this.name = "OrderError"
    this.code = readonlyCode
    this.status = status
  }

  readonly code: string
  readonly status: number

  /** Build the HTTP problem category and include the original rejection details. */
  problem(): { code: string; message: string; category: string } {
    let category: string
    switch (this.status) {
      case 400:
        category = "invalid_input"
        break
      case 404:
        category = "missing_resource"
        break
      case 409:
        category = "state_conflict"
        break
      case 422:
        category = "rule_rejected"
        break
      default:
        category = "order_failure"
    }
    return {
      category,
      code: this.code,
      message: this.message,
    }
  }
}

/** A lifecycle transition recorded against a specific order. */
export type OrderEvent = {
  orderId: string
  occurredAt: number
  effect: "reserved" | "expired" | "cancelled" | "dispatched" | "delivered" | "refunded"
  warehouse?: string
  trackingNumber?: string
  refund?: number
}
