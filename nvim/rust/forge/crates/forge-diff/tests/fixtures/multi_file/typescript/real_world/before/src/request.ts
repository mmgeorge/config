import { OrderError } from "./model.ts"
import type { OrderLine, OrderRequest } from "./model.ts"
import type { ReturnClaim } from "./returns.ts"
import type { ReportWindow } from "./operations-report.ts"

type CheckoutRequest = { order: OrderRequest; key: string; now: number }
type BatchReturnRequest = { claims: ReturnClaim[]; key: string | null; now: number; single: boolean }

/** Decode HTTP inputs into validated order, return and report requests. */
export class RequestDecoder {
  /** Validate a quote request and combine repeated SKUs into sorted quantities. */
  static parseOrder(value: unknown): OrderRequest {
    if (!isRecord(value)) throw invalid("Expected an order object")
    const { tier, zone, service, coupon, lines, deliverBy, allowSplit, preference = "earliest" } = value
    if (tier !== "guest" && tier !== "member" && tier !== "contract") throw invalid("Unknown account tier")
    if (zone !== "metro" && zone !== "regional" && zone !== "remote") throw invalid("Unknown destination zone")
    if (service !== "economy" && service !== "priority") throw invalid("Unknown service")
    if (coupon !== null && typeof coupon !== "string") throw invalid("Expected a coupon string or null")
    if (allowSplit !== undefined && typeof allowSplit !== "boolean") throw invalid("Expected allowSplit to be a boolean")
    if (preference !== "earliest" && preference !== "consolidated" && preference !== "shortest") {
      throw invalid("Unknown dispatch ranking preference")
    }
    const requestedDate = deliverBy == null ? null : RequestDecoder.parseDate(deliverBy)
    if (!Array.isArray(lines) || lines.length === 0) throw invalid("Expected at least one order line")
    const totals = new Map<string, number>()
    for (const rawLine of lines) {
      const { sku, quantity } = RequestDecoder.parseLine(rawLine)
      const total = quantity + (totals.get(sku) ?? 0)
      if (!Number.isSafeInteger(total)) throw invalid("Combined quantity is invalid")
      totals.set(sku, total)
    }
    const normalized = [...totals].sort(([left], [right]) => left.localeCompare(right))
    return {
      tier,
      zone,
      service,
      coupon,
      deliverBy: requestedDate,
      allowSplit: allowSplit ?? true,
      preference,
      lines: normalized.map(([sku, quantity]) => ({ sku, quantity })),
    }
  }

  /** Validate the checkout request and its idempotency key. */
  static parseCheckout(value: unknown, fallback: number): CheckoutRequest {
    if (!isRecord(value) || typeof value.key !== "string" || value.key.trim() === "") {
      throw invalid("Expected a checkout key")
    }
    const order = RequestDecoder.parseOrder(value.order)
    return {
      key: value.key,
      order,
      now: RequestDecoder.parseTime(value.now, fallback),
    }
  }

  /** Normalize a single return or validate a keyed batch. */
  static parseReturn(value: unknown, fallback: number): BatchReturnRequest {
    if (!isRecord(value)) throw invalid("Expected a return object")
    const now = RequestDecoder.parseTime(value.now, fallback)
    if (value.lines === undefined) {
      return { claims: [RequestDecoder.parseClaim(value)], key: null, now, single: true }
    }
    if (!Array.isArray(value.lines) || value.lines.length === 0) {
      throw invalid("A return batch must include at least one claim")
    }
    if (typeof value.key !== "string" || value.key.trim() === "") {
      throw invalid("A return batch requires a reconciliation key")
    }
    return {
      claims: value.lines.map((claim) => RequestDecoder.parseClaim(claim)),
      key: value.key.trim(),
      now,
      single: false,
    }
  }

  /** Validate an optional warehouse filter for a shipment scan. */
  static parseWarehouse(value: string | null): string | null {
    if (value === null) {
      return null
    }
    if (!/^[a-z][a-z0-9-]*$/.test(value)) {
      throw invalid("Invalid warehouse")
    }

    return value
  }

  /** Parse the report period and an optional warehouse manifest filter. */
  static parseReport(query: URLSearchParams, today: string): ReportWindow {
    const from = RequestDecoder.parseDate(query.get("from") ?? today)
    const through = RequestDecoder.parseDate(query.get("through") ?? from)
    if (from > through) {
      throw invalid("Report end date precedes its start date")
    }
    const warehouse = RequestDecoder.parseWarehouse(query.get("warehouse"))
    return {
      from,
      through,
      warehouse,
    }
  }

  /** Decode the return reason alongside its SKU and quantity. */
  private static parseClaim(value: unknown): ReturnClaim {
    if (!isRecord(value)) {
      throw invalid("Expected a return line")
    }
    const { reason } = value
    if (reason !== "unwanted" && reason !== "damaged" && reason !== "incorrect") {
      throw invalid("Unknown return reason")
    }
    return { ...RequestDecoder.parseLine(value), reason }
  }

  /** Use the demo clock when omitted and validate supplied timestamps. */
  static parseTime(value: unknown, fallback: number): number {
    if (value === undefined) {
      return fallback
    }
    if (typeof value !== "string") {
      throw invalid("Expected an ISO timestamp")
    }
    const instant = Date.parse(value)
    if (!Number.isFinite(instant) || new Date(instant).toISOString() !== value) {
      throw invalid("Use an ISO UTC timestamp with milliseconds")
    }
    return instant
  }

  /** Validate a calendar date independently of the client time zone. */
  private static parseDate(value: unknown): string {
    if (typeof value !== "string" || !/^\d{4}-\d{2}-\d{2}$/.test(value)) {
      throw invalid("Expected a delivery date in YYYY-MM-DD format")
    }
    const instant = Date.parse(value)
    if (!Number.isFinite(instant) || new Date(instant).toISOString().slice(0, 10) !== value) {
      throw invalid("The delivery date does not exist")
    }
    return value
  }

  /** Narrow one request line to a valid SKU and positive integer quantity. */
  private static parseLine(value: unknown): OrderLine {
    if (!isRecord(value)) {
      throw invalid("Expected an order line object")
    }
    const { sku, quantity } = value
    if (typeof sku !== "string" || !/^[A-Z][A-Z0-9-]*$/.test(sku)) throw invalid("Invalid SKU")
    if (typeof quantity !== "number" || !Number.isSafeInteger(quantity) || quantity < 1) {
      throw invalid("Quantity must be a positive safe integer")
    }
    return { sku, quantity }
  }
}

/** Narrow a JSON object while retaining unknown field values. */
function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null && !Array.isArray(value)
}

/** Create an HTTP rejection for malformed input. */
function invalid(message: string): OrderError {
  return new OrderError("invalid_request", 400, message)
}
