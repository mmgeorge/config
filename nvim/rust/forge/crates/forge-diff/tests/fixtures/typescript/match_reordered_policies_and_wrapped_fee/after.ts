import { OrderError } from "./model.ts"
import type { Order, OrderLine, ReturnReason, ReturnReceipt } from "./model.ts"

const day = 86_400_000
type ReturnPolicy = {
  days: number
  fee: (order: Delivered, merchandise: number) => number
}

const returnPolicy: Record<ReturnReason, ReturnPolicy> = {
  damaged: { days: 21, fee: () => 0 },
  unwanted: { days: 30, fee: retailRestockingFee },
  incorrect: { days: 45, fee: () => 0 },
}

/** Charge the restocking fee on retail returns. */
function retailRestockingFee(order: Delivered, merchandise: number): number {
  if (order.request.tier === "contract") return 0
  return Math.floor(merchandise * (order.request.tier === "member" ? 750 : 1250) / 10_000)
}

type Delivered = Extract<Order, { state: "delivered" }>

/** A requested return quantity and its reason. */
export type ReturnClaim = OrderLine & { reason: ReturnReason }

/** Calculate refunds from the purchase snapshot and earlier returns. */
export class ReturnSettlement {
  /** Validate and settle a batch of returns against one original checkout. */
  static settle(order: Delivered, claims: ReturnClaim[], now: number): ReturnReceipt[] {
    const purchased = new Map(order.quote.lines.map((line) => [line.sku, line]))
    const returned = new Map<string, number>()
    for (const receipt of order.returns) {
      returned.set(receipt.sku, (returned.get(receipt.sku) ?? 0) + receipt.quantity)
    }

    const settled: ReturnReceipt[] = []
    const holidayExtension = order.deliveredAt >= Date.parse("2026-12-15")
      && order.deliveredAt < Date.parse("2027-01-01")
    for (const claim of claims) {
      const line = purchased.get(claim.sku)
      if (!line) throw new OrderError("sku_not_purchased", 422, `The order has no line for ${claim.sku}`)
      if (line.handling === "chilled" && claim.reason === "unwanted") {
        throw new OrderError("nonreturnable_item", 422, `Chilled item ${claim.sku} requires a delivery claim`)
      }
      const policy = returnPolicy[claim.reason]
      const age = now - order.deliveredAt
      const extension = holidayExtension && claim.reason === "unwanted" ? 15 : 0
      const deadline = (policy.days + extension) * day
      if (age < 0 || age > deadline) {
        throw new OrderError("return_window_closed", 409, `Return window is closed for ${claim.sku}`)
      }

      const prior = returned.get(claim.sku) ?? 0
      const next = prior + claim.quantity
      if (next > line.quantity) {
        throw new OrderError("return_exceeds_purchase", 409, `Return exceeds the remaining quantity for ${claim.sku}`)
      }

      const merchandise = ReturnSettlement.incrementalShare(line.subtotal - line.discount, line.quantity, prior, next)
      const tax = ReturnSettlement.incrementalShare(line.tax, line.quantity, prior, next)
      const fee = policy.fee(order, merchandise)
      settled.push({ ...claim, merchandise, tax, fee, refund: merchandise + tax - fee })
      returned.set(claim.sku, next)
    }
    return settled
  }

  /** Use cumulative shares so every cent is recovered across partial refunds. */
  private static incrementalShare(total: number, quantity: number, prior: number, next: number): number {
    if (prior < 0 || next < prior || next > quantity || quantity <= 0) {
      throw new Error("Refund quantities fall outside the purchased line")
    }
    if (total === 0) {
      return 0
    }
    const oldShare = Math.floor(total * prior / quantity)
    const newShare = Math.floor(total * next / quantity)
    return newShare - oldShare
  }
}
