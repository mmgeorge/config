import { OrderError } from "./model.ts"
import type { Order, ReturnReceipt } from "./model.ts"
import { ReturnSettlement } from "./returns.ts"
import type { ReturnClaim } from "./returns.ts"

type RefundReceipt = { fingerprint: string; lines: ReturnReceipt[] }
type RefundResult =
  | { type: "replay"; lines: ReturnReceipt[] }
  | { type: "settled"; lines: ReturnReceipt[] }

/** Own refund idempotency keys for one order service. */
export class RefundLedger {
  private readonly receipts = new Map<string, Map<string, RefundReceipt>>()

  /** Settle new claims or replay the result recorded under the key. */
  settle(order: Extract<Order, { state: "delivered" }>, claims: ReturnClaim[], key: string | null, now: number): RefundResult {
    if (claims.length === 0) {
      throw new OrderError("empty_return", 422, "A refund requires at least one claim")
    }
    const normalized = new Map<string, ReturnClaim>()
    for (const claim of claims) {
      const claimKey = JSON.stringify([claim.sku, claim.reason])
      const quantity = claim.quantity + (normalized.get(claimKey)?.quantity ?? 0)
      if (!Number.isSafeInteger(quantity) || quantity < 1) {
        throw new OrderError("invalid_return_quantity", 422, `Invalid return quantity for ${claim.sku}`)
      }
      normalized.set(claimKey, { ...claim, quantity })
    }
    const requested = [...normalized.values()].sort((left, right) =>
      left.sku.localeCompare(right.sku) || left.reason.localeCompare(right.reason),
    )
    const fingerprint = JSON.stringify(requested)
    const orderReceipts = this.receipts.get(order.id) ?? new Map<string, RefundReceipt>()
    if (key !== null) {
      const prior = orderReceipts.get(key)
      if (prior) {
        if (prior.fingerprint !== fingerprint) {
          throw new OrderError("return_key_conflict", 409, "A different refund batch uses this key")
        }
        return { type: "replay", lines: structuredClone(prior.lines) }
      }
    }
    // Keep the first request's receipt order even if a replay lists its lines differently.
    const lines = ReturnSettlement.settle(order, [...normalized.values()], now)
    if (key !== null) {
      orderReceipts.set(key, { fingerprint, lines: structuredClone(lines) })
      this.receipts.set(order.id, orderReceipts)
    }
    return { type: "settled", lines }
  }
}
