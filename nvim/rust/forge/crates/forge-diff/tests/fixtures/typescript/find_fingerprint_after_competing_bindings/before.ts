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
    const fingerprint = JSON.stringify(claims)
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
    const lines = ReturnSettlement.settle(order, claims, now)
    if (key !== null) {
      orderReceipts.set(key, { fingerprint, lines: structuredClone(lines) })
      this.receipts.set(order.id, orderReceipts)
    }
    return { type: "settled", lines }
  }
}
