import type { OrderEvent } from "./model.ts"
import { CarrierCalendar } from "./calendar.ts"

/** Collect the lifecycle events published by order transitions. */
export class OrderJournal {
  private readonly events = new Map<string, OrderEvent[]>()

  /** Validate a transition batch and append it to a single order's history. */
  appendBatch(batch: OrderEvent[]): void {
    const first = batch[0]
    if (!first) {
      throw new Error("Cannot record an empty order transition")
    }

    const accepted: OrderEvent[] = []
    for (const event of batch) {
      if (event.orderId !== first.orderId) {
        throw new Error("A transition batch may only address one order")
      }
      if (!Number.isFinite(event.occurredAt)) {
        throw new Error("An order event needs a valid timestamp")
      }
      accepted.push({ ...event })
    }

    const prior = this.events.get(first.orderId) ?? []
    for (const event of accepted) {
      prior.push(event)
    }
    this.events.set(first.orderId, prior)
  }

  /** Snapshot the event history in the order the events were recorded. */
  forOrder(id: string): OrderEvent[] {
    const events = this.events.get(id)
    if (!events) {
      return []
    }
    const snapshot: OrderEvent[] = []
    for (const event of events) {
      snapshot.push({ ...event })
    }
    return snapshot
  }

  /** Yield events recorded in the inclusive UTC reporting interval. */
  *between(from: string, through: string): Iterable<{ date: string; event: OrderEvent }> {
    for (const group of this.events.values()) {
      for (const event of group) {
        const date = CarrierCalendar.dateKey(event.occurredAt)
        if (from <= date && date <= through) {
          yield { date, event }
        }
      }
    }
  }
}
