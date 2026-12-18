import { computed, inject, provide, reactive, type ComputedRef, type InjectionKey } from "vue"
import type { Reading } from "./readings"

/** An operator's decision belongs to one station and timestamp. */
export type Decision =
  | { outcome: "confirmed", note: string }
  | { outcome: "investigate", note: string }

type Review = {
  pending: ComputedRef<Reading[]>
  decision: (row: Reading) => Decision | undefined
  record: (row: Reading, decision: Decision) => void
  reopen: (row: Reading) => void
}

const reviewKey: InjectionKey<Review> = Symbol("tide-review")

/** Share decisions for this shift only, independently of visible table filters. */
export function provideShiftReview(rows: readonly Reading[]): Review {
  const decisions = reactive(new Map<string, Decision>())
  const pending = computed(() =>
    rows.filter(row => needsReview(row) && !decisions.has(row.id)),
  )
  const review: Review = {
    pending,
    decision: row => decisions.get(row.id),
    record(row, decision) {
      const note = decision.note.trim()
      if (note.length === 0) throw new Error("A decision needs a note")
      decisions.set(row.id, { ...decision, note })
    },
    reopen(row) {
      decisions.delete(row.id)
    },
  }
  provide(reviewKey, review)
  return review
}

/** Resolve the enclosing shift's review session. */
export function useReview(): Review {
  const review = inject(reviewKey)
  if (review === undefined) throw new Error("A shift must provide a review session")
  return review
}

/** Select the rows that need an operator's attention before handover. */
export function needsReview(row: Reading): boolean {
  return row.quality !== "measured" || row.band === "critical"
}
