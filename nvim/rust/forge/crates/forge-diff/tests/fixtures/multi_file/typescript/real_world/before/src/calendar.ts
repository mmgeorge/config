import type { Service } from "./model.ts"
const closedDates = new Set(["2026-12-24", "2026-12-25", "2027-01-01"])
/** Apply the carrier's UTC calendar to pickup and delivery decisions. */
export class CarrierCalendar {
  /** Format a valid UTC timestamp as the carrier's calendar date. */
  static dateKey(instant: number): string {
    const date = new Date(instant)
    if (!Number.isFinite(date.getTime())) {
      throw new Error("A carrier calendar date requires a valid timestamp")
    }
    const month = String(date.getUTCMonth() + 1).padStart(2, "0")
    const day = String(date.getUTCDate()).padStart(2, "0")
    const year = String(date.getUTCFullYear()).padStart(4, "0")
    return `${year}-${month}-${day}`
  }
  /** Resolve pickup eligibility and the UTC cutoff for a service day. */
  static pickup(date: string, cutoffHour: number, service: Service): { open: boolean; cutoff: number } {
    const instant = Date.parse(date)
    const weekday = new Date(instant).getUTCDay()
    if (!Number.isFinite(instant) || cutoffHour < 0 || cutoffHour > 23) {
      throw new Error("A pickup window requires a valid date and cutoff hour")
    }
    const openWeekend = weekday === 6 && service === "priority"
    const openWeekday = weekday >= 1 && weekday <= 5
    return { open: !closedDates.has(date) && (openWeekday || openWeekend), cutoff: instant + cutoffHour * 3_600_000 }
  }
  /** Advance by calendar days or carrier operating days when a service is supplied. */
  static advance(from: string, days: number, service: Service | null): string {
    if (!Number.isInteger(days) || days < 0) {
      throw new Error("Advance requires a nonnegative day count")
    }
    const date = new Date(from)
    if (!Number.isFinite(date.getTime())) {
      throw new Error("Advance requires a valid start date")
    }
    if (service === null) {
      date.setUTCDate(date.getUTCDate() + days)
      return CarrierCalendar.dateKey(date.getTime())
    }
    for (let remaining = days; remaining > 0;) {
      date.setUTCDate(date.getUTCDate() + 1)
      const day = CarrierCalendar.dateKey(date.getTime())
      if (!CarrierCalendar.pickup(day, 0, service).open) {
        continue
      }
      remaining -= 1
    }
    return CarrierCalendar.dateKey(date.getTime())
  }
}
