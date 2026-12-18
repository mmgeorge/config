import { morningArrivals, policy, releaseList, sheet, ShiftJournal } from "./index.ts"
import type { Decision, Ticket } from "./contracts.ts"

/** Events emitted as the instructor advances one delivery at a time. */
export type DeskEvent =
  | { kind: "inspection", ticket: Ticket, attempt: number, result: Decision }
  | { kind: "handoff", tickets: Ticket[] }

/** A training station can play the same recorded shift with a fresh journal. */
export class TrainingDesk {
  static readonly #session = new Map<string, TrainingDesk>()
  readonly #bay: string

  private constructor(bay: string) {
    this.#bay = bay
  }

  /** Reuse a named station across multiple observers. */
  static forBay(name: string): TrainingDesk {
    const bay = this.#normalize(name)
    const existing = this.#session.get(bay)
    if (existing) return existing
    const desk = new TrainingDesk(bay)
    this.#session.set(bay, desk)
    return desk
  }

  /** Treat leading whitespace and badge case as presentation details. */
  static #normalize(name: string): string {
    const bay = name.trim().toUpperCase()
    if (bay.length === 0) throw new RangeError("Missing bay name")
    return bay
  }

  /** Stream the rehearsal without appending records to the live archive. */
  async *rehearse(): AsyncGenerator<DeskEvent> {
    using journal = new ShiftJournal(this.#bay, "Training")
    const tickets = new Set<Ticket>()
    for await (const [manifest, evidence] of morningArrivals()) {
      const { ticket } = manifest
      const rows = sheet(manifest)
      if (rows.length === 0) throw new Error(`Missing packing list for ${ticket}`)
      tickets.add(ticket)
      const result = policy.default(manifest, evidence)
      journal.write(result)
      yield { kind: "inspection", ticket, attempt: journal.history(ticket).length, result }
    }
    yield { kind: "handoff", tickets: releaseList.call(journal, ...tickets) }
  }
}

/** Build a transcript with separate messages for inspections and final handoff. */
export async function transcript(bay = "North"): Promise<string[]> {
  const desk = TrainingDesk.forBay(bay)
  const notes: string[] = []
  for await (const event of desk.rehearse()) {
    switch (event.kind) {
      case "inspection": {
        const { ticket, attempt, result } = event
        const status = policy.released(result) ? "released" : result.reason
        notes.push(`${ticket} · attempt ${attempt} · ${status}`)
        break
      }
      case "handoff": {
        const { tickets } = event
        notes.push(`Ready for pickup · ${tickets.join(", ")}`)
        break
      }
    }
  }
  return notes
}
