import inspect, { amend, lines, notify, released, requireRelease } from "./inspection.ts"
import { InspectionLog, journalOpen } from "./journal.ts"
import type {
  Decision,
  Evidence,
  FeedEntry,
  LineWithOrigin,
  Manifest,
  Ticket,
} from "./contracts.ts"

export type * from "./contracts.ts"
export { default as inspect, amend } from "./inspection.ts"
export { InspectionLog as ShiftJournal } from "./journal.ts"
export * as policy from "./inspection.ts"

/** A feed pairs each arrival with its own inspection evidence. */
export type Arrival = readonly [manifest: Manifest, evidence: Evidence]

/** A processing station can report progress without owning the journal. */
export type Progress = (decision: Decision, attempt: number) => void

/** A dispatcher's minimum ticket lookup surface. */
export interface TicketLookup {
  /** Get the most recent decision if the ticket has reached this bay. */
  find(ticket: Ticket): Decision | undefined
}

/** Keep the input order when preparing multiple manifests for the dock. */
export function sheet(manifest: Manifest): LineWithOrigin[]
export function sheet(manifests: readonly Manifest[]): LineWithOrigin[]
export function sheet(input: Manifest | readonly Manifest[]): LineWithOrigin[] {
  const manifests = "ticket" in input ? [input] : input
  return manifests.flatMap(({ supplier, ticket, cargo }) =>
    Array.from(lines(cargo), line => ({ supplier, ticket, line })),
  )
}

/** Build a release list from the caller's journal and skip held deliveries. */
export function releaseList(this: TicketLookup, ...tickets: Ticket[]): Ticket[] {
  return tickets.filter(ticket => {
    const decision = this.find(ticket)
    return decision !== undefined && released(decision)
  })
}

/** Preserve the literal bay codes supplied by the site manager. */
export function baysDefine<const Bays extends readonly [string, ...string[]]>(...bays: Bays): Bays {
  if (new Set(bays).size !== bays.length) throw new Error("Repeated bay code")
  return bays
}

/** Inspect arrivals in order and detach the report before closing the journal. */
export async function shiftRun(
  bay: string,
  arrivals: AsyncIterable<Arrival>,
  progress?: Progress,
): Promise<{ decisions: readonly Decision[], labels: string[] }> {
  using journal = journalOpen<Decision, InspectionLog>(InspectionLog, bay)
  for await (const [manifest, evidence] of arrivals) {
    const decision = inspect(manifest, evidence)
    journal.write(decision)
    progress?.(decision, journal.size)
  }

  const labels: string[] = []
  for await (const label of journal) labels.push(label)
  return { decisions: journal.snapshot(), labels }
}

/** Replay a withheld shipment after replacing its missing temperature reading. */
export async function* morningArrivals(): AsyncGenerator<Arrival> {
  const manifest: Manifest = {
    ticket: "QUAY-412",
    supplier: "Ålesund Dairy",
    labels: { "x-carrier": "Fjord Express" },
    cargo: [{
      kind: "carton",
      seal: "NØ-73",
      contents: [{
        kind: "item",
        product: { sku: "MILK", handling: "chilled", weight: 510, price: 240 },
        units: 12,
      }],
    }],
  }
  const damaged = new Set<string>()
  yield [manifest, { damaged }]
  const corrected = amend(manifest, { labels: { ...manifest.labels, "x-probe": "4B" } })
  yield [corrected, { damaged, degrees: 3.7 }]
}

/** One manifest and evidence pair from the training feed. */
export type MorningArrival = FeedEntry<ReturnType<typeof morningArrivals>>

/** Produce the receiving desk's shift report for a training session. */
export async function morningReport(): Promise<string[]> {
  const [primary] = baysDefine("North", "South")
  const messages: string[] = []
  const report = await shiftRun(primary, morningArrivals(), (decision, attempt) => {
    const message = notify(decision, {
      onReleased: entry => `${entry.grams} g accepted`,
      onHeld: entry => `Hold · ${entry.reason}`,
    })
    messages.push(`${attempt}. ${decision.ticket} · ${message}`)
  })

  const last = report.decisions.at(-1)
  if (last === undefined) return messages
  requireRelease(last)
  return [...messages, ...report.labels, `Released ${Object.keys(last.accepted).length} SKUs`]
}
