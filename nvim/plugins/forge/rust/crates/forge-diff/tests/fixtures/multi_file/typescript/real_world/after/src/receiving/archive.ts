import { open, type FileHandle } from "node:fs/promises"
import { EOL } from "node:os"
import inspect, { coldChain } from "./inspection.ts"
import { InspectionLog } from "./journal.ts"
import type { Arrival } from "./index.ts"
import type { Decision, Rule, Ticket } from "./contracts.ts"

declare module "./contracts.ts" {
  interface Evidence {
    /** Calibration expiry reported by the inspection probe, in Unix milliseconds. */
    readonly calibratedUntil?: number
  }
}

/** A symbol keys the receipt version independently of its string fields. */
export const archiveVersion: unique symbol = Symbol("receiving.archive.version")

/** A receipt lists the accepted and rejected tickets in inspection order. */
export interface Receipt<Version extends number = 1> {
  readonly [archiveVersion]: Version
  readonly accepted: readonly Ticket[]
  readonly rejected: readonly Ticket[]
}

type Format = (decision: Decision) => string
type ArchiveOptions = {
  readonly format?: Format
  readonly now?: () => number
}

const formatJson: Format = decision => JSON.stringify(decision)

/** Append inspection records in the order the bay delivers them. */
export class Archive implements AsyncDisposable {
  readonly #file: FileHandle
  readonly #format: Format
  private closing?: Promise<void>

  private constructor(file: FileHandle, format: Format) {
    this.#file = file
    this.#format = format
  }

  /** Open an existing archive or create a new one for this shift. */
  static async open(path: string, format: Format = formatJson): Promise<Archive> {
    const file = await open(path, "a")
    return new Archive(file, format)
  }

  /** Append one line and reject embedded line endings from custom formatters. */
  async write(decision: Decision): Promise<void> {
    if (this.closing) throw new Error("Archive is closing")
    const line = this.#format(decision)
    if (/[\r\n]/u.test(line)) throw new TypeError("Expected a single archive row")
    await this.#file.appendFile(line + EOL)
  }

  /** Share the same close operation across repeated disposal requests. */
  [Symbol.asyncDispose](): Promise<void> {
    this.closing ??= this.#file.close()
    return this.closing
  }
}

/** Save a shift to disk and report every outcome, including repeated inspections. */
export async function archiveShift(
  path: string,
  bay: string,
  arrivals: AsyncIterable<Arrival>,
  { format, now = Date.now }: ArchiveOptions = {},
): Promise<Receipt> {
  await using archive = await Archive.open(path, format)
  using journal = new InspectionLog(bay)
  const accepted: Ticket[] = []
  const rejected: Ticket[] = []
  for await (const [manifest, evidence] of arrivals) {
    const decision = inspect(manifest, evidence, [probeRule(now())])
    journal.write(decision)
    await archive.write(decision)
    const tickets = decision.kind === "released" ? accepted : rejected
    tickets.push(decision.ticket)
  }
  return { [archiveVersion]: 1, accepted, rejected }
}

/** Withhold chilled cargo if its temperature probe has expired. */
function probeRule(at: number): Rule {
  return Object.assign(
    (manifest: import("./contracts.ts").Manifest, evidence: import("./contracts.ts").Evidence) => {
      const expired = evidence.calibratedUntil !== undefined && evidence.calibratedUntil < at
      const readings = expired ? { damaged: evidence.damaged } : evidence
      return coldChain(manifest, readings)
    },
    { title: "Verify probe calibration" },
  )
}
