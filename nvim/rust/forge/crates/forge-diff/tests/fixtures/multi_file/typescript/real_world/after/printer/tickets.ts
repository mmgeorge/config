/// <reference path="./device.d.ts" />

/** Routing outcomes encoded by the dock's label printers. */
export enum Destination {
  Shelf = "stock",
  Cage = "quarantine",
  Return = "supplier",
}

/** Track the last service time of each active print queue. */
export namespace Queue {
  const active = new Map<string, Date>()

  /** Record the time at which the printer accepted a job. */
  export function touch(name: string, at = new Date()): void {
    active.set(name, at)
  }

  /** List queues that have handled work since the cutoff. */
  export function recent(cutoff: Date): string[] {
    return Array.from(active)
      .filter(([, instant]) => instant >= cutoff)
      .map(([name]) => name)
  }
}

/** Print options combined into the controller's numeric status register. */
export enum PrintFlag {
  None = 0,
  Bold = 1 << 0,
  BarCode = 1 << 1,
  Duplicate = 1 << 2,
}

/** Keep the operator's destination and print settings together. */
export class Ticket {
  constructor(
    public readonly code: string,
    public destination: Destination,
    private readonly flags: PrintFlag = PrintFlag.None,
  ) {}

  /** Build the localized payload for the terminal. */
  render(): DockDevice.Ticket {
    const mark = this.flags & PrintFlag.Duplicate ? " ×2" : ""
    const barcode = this.flags & PrintFlag.BarCode ? ` [${this.code}]` : ""
    return { en: `${this.code} → ${this.destination}${mark}${barcode}` }
  }
}

/** Construct tickets with the defaults for specific receiving lanes. */
export namespace Ticket {
  /** Mark quarantine tickets for duplicate printing. */
  export function held(code: string): Ticket {
    return new Ticket(code, Destination.Cage, PrintFlag.Bold | PrintFlag.Duplicate | PrintFlag.BarCode)
  }
}

/** Measure submissions while preserving the caller's receiver and result. */
function countSubmission<Owner, Args extends unknown[], Result>(
  method: (this: Owner, ...args: Args) => Result,
  context: ClassMethodDecoratorContext<Owner, (this: Owner, ...args: Args) => Result>,
): (this: Owner, ...args: Args) => Result {
  const name = String(context.name)
  /** Count a call before control passes to the driver. */
  return function submit(this: Owner, ...args: Args): Result {
    console.count(name)
    return method.apply(this, args)
  }
}

type QueueFactory = new (printer: DockDevice.Printer) => PrintQueue

const profiles = new Map<string, QueueFactory>()

/** Register a named queue when its class finishes initialization. */
function profile(name: string): (factory: QueueFactory, context: ClassDecoratorContext<QueueFactory>) => void {
  return (factory, context) => {
    if (profiles.has(name)) throw new Error(`Duplicate profile ${name} on ${context.name}`)
    profiles.set(name, factory)
  }
}

/** Record pause transitions once even if a button sends duplicate requests. */
function monitored(
  target: ClassAccessorDecoratorTarget<PrintQueue, boolean>,
  context: ClassAccessorDecoratorContext<PrintQueue, boolean>,
): ClassAccessorDecoratorResult<PrintQueue, boolean> {
  return {
    set(value) {
      if (target.get.call(this) === value) return
      console.info(String(context.name), value)
      target.set.call(this, value)
    },
  }
}

/** Bind a queue to a single printer until the operator changes stations. */
@profile("quarantine")
export class PrintQueue {
  @monitored
  accessor paused = false

  constructor(protected readonly printer: DockDevice.Printer) {}

  /** Send a ticket and record the serial number on successful completion. */
  @countSubmission
  async submit(ticket: Ticket): Promise<number> {
    if (this.paused) throw new Error("Print queue paused")
    const number = await this.printer.print(ticket.render())
    Queue.touch(this.printer.serial)
    if (!this.paused) await this.printer.cut?.()
    return number
  }
}

/** Print a quarantine ticket if the firmware has an active device. */
export async function quarantine(code: string): Promise<number | undefined> {
  const printer = DockDevice.current
  if (printer === undefined) return undefined
  const Factory = profiles.get("quarantine")
  if (Factory === undefined) throw new Error("Quarantine profile unavailable")
  const queue = new Factory(printer)
  return queue.submit(Ticket.held(code))
}
