/** Hardware contract installed by the receiving terminal firmware. */
declare namespace DockDevice {
  /** A print head can spool jobs before the operator replaces the paper. */
  interface Printer {
    readonly serial: string
    readonly capabilities: readonly Feature[]
    /** Print one or more rows in order. */
    print(...rows: string[]): Promise<number>
    /** Print a single formatted ticket. */
    print(ticket: Ticket): Promise<number>
  }

  /** Some models also expose a cutter. */
  interface Printer {
    /** Advance to the next blank ticket. */
    cut?(): Promise<void>
  }

  /** Functions advertised by a connected printer. */
  const enum Feature {
    Cutter = 1,
    Colour = 2,
    Barcode = 4,
  }

  /** A local ticket can contain multiple translations of the same label. */
  interface Ticket {
    readonly [language: string]: string
  }

  /** The firmware selects the first available print head. */
  const current: Printer | undefined
}

/** The serial driver is available only on a dock terminal. */
declare module "dock:serial" {
  /** Open a connection bound to the specified hardware serial number. */
  export function connect(serial: string): Promise<DockDevice.Printer>
  /** IDs of terminals currently answering discovery requests. */
  export const ports: readonly string[]
}
