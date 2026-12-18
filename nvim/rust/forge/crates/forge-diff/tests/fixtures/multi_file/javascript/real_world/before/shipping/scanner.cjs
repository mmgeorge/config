"use strict"

const { EventEmitter } = require("node:events")
const prefix = /^([A-Z]+)-([0-9]+)$/

/** Receive line-oriented scanner input from the serial bridge. */
function Scanner(depot) {
  if (!new.target) return new Scanner(depot)
  this.depot = depot
  this.events = new EventEmitter()
  this.pending = ""
  this.sequence = 0
}

/** Accept partial frames and preserve the final unfinished line. */
Scanner.prototype.write = function write(chunk) {
  const lines = (this.pending + chunk).split(/\r?\n/)
  this.pending = lines.pop()
  for (const line of lines) {
    const match = prefix.exec(line.trim())
    if (match === null || match[1] !== this.depot) {
      this.events.emit("rejected", line)
      continue
    }
    const [code, depot, serial] = match
    this.events.emit("scan", { code, depot, serial: Number(serial), sequence: ++this.sequence })
  }
}

/** Finish a scan without requiring a trailing line break. */
Scanner.prototype.end = function end() {
  if (this.pending.length > 0) this.write("\n")
  this.events.emit("end", this.sequence)
}

Object.defineProperty(Scanner.prototype, "busy", {
  /** Report whether the driver holds a partial frame. */
  get() {
    return this.pending.length > 0
  },
})

/** Open a scanner with callbacks for valid labels and damaged frames. */
module.exports = function scannerOpen(depot, { scan, rejected = console.warn }) {
  const reader = new Scanner(depot)
  reader.events.on("scan", scan)
  reader.events.on("rejected", rejected)
  return reader
}

module.exports.Scanner = Scanner
