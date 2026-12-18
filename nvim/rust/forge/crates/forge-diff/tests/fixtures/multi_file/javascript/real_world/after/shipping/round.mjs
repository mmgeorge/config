import Crate, { ClimateCrate, courierProfile } from "./crates.js"
import scannerOpen from "./scanner.cjs"
import * as custody from "./custody.js"

export { default as Crate, ClimateCrate } from "./crates.js"
export * from "./custody.js"

const ExpressCrate = courierProfile(ClimateCrate, "Musée Éclair")
const destination = "Quai Est"

/** Reconcile a sequence of barcode scans against the carrier's manifest. */
export async function reconcile(crates, chunks) {
  const inbound = custody.custodyCreate(destination)
  const outbound = custody.departuresCreate(destination)
  const manifest = new Map()
  for (const crate of crates) {
    outbound.send(crate)
    manifest.set(crate.code, crate)
  }

  const exceptions = []
  const stop = inbound.subscribe(entry => outbound.receive(entry))
  const scanner = scannerOpen("LYON", {
    scan({ code, sequence }) {
      const crate = manifest.get(code)
      if (crate === undefined || inbound.find(code)) {
        exceptions.push(label`Scan ${sequence} · unexpected ${code}`)
        return
      }
      inbound.receive(crate, "Élise Noël")
    },
    rejected(line) {
      exceptions.push(label`Damaged label · ${line}`)
    },
  })

  try {
    for await (const chunk of chunks) scanner.write(chunk)
    scanner.end()
  } finally {
    stop()
  }

  const arrivals = []
  for await (const { code, desk, weight } of inbound) {
    arrivals.push(label`${code} → ${desk} · ${weight} kg`)
  }
  return { arrivals, exceptions, pending: outbound.size }
}

/** Prepare an overnight delivery with two packing profiles. */
export async function overnight() {
  const painting = new ExpressCrate("LYON")
  const photograph = Crate.create({ depot: "LYON", tags: ["fragile"] })
  painting.add({ accession: "PA-1932-014", kilos: 12, humidity: 48 }).seal("A-15")
  photograph.add({ accession: "PH-1987-209", kilos: 4 }).seal("A-16")
  const manifest = [painting, photograph]
  const labels = manifest.map(crate => crate.label())
  const { arrivals, ...summary } = await reconcile(manifest, [
    painting.code.slice(0, 3),
    painting.code.slice(3) + "\r\n",
    photograph.code + "\n",
    painting.code,
  ])
  return { labels, arrivals, ...summary }
}

/** Format a literal label while escaping tabs and newlines in interpolated values. */
export function label(parts, ...values) {
  return parts.reduce((text, part, index) => {
    const value = String(values[index] ?? "").replace(/[\t\r\n]+/gu, " ")
    return text + part + value
  }, "")
}
