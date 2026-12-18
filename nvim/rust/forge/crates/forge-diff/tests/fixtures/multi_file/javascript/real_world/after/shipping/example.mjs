import printer from "./forms.cjs"

const { overnight } = await import("./round.mjs")
const shipment = await overnight()
const {
  labels,
  pending
} = shipment

for (const line of labels) console.log(line)
const printed = await printer.submit(
  [shipment],
  line => console.log(line)
)
console.log({ printed, pending })
