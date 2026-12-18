import type { DispatchSlot, Product, Zone } from "./model.ts"
import { FulfillmentYard } from "./warehouse.ts"
import { OrderService } from "./order-service.ts"
import { ProductCatalog } from "./catalog.ts"
import { QuoteEngine } from "./pricing.ts"
import { CampaignFactory } from "./promotions.ts"

/** The fixed date used for dispatch and refund examples. */
export const demoDate = Date.parse("2026-12-15T09:00:00Z")

const product: Product[] = [
  { sku: "CHEESE", price: 2250, weight: 350, handling: "chilled" },
  { sku: "CIDER", price: 1325, weight: 910, handling: "chilled" },
  { sku: "TRUFFLE", price: 2600, weight: 180, handling: "chilled" },
  { sku: "BLANKET", price: 4450, weight: 1420, handling: "standard" },
  { sku: "COCOA", price: 1480, weight: 320, handling: "standard" },
  { sku: "MAP", price: 925, weight: 120, handling: "standard" },
  { sku: "TEA", price: 990, weight: 150, handling: "standard" },
  { sku: "THERMOS", price: 3500, weight: 610, handling: "standard" },
  { sku: "LANTERN", price: 2950, weight: 470, handling: "fragile" },
  { sku: "MUG", price: 1400, weight: 315, handling: "fragile" },
]

const zone: Zone[] = ["metro", "regional", "remote"]

/** Create a fresh service with stock and capacity for the demo orders. */
export function createDemoService(): OrderService {
  const warehouse = [
    {
      id: "harbor",
      zones: zone,
      handling: ["standard", "fragile"] as const,
      stock: new Map([
        ["MAP", 32],
        ["COCOA", 24],
        ["BLANKET", 6],
        ["MUG", 18],
        ["LANTERN", 7],
        ["TEA", 24],
      ]),
    },
    {
      id: "ridge",
      zones: zone.slice(0, 2),
      handling: ["standard", "fragile", "chilled"] as const,
      stock: new Map([
        ["TRUFFLE", 8],
        ["CHEESE", 16],
        ["CIDER", 12],
        ["BLANKET", 10],
        ["LANTERN", 4],
        ["THERMOS", 12],
      ]),
    },
    {
      id: "cedar",
      zones: zone.slice(1),
      handling: ["standard", "fragile"] as const,
      stock: new Map([
        ["MAP", 20],
        ["THERMOS", 9],
        ["BLANKET", 12],
        ["MUG", 6],
        ["TEA", 30],
        ["COCOA", 12],
      ]),
    },
  ]
  const slots: DispatchSlot[] = []
  for (const { id } of warehouse) {
    const priorityReserve = id === "ridge" ? 3 : 2
    slots.push(
      { warehouse: id, date: "2026-12-15", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: 5, booked: 0 },
      { warehouse: id, date: "2026-12-15", cutoffHour: 18, parcelWeight: 28000, chilledUnits: 16, capacity: 8, priorityReserve, booked: 0 },
      { warehouse: id, date: "2026-12-16", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: id === "ridge" ? 6 : 8, booked: 0 },
      { warehouse: id, date: "2026-12-18", cutoffHour: 12, parcelWeight: 18000, chilledUnits: 8, capacity: 11, booked: 0 },
      { warehouse: id, date: "2026-12-18", cutoffHour: 18, parcelWeight: 28000, chilledUnits: 16, capacity: 14, priorityReserve, booked: 0 },
      { warehouse: id, date: "2026-12-21", cutoffHour: 14, parcelWeight: 20000, chilledUnits: 9, capacity: 8, priorityReserve, booked: 0 },
      { warehouse: id, date: "2026-12-22", cutoffHour: 14, parcelWeight: 20000, chilledUnits: 9, capacity: 8, priorityReserve, booked: 0 },
      { warehouse: id, date: "2026-12-22", cutoffHour: 18, parcelWeight: 28000, chilledUnits: 16, capacity: 12, priorityReserve, booked: 0 },
      { warehouse: id, date: "2026-12-23", cutoffHour: 14, parcelWeight: 20000, chilledUnits: 9, capacity: 8, priorityReserve, booked: 0 },
      { warehouse: id, date: "2026-12-26", cutoffHour: 15, parcelWeight: 18000, chilledUnits: 8, capacity: 5, booked: 0 },
      { warehouse: id, date: "2026-12-28", cutoffHour: 16, parcelWeight: 20000, chilledUnits: 10, capacity: 11, booked: 0 },
      { warehouse: id, date: "2026-12-29", cutoffHour: 16, parcelWeight: 20000, chilledUnits: 10, capacity: 11, booked: 0 },
      { warehouse: id, date: "2026-12-30", cutoffHour: 16, parcelWeight: 20000, chilledUnits: 10, capacity: 11, booked: 0 },
    )
  }
  const catalog = new ProductCatalog(product)
  const yard = new FulfillmentYard(warehouse, slots)
  const pricing = new QuoteEngine(catalog, CampaignFactory.create())
  return new OrderService(catalog, yard, pricing)
}
