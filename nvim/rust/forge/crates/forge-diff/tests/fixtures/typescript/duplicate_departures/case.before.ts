import type { DispatchSlot, Product, Zone } from "./model.ts"
import { FulfillmentYard } from "./warehouse.ts"
import { OrderService } from "./order-service.ts"
import { ProductCatalog } from "./catalog.ts"
import { QuoteEngine } from "./pricing.ts"
import { CampaignFactory } from "./promotions.ts"

/** The fixed date used for dispatch and refund examples. */
export const demoDate = Date.parse("2026-12-15T09:00:00Z")

const product: Product[] = [
  { sku: "BLANKET", price: 4200, weight: 1420, handling: "standard" },
  { sku: "CHEESE", price: 2180, weight: 350, handling: "chilled" },
  { sku: "CIDER", price: 1250, weight: 880, handling: "chilled" },
  { sku: "COCOA", price: 1450, weight: 320, handling: "standard" },
  { sku: "LANTERN", price: 2850, weight: 480, handling: "fragile" },
  { sku: "MAP", price: 900, weight: 120, handling: "standard" },
  { sku: "MUG", price: 1350, weight: 310, handling: "fragile" },
  { sku: "THERMOS", price: 3400, weight: 580, handling: "standard" },
  { sku: "TEA", price: 950, weight: 160, handling: "standard" },
]

const zone: Zone[] = ["metro", "regional", "remote"]

/** Create a fresh service with stock and capacity for the demo orders. */
export function createDemoService(): OrderService {
  const warehouse = [
    {
      id: "harbor",
      zones: zone,
      handling: ["standard", "fragile"] as const,
      stock: new Map([["LANTERN", 8], ["MAP", 30], ["BLANKET", 5], ["COCOA", 24], ["MUG", 12], ["TEA", 24]]),
    },
    {
      id: "ridge",
      zones: zone.slice(0, 2),
      handling: ["standard", "fragile", "chilled"] as const,
      stock: new Map([["LANTERN", 4], ["CIDER", 10], ["CHEESE", 15], ["BLANKET", 10], ["THERMOS", 12]]),
    },
    {
      id: "cedar",
      zones: zone.slice(1),
      handling: ["standard", "fragile"] as const,
      stock: new Map([["MAP", 18], ["THERMOS", 8], ["BLANKET", 12], ["MUG", 6], ["TEA", 35]]),
    },
  ]
  const slots: DispatchSlot[] = []
  for (const { id } of warehouse) {
    slots.push(
      { warehouse: id, date: "2026-12-15", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: 5, booked: 0 },
      { warehouse: id, date: "2026-12-15", cutoffHour: 17, parcelWeight: 28000, chilledUnits: 18, capacity: 8, booked: 0 },
      { warehouse: id, date: "2026-12-16", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: id === "ridge" ? 6 : 8, booked: 0 },
      { warehouse: id, date: "2026-12-17", cutoffHour: 16, parcelWeight: 28000, chilledUnits: 18, capacity: 9, booked: 0 },
      { warehouse: id, date: "2026-12-18", cutoffHour: 12, parcelWeight: 18000, chilledUnits: 8, capacity: 11, booked: 0 },
      { warehouse: id, date: "2026-12-18", cutoffHour: 17, parcelWeight: 28000, chilledUnits: 18, capacity: 14, booked: 0 },
      { warehouse: id, date: "2026-12-19", cutoffHour: 15, parcelWeight: 18000, chilledUnits: 8, capacity: 4, booked: 0 },
      { warehouse: id, date: "2026-12-21", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: 7, booked: 0 },
      { warehouse: id, date: "2026-12-22", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: 7, booked: 0 },
      { warehouse: id, date: "2026-12-23", cutoffHour: 13, parcelWeight: 18000, chilledUnits: 8, capacity: 7, booked: 0 },
      { warehouse: id, date: "2026-12-26", cutoffHour: 15, parcelWeight: 18000, chilledUnits: 8, capacity: 5, booked: 0 },
      { warehouse: id, date: "2026-12-28", cutoffHour: 15, parcelWeight: 18000, chilledUnits: 8, capacity: 10, booked: 0 },
      { warehouse: id, date: "2026-12-29", cutoffHour: 15, parcelWeight: 18000, chilledUnits: 8, capacity: 10, booked: 0 },
      { warehouse: id, date: "2026-12-30", cutoffHour: 15, parcelWeight: 18000, chilledUnits: 8, capacity: 10, booked: 0 },
    )
  }
  const catalog = new ProductCatalog(product)
  const yard = new FulfillmentYard(warehouse, slots)
  const pricing = new QuoteEngine(catalog, CampaignFactory.create())
  return new OrderService(catalog, yard, pricing)
}
