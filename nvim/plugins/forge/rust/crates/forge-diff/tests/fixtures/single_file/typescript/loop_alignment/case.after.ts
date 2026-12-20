import { OrderError } from "./model.ts"
import type { AccountTier, OrderRequest, Quote, QuotedLine, Zone } from "./model.ts"
import { FreightTariff } from "./freight.ts"
import type { PromotionBook } from "./promotions.ts"
import type { ProductCatalog } from "./catalog.ts"
import { CentAllocation } from "./quote-allocation.ts"

const tierRate: Record<AccountTier, number> = { guest: 0, member: 800, contract: 1350 }
const taxRate: Record<Zone, number> = { metro: 825, regional: 700, remote: 425 }
const parcelWeightByService = { economy: 30_000, priority: 22_000 }
const holidayAccountThreshold = 9000

type ParcelTotals = { weight: number; fragileCount: number; chilledCount: number }

/** Price orders against one product catalog and coupon policy. */
export class QuoteEngine {
  private readonly catalog: ProductCatalog
  private readonly promotions: PromotionBook
  private readonly freight: typeof FreightTariff.select

  /** Use the given pricing catalog and promotions for each quote. */
  constructor(
    catalog: ProductCatalog,
    promotions: PromotionBook,
    freight: typeof FreightTariff.select = FreightTariff.select,
  ) {
    this.catalog = catalog
    this.promotions = promotions
    this.freight = freight
    Object.freeze(this)
  }

  /** Build a quote and assign discount and tax cents to its lines. */
  quote(request: OrderRequest): Quote {
    const parcel: ParcelTotals = { weight: 0, fragileCount: 0, chilledCount: 0 }
    const lines: QuotedLine[] = []

    for (const line of request.lines) {
      const product = this.catalog.require(line.sku)
      parcel.weight += product.weight * line.quantity
      if (parcel.weight > parcelWeightByService[request.service]) {
        throw new OrderError("parcel_overweight", 422, "The order exceeds the service weight allowance")
      }
      switch (product.handling) {
        case "chilled":
          if (request.zone === "remote") {
            throw new OrderError("cold_chain_unavailable", 422, "Remote destinations have no chilled route")
          }
          parcel.chilledCount += line.quantity
          break
        case "fragile":
          parcel.fragileCount += line.quantity
          break
      }
      const taxExempt = product.handling === "chilled"
      const subtotal = product.price * line.quantity
      lines.push({
        ...line,
        subtotal,
        taxExempt,
        handling: product.handling,
        discount: 0,
        tax: 0,
      })
    }

    const subtotal = lines.reduce((sum, line) => sum + line.subtotal, 0)
    const contractCredit = request.tier === "contract" && subtotal >= holidayAccountThreshold ? 200 : 0
    const accountDiscount = Math.floor(subtotal * tierRate[request.tier] / 10_000) + contractCredit
    const promoSubtotal = subtotal - accountDiscount
    const campaignDiscount = this.promotions.discount(request, promoSubtotal)
    const discount = accountDiscount + campaignDiscount
    const lineDiscount = CentAllocation.apportion(discount, lines.map(({ sku, subtotal }) => ({ sku, weight: subtotal })))
    const netLines = lines.map((line) => {
      line.discount = lineDiscount.get(line.sku) ?? 0
      const taxable = line.taxExempt ? 0 : line.subtotal - line.discount
      return { sku: line.sku, weight: taxable }
    })

    const taxableMerchandise = netLines.reduce((total, line) => total + line.weight, 0)
    const tax = Math.round(taxableMerchandise * taxRate[request.zone] / 10_000)
    const lineTax = CentAllocation.apportion(tax, netLines)
    for (const line of lines) {
      line.tax = lineTax.get(line.sku) ?? 0
    }
    const merchandise = subtotal - discount

    const freight = this.freight(request.service).quote(request, { merchandise, ...parcel })
    return { lines, subtotal, discount, freight, tax, total: merchandise + freight + tax }
  }
}
