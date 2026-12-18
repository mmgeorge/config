import { OrderError } from "./model.ts"
import type { Product } from "./model.ts"

/** Resolve products for pricing, warehouse allocation and manifest reporting. */
export class ProductCatalog {
  private readonly products: Map<string, Product>

  /** Index the products by SKU and reject conflicting definitions. */
  constructor(products: Product[]) {
    this.products = new Map()
    for (const product of products) {
      if (this.products.has(product.sku)) {
        throw new Error(`Duplicate product ${product.sku}`)
      }
      if (product.weight <= 0 || product.price < 0) {
        throw new Error(`Invalid physical catalog entry ${product.sku}`)
      }
      this.products.set(product.sku, { ...product })
    }
  }

  /** Resolve an SKU or report nearby catalog entries for the same prefix. */
  require(sku: string): Product {
    const product = this.products.get(sku)
    if (product) {
      return product
    }

    const prefix = sku.split("-")[0]?.slice(0, 2)
    const suggestions: string[] = []
    if (prefix) {
      for (const candidate of this.products.keys()) {
        if (candidate.startsWith(prefix)) {
          suggestions.push(candidate)
        }
      }
    }
    suggestions.sort()
    const detail = suggestions.length === 0
      ? `Unknown SKU ${sku}`
      : `Unknown SKU ${sku}. Matching entries include ${suggestions.join(", ")}`
    throw new OrderError("unknown_product", 422, detail)
  }
}
