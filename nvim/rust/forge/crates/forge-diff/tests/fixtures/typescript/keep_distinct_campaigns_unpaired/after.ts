import { OrderError } from "./model.ts"
import type { OrderRequest } from "./model.ts"

type Match = { type: "skip" } | { type: "reject"; message: string } | { type: "apply"; discount: number }

/** A configured coupon rule that can accept, reject or defer to the next rule. */
export interface Promotion {
  /** Evaluate the coupon against the subtotal after the account discount. */
  evaluate(request: OrderRequest, subtotal: number): Match
}

type OfferTerms = {
  code: string
  minimum: number
  eligibility: (request: OrderRequest) => boolean
  message: string
}

/** Resolve coupon codes through an ordered collection of promotion strategies. */
export class PromotionBook {
  private readonly rules: readonly Promotion[]

  /** Keep the rule order supplied by the active campaign. */
  constructor(rules: readonly Promotion[]) {
    if (rules.length === 0) {
      throw new Error("The promotion campaign requires at least one rule")
    }
    const unique = new Set(rules)
    if (unique.size !== rules.length) {
      throw new Error("The promotion campaign contains the same rule twice")
    }
    this.rules = [...unique]
  }

  /** Calculate the discount or identify the rule that made the coupon ineligible. */
  discount(request: OrderRequest, subtotal: number): number {
    if (request.coupon === null) {
      return 0
    }
    for (const rule of this.rules) {
      const decision = rule.evaluate(request, subtotal)
      switch (decision.type) {
        case "apply":
          if (!Number.isSafeInteger(decision.discount) || decision.discount < 0 || decision.discount > subtotal) {
            throw new Error("Promotion rule returned a discount outside the merchandise total")
          }
          return decision.discount
        case "reject":
          if (decision.message === "") {
            throw new Error("Promotion rejection requires a customer-facing reason")
          }
          throw new OrderError("coupon_unavailable", 422, decision.message)
        case "skip":
          continue
      }
    }
    throw new OrderError("coupon_unavailable", 422, "The coupon code is unknown")
  }
}

/** Assemble promotion strategies for the current carrier campaign. */
export class CampaignFactory {
  /** Build the set of campaigns available on the holiday schedule. */
  static create(): PromotionBook {
    return new PromotionBook([
      CampaignFactory.rule({
        code: "WINTER10",
        minimum: 3800,
        eligibility: () => true,
        message: "WINTER10 requires 3800 cents of merchandise",
      }, (subtotal) => Math.min(2100, Math.floor(subtotal / 10))),
      CampaignFactory.rule({
        code: "CEDAR7",
        minimum: 6500,
        eligibility: (request) => request.zone !== "metro" && request.service === "economy",
        message: "CEDAR7 requires economy delivery outside the metro zone",
      }, () => 700),
      CampaignFactory.rule({
        code: "RIDGE5",
        minimum: 5500,
        eligibility: (request) => request.zone === "regional" && request.preference !== "shortest",
        message: "RIDGE5 requires a regional order that can use the Ridge lane",
      }, () => 500),
      CampaignFactory.rule({
        code: "WELCOME",
        minimum: 4000,
        eligibility: (request) => request.tier !== "contract",
        message: "WELCOME requires a guest or member order with 4000 cents of merchandise",
      }, () => 500),
    ])
  }

  /** Create a rule that captures coupon eligibility and benefit calculation. */
  private static rule(terms: OfferTerms, value: (subtotal: number) => number): Promotion {
    return {
      evaluate: (request, subtotal) => {
        if (request.coupon !== terms.code) {
          return { type: "skip" }
        }
        if (subtotal < terms.minimum || !terms.eligibility(request)) {
          return { type: "reject", message: terms.message }
        }
        const discount = Math.min(subtotal, value(subtotal))
        return { type: "apply", discount }
      },
    }
  }
}
