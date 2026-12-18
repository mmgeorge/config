import type { OrderRequest, Service, Zone } from "./model.ts"

/** Freight inputs expressed in cents, grams and item counts. */
export type Parcel = {
  merchandise: number
  weight: number
  fragileCount: number
  chilledCount: number
}

/** Calculate freight for a specific service speed. */
export interface FreightStrategy {
  /** Calculate the freight amount in cents for the request and parcel. */
  quote(request: OrderRequest, parcel: Parcel): number
}

const baseFreight: Record<Zone, number> = { metro: 550, regional: 850, remote: 1500 }

/** Price a configured service with its own weight bands, credits and handling rules. */
export class FreightTariff implements FreightStrategy {
  static readonly economy = new FreightTariff("economy", 2500, 125)
  static readonly priority = new FreightTariff("priority", 2000, 160)

  private readonly service: Service
  private readonly includedWeight: number
  private readonly excessRate: number

  /** Configure one carrier tariff using grams and cents per excess band. */
  private constructor(service: Service, includedWeight: number, excessRate: number) {
    if (includedWeight <= 0 || excessRate < 0) {
      throw new Error("A freight tariff needs a positive weight band and a nonnegative rate")
    }
    this.service = service
    this.includedWeight = includedWeight
    this.excessRate = excessRate

    Object.freeze(this)
  }

  /** Select the shared tariff for the requested service. */
  static select(service: Service): FreightStrategy {
    switch (service) {
      case "economy":
        return FreightTariff.economy
      case "priority":
        return FreightTariff.priority
    }

    throw new Error("Unrecognized freight service")
  }

  /** Apply the carrier's handling and delivery charges to a parcel. */
  quote(request: OrderRequest, parcel: Parcel): number {
    const base = baseFreight[request.zone]
    const excess = Math.max(0, parcel.weight - this.includedWeight)
    const oversize = Math.ceil(excess / 500) * this.excessRate
    const chilled = parcel.chilledCount > 0 ? 650 : 0
    const fragile = parcel.fragileCount > 0
      ? 240 + Math.max(0, parcel.fragileCount - 1) * 75
      : 0
    const handling = oversize + chilled + fragile

    if (this.service === "economy") {
      const threshold = request.tier === "contract" ? 6500 : 9000
      const qualifies = request.zone === "metro" && parcel.merchandise >= threshold
      const waiver = qualifies ? base : 0
      return base + handling - waiver
    }

    const priority = request.zone === "remote" ? 975 : 725
    const eligibleForCredit = request.tier === "contract" && parcel.merchandise >= 12_000
    const credit = eligibleForCredit ? 300 : 0
    return base + handling + priority - credit
  }
}
