const rate = 0.75

export function quote(parcels, rate) {
  const charge = parcel => parcel.weight * rate
  return parcels.map(charge)
}

export const baseRate = rate
