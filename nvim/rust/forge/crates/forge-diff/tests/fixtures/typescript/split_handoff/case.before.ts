type Parcel = { id: string, weight: number }

export function handoff(parcel: Parcel, depot: string, rate: number) {
  const route = depot + "/" + parcel.id
  const label = route.toUpperCase()
  const grams = Math.ceil(parcel.weight * 1000)
  const fee = grams * rate
  return { label, fee }
}
