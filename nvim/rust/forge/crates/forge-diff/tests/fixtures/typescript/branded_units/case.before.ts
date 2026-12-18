type Meters = number & { unit: "m" }
type Feet = number & { unit: "ft" }

export function altitude(readFeet: () => Feet): Feet {
  const height = readFeet()
  return height
}
