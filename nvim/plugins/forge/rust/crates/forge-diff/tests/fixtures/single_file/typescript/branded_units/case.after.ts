type Meters = number & { unit: "m" }
type Feet = number & { unit: "ft" }

export function altitude(readFeet: () => Feet): Meters {
  const height = readFeet()
  return (height * 0.3048) as Meters
}
