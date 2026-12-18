type City = { id: string; label: string }
type Props = { city: City; choose: (key: string) => void }

export function CityOption({ city, choose }: Props) {
  return (
    <button onClick={() => choose(city.label)}>
      {city.label}
    </button>
  )
}
