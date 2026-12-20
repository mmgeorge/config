type Channel = "left" | "right"

type Meter<Levels> = {
  [Key in keyof Levels]: Levels[Key][]
}

type Balance = Record<Channel, number>
