type Channel = "left" | "right"

type Meter<Levels> = {
  [Channel in keyof Levels]: Levels[Channel][]
}

type Balance = Record<Channel, number>
