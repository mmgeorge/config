const portCount = 20
type Port = "input" | "output"
type Routing = Map<string, Readonly<Partial<Record<Port, number>>>>
const rack: Routing = new Map()
