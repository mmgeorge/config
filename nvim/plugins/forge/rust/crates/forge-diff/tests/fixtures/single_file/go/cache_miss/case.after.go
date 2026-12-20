package palette

type Codes map[string]int

func (codes Codes) Lookup(name string) (int, bool) {
	value, ok := codes[name]
	return value, ok
}

func (codes Codes) Size() int { return len(codes) }
