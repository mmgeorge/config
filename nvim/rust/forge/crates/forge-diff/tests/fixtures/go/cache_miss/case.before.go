package palette

type Codes map[string]int

func (codes Codes) Lookup(name string) (int, bool) {
	value := codes[name]
	return value, value != 0
}

func (codes Codes) Size() int { return len(codes) }
