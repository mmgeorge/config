package render

type Frame struct {
	pixels []byte
	undo   []byte
}

func (f *Frame) Snapshot() {
	f.undo = append([]byte(nil), f.pixels...)
}
