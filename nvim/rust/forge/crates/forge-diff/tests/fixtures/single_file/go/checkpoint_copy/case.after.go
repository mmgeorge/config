package render

type Frame struct {
	pixels []byte
	undo   []byte
	saved  []byte
}

func (f *Frame) Snapshot() {
	f.undo = append([]byte(nil), f.pixels...)
	f.saved = append([]byte(nil), f.pixels...)
}
