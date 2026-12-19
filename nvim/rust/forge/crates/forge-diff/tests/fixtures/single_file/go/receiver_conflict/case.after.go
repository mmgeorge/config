package stock

type Shelf struct{ count int }
type Bin struct{ slots int }

func (s Shelf) Available() int { return s.count }
func (b Bin) Free() int { return b.slots }

func canStore(place Shelf, bins []Bin, needed int) bool {
	if place.Available() >= needed {
		return true
	}
	for _, place := range bins {
		needed -= place.Free()
	}
	return place.Available() >= needed
}
