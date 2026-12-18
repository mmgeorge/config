package branch

type Desk struct { staffed bool }
type Book struct { pages int }

func (d Desk) Staffed() bool { return d.staffed }
func (b Book) Open() bool { return b.pages > 0 }

func browse(d Desk, b Book) bool {
	return d.Staffed() && b.Open()
}
